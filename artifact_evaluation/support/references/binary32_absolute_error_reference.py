#!/usr/bin/env python3
"""Integer-only semantic oracle for the frozen binary32 absolute-error policy.

This module is deliberately a *semantic* reference, not a codec.  It classifies
stored IEEE-754 binary32 words, converts finite values to exact dyadic integers,
models one checked signed-64 block quantizer, rounds reconstruction to binary32
with round-to-nearest/ties-to-even, and proves the caller's absolute-error bound
without using host floating-point arithmetic.

The module does not define headers, byte ordering, bit packing, stream framing,
or a production hardware interface.  Any failure named by the frozen policy
selects the complete raw stored-bit block; exceptional values always use an
exact, position-preserving side bypass.
"""

from __future__ import annotations

from dataclasses import dataclass
from enum import Enum
import json
from typing import Iterable, Sequence


UINT32_LIMIT = 1 << 32
POLICY_TARGET_PATH = (
    "evaluation/config/binary32_absolute_error_implementation_target.json"
)
SEMANTIC_GOLDEN_SCHEMA = "binary32_absolute_error_semantic_golden_v1.0"


class ConfigurationError(ValueError):
    """The caller supplied an unsupported frame configuration."""


class MalformedRecordError(ValueError):
    """A candidate record is ambiguous or cannot be represented canonically."""


class FrameMode(str, Enum):
    LOSSLESS_STORED_BITS = "lossless_stored_bits"
    BOUNDED_ABSOLUTE_ERROR = "bounded_lossy_absolute_error"


class Binary32Class(str, Enum):
    FINITE_NORMAL = "finite_normal"
    POSITIVE_ZERO = "positive_zero"
    NEGATIVE_ZERO = "negative_zero"
    SUBNORMAL = "subnormal"
    POSITIVE_INFINITY = "positive_infinity"
    NEGATIVE_INFINITY = "negative_infinity"
    QUIET_NAN = "quiet_nan"
    SIGNALING_NAN = "signaling_nan"


class FailureCode(str, Enum):
    SIGNED64_RANGE = "signed64_range_failure"
    SCALE_OR_METADATA_CAPACITY = "scale_or_metadata_capacity_failure"
    CHECKED_OPERATION = "checked_operation_failure"
    RECONSTRUCTION_NOT_FINITE_NORMAL = "reconstruction_not_finite_normal"
    EXACT_DYADIC_ERROR_PROOF = "exact_dyadic_error_proof_failure"
    UNREPRESENTABLE_OR_AMBIGUOUS_RECORD = (
        "unrepresentable_or_ambiguous_encoded_record"
    )


FAILURE_PRIORITY = tuple(code.value for code in FailureCode)


def _require_integer(value: object, label: str) -> int:
    if not isinstance(value, int) or isinstance(value, bool):
        raise TypeError(f"{label} must be an integer")
    return value


def _require_word(word: object, label: str = "stored word") -> int:
    value = _require_integer(word, label)
    if not 0 <= value < UINT32_LIMIT:
        raise ValueError(f"{label} must be in [0, 2^32)")
    return value


def _trailing_zero_count(value: int) -> int:
    if value <= 0:
        raise ValueError("trailing-zero input must be positive")
    return (value & -value).bit_length() - 1


@dataclass(frozen=True)
class Dyadic:
    """Canonical exact value ``coefficient * 2**exponent``.

    Zero has the sole representation ``(0, 0)``.  Every nonzero coefficient is
    odd, which makes equality and JSON golden vectors deterministic.
    """

    coefficient: int
    exponent: int

    def __post_init__(self) -> None:
        coefficient = _require_integer(self.coefficient, "dyadic coefficient")
        exponent = _require_integer(self.exponent, "dyadic exponent")
        if coefficient == 0:
            object.__setattr__(self, "exponent", 0)
            return
        shift = _trailing_zero_count(abs(coefficient))
        if shift:
            object.__setattr__(self, "coefficient", coefficient >> shift)
            object.__setattr__(self, "exponent", exponent + shift)


@dataclass(frozen=True)
class OracleLimits:
    """Finite capacities of the future RTL target, injectable for small tests."""

    max_block_size: int = 64
    signed_bits: int = 64
    code_bits: int = 64
    scale_min: int = -256
    scale_max: int = 255

    def __post_init__(self) -> None:
        for field in ("max_block_size", "signed_bits", "code_bits"):
            value = _require_integer(getattr(self, field), field)
            if value < 1:
                raise ValueError(f"{field} must be positive")
        if self.signed_bits < 2:
            raise ValueError("signed_bits must be at least two")
        _require_integer(self.scale_min, "scale_min")
        _require_integer(self.scale_max, "scale_max")
        if self.scale_min > self.scale_max:
            raise ValueError("scale_min must not exceed scale_max")

    @property
    def signed_min(self) -> int:
        return -(1 << (self.signed_bits - 1))

    @property
    def signed_max(self) -> int:
        return (1 << (self.signed_bits - 1)) - 1

    @property
    def code_max(self) -> int:
        return (1 << self.code_bits) - 1


@dataclass(frozen=True)
class FrameConfig:
    mode: FrameMode
    block_size: int
    source_items: int
    error_bound_word: int | None = None

    def __post_init__(self) -> None:
        if not isinstance(self.mode, FrameMode):
            raise ConfigurationError("mode must be one supported FrameMode")
        block_size = _require_integer(self.block_size, "block_size")
        source_items = _require_integer(self.source_items, "source_items")
        if block_size < 1:
            raise ConfigurationError("block_size must be positive")
        if source_items < 0:
            raise ConfigurationError("source_items must be nonnegative")
        if self.mode is FrameMode.LOSSLESS_STORED_BITS:
            if self.error_bound_word is not None:
                raise ConfigurationError("lossless mode must not carry an error bound")
        else:
            if self.error_bound_word is None:
                raise ConfigurationError("bounded mode requires an error bound")
            try:
                decode_positive_error_bound(self.error_bound_word)
            except (TypeError, ValueError) as error:
                raise ConfigurationError(str(error)) from error


@dataclass(frozen=True)
class BlockTag:
    block_index: int
    item_count: int
    last_block: bool

    def __post_init__(self) -> None:
        block_index = _require_integer(self.block_index, "block_index")
        item_count = _require_integer(self.item_count, "item_count")
        if block_index < 0:
            raise ValueError("block_index must be nonnegative")
        if item_count < 1:
            raise ValueError("a materialized block must contain at least one item")
        if not isinstance(self.last_block, bool):
            raise TypeError("last_block must be Boolean")


@dataclass(frozen=True)
class ScaledBlock:
    tag: BlockTag
    original_words: tuple[int, ...]
    bypass_mask: int
    bypass_words: tuple[int, ...]
    scale: int
    scaled_values: tuple[int, ...]


@dataclass(frozen=True)
class DyadicBlockRecord:
    tag: BlockTag
    bypass_mask: int
    bypass_words: tuple[int, ...]
    scale: int
    base: int
    step: int
    bit_width: int
    codes: tuple[int, ...]


@dataclass(frozen=True)
class RawBlockRecord:
    tag: BlockTag
    words: tuple[int, ...]
    failure: FailureCode | None


@dataclass(frozen=True)
class SampleProof:
    position: int
    sample_class: Binary32Class
    bypassed: bool
    source_word: int
    reconstructed_word: int
    source_value: Dyadic | None
    reconstructed_value: Dyadic | None
    absolute_error: Dyadic | None
    error_bound: Dyadic | None
    accepted: bool


@dataclass(frozen=True)
class CandidateAttempt:
    raw_record: RawBlockRecord
    scaled_block: ScaledBlock | None
    candidate_record: DyadicBlockRecord | None
    candidate_reconstructed_words: tuple[int, ...] | None
    proofs: tuple[SampleProof, ...]
    failure: FailureCode | None

    @property
    def selected_record(self) -> RawBlockRecord | DyadicBlockRecord:
        if self.failure is not None or self.candidate_record is None:
            return self.raw_record
        return self.candidate_record

    @property
    def reconstructed_words(self) -> tuple[int, ...]:
        if self.failure is not None or self.candidate_reconstructed_words is None:
            return self.raw_record.words
        return self.candidate_reconstructed_words


@dataclass(frozen=True)
class FrameEvaluation:
    config: FrameConfig
    blocks: tuple[CandidateAttempt, ...]
    reconstructed_words: tuple[int, ...]


class _Fallback(RuntimeError):
    def __init__(self, code: FailureCode, detail: str) -> None:
        super().__init__(detail)
        self.code = code


def classify_binary32(word: int) -> Binary32Class:
    """Classify one stored binary32 word without a numeric conversion."""

    value = _require_word(word)
    sign = value >> 31
    biased_exponent = (value >> 23) & 0xFF
    fraction = value & 0x7FFFFF
    if biased_exponent == 0:
        if fraction == 0:
            return (
                Binary32Class.NEGATIVE_ZERO
                if sign
                else Binary32Class.POSITIVE_ZERO
            )
        return Binary32Class.SUBNORMAL
    if biased_exponent == 0xFF:
        if fraction == 0:
            return (
                Binary32Class.NEGATIVE_INFINITY
                if sign
                else Binary32Class.POSITIVE_INFINITY
            )
        if fraction & (1 << 22):
            return Binary32Class.QUIET_NAN
        return Binary32Class.SIGNALING_NAN
    return Binary32Class.FINITE_NORMAL


def decode_binary32_dyadic(word: int) -> Dyadic:
    """Decode one finite binary32 stored word to its canonical exact dyadic."""

    value = _require_word(word)
    classification = classify_binary32(value)
    if classification in {
        Binary32Class.POSITIVE_INFINITY,
        Binary32Class.NEGATIVE_INFINITY,
        Binary32Class.QUIET_NAN,
        Binary32Class.SIGNALING_NAN,
    }:
        raise ValueError("infinity and NaN do not have finite dyadic values")
    sign = -1 if value >> 31 else 1
    biased_exponent = (value >> 23) & 0xFF
    fraction = value & 0x7FFFFF
    if biased_exponent == 0:
        if fraction == 0:
            return Dyadic(0, 0)
        return Dyadic(sign * fraction, -149)
    significand = (1 << 23) | fraction
    return Dyadic(sign * significand, biased_exponent - 150)


def decode_positive_error_bound(word: int) -> Dyadic:
    """Decode the caller's positive, finite, nonzero binary32 error bound."""

    value = _require_word(word, "error_bound_word")
    if value >> 31:
        raise ValueError("error bound must have a zero sign bit")
    classification = classify_binary32(value)
    if classification in {
        Binary32Class.POSITIVE_ZERO,
        Binary32Class.NEGATIVE_ZERO,
        Binary32Class.POSITIVE_INFINITY,
        Binary32Class.NEGATIVE_INFINITY,
        Binary32Class.QUIET_NAN,
        Binary32Class.SIGNALING_NAN,
    }:
        raise ValueError("error bound must be positive, finite, and nonzero")
    return decode_binary32_dyadic(value)


def _round_nonnegative_shift_rne(value: int, discard_bits: int) -> int:
    """Round ``value / 2**discard_bits`` to nearest integer, ties to even."""

    value = _require_integer(value, "rounding value")
    discard_bits = _require_integer(discard_bits, "discard_bits")
    if value < 0:
        raise ValueError("rounding value must be nonnegative")
    if discard_bits <= 0:
        return value << -discard_bits
    quotient, remainder = divmod(value, 1 << discard_bits)
    halfway = 1 << (discard_bits - 1)
    if remainder > halfway or (remainder == halfway and (quotient & 1)):
        quotient += 1
    return quotient


def encode_binary32_rne(value: Dyadic) -> int:
    """Encode an exact dyadic as binary32 using nearest/ties-to-even.

    Overflow produces the appropriately signed infinity, matching IEEE-754
    round-to-nearest behavior.  Underflow may produce a signed zero.
    """

    if not isinstance(value, Dyadic):
        raise TypeError("value must be a Dyadic")
    coefficient = value.coefficient
    if coefficient == 0:
        return 0
    sign_word = 0x80000000 if coefficient < 0 else 0
    magnitude = abs(coefficient)
    floor_log2 = magnitude.bit_length() - 1 + value.exponent

    if floor_log2 < -126:
        units = _round_nonnegative_shift_rne(
            magnitude, -(value.exponent + 149)
        )
        if units == 0:
            return sign_word
        if units < (1 << 23):
            return sign_word | units
        if units == (1 << 23):
            return sign_word | (1 << 23)
        raise AssertionError("subnormal rounding exceeded the minimum normal")

    significand = _round_nonnegative_shift_rne(
        magnitude, magnitude.bit_length() - 24
    )
    if significand == (1 << 24):
        significand >>= 1
        floor_log2 += 1
    if floor_log2 > 127:
        return sign_word | 0x7F800000
    biased_exponent = floor_log2 + 127
    fraction = significand - (1 << 23)
    if not (1 <= biased_exponent <= 254 and 0 <= fraction < (1 << 23)):
        raise AssertionError("normal binary32 encoding invariant failed")
    return sign_word | (biased_exponent << 23) | fraction


def exact_abs_difference(left: Dyadic, right: Dyadic) -> Dyadic:
    """Return ``abs(left-right)`` exactly."""

    common_exponent = min(left.exponent, right.exponent)
    left_integer = left.coefficient << (left.exponent - common_exponent)
    right_integer = right.coefficient << (right.exponent - common_exponent)
    return Dyadic(abs(left_integer - right_integer), common_exponent)


def exact_dyadic_le(left: Dyadic, right: Dyadic) -> bool:
    """Exact nonnegative dyadic comparison."""

    if left.coefficient < 0 or right.coefficient < 0:
        raise ValueError("exact_dyadic_le expects nonnegative operands")
    common_exponent = min(left.exponent, right.exponent)
    return (
        left.coefficient << (left.exponent - common_exponent)
        <= right.coefficient << (right.exponent - common_exponent)
    )


def exact_error_le(source: Dyadic, reconstructed: Dyadic, bound: Dyadic) -> bool:
    """Prove ``abs(source-reconstructed) <= bound`` using integers only."""

    if bound.coefficient <= 0:
        raise ValueError("bound must be positive")
    return exact_dyadic_le(exact_abs_difference(source, reconstructed), bound)


def integer_error_radius(bound: Dyadic, scale: int) -> int:
    """Return ``floor(bound / 2**scale)`` exactly for a positive dyadic."""

    if bound.coefficient <= 0:
        raise ValueError("bound must be positive")
    scale = _require_integer(scale, "scale")
    shift = bound.exponent - scale
    if shift >= 0:
        return bound.coefficient << shift
    return bound.coefficient >> -shift


def nearest_odd_lattice_code(delta: int, radius: int) -> int:
    """Quantize a nonnegative integer delta on spacing ``2*radius+1``.

    The odd spacing eliminates exact half-way cases.  The comparison is written
    as ``remainder > radius`` rather than ``delta + radius`` so a fixed-width
    implementation need not introduce a gratuitous addition overflow.
    """

    delta = _require_integer(delta, "delta")
    radius = _require_integer(radius, "radius")
    if delta < 0 or radius < 0:
        raise ValueError("delta and radius must be nonnegative")
    step = 2 * radius + 1
    quotient, remainder = divmod(delta, step)
    return quotient + int(remainder > radius)


def _fits_signed(value: int, limits: OracleLimits) -> bool:
    return limits.signed_min <= value <= limits.signed_max


def _derive_scaled_block(
    tag: BlockTag, words: tuple[int, ...], limits: OracleLimits
) -> ScaledBlock:
    if tag.item_count > limits.max_block_size:
        raise _Fallback(
            FailureCode.SCALE_OR_METADATA_CAPACITY,
            "block item count exceeds the configured capacity",
        )
    classes = tuple(classify_binary32(word) for word in words)
    finite_values = tuple(
        decode_binary32_dyadic(word)
        for word, classification in zip(words, classes, strict=True)
        if classification is Binary32Class.FINITE_NORMAL
    )
    bypass_mask = 0
    bypass_words = []
    for position, (word, classification) in enumerate(
        zip(words, classes, strict=True)
    ):
        bypassed = classification is not Binary32Class.FINITE_NORMAL
        bypass_mask |= int(bypassed) << position
        bypass_words.append(word if bypassed else 0)

    if not finite_values:
        return ScaledBlock(
            tag=tag,
            original_words=words,
            bypass_mask=bypass_mask,
            bypass_words=tuple(bypass_words),
            scale=0,
            scaled_values=(0,) * tag.item_count,
        )

    scale = min(value.exponent for value in finite_values)
    if not limits.scale_min <= scale <= limits.scale_max:
        raise _Fallback(
            FailureCode.SCALE_OR_METADATA_CAPACITY,
            "block scale does not fit the configured metadata",
        )
    scaled_values: list[int] = []
    for word, classification in zip(words, classes, strict=True):
        if classification is not Binary32Class.FINITE_NORMAL:
            scaled_values.append(0)
            continue
        dyadic = decode_binary32_dyadic(word)
        shift = dyadic.exponent - scale
        scaled = dyadic.coefficient << shift
        if not _fits_signed(scaled, limits):
            raise _Fallback(
                FailureCode.SIGNED64_RANGE,
                "scaled finite-normal value does not fit checked signed arithmetic",
            )
        scaled_values.append(scaled)
    return ScaledBlock(
        tag=tag,
        original_words=words,
        bypass_mask=bypass_mask,
        bypass_words=tuple(bypass_words),
        scale=scale,
        scaled_values=tuple(scaled_values),
    )


def _build_candidate(
    scaled: ScaledBlock, bound: Dyadic, limits: OracleLimits
) -> DyadicBlockRecord:
    numeric_positions = tuple(
        position
        for position in range(scaled.tag.item_count)
        if not ((scaled.bypass_mask >> position) & 1)
    )
    if not numeric_positions:
        return DyadicBlockRecord(
            tag=scaled.tag,
            bypass_mask=scaled.bypass_mask,
            bypass_words=scaled.bypass_words,
            scale=0,
            base=0,
            step=1,
            bit_width=0,
            codes=(0,) * scaled.tag.item_count,
        )

    radius = integer_error_radius(bound, scaled.scale)
    if radius > (limits.code_max - 1) // 2:
        raise _Fallback(
            FailureCode.SCALE_OR_METADATA_CAPACITY,
            "quantizer radius or odd step exceeds metadata capacity",
        )
    step = 2 * radius + 1
    base = min(scaled.scaled_values[position] for position in numeric_positions)
    codes: list[int] = []
    for position, value in enumerate(scaled.scaled_values):
        if (scaled.bypass_mask >> position) & 1:
            codes.append(0)
            continue
        delta = value - base
        if not 0 <= delta <= limits.code_max:
            raise _Fallback(
                FailureCode.CHECKED_OPERATION,
                "checked base subtraction exceeded the unsigned code domain",
            )
        code = nearest_odd_lattice_code(delta, radius)
        if code > limits.code_max:
            raise _Fallback(
                FailureCode.CHECKED_OPERATION,
                "quantized code exceeded the configured code width",
            )
        codes.append(code)
    bit_width = max(codes).bit_length()
    if bit_width > limits.code_bits:
        raise _Fallback(
            FailureCode.SCALE_OR_METADATA_CAPACITY,
            "bit width exceeds the configured metadata",
        )
    candidate = DyadicBlockRecord(
        tag=scaled.tag,
        bypass_mask=scaled.bypass_mask,
        bypass_words=scaled.bypass_words,
        scale=scaled.scale,
        base=base,
        step=step,
        bit_width=bit_width,
        codes=tuple(codes),
    )
    try:
        validate_candidate_record(candidate, limits, bound)
    except MalformedRecordError as error:
        raise _Fallback(
            FailureCode.UNREPRESENTABLE_OR_AMBIGUOUS_RECORD, str(error)
        ) from error
    return candidate


def validate_candidate_record(
    record: DyadicBlockRecord,
    limits: OracleLimits = OracleLimits(),
    error_bound: Dyadic | None = None,
) -> None:
    """Reject every noncanonical or policy-ambiguous candidate record.

    This is the public proof boundary, not merely a structural parser.  A
    positive error bound is therefore mandatory: without it, an arbitrary odd
    lattice step could be structurally valid while violating the frozen
    bounded-lossy policy.
    """

    if not isinstance(record, DyadicBlockRecord):
        raise MalformedRecordError("record must be a DyadicBlockRecord")
    if not isinstance(limits, OracleLimits):
        raise MalformedRecordError("limits must be an OracleLimits instance")
    if not isinstance(record.tag, BlockTag):
        raise MalformedRecordError("record tag must be a BlockTag")
    if not isinstance(record.bypass_words, tuple) or not isinstance(
        record.codes, tuple
    ):
        raise MalformedRecordError("record lane arrays must be tuples")
    if not isinstance(error_bound, Dyadic) or error_bound.coefficient <= 0:
        raise MalformedRecordError(
            "candidate validation requires a positive Dyadic error bound"
        )

    try:
        bypass_mask = _require_integer(record.bypass_mask, "bypass_mask")
        scale = _require_integer(record.scale, "scale")
        base = _require_integer(record.base, "base")
        step = _require_integer(record.step, "step")
        bit_width = _require_integer(record.bit_width, "bit_width")
    except (TypeError, ValueError) as error:
        raise MalformedRecordError(str(error)) from error

    count = record.tag.item_count
    if count > limits.max_block_size:
        raise MalformedRecordError("record item count exceeds block capacity")
    if len(record.bypass_words) != count or len(record.codes) != count:
        raise MalformedRecordError("record lane arrays must match item_count")
    if not 0 <= bypass_mask < (1 << count):
        raise MalformedRecordError("bypass mask contains an out-of-range position")
    if not limits.scale_min <= scale <= limits.scale_max:
        raise MalformedRecordError("record scale exceeds metadata capacity")
    if not _fits_signed(base, limits):
        raise MalformedRecordError("record base exceeds signed capacity")
    if not 1 <= step <= limits.code_max or not (step & 1):
        raise MalformedRecordError("record step must be positive, odd, and representable")
    if not 0 <= bit_width <= limits.code_bits:
        raise MalformedRecordError("record bit width exceeds metadata capacity")

    numeric_count = 0
    for position, (bypass_word, code) in enumerate(
        zip(record.bypass_words, record.codes, strict=True)
    ):
        try:
            _require_word(bypass_word, f"bypass_words[{position}]")
            _require_integer(code, f"codes[{position}]")
        except (TypeError, ValueError) as error:
            raise MalformedRecordError(str(error)) from error
        if not 0 <= code <= limits.code_max:
            raise MalformedRecordError("record code exceeds configured capacity")
        bypassed = bool((bypass_mask >> position) & 1)
        if bypassed:
            if code != 0:
                raise MalformedRecordError("bypass lanes require canonical zero codes")
            if classify_binary32(bypass_word) is Binary32Class.FINITE_NORMAL:
                raise MalformedRecordError("finite normals cannot use the side bypass")
        else:
            numeric_count += 1
            if bypass_word != 0:
                raise MalformedRecordError(
                    "numeric lanes require canonical zero bypass words"
                )
    required_width = max(record.codes).bit_length()
    if record.bit_width != required_width:
        raise MalformedRecordError("record bit width is not canonical")
    if numeric_count == 0:
        if (record.scale, record.base, record.step, record.bit_width) != (0, 0, 1, 0):
            raise MalformedRecordError("all-bypass record is not canonical")
    else:
        radius = integer_error_radius(error_bound, record.scale)
        if radius > (limits.code_max - 1) // 2:
            raise MalformedRecordError("bound-derived step is not representable")
        if record.step != 2 * radius + 1:
            raise MalformedRecordError("record step disagrees with bound and scale")


def reconstruct_candidate(
    record: DyadicBlockRecord,
    limits: OracleLimits = OracleLimits(),
    error_bound: Dyadic | None = None,
) -> tuple[int, ...]:
    """Reconstruct a policy-validated candidate and check every numeric lane."""

    validate_candidate_record(record, limits, error_bound)
    words: list[int] = []
    for position, (bypass_word, code) in enumerate(
        zip(record.bypass_words, record.codes, strict=True)
    ):
        if (record.bypass_mask >> position) & 1:
            words.append(bypass_word)
            continue
        product = code * record.step
        if not _fits_signed(product, limits):
            raise _Fallback(
                FailureCode.CHECKED_OPERATION,
                "checked code-times-step multiplication overflowed",
            )
        reconstructed_integer = record.base + product
        if not _fits_signed(reconstructed_integer, limits):
            raise _Fallback(
                FailureCode.CHECKED_OPERATION,
                "checked base-plus-product addition overflowed",
            )
        reconstructed_word = encode_binary32_rne(
            Dyadic(reconstructed_integer, record.scale)
        )
        if classify_binary32(reconstructed_word) is not Binary32Class.FINITE_NORMAL:
            raise _Fallback(
                FailureCode.RECONSTRUCTION_NOT_FINITE_NORMAL,
                "numeric reconstruction did not produce a finite normal",
            )
        words.append(reconstructed_word)
    return tuple(words)


def _prove_candidate(
    source_words: tuple[int, ...],
    record: DyadicBlockRecord,
    reconstructed_words: tuple[int, ...],
    bound: Dyadic,
) -> tuple[SampleProof, ...]:
    proofs: list[SampleProof] = []
    any_failed = False
    for position, (source_word, reconstructed_word) in enumerate(
        zip(source_words, reconstructed_words, strict=True)
    ):
        sample_class = classify_binary32(source_word)
        bypassed = bool((record.bypass_mask >> position) & 1)
        expected_bypass = sample_class is not Binary32Class.FINITE_NORMAL
        if bypassed != expected_bypass:
            raise _Fallback(
                FailureCode.UNREPRESENTABLE_OR_AMBIGUOUS_RECORD,
                "record classification mask disagrees with the source",
            )
        if bypassed:
            accepted = reconstructed_word == source_word
            proofs.append(
                SampleProof(
                    position=position,
                    sample_class=sample_class,
                    bypassed=True,
                    source_word=source_word,
                    reconstructed_word=reconstructed_word,
                    source_value=None,
                    reconstructed_value=None,
                    absolute_error=None,
                    error_bound=None,
                    accepted=accepted,
                )
            )
        else:
            source_value = decode_binary32_dyadic(source_word)
            reconstructed_value = decode_binary32_dyadic(reconstructed_word)
            difference = exact_abs_difference(source_value, reconstructed_value)
            accepted = exact_dyadic_le(difference, bound)
            proofs.append(
                SampleProof(
                    position=position,
                    sample_class=sample_class,
                    bypassed=False,
                    source_word=source_word,
                    reconstructed_word=reconstructed_word,
                    source_value=source_value,
                    reconstructed_value=reconstructed_value,
                    absolute_error=difference,
                    error_bound=bound,
                    accepted=accepted,
                )
            )
        any_failed |= not accepted
    if any_failed:
        raise _Fallback(
            FailureCode.EXACT_DYADIC_ERROR_PROOF,
            "at least one per-sample exact absolute-error proof failed",
        )
    return tuple(proofs)


def evaluate_block(
    tag: BlockTag,
    words: Sequence[int],
    mode: FrameMode,
    error_bound: Dyadic | None = None,
    limits: OracleLimits = OracleLimits(),
) -> CandidateAttempt:
    """Evaluate one block atomically, selecting raw on every legal failure."""

    source_words = tuple(_require_word(word) for word in words)
    if len(source_words) != tag.item_count:
        raise ValueError("block length must equal tag.item_count")
    if tag.item_count > limits.max_block_size:
        raise ConfigurationError("block item count exceeds oracle block capacity")
    raw = RawBlockRecord(tag=tag, words=source_words, failure=None)
    if mode is FrameMode.LOSSLESS_STORED_BITS:
        if error_bound is not None:
            raise ConfigurationError("lossless block must not carry an error bound")
        return CandidateAttempt(raw, None, None, None, (), None)
    if mode is not FrameMode.BOUNDED_ABSOLUTE_ERROR:
        raise ConfigurationError("unsupported frame mode")
    if not isinstance(error_bound, Dyadic) or error_bound.coefficient <= 0:
        raise ConfigurationError("bounded block requires a positive Dyadic bound")

    scaled: ScaledBlock | None = None
    candidate: DyadicBlockRecord | None = None
    candidate_words: tuple[int, ...] | None = None
    proofs: tuple[SampleProof, ...] = ()
    try:
        scaled = _derive_scaled_block(tag, source_words, limits)
        candidate = _build_candidate(scaled, error_bound, limits)
        candidate_words = reconstruct_candidate(candidate, limits, error_bound)
        proofs = _prove_candidate(source_words, candidate, candidate_words, error_bound)
    except MalformedRecordError as error:
        failure = FailureCode.UNREPRESENTABLE_OR_AMBIGUOUS_RECORD
        raw = RawBlockRecord(tag=tag, words=source_words, failure=failure)
        return CandidateAttempt(
            raw, scaled, candidate, candidate_words, proofs, failure
        )
    except _Fallback as error:
        raw = RawBlockRecord(tag=tag, words=source_words, failure=error.code)
        return CandidateAttempt(
            raw, scaled, candidate, candidate_words, proofs, error.code
        )
    return CandidateAttempt(raw, scaled, candidate, candidate_words, proofs, None)


def evaluate_frame(
    words: Iterable[int],
    config: FrameConfig,
    limits: OracleLimits = OracleLimits(),
) -> FrameEvaluation:
    """Split a frame into fixed-capacity blocks and evaluate each whole block."""

    source_words = tuple(_require_word(word) for word in words)
    if config.source_items != len(source_words):
        raise ConfigurationError("source_items must equal the supplied frame length")
    if config.block_size > limits.max_block_size:
        raise ConfigurationError("block_size exceeds the oracle block capacity")
    bound = (
        decode_positive_error_bound(config.error_bound_word)
        if config.mode is FrameMode.BOUNDED_ABSOLUTE_ERROR
        else None
    )
    attempts: list[CandidateAttempt] = []
    for start in range(0, len(source_words), config.block_size):
        block_words = source_words[start : start + config.block_size]
        tag = BlockTag(
            block_index=len(attempts),
            item_count=len(block_words),
            last_block=start + len(block_words) == len(source_words),
        )
        attempts.append(evaluate_block(tag, block_words, config.mode, bound, limits))
    reconstructed = tuple(
        word for attempt in attempts for word in attempt.reconstructed_words
    )
    return FrameEvaluation(config, tuple(attempts), reconstructed)


def _hex_word(word: int) -> str:
    return f"0x{word:08x}"


def _dyadic_json(value: Dyadic | None) -> dict[str, object] | None:
    if value is None:
        return None
    return {"coefficient": str(value.coefficient), "exponent": value.exponent}


def _tag_json(tag: BlockTag) -> dict[str, object]:
    return {
        "block_index": tag.block_index,
        "item_count": tag.item_count,
        "last_block": tag.last_block,
    }


def _attempt_json(attempt: CandidateAttempt) -> dict[str, object]:
    scaled = attempt.scaled_block
    candidate = attempt.candidate_record
    return {
        "tag": _tag_json(attempt.raw_record.tag),
        "source_words": [_hex_word(word) for word in attempt.raw_record.words],
        "failure": attempt.failure.value if attempt.failure else None,
        "selected_mode": (
            "raw_stored_bits" if isinstance(attempt.selected_record, RawBlockRecord)
            else "bounded_dyadic_candidate"
        ),
        "scaled": None
        if scaled is None
        else {
            "bypass_mask": str(scaled.bypass_mask),
            "bypass_positions": [
                position
                for position in range(scaled.tag.item_count)
                if (scaled.bypass_mask >> position) & 1
            ],
            "bypass_words": [_hex_word(word) for word in scaled.bypass_words],
            "scale": scaled.scale,
            "scaled_values": [str(value) for value in scaled.scaled_values],
        },
        "candidate": None
        if candidate is None
        else {
            "bypass_mask": str(candidate.bypass_mask),
            "bypass_words": [_hex_word(word) for word in candidate.bypass_words],
            "scale": candidate.scale,
            "base": str(candidate.base),
            "step": str(candidate.step),
            "bit_width": candidate.bit_width,
            "codes": [str(code) for code in candidate.codes],
        },
        "candidate_reconstructed_words": None
        if attempt.candidate_reconstructed_words is None
        else [_hex_word(word) for word in attempt.candidate_reconstructed_words],
        "selected_reconstructed_words": [
            _hex_word(word) for word in attempt.reconstructed_words
        ],
        "proofs": [
            {
                "position": proof.position,
                "class": proof.sample_class.value,
                "bypassed": proof.bypassed,
                "source_word": _hex_word(proof.source_word),
                "reconstructed_word": _hex_word(proof.reconstructed_word),
                "source_value": _dyadic_json(proof.source_value),
                "reconstructed_value": _dyadic_json(proof.reconstructed_value),
                "absolute_error": _dyadic_json(proof.absolute_error),
                "error_bound": _dyadic_json(proof.error_bound),
                "accepted": proof.accepted,
            }
            for proof in attempt.proofs
        ],
    }


_GOLDEN_VECTOR_SPECS = (
    {
        "name": "lossless_preserves_all_stored_classes",
        "mode": FrameMode.LOSSLESS_STORED_BITS,
        "block_size": 9,
        "error_bound_word": None,
        "words": (
            0x3F800000,
            0x00000000,
            0x80000000,
            0x00000001,
            0x7F800000,
            0xFF800000,
            0x7FC12345,
            0x7F812345,
            0xBF800000,
        ),
    },
    {
        "name": "bounded_mixed_exact_bypass_and_numeric_lanes",
        "mode": FrameMode.BOUNDED_ABSOLUTE_ERROR,
        "block_size": 9,
        "error_bound_word": 0x00000001,
        "words": (
            0x3F800000,
            0x00000000,
            0x80000000,
            0x00000001,
            0x7F800000,
            0xFF800000,
            0x7FC12345,
            0x7F812345,
            0xC0000000,
        ),
    },
    {
        "name": "bounded_all_bypass_canonical_candidate",
        "mode": FrameMode.BOUNDED_ABSOLUTE_ERROR,
        "block_size": 8,
        "error_bound_word": 0x3F000000,
        "words": (
            0x00000000,
            0x80000000,
            0x00000001,
            0x807FFFFF,
            0x7F800000,
            0xFF800000,
            0x7FC00001,
            0x7F800001,
        ),
    },
    {
        "name": "bounded_zero_radius_exact_candidate",
        "mode": FrameMode.BOUNDED_ABSOLUTE_ERROR,
        "block_size": 2,
        "error_bound_word": 0x00000001,
        "words": (0x3F800000, 0x3FC00000),
    },
    {
        "name": "bounded_positive_candidate_reaches_error_bound",
        "mode": FrameMode.BOUNDED_ABSOLUTE_ERROR,
        "block_size": 3,
        "error_bound_word": 0x3F000000,
        "words": (0x3F800000, 0x3FC00000, 0x40200000),
    },
    {
        "name": "bounded_negative_candidate_reaches_error_bound",
        "mode": FrameMode.BOUNDED_ABSOLUTE_ERROR,
        "block_size": 3,
        "error_bound_word": 0x3F000000,
        "words": (0xBF800000, 0xBFC00000, 0xC0200000),
    },
    {
        "name": "bounded_cross_zero_candidate_reaches_error_bound",
        "mode": FrameMode.BOUNDED_ABSOLUTE_ERROR,
        "block_size": 2,
        "error_bound_word": 0x3F800000,
        "words": (0xBF800000, 0x3F800000),
    },
    {
        "name": "rounded_binary32_postcheck_forces_raw",
        "mode": FrameMode.BOUNDED_ABSOLUTE_ERROR,
        "block_size": 2,
        "error_bound_word": 0x3F000000,
        "words": (0xC92B8682, 0x4B7EA2CF),
    },
    {
        "name": "nonnormal_reconstruction_forces_raw",
        "mode": FrameMode.BOUNDED_ABSOLUTE_ERROR,
        "block_size": 2,
        "error_bound_word": 0x3F800000,
        "words": (0xC0400000, 0x3F800000),
    },
    {
        "name": "scaled_signed64_range_forces_raw",
        "mode": FrameMode.BOUNDED_ABSOLUTE_ERROR,
        "block_size": 2,
        "error_bound_word": 0x3F000000,
        "words": (0x00800000, 0x7F000000),
    },
    {
        "name": "step_capacity_forces_raw",
        "mode": FrameMode.BOUNDED_ABSOLUTE_ERROR,
        "block_size": 2,
        "error_bound_word": 0x7F7FFFFF,
        "words": (0x3F800000, 0x40000000),
    },
    {
        "name": "checked_reconstruction_operation_forces_raw",
        "mode": FrameMode.BOUNDED_ABSOLUTE_ERROR,
        "block_size": 3,
        "error_bound_word": 0x33800000,
        "words": (0x27DA1700, 0x345A0320, 0x205E6366),
    },
)


def semantic_golden_document(policy_target_sha256: str) -> dict[str, object]:
    """Build the deterministic semantic fixture; no codec bytes are produced."""

    if (
        not isinstance(policy_target_sha256, str)
        or len(policy_target_sha256) != 64
        or any(character not in "0123456789abcdef" for character in policy_target_sha256)
    ):
        raise ValueError("policy_target_sha256 must be 64 lower-case hex digits")
    vectors: list[dict[str, object]] = []
    for specification in _GOLDEN_VECTOR_SPECS:
        words = specification["words"]
        mode = specification["mode"]
        error_bound_word = specification["error_bound_word"]
        config = FrameConfig(
            mode=mode,
            block_size=specification["block_size"],
            source_items=len(words),
            error_bound_word=error_bound_word,
        )
        evaluation = evaluate_frame(words, config)
        vectors.append(
            {
                "name": specification["name"],
                "mode": mode.value,
                "block_size": config.block_size,
                "error_bound_word": (
                    _hex_word(error_bound_word)
                    if error_bound_word is not None
                    else None
                ),
                "blocks": [_attempt_json(block) for block in evaluation.blocks],
            }
        )
    return {
        "schema_version": SEMANTIC_GOLDEN_SCHEMA,
        "artifact_id": "modularhwcomp.binary32-absolute-error-semantic-golden",
        "scope": (
            "Integer-only stored-word, dyadic, checked-block, fallback, and "
            "proof semantics for pre-RTL validation."
        ),
        "byte_format_status": "not_frozen",
        "codec_serialization_present": False,
        "heldout_dataset_payloads_read": False,
        "policy_target": {
            "path": POLICY_TARGET_PATH,
            "sha256": policy_target_sha256,
        },
        "integer_arithmetic_limits": {
            "max_block_size": 64,
            "signed_bits": 64,
            "code_bits": 64,
            "scale_min": -256,
            "scale_max": 255,
        },
        "failure_priority": list(FAILURE_PRIORITY),
        "vectors": vectors,
    }


def canonical_semantic_golden_json(policy_target_sha256: str) -> str:
    """Return canonical checked-in fixture text."""

    return json.dumps(
        semantic_golden_document(policy_target_sha256), sort_keys=True, indent=2
    ) + "\n"
