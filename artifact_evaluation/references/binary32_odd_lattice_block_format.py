#!/usr/bin/env python3
"""Byte-exact block oracle for the bounded-binary32 ``BOL1`` format.

The existing :mod:`binary32_absolute_error_reference` module remains the
authoritative arithmetic and error-proof oracle.  This module adds only the
deterministic block grammar that follows the fixed 20-byte frame header.

Each materialized block begins with ``mode, item_count``.  Raw blocks contain
the original binary32 stored words.  Numeric lattice blocks contain
``bit_width, scale:s16le, base:s64le`` followed by compact LSB-first codes.
Mixed lattice blocks insert an LSB-first bypass bitmap before the code payload
and append exact little-endian bypass words in original-position order.

The odd step is intentionally not stored.  The decoder rederives it exactly
from the frame error bound and block scale, preventing redundant metadata from
becoming inconsistent.  Candidate selection is byte-exact and strict: raw wins
ties, every semantic failure, and every all-bypass block.
"""

from __future__ import annotations

from dataclasses import dataclass
from enum import IntEnum
from typing import Iterable

import binary32_absolute_error_reference as semantic


FORMAT_MAX_BLOCK_SIZE = 64
FORMAT_SCALE_MIN = -149
FORMAT_SCALE_MAX = 127
RAW_PREFIX_BYTES = 2
COMPRESSED_PREFIX_BYTES = 13

FORMAT_LIMITS = semantic.OracleLimits(
    max_block_size=FORMAT_MAX_BLOCK_SIZE,
    signed_bits=64,
    code_bits=64,
    scale_min=FORMAT_SCALE_MIN,
    scale_max=FORMAT_SCALE_MAX,
)


class BlockMode(IntEnum):
    RAW = 0x00
    NUMERIC_LATTICE = 0x01
    MIXED_LATTICE = 0x02


class BlockFormatError(ValueError):
    """A block record is noncanonical, truncated, or unsupported."""


@dataclass(frozen=True)
class BlockCosts:
    raw_bytes: int
    candidate_bytes: int | None
    candidate_mode: BlockMode | None
    selected_mode: BlockMode


@dataclass(frozen=True)
class EncodedBlock:
    payload: bytes
    mode: BlockMode
    raw_bytes: int
    candidate_bytes: int | None


@dataclass(frozen=True)
class DecodedBlock:
    mode: BlockMode
    tag: semantic.BlockTag
    reconstructed_words: tuple[int, ...]
    candidate_record: semantic.DyadicBlockRecord | None


def _ceil_bytes(bit_count: int) -> int:
    if bit_count < 0:
        raise BlockFormatError("bit count must be nonnegative")
    return (bit_count + 7) // 8


def _require_plain_int(value: object, label: str) -> int:
    if not isinstance(value, int) or isinstance(value, bool):
        raise BlockFormatError(f"{label} must be an integer")
    return value


def _validate_tag(tag: semantic.BlockTag) -> None:
    if not isinstance(tag, semantic.BlockTag):
        raise BlockFormatError("tag must be a semantic BlockTag")
    if not 1 <= tag.item_count <= FORMAT_MAX_BLOCK_SIZE:
        raise BlockFormatError("item count must be in [1, 64]")
    if not 0 <= tag.block_index <= 0xFFFFFFFF:
        raise BlockFormatError("block index exceeds the selected UInt32 tag")


def _validate_word(word: object, label: str) -> int:
    value = _require_plain_int(word, label)
    if not 0 <= value <= 0xFFFFFFFF:
        raise BlockFormatError(f"{label} is not a binary32 stored word")
    return value


def calculate_block_costs(
    item_count: int,
    bit_width: int,
    bypass_count: int,
    *,
    candidate_available: bool = True,
) -> BlockCosts:
    """Return exact block-record costs and strict-smaller selection.

    An all-bypass candidate has no compressed representation: it necessarily
    carries every raw word plus metadata, so the sole canonical wire choice is
    raw mode.
    """

    n = _require_plain_int(item_count, "item_count")
    width = _require_plain_int(bit_width, "bit_width")
    bypasses = _require_plain_int(bypass_count, "bypass_count")
    if not 1 <= n <= FORMAT_MAX_BLOCK_SIZE:
        raise BlockFormatError("item_count must be in [1, 64]")
    if not 0 <= width <= 64:
        raise BlockFormatError("bit_width must be in [0, 64]")
    if not 0 <= bypasses <= n:
        raise BlockFormatError("bypass_count must be in [0, item_count]")
    if not isinstance(candidate_available, bool):
        raise BlockFormatError("candidate_available must be Boolean")

    raw_bytes = RAW_PREFIX_BYTES + 4 * n
    if not candidate_available or bypasses == n:
        return BlockCosts(raw_bytes, None, None, BlockMode.RAW)

    if bypasses == 0:
        mode = BlockMode.NUMERIC_LATTICE
        candidate_bytes = COMPRESSED_PREFIX_BYTES + _ceil_bytes(n * width)
    else:
        mode = BlockMode.MIXED_LATTICE
        numeric_count = n - bypasses
        candidate_bytes = (
            COMPRESSED_PREFIX_BYTES
            + _ceil_bytes(n)
            + _ceil_bytes(numeric_count * width)
            + 4 * bypasses
        )
    selected = mode if candidate_bytes < raw_bytes else BlockMode.RAW
    return BlockCosts(raw_bytes, candidate_bytes, mode, selected)


def _validate_raw_record(record: semantic.RawBlockRecord) -> tuple[int, ...]:
    if not isinstance(record, semantic.RawBlockRecord):
        raise BlockFormatError("raw record must be a semantic RawBlockRecord")
    _validate_tag(record.tag)
    if not isinstance(record.words, tuple):
        raise BlockFormatError("raw words must be a tuple")
    if len(record.words) != record.tag.item_count:
        raise BlockFormatError("raw word count disagrees with item_count")
    return tuple(
        _validate_word(word, f"raw word {index}")
        for index, word in enumerate(record.words)
    )


def _semantic_candidate_check(
    raw: semantic.RawBlockRecord,
    candidate: semantic.DyadicBlockRecord,
    error_bound: semantic.Dyadic,
) -> tuple[int, ...]:
    if candidate.tag != raw.tag:
        raise BlockFormatError("candidate and raw tags disagree")
    try:
        semantic.validate_candidate_record(candidate, FORMAT_LIMITS, error_bound)
        reconstructed = semantic.reconstruct_candidate(
            candidate, FORMAT_LIMITS, error_bound
        )
    except (semantic.MalformedRecordError, RuntimeError, TypeError, ValueError) as error:
        raise BlockFormatError(str(error)) from error

    for position, (source, restored) in enumerate(
        zip(raw.words, reconstructed, strict=True)
    ):
        bypassed = bool((candidate.bypass_mask >> position) & 1)
        source_class = semantic.classify_binary32(source)
        expected_bypass = source_class is not semantic.Binary32Class.FINITE_NORMAL
        if bypassed != expected_bypass:
            raise BlockFormatError("candidate bypass mask disagrees with source class")
        if bypassed:
            if restored != source:
                raise BlockFormatError("bypass word is not bit-exact")
        else:
            source_value = semantic.decode_binary32_dyadic(source)
            restored_value = semantic.decode_binary32_dyadic(restored)
            if not semantic.exact_error_le(source_value, restored_value, error_bound):
                raise BlockFormatError("candidate violates the absolute error bound")
    return reconstructed


def _encode_raw(record: semantic.RawBlockRecord) -> bytes:
    words = _validate_raw_record(record)
    output = bytearray((BlockMode.RAW, record.tag.item_count))
    for word in words:
        output.extend(word.to_bytes(4, "little", signed=False))
    return bytes(output)


def _pack_codes(codes: Iterable[int], bit_width: int) -> bytes:
    code_values = tuple(codes)
    if bit_width == 0:
        if any(code_values):
            raise BlockFormatError("zero-width code stream contains a nonzero code")
        return b""
    mask = (1 << bit_width) - 1
    payload = 0
    for index, code in enumerate(code_values):
        value = _require_plain_int(code, f"code {index}")
        if not 0 <= value <= mask:
            raise BlockFormatError("code exceeds its declared bit width")
        payload |= value << (index * bit_width)
    return payload.to_bytes(_ceil_bytes(len(code_values) * bit_width), "little")


def _encode_candidate(candidate: semantic.DyadicBlockRecord) -> bytes:
    n = candidate.tag.item_count
    bypass_positions = tuple(
        position for position in range(n)
        if (candidate.bypass_mask >> position) & 1
    )
    if len(bypass_positions) == n:
        raise BlockFormatError("all-bypass candidates have no compressed wire mode")
    mode = (
        BlockMode.NUMERIC_LATTICE
        if not bypass_positions
        else BlockMode.MIXED_LATTICE
    )
    output = bytearray((mode, n, candidate.bit_width))
    output.extend(candidate.scale.to_bytes(2, "little", signed=True))
    output.extend(candidate.base.to_bytes(8, "little", signed=True))

    if mode is BlockMode.MIXED_LATTICE:
        output.extend(
            candidate.bypass_mask.to_bytes(_ceil_bytes(n), "little", signed=False)
        )
    numeric_codes = tuple(
        candidate.codes[position]
        for position in range(n)
        if not ((candidate.bypass_mask >> position) & 1)
    )
    output.extend(_pack_codes(numeric_codes, candidate.bit_width))
    for position in bypass_positions:
        output.extend(
            candidate.bypass_words[position].to_bytes(4, "little", signed=False)
        )
    return bytes(output)


def encode_attempt(
    attempt: semantic.CandidateAttempt,
    error_bound_word: int,
) -> EncodedBlock:
    """Encode one proved semantic attempt with raw-on-any-failure behavior."""

    if not isinstance(attempt, semantic.CandidateAttempt):
        raise BlockFormatError("attempt must be a semantic CandidateAttempt")
    error_word = _validate_word(error_bound_word, "error_bound_word")
    try:
        error_bound = semantic.decode_positive_error_bound(error_word)
    except (TypeError, ValueError) as error:
        raise BlockFormatError(str(error)) from error
    raw_payload = _encode_raw(attempt.raw_record)

    candidate = attempt.candidate_record
    if attempt.failure is not None or candidate is None:
        return EncodedBlock(raw_payload, BlockMode.RAW, len(raw_payload), None)

    try:
        _semantic_candidate_check(attempt.raw_record, candidate, error_bound)
        bypass_count = candidate.bypass_mask.bit_count()
        costs = calculate_block_costs(
            candidate.tag.item_count,
            candidate.bit_width,
            bypass_count,
        )
        if costs.selected_mode is BlockMode.RAW:
            return EncodedBlock(
                raw_payload, BlockMode.RAW, costs.raw_bytes, costs.candidate_bytes
            )
        candidate_payload = _encode_candidate(candidate)
        if len(candidate_payload) != costs.candidate_bytes:
            raise BlockFormatError("candidate bytes disagree with exact cost")
        return EncodedBlock(
            candidate_payload,
            costs.selected_mode,
            costs.raw_bytes,
            costs.candidate_bytes,
        )
    except BlockFormatError:
        # Candidate construction, representation, or proof failure is an atomic
        # raw fallback.  The authoritative raw record has already been checked.
        return EncodedBlock(raw_payload, BlockMode.RAW, len(raw_payload), None)


def _validate_zero_padding(payload: bytes, meaningful_bits: int, label: str) -> None:
    if meaningful_bits == 0:
        if payload:
            raise BlockFormatError(f"{label} unexpectedly contains bytes")
        return
    remainder = meaningful_bits & 7
    if remainder and payload[-1] >> remainder:
        raise BlockFormatError(f"{label} has nonzero terminal padding")


def _unpack_codes(payload: bytes, count: int, bit_width: int) -> tuple[int, ...]:
    meaningful_bits = count * bit_width
    if len(payload) != _ceil_bytes(meaningful_bits):
        raise BlockFormatError("code payload length is inconsistent")
    _validate_zero_padding(payload, meaningful_bits, "code payload")
    if bit_width == 0:
        return (0,) * count
    packed = int.from_bytes(payload, "little", signed=False)
    mask = (1 << bit_width) - 1
    return tuple((packed >> (index * bit_width)) & mask for index in range(count))


def decode_block(
    payload: bytes,
    tag: semantic.BlockTag,
    error_bound_word: int,
) -> DecodedBlock:
    """Strictly parse and reconstruct exactly one BOL1 block record."""

    if not isinstance(payload, bytes):
        raise BlockFormatError("payload must be immutable bytes")
    _validate_tag(tag)
    error_word = _validate_word(error_bound_word, "error_bound_word")
    try:
        error_bound = semantic.decode_positive_error_bound(error_word)
    except (TypeError, ValueError) as error:
        raise BlockFormatError(str(error)) from error
    if len(payload) < RAW_PREFIX_BYTES:
        raise BlockFormatError("block record is truncated before mode/count")
    try:
        mode = BlockMode(payload[0])
    except ValueError as error:
        raise BlockFormatError("unknown block mode") from error
    if payload[1] != tag.item_count:
        raise BlockFormatError("stored item count disagrees with expected block")

    n = tag.item_count
    if mode is BlockMode.RAW:
        expected = RAW_PREFIX_BYTES + 4 * n
        if len(payload) != expected:
            raise BlockFormatError("raw block length is inconsistent")
        words = tuple(
            int.from_bytes(payload[2 + 4 * index : 6 + 4 * index], "little")
            for index in range(n)
        )
        return DecodedBlock(mode, tag, words, None)

    if len(payload) < COMPRESSED_PREFIX_BYTES:
        raise BlockFormatError("compressed block prefix is truncated")
    bit_width = payload[2]
    if bit_width > 64:
        raise BlockFormatError("bit width exceeds UInt64 code capacity")
    scale = int.from_bytes(payload[3:5], "little", signed=True)
    if not FORMAT_SCALE_MIN <= scale <= FORMAT_SCALE_MAX:
        raise BlockFormatError("scale is outside the binary32 hardware domain")
    base = int.from_bytes(payload[5:13], "little", signed=True)

    cursor = COMPRESSED_PREFIX_BYTES
    if mode is BlockMode.NUMERIC_LATTICE:
        bypass_mask = 0
        bypass_count = 0
    else:
        bitmap_bytes = _ceil_bytes(n)
        if len(payload) < cursor + bitmap_bytes:
            raise BlockFormatError("mixed bypass bitmap is truncated")
        bitmap_payload = payload[cursor : cursor + bitmap_bytes]
        _validate_zero_padding(bitmap_payload, n, "bypass bitmap")
        bypass_mask = int.from_bytes(bitmap_payload, "little")
        bypass_count = bypass_mask.bit_count()
        if not 1 <= bypass_count < n:
            raise BlockFormatError("mixed mode requires both numeric and bypass lanes")
        cursor += bitmap_bytes

    numeric_count = n - bypass_count
    costs = calculate_block_costs(n, bit_width, bypass_count)
    if costs.candidate_mode is not mode or costs.candidate_bytes is None:
        raise BlockFormatError("candidate mode disagrees with its canonical layout")
    if costs.selected_mode is BlockMode.RAW:
        raise BlockFormatError(
            "candidate block is not strictly smaller than its raw representation"
        )
    code_bytes = _ceil_bytes(numeric_count * bit_width)
    side_bytes = 4 * bypass_count
    expected_length = cursor + code_bytes + side_bytes
    if len(payload) != expected_length:
        raise BlockFormatError("compressed block length is inconsistent")
    compact_codes = _unpack_codes(
        payload[cursor : cursor + code_bytes], numeric_count, bit_width
    )
    cursor += code_bytes

    codes: list[int] = []
    bypass_words: list[int] = []
    numeric_index = 0
    bypass_index = 0
    for position in range(n):
        bypassed = bool((bypass_mask >> position) & 1)
        if bypassed:
            start = cursor + 4 * bypass_index
            word = int.from_bytes(payload[start : start + 4], "little")
            codes.append(0)
            bypass_words.append(word)
            bypass_index += 1
        else:
            codes.append(compact_codes[numeric_index])
            bypass_words.append(0)
            numeric_index += 1

    radius = semantic.integer_error_radius(error_bound, scale)
    if radius > (FORMAT_LIMITS.code_max - 1) // 2:
        raise BlockFormatError("bound-derived odd step exceeds UInt64")
    step = 2 * radius + 1
    candidate = semantic.DyadicBlockRecord(
        tag=tag,
        bypass_mask=bypass_mask,
        bypass_words=tuple(bypass_words),
        scale=scale,
        base=base,
        step=step,
        bit_width=bit_width,
        codes=tuple(codes),
    )
    try:
        semantic.validate_candidate_record(candidate, FORMAT_LIMITS, error_bound)
        reconstructed = semantic.reconstruct_candidate(
            candidate, FORMAT_LIMITS, error_bound
        )
    except (semantic.MalformedRecordError, RuntimeError, TypeError, ValueError) as error:
        raise BlockFormatError(str(error)) from error
    return DecodedBlock(mode, tag, reconstructed, candidate)
