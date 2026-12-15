#!/usr/bin/env python3
"""Strict complete-frame oracle for the scalar-byte binary32 ``BOL1`` format.

This module deliberately composes the existing arithmetic/proof oracle and the
existing byte-exact block oracle.  It owns only the fixed 20-byte frame header,
deterministic fixed-capacity block scheduling, safe discovery of each variable
block-record length, and strict whole-frame consumption.

The grammar is:

``BOL1 | 32 | block_size | 0 | 0 | error_bound:u32le |
source_item_count:u64le | block_record*``.

The positive finite nonzero binary32 error-bound word and source extent are
authoritative for every block.  Empty frames contain only the header.  Nonempty
frames contain exactly ``ceil(source_item_count / block_size)`` records, with
the final record carrying the remaining item count.  No trailing byte is legal.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Iterable, Sequence

import binary32_absolute_error_reference as semantic
import binary32_odd_lattice_block_format as block_format


MAGIC = b"BOL1"
ELEMENT_BITS = 32
FLAGS = 0
RESERVED = 0
HEADER_BYTES = 20
MAX_BLOCK_SIZE = block_format.FORMAT_MAX_BLOCK_SIZE
MAX_BLOCK_COUNT = 1 << 32


class FrameFormatError(ValueError):
    """A BOL1 frame is unsupported, truncated, noncanonical, or malformed."""


def _require_plain_int(value: object, label: str) -> int:
    if not isinstance(value, int) or isinstance(value, bool):
        raise FrameFormatError(f"{label} must be an integer")
    return value


def _require_uint(value: object, bits: int, label: str) -> int:
    number = _require_plain_int(value, label)
    if not 0 <= number < (1 << bits):
        raise FrameFormatError(f"{label} must fit UInt{bits}")
    return number


def _ceil_bytes(bit_count: int) -> int:
    return (bit_count + 7) // 8


@dataclass(frozen=True)
class FrameHeader:
    block_size: int
    error_bound_word: int
    source_item_count: int

    def __post_init__(self) -> None:
        block_size = _require_plain_int(self.block_size, "block_size")
        if not 1 <= block_size <= MAX_BLOCK_SIZE:
            raise FrameFormatError("block_size must be in [1, 64]")
        error_bound_word = _require_uint(
            self.error_bound_word, 32, "error_bound_word"
        )
        try:
            semantic.decode_positive_error_bound(error_bound_word)
        except (TypeError, ValueError) as error:
            raise FrameFormatError(str(error)) from error
        source_item_count = _require_uint(
            self.source_item_count, 64, "source_item_count"
        )
        if source_item_count > block_size * MAX_BLOCK_COUNT:
            raise FrameFormatError(
                "source_item_count exceeds the UInt32 block-index domain"
            )


@dataclass(frozen=True)
class EncodedFrame:
    payload: bytes
    header: FrameHeader
    blocks: tuple[block_format.EncodedBlock, ...]
    reconstructed_words: tuple[int, ...]


@dataclass(frozen=True)
class DecodedFrame:
    header: FrameHeader
    blocks: tuple[block_format.DecodedBlock, ...]
    reconstructed_words: tuple[int, ...]


def encode_header(header: FrameHeader) -> bytes:
    """Serialize exactly one validated 20-byte BOL1 header."""

    if not isinstance(header, FrameHeader):
        raise FrameFormatError("header must be a FrameHeader")
    return b"".join(
        (
            MAGIC,
            bytes((ELEMENT_BITS, header.block_size, FLAGS, RESERVED)),
            header.error_bound_word.to_bytes(4, "little", signed=False),
            header.source_item_count.to_bytes(8, "little", signed=False),
        )
    )


def decode_header(payload: bytes) -> FrameHeader:
    """Strictly parse exactly one header, rejecting prefixes and extra bytes."""

    if not isinstance(payload, bytes):
        raise FrameFormatError("header payload must be immutable bytes")
    if len(payload) != HEADER_BYTES:
        raise FrameFormatError("BOL1 header must contain exactly 20 bytes")
    if payload[0:4] != MAGIC:
        raise FrameFormatError("BOL1 magic is invalid")
    if payload[4] != ELEMENT_BITS:
        raise FrameFormatError("BOL1 element width must be literal 32")
    if not 1 <= payload[5] <= MAX_BLOCK_SIZE:
        raise FrameFormatError("BOL1 block size must be in [1, 64]")
    if payload[6] != FLAGS:
        raise FrameFormatError("BOL1 flags byte must be zero")
    if payload[7] != RESERVED:
        raise FrameFormatError("BOL1 reserved byte must be zero")
    return FrameHeader(
        block_size=payload[5],
        error_bound_word=int.from_bytes(payload[8:12], "little", signed=False),
        source_item_count=int.from_bytes(payload[12:20], "little", signed=False),
    )


def discover_block_length(
    payload: bytes,
    offset: int,
    expected_item_count: int,
) -> int:
    """Return one complete record length without consuming a following block.

    The result is derived solely from the canonical mode/count/width fields and,
    for mixed mode, its bounded bitmap.  Structural and semantic validation is
    still completed by :func:`binary32_odd_lattice_block_format.decode_block`.
    """

    if not isinstance(payload, bytes):
        raise FrameFormatError("frame payload must be immutable bytes")
    start = _require_plain_int(offset, "offset")
    if not 0 <= start <= len(payload):
        raise FrameFormatError("offset is outside the frame payload")
    item_count = _require_plain_int(expected_item_count, "expected_item_count")
    if not 1 <= item_count <= MAX_BLOCK_SIZE:
        raise FrameFormatError("expected_item_count must be in [1, 64]")
    if len(payload) - start < block_format.RAW_PREFIX_BYTES:
        raise FrameFormatError("block record is truncated before mode/count")

    try:
        mode = block_format.BlockMode(payload[start])
    except ValueError as error:
        raise FrameFormatError("unknown block mode") from error
    if payload[start + 1] != item_count:
        raise FrameFormatError("stored item count disagrees with expected block")

    if mode is block_format.BlockMode.RAW:
        length = block_format.RAW_PREFIX_BYTES + 4 * item_count
        if len(payload) - start < length:
            raise FrameFormatError("raw block record is truncated")
        return length

    if len(payload) - start < block_format.COMPRESSED_PREFIX_BYTES:
        raise FrameFormatError("compressed block prefix is truncated")
    bit_width = payload[start + 2]
    if bit_width > block_format.FORMAT_LIMITS.code_bits:
        raise FrameFormatError("bit width exceeds UInt64 code capacity")

    cursor = block_format.COMPRESSED_PREFIX_BYTES
    bypass_count = 0
    if mode is block_format.BlockMode.MIXED_LATTICE:
        bitmap_bytes = _ceil_bytes(item_count)
        if len(payload) - start < cursor + bitmap_bytes:
            raise FrameFormatError("mixed bypass bitmap is truncated")
        bitmap = payload[start + cursor : start + cursor + bitmap_bytes]
        remainder = item_count & 7
        if remainder and bitmap[-1] >> remainder:
            raise FrameFormatError("bypass bitmap has nonzero terminal padding")
        bypass_count = int.from_bytes(bitmap, "little", signed=False).bit_count()
        if not 1 <= bypass_count < item_count:
            raise FrameFormatError(
                "mixed mode requires both numeric and bypass lanes"
            )
        cursor += bitmap_bytes

    numeric_count = item_count - bypass_count
    length = (
        cursor
        + _ceil_bytes(numeric_count * bit_width)
        + 4 * bypass_count
    )
    if len(payload) - start < length:
        raise FrameFormatError("compressed block record is truncated")
    return length


def validate_bounded_reconstruction(
    source_words: Sequence[int],
    reconstructed_words: Sequence[int],
    error_bound_word: int,
) -> None:
    """Prove the BOL1 policy against source words with exact dyadic arithmetic.

    Finite-normal lanes must be within the absolute error bound.  Every other
    binary32 class uses the format's side bypass and therefore must be bit-exact.
    """

    try:
        source = tuple(source_words)
        reconstructed = tuple(reconstructed_words)
    except TypeError as error:
        raise FrameFormatError(
            "source and reconstructed words must be iterable"
        ) from error
    if len(source) != len(reconstructed):
        raise FrameFormatError("source and reconstructed frame lengths disagree")
    bound_word = _require_uint(error_bound_word, 32, "error_bound_word")
    try:
        bound = semantic.decode_positive_error_bound(bound_word)
    except (TypeError, ValueError) as error:
        raise FrameFormatError(str(error)) from error

    for position, (source_word, restored_word) in enumerate(
        zip(source, reconstructed, strict=True)
    ):
        source_value_word = _require_uint(
            source_word, 32, f"source word {position}"
        )
        restored_value_word = _require_uint(
            restored_word, 32, f"reconstructed word {position}"
        )
        if (
            semantic.classify_binary32(source_value_word)
            is not semantic.Binary32Class.FINITE_NORMAL
        ):
            if restored_value_word != source_value_word:
                raise FrameFormatError(
                    f"bypass lane {position} is not bit-exact"
                )
            continue
        try:
            source_value = semantic.decode_binary32_dyadic(source_value_word)
            restored_value = semantic.decode_binary32_dyadic(restored_value_word)
        except ValueError as error:
            raise FrameFormatError(
                f"numeric lane {position} did not reconstruct a finite value"
            ) from error
        if not semantic.exact_error_le(source_value, restored_value, bound):
            raise FrameFormatError(
                f"numeric lane {position} violates the absolute error bound"
            )


def encode_frame(
    words: Iterable[int],
    block_size: int,
    error_bound_word: int,
) -> EncodedFrame:
    """Evaluate, prove, and serialize one complete bounded-lossy BOL1 frame."""

    try:
        source_words = tuple(words)
    except TypeError as error:
        raise FrameFormatError("words must be iterable") from error
    header = FrameHeader(block_size, error_bound_word, len(source_words))
    try:
        evaluation = semantic.evaluate_frame(
            source_words,
            semantic.FrameConfig(
                mode=semantic.FrameMode.BOUNDED_ABSOLUTE_ERROR,
                block_size=header.block_size,
                source_items=header.source_item_count,
                error_bound_word=header.error_bound_word,
            ),
            block_format.FORMAT_LIMITS,
        )
        encoded_blocks = tuple(
            block_format.encode_attempt(attempt, header.error_bound_word)
            for attempt in evaluation.blocks
        )
    except (TypeError, ValueError, RuntimeError) as error:
        raise FrameFormatError(str(error)) from error

    payload = encode_header(header) + b"".join(
        block.payload for block in encoded_blocks
    )
    decoded = decode_frame(payload)
    # Byte-cost selection is part of the wire-format policy.  The semantic
    # evaluator proves the lattice candidate, but encode_attempt may correctly
    # choose the strictly smaller RAW record afterward.  Validate the decoded
    # frame against the reconstruction selected for each emitted mode rather
    # than unconditionally against the pre-cost candidate reconstruction.
    selected_reconstruction = tuple(
        word
        for attempt, encoded in zip(
            evaluation.blocks, encoded_blocks, strict=True
        )
        for word in (
            attempt.raw_record.words
            if encoded.mode is block_format.BlockMode.RAW
            else attempt.reconstructed_words
        )
    )
    if decoded.reconstructed_words != selected_reconstruction:
        raise FrameFormatError(
            "serialized frame disagrees with selected semantic reconstruction"
        )
    validate_bounded_reconstruction(
        source_words, decoded.reconstructed_words, header.error_bound_word
    )
    return EncodedFrame(
        payload=payload,
        header=header,
        blocks=encoded_blocks,
        reconstructed_words=selected_reconstruction,
    )


def decode_frame(payload: bytes) -> DecodedFrame:
    """Strictly parse and reconstruct one complete, fully consumed BOL1 frame."""

    if not isinstance(payload, bytes):
        raise FrameFormatError("frame payload must be immutable bytes")
    if len(payload) < HEADER_BYTES:
        raise FrameFormatError("BOL1 frame is truncated before its complete header")
    header = decode_header(payload[:HEADER_BYTES])
    cursor = HEADER_BYTES
    remaining_items = header.source_item_count
    block_index = 0
    decoded_blocks: list[block_format.DecodedBlock] = []
    reconstructed_words: list[int] = []

    while remaining_items:
        item_count = min(header.block_size, remaining_items)
        tag = semantic.BlockTag(
            block_index=block_index,
            item_count=item_count,
            last_block=item_count == remaining_items,
        )
        try:
            block_length = discover_block_length(payload, cursor, item_count)
            end = cursor + block_length
            decoded = block_format.decode_block(
                payload[cursor:end], tag, header.error_bound_word
            )
        except (block_format.BlockFormatError, FrameFormatError) as error:
            raise FrameFormatError(
                f"block {block_index} is malformed: {error}"
            ) from error
        decoded_blocks.append(decoded)
        reconstructed_words.extend(decoded.reconstructed_words)
        cursor = end
        remaining_items -= item_count
        block_index += 1

    if cursor != len(payload):
        raise FrameFormatError("BOL1 frame contains trailing bytes")
    if len(reconstructed_words) != header.source_item_count:
        raise FrameFormatError("decoded source extent disagrees with the header")
    return DecodedFrame(
        header=header,
        blocks=tuple(decoded_blocks),
        reconstructed_words=tuple(reconstructed_words),
    )
