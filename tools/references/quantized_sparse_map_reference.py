#!/usr/bin/env python3
"""Independent software oracle for the bounded-loss unsigned ``QSM1`` format.

QSM1 uses the zero-anchored quantizer ``q = floor((x + E) / (2E + 1))``.
Every block then selects the smallest exact-raw, dense-index, or sparse-index
record by encoded byte count. Raw wins ties, followed by dense, so the encoder
is deterministic. The decoder validates the complete byte stream and guarantees
``abs(x - reconstructed) <= E`` for every quantized item.
"""

from __future__ import annotations

import argparse
import dataclasses
import pathlib
import struct
import sys


MAGIC = b"QSM1"
HEADER = struct.Struct("<4sBBBBIQ")
SUPPORTED_BITS = (8, 16, 32)
MODE_RAW = 0
MODE_DENSE = 1
MODE_SPARSE = 2


@dataclasses.dataclass(frozen=True)
class Header:
    element_bits: int
    block_size: int
    error_bound: int
    source_items: int


@dataclasses.dataclass(frozen=True)
class Statistics:
    raw_blocks: int
    dense_blocks: int
    sparse_blocks: int


def _validate_config(element_bits: int, block_size: int, error_bound: int) -> int:
    if element_bits not in SUPPORTED_BITS:
        raise ValueError(f"element bits must be one of {SUPPORTED_BITS}")
    if not 1 <= block_size <= 255:
        raise ValueError("block size must be in [1, 255]")
    maximum_error = ((1 << element_bits) - 1) // 2
    if not 1 <= error_bound <= maximum_error:
        raise ValueError(
            f"error bound must be in [1, {maximum_error}] for UInt{element_bits}"
        )
    return element_bits // 8


def quantize(value: int, error_bound: int) -> int:
    """Apply the exact zero-anchored integer quantizer."""
    return (value + error_bound) // (2 * error_bound + 1)


def dequantize(index: int, element_bits: int, error_bound: int) -> int:
    """Recover the quantizer representative, clamped to the unsigned domain."""
    return min(index * (2 * error_bound + 1), (1 << element_bits) - 1)


def _pack_indices(indices: list[int], bit_width: int) -> bytes:
    if bit_width == 0:
        if any(indices):
            raise ValueError("zero-width payload contains a nonzero index")
        return b""
    accumulator = 0
    bit_position = 0
    for index in indices:
        if index < 0 or index >= 1 << bit_width:
            raise ValueError("index does not fit the selected bit width")
        accumulator |= index << bit_position
        bit_position += bit_width
    return accumulator.to_bytes((bit_position + 7) // 8, "little")


def _unpack_indices(payload: bytes, count: int, bit_width: int) -> list[int]:
    payload_bits = count * bit_width
    expected_bytes = (payload_bits + 7) // 8
    if len(payload) != expected_bytes:
        raise ValueError("fixed-width payload has the wrong byte count")
    if bit_width == 0:
        return [0] * count
    if payload_bits % 8 and payload[-1] >> (payload_bits % 8):
        raise ValueError("fixed-width payload sets padding bits")
    accumulator = int.from_bytes(payload, "little")
    mask = (1 << bit_width) - 1
    return [(accumulator >> (index * bit_width)) & mask for index in range(count)]


def _encode_block(values: list[int], sample_bytes: int, error_bound: int) -> tuple[int, bytes]:
    count = len(values)
    indices = [quantize(value, error_bound) for value in values]
    bit_width = max(indices, default=0).bit_length()
    dense_payload = _pack_indices(indices, bit_width)

    bitmap = bytearray((count + 7) // 8)
    nonzero_indices: list[int] = []
    for position, index in enumerate(indices):
        if index:
            bitmap[position // 8] |= 1 << (position % 8)
            nonzero_indices.append(index)
    sparse_payload = _pack_indices(nonzero_indices, bit_width)

    raw_size = 2 + count * sample_bytes
    dense_size = 3 + len(dense_payload)
    sparse_size = 3 + len(bitmap) + len(sparse_payload)
    best_size = min(raw_size, dense_size, sparse_size)

    if raw_size == best_size:
        body = b"".join(value.to_bytes(sample_bytes, "little") for value in values)
        return MODE_RAW, bytes((MODE_RAW, count)) + body
    if dense_size == best_size:
        return MODE_DENSE, bytes((MODE_DENSE, count, bit_width)) + dense_payload
    return (
        MODE_SPARSE,
        bytes((MODE_SPARSE, count, bit_width)) + bytes(bitmap) + sparse_payload,
    )


def compress_with_statistics(
    payload: bytes, element_bits: int, block_size: int, error_bound: int
) -> tuple[bytes, Statistics]:
    """Encode aligned unsigned samples and return deterministic mode counts."""
    sample_bytes = _validate_config(element_bits, block_size, error_bound)
    if len(payload) % sample_bytes:
        raise ValueError("input length is not aligned to the selected element width")

    source_items = len(payload) // sample_bytes
    output = bytearray(
        HEADER.pack(
            MAGIC, element_bits, block_size, 0, 0, error_bound, source_items
        )
    )
    mode_counts = [0, 0, 0]
    for item_start in range(0, source_items, block_size):
        count = min(block_size, source_items - item_start)
        values = [
            int.from_bytes(
                payload[(item_start + index) * sample_bytes :
                        (item_start + index + 1) * sample_bytes],
                "little",
            )
            for index in range(count)
        ]
        mode, record = _encode_block(values, sample_bytes, error_bound)
        mode_counts[mode] += 1
        output.extend(record)
    return bytes(output), Statistics(*mode_counts)


def compress(payload: bytes, element_bits: int, block_size: int, error_bound: int) -> bytes:
    return compress_with_statistics(
        payload, element_bits, block_size, error_bound
    )[0]


def parse_header(stream: bytes) -> Header:
    if len(stream) < HEADER.size:
        raise ValueError("stream ends before the 20-byte header")
    magic, element_bits, block_size, flags, reserved, error_bound, source_items = (
        HEADER.unpack_from(stream)
    )
    if magic != MAGIC:
        raise ValueError("wrong QuantizedSparseMap magic")
    _validate_config(element_bits, block_size, error_bound)
    if flags:
        raise ValueError("QSM1 v1 flags must be zero (unsigned input only)")
    if reserved:
        raise ValueError("reserved header byte must be zero")
    return Header(element_bits, block_size, error_bound, source_items)


def decompress(stream: bytes) -> tuple[Header, bytes]:
    """Decode and strictly validate one complete self-delimiting QSM1 frame."""
    header = parse_header(stream)
    sample_bytes = header.element_bits // 8
    maximum_value = (1 << header.element_bits) - 1
    maximum_index = quantize(maximum_value, header.error_bound)
    cursor = HEADER.size
    remaining = header.source_items
    output_values: list[int] = []

    while remaining:
        if cursor + 2 > len(stream):
            raise ValueError("stream ends before a block mode and length")
        mode, count = stream[cursor : cursor + 2]
        cursor += 2
        if mode not in (MODE_RAW, MODE_DENSE, MODE_SPARSE):
            raise ValueError(f"invalid QSM1 block mode {mode}")
        expected_count = min(header.block_size, remaining)
        if count != expected_count:
            raise ValueError(
                f"block has {count} items; expected {expected_count} from the header"
            )

        if mode == MODE_RAW:
            body_bytes = count * sample_bytes
            if cursor + body_bytes > len(stream):
                raise ValueError("stream ends inside a raw QSM1 block")
            output_values.extend(
                int.from_bytes(stream[offset : offset + sample_bytes], "little")
                for offset in range(cursor, cursor + body_bytes, sample_bytes)
            )
            cursor += body_bytes
        else:
            if cursor >= len(stream):
                raise ValueError("stream ends before the quantized bit width")
            bit_width = stream[cursor]
            cursor += 1
            if bit_width > header.element_bits:
                raise ValueError("quantized bit width exceeds the element width")

            if mode == MODE_DENSE:
                value_count = count
                bitmap = None
            else:
                if bit_width == 0:
                    raise ValueError("sparse QSM1 blocks require a nonzero bit width")
                bitmap_bytes = (count + 7) // 8
                if cursor + bitmap_bytes > len(stream):
                    raise ValueError("stream ends inside a sparse QSM1 bitmap")
                bitmap = stream[cursor : cursor + bitmap_bytes]
                cursor += bitmap_bytes
                valid_last_bits = count % 8
                if valid_last_bits and bitmap[-1] >> valid_last_bits:
                    raise ValueError("sparse QSM1 bitmap sets padding bits")
                value_count = sum(byte.bit_count() for byte in bitmap)
                if value_count == 0:
                    raise ValueError("sparse QSM1 block contains no nonzero indices")

            payload_bytes = (value_count * bit_width + 7) // 8
            if cursor + payload_bytes > len(stream):
                raise ValueError("stream ends inside a quantized QSM1 payload")
            indices = _unpack_indices(
                stream[cursor : cursor + payload_bytes], value_count, bit_width
            )
            cursor += payload_bytes
            if any(index > maximum_index for index in indices):
                raise ValueError("QSM1 index exceeds the legal zero-anchor range")
            if mode == MODE_SPARSE and any(index == 0 for index in indices):
                raise ValueError("sparse QSM1 payload explicitly stores a zero index")

            decoded = [
                dequantize(index, header.element_bits, header.error_bound)
                for index in indices
            ]
            if mode == MODE_DENSE:
                output_values.extend(decoded)
            else:
                value_cursor = 0
                for position in range(count):
                    if bitmap[position // 8] & (1 << (position % 8)):
                        output_values.append(decoded[value_cursor])
                        value_cursor += 1
                    else:
                        output_values.append(0)
        remaining -= count

    if cursor != len(stream):
        raise ValueError(f"{len(stream) - cursor} trailing byte(s) after the frame")
    output = b"".join(
        value.to_bytes(sample_bytes, "little") for value in output_values
    )
    return header, output


def _positive_int(text: str) -> int:
    value = int(text)
    if value <= 0:
        raise argparse.ArgumentTypeError("value must be positive")
    return value


def _add_format_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--element-bits", type=int, choices=SUPPORTED_BITS, default=16)
    parser.add_argument("--block-size", type=_positive_int, default=64)
    parser.add_argument("--error-bound", type=_positive_int, default=1)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)

    compress_parser = commands.add_parser("compress", help="encode a raw unsigned file")
    compress_parser.add_argument("input", type=pathlib.Path)
    compress_parser.add_argument("output", type=pathlib.Path)
    _add_format_arguments(compress_parser)

    decompress_parser = commands.add_parser("decompress", help="decode a QSM1 file")
    decompress_parser.add_argument("input", type=pathlib.Path)
    decompress_parser.add_argument("output", type=pathlib.Path)

    roundtrip_parser = commands.add_parser(
        "roundtrip", help="verify the requested absolute-error bound"
    )
    roundtrip_parser.add_argument("input", type=pathlib.Path)
    _add_format_arguments(roundtrip_parser)

    args = parser.parse_args()
    try:
        payload = args.input.read_bytes()
        if args.command == "compress":
            encoded, statistics = compress_with_statistics(
                payload, args.element_bits, args.block_size, args.error_bound
            )
            args.output.write_bytes(encoded)
            print(
                f"input_bytes={len(payload)} compressed_bytes={len(encoded)} "
                f"raw_blocks={statistics.raw_blocks} "
                f"dense_blocks={statistics.dense_blocks} "
                f"sparse_blocks={statistics.sparse_blocks}"
            )
        elif args.command == "decompress":
            header, decoded = decompress(payload)
            args.output.write_bytes(decoded)
            print(
                f"compressed_bytes={len(payload)} output_bytes={len(decoded)} "
                f"element_bits={header.element_bits} block_size={header.block_size} "
                f"error_bound={header.error_bound}"
            )
        else:
            sample_bytes = args.element_bits // 8
            if len(payload) % sample_bytes:
                raise ValueError("input length is not sample aligned")
            encoded, statistics = compress_with_statistics(
                payload, args.element_bits, args.block_size, args.error_bound
            )
            header, decoded = decompress(encoded)
            original_values = [
                int.from_bytes(payload[i : i + sample_bytes], "little")
                for i in range(0, len(payload), sample_bytes)
            ]
            decoded_values = [
                int.from_bytes(decoded[i : i + sample_bytes], "little")
                for i in range(0, len(decoded), sample_bytes)
            ]
            maximum_error = max(
                (abs(a - b) for a, b in zip(original_values, decoded_values)),
                default=0,
            )
            if maximum_error > args.error_bound:
                raise ValueError("round trip exceeded the requested error bound")
            ratio = len(payload) / len(encoded) if encoded else float("inf")
            print(
                f"status=PASS input_bytes={len(payload)} compressed_bytes={len(encoded)} "
                f"ratio={ratio:.6f} max_error={maximum_error} "
                f"element_bits={header.element_bits} block_size={header.block_size} "
                f"error_bound={header.error_bound} raw_blocks={statistics.raw_blocks} "
                f"dense_blocks={statistics.dense_blocks} "
                f"sparse_blocks={statistics.sparse_blocks}"
            )
    except (OSError, ValueError) as error:
        print(f"error: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
