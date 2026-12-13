#!/usr/bin/env python3
"""Independent software oracle for the exact lossless ``SPM1`` format.

The reference intentionally does not call the Chisel test model.  It provides
compress, decompress, and artifact-free round-trip modes for checking complete
hardware streams against a separately implemented byte-level specification.
"""

from __future__ import annotations

import argparse
import dataclasses
import pathlib
import struct
import sys


MAGIC = b"SPM1"
HEADER = struct.Struct("<4sBBBBQ")
SUPPORTED_BITS = (8, 16, 32)


@dataclasses.dataclass(frozen=True)
class Header:
    element_bits: int
    block_size: int
    signed: bool
    source_items: int


def _validate_config(element_bits: int, block_size: int) -> int:
    if element_bits not in SUPPORTED_BITS:
        raise ValueError(f"element bits must be one of {SUPPORTED_BITS}")
    if not 1 <= block_size <= 255:
        raise ValueError("block size must be in [1, 255]")
    return element_bits // 8


def compress(payload: bytes, element_bits: int, block_size: int, signed: bool) -> bytes:
    """Encode aligned sample bytes while preserving every input bit exactly."""
    sample_bytes = _validate_config(element_bits, block_size)
    if len(payload) % sample_bytes:
        raise ValueError("input length is not aligned to the selected element width")

    source_items = len(payload) // sample_bytes
    output = bytearray(
        HEADER.pack(MAGIC, element_bits, block_size, int(signed), 0, source_items)
    )
    for item_start in range(0, source_items, block_size):
        count = min(block_size, source_items - item_start)
        byte_start = item_start * sample_bytes
        samples = [
            payload[offset : offset + sample_bytes]
            for offset in range(
                byte_start, byte_start + count * sample_bytes, sample_bytes
            )
        ]
        bitmap = bytearray((count + 7) // 8)
        nonzeros: list[bytes] = []
        for index, sample in enumerate(samples):
            if any(sample):
                bitmap[index // 8] |= 1 << (index % 8)
                nonzeros.append(sample)

        sparse_body_size = len(bitmap) + len(nonzeros) * sample_bytes
        raw_body_size = count * sample_bytes
        if sparse_body_size < raw_body_size:
            output.extend((1, count))
            output.extend(bitmap)
            output.extend(b"".join(nonzeros))
        else:
            output.extend((0, count))
            output.extend(b"".join(samples))
    return bytes(output)


def parse_header(stream: bytes) -> Header:
    if len(stream) < HEADER.size:
        raise ValueError("stream ends before the 16-byte header")
    magic, element_bits, block_size, flags, reserved, source_items = HEADER.unpack_from(
        stream
    )
    if magic != MAGIC:
        raise ValueError("wrong SparseMap magic")
    _validate_config(element_bits, block_size)
    if flags & ~1:
        raise ValueError("unsupported SparseMap header flags")
    if reserved:
        raise ValueError("reserved header byte must be zero")
    return Header(element_bits, block_size, bool(flags & 1), source_items)


def decompress(stream: bytes) -> tuple[Header, bytes]:
    """Decode and strictly validate a complete self-delimiting SPM1 frame."""
    header = parse_header(stream)
    sample_bytes = header.element_bits // 8
    cursor = HEADER.size
    remaining = header.source_items
    output = bytearray()

    while remaining:
        if cursor + 2 > len(stream):
            raise ValueError("stream ends before a block tag and length")
        tag, count = stream[cursor : cursor + 2]
        cursor += 2
        if tag not in (0, 1):
            raise ValueError(f"invalid block tag {tag}")
        expected_count = min(header.block_size, remaining)
        if count != expected_count:
            raise ValueError(
                f"block has {count} items; expected {expected_count} from the frame header"
            )

        if tag == 0:
            body_bytes = count * sample_bytes
            if cursor + body_bytes > len(stream):
                raise ValueError("stream ends inside a raw block")
            output.extend(stream[cursor : cursor + body_bytes])
            cursor += body_bytes
        else:
            bitmap_bytes = (count + 7) // 8
            if cursor + bitmap_bytes > len(stream):
                raise ValueError("stream ends inside a sparse bitmap")
            bitmap = stream[cursor : cursor + bitmap_bytes]
            cursor += bitmap_bytes
            valid_last_bits = count % 8
            if valid_last_bits and bitmap[-1] >> valid_last_bits:
                raise ValueError("sparse bitmap sets padding bits")
            nonzero_count = sum(byte.bit_count() for byte in bitmap)
            value_bytes = nonzero_count * sample_bytes
            if cursor + value_bytes > len(stream):
                raise ValueError("stream ends inside sparse nonzero values")
            values = stream[cursor : cursor + value_bytes]
            cursor += value_bytes
            value_cursor = 0
            for index in range(count):
                if bitmap[index // 8] & (1 << (index % 8)):
                    output.extend(values[value_cursor : value_cursor + sample_bytes])
                    value_cursor += sample_bytes
                else:
                    output.extend(b"\x00" * sample_bytes)
        remaining -= count

    if cursor != len(stream):
        raise ValueError(f"{len(stream) - cursor} trailing byte(s) after the frame")
    return header, bytes(output)


def _positive_int(text: str) -> int:
    value = int(text)
    if value <= 0:
        raise argparse.ArgumentTypeError("value must be positive")
    return value


def _add_format_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--element-bits", type=int, choices=SUPPORTED_BITS, default=16)
    parser.add_argument("--block-size", type=_positive_int, default=64)
    parser.add_argument("--signed", action="store_true")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)

    compress_parser = commands.add_parser("compress", help="encode a raw sample file")
    compress_parser.add_argument("input", type=pathlib.Path)
    compress_parser.add_argument("output", type=pathlib.Path)
    _add_format_arguments(compress_parser)

    decompress_parser = commands.add_parser(
        "decompress", help="decode and validate an SPM1 file"
    )
    decompress_parser.add_argument("input", type=pathlib.Path)
    decompress_parser.add_argument("output", type=pathlib.Path)

    roundtrip_parser = commands.add_parser(
        "roundtrip", help="verify a raw file without retaining intermediate artifacts"
    )
    roundtrip_parser.add_argument("input", type=pathlib.Path)
    _add_format_arguments(roundtrip_parser)

    args = parser.parse_args()
    try:
        payload = args.input.read_bytes()
        if args.command == "compress":
            encoded = compress(payload, args.element_bits, args.block_size, args.signed)
            args.output.write_bytes(encoded)
            print(f"input_bytes={len(payload)} compressed_bytes={len(encoded)}")
        elif args.command == "decompress":
            header, decoded = decompress(payload)
            args.output.write_bytes(decoded)
            print(
                f"compressed_bytes={len(payload)} output_bytes={len(decoded)} "
                f"element_bits={header.element_bits} block_size={header.block_size}"
            )
        else:
            encoded = compress(payload, args.element_bits, args.block_size, args.signed)
            header, decoded = decompress(encoded)
            if decoded != payload:
                raise ValueError("round-trip output differs from input")
            ratio = len(payload) / len(encoded) if encoded else float("inf")
            print(
                f"status=PASS input_bytes={len(payload)} "
                f"compressed_bytes={len(encoded)} ratio={ratio:.6f} "
                f"element_bits={header.element_bits} block_size={header.block_size} "
                f"signed={int(header.signed)}"
            )
    except (OSError, ValueError) as error:
        print(f"error: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
