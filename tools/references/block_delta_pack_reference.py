#!/usr/bin/env python3
"""Independent oracle for the exact lossless ``BDP1`` block-delta format.

Each block stores its first sample as an anchor.  The remaining samples become
first-order deltas, ZigZag mapped into unsigned codes, and all codes (including
an explicit zero for the anchor lane) use one block-local fixed width.  Blocks
restart independently, which bounds error propagation and exposes parallelism.
"""

from __future__ import annotations

import argparse
import dataclasses
import pathlib
import struct
import sys


MAGIC = b"BDP1"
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


def _sample_value(raw: bytes, signed: bool) -> int:
    return int.from_bytes(raw, "little", signed=signed)


def _zigzag(value: int, code_bits: int) -> int:
    if not -(1 << (code_bits - 1)) <= value < (1 << (code_bits - 1)):
        raise ValueError("delta exceeds the widened signed representation")
    return (value << 1) ^ (value >> (code_bits - 1))


def _unzigzag(value: int) -> int:
    return (value >> 1) ^ -(value & 1)


def _pack_codes(codes: list[int], bit_width: int) -> bytes:
    accumulator = 0
    for index, code in enumerate(codes):
        if ((bit_width == 0 and code != 0) or
                (bit_width > 0 and code >= (1 << bit_width))):
            raise ValueError("code exceeds its declared block width")
        accumulator |= code << (index * bit_width)
    byte_count = (len(codes) * bit_width + 7) // 8
    return accumulator.to_bytes(byte_count, "little")


def compress(payload: bytes, element_bits: int, block_size: int, signed: bool) -> bytes:
    """Encode aligned integer samples into one self-describing BDP1 frame."""
    sample_bytes = _validate_config(element_bits, block_size)
    if len(payload) % sample_bytes:
        raise ValueError("input length is not aligned to the selected element width")

    source_items = len(payload) // sample_bytes
    output = bytearray(
        HEADER.pack(MAGIC, element_bits, block_size, int(signed), 0, source_items)
    )
    code_bits = element_bits + 1
    for item_start in range(0, source_items, block_size):
        count = min(block_size, source_items - item_start)
        byte_start = item_start * sample_bytes
        raw_samples = [
            payload[offset : offset + sample_bytes]
            for offset in range(
                byte_start, byte_start + count * sample_bytes, sample_bytes
            )
        ]
        values = [_sample_value(raw, signed) for raw in raw_samples]
        codes = [0]
        codes.extend(
            _zigzag(current - previous, code_bits)
            for previous, current in zip(values, values[1:])
        )
        bit_width = max(codes).bit_length()
        output.extend((count, bit_width))
        output.extend(raw_samples[0])
        output.extend(_pack_codes(codes, bit_width))
    return bytes(output)


def parse_header(stream: bytes) -> Header:
    if len(stream) < HEADER.size:
        raise ValueError("stream ends before the 16-byte header")
    magic, element_bits, block_size, flags, reserved, source_items = HEADER.unpack_from(
        stream
    )
    if magic != MAGIC:
        raise ValueError("wrong BlockDeltaPack magic")
    _validate_config(element_bits, block_size)
    if flags & ~1:
        raise ValueError("unsupported BlockDeltaPack header flags")
    if reserved:
        raise ValueError("reserved header byte must be zero")
    return Header(element_bits, block_size, bool(flags & 1), source_items)


def decompress(stream: bytes) -> tuple[Header, bytes]:
    """Decode a complete BDP1 frame and reject noncanonical metadata/padding."""
    header = parse_header(stream)
    sample_bytes = header.element_bits // 8
    code_bits = header.element_bits + 1
    minimum = -(1 << (header.element_bits - 1)) if header.signed else 0
    maximum = (
        (1 << (header.element_bits - 1)) - 1
        if header.signed
        else (1 << header.element_bits) - 1
    )
    cursor = HEADER.size
    remaining = header.source_items
    output = bytearray()

    while remaining:
        if cursor + 2 + sample_bytes > len(stream):
            raise ValueError("stream ends inside block metadata")
        count, bit_width = stream[cursor : cursor + 2]
        cursor += 2
        expected_count = min(header.block_size, remaining)
        if count != expected_count:
            raise ValueError(
                f"block has {count} items; expected {expected_count} from the header"
            )
        if bit_width > code_bits:
            raise ValueError("block width exceeds the widened delta code")
        anchor_raw = stream[cursor : cursor + sample_bytes]
        cursor += sample_bytes
        anchor = _sample_value(anchor_raw, header.signed)
        payload_bits = count * bit_width
        payload_bytes = (payload_bits + 7) // 8
        if cursor + payload_bytes > len(stream):
            raise ValueError("stream ends inside a fixed-width payload")
        payload = stream[cursor : cursor + payload_bytes]
        cursor += payload_bytes
        if payload_bits % 8 and payload and payload[-1] >> (payload_bits % 8):
            raise ValueError("fixed-width payload has nonzero padding")
        packed = int.from_bytes(payload, "little")
        mask = (1 << bit_width) - 1 if bit_width else 0
        codes = [
            (packed >> (index * bit_width)) & mask if bit_width else 0
            for index in range(count)
        ]
        if codes[0] != 0:
            raise ValueError("anchor lane code must be zero")

        values = [anchor]
        for code in codes[1:]:
            value = values[-1] + _unzigzag(code)
            if not minimum <= value <= maximum:
                raise ValueError("reconstructed sample exceeds its element range")
            values.append(value)
        for value in values:
            output.extend(value.to_bytes(sample_bytes, "little", signed=header.signed))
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
    compress_parser = commands.add_parser("compress")
    compress_parser.add_argument("input", type=pathlib.Path)
    compress_parser.add_argument("output", type=pathlib.Path)
    _add_format_arguments(compress_parser)
    decompress_parser = commands.add_parser("decompress")
    decompress_parser.add_argument("input", type=pathlib.Path)
    decompress_parser.add_argument("output", type=pathlib.Path)
    roundtrip_parser = commands.add_parser("roundtrip")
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
            print(
                f"status=PASS input_bytes={len(payload)} "
                f"compressed_bytes={len(encoded)} ratio={len(payload) / len(encoded):.6f} "
                f"element_bits={header.element_bits} block_size={header.block_size} "
                f"signed={int(header.signed)}"
            )
    except (OSError, ValueError) as error:
        print(f"error: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
