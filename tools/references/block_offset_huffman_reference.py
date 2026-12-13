#!/usr/bin/env python3
"""Independent BOH1 block-offset/Huffman format oracle.

BOH1 is a bounded, lossless integer composition. Each block stores its exact
minimum bit pattern, converts samples to minimum-relative offsets, and encodes
the frame-wide offset alphabet with one deterministic Huffman tree. A canonical
raw mode handles incompressible or out-of-bound inputs.
"""

from __future__ import annotations

import argparse
import collections
import dataclasses
import heapq
import pathlib
import struct
import sys
from typing import Iterable, Optional


MAGIC = b"BOH1"
HEADER = struct.Struct("<4sBBBBIHHHHII")
RAW_FLAG = 0x01
SIGNED_FLAG = 0x02
KNOWN_FLAGS = RAW_FLAG | SIGNED_FLAG
SUPPORTED_SAMPLE_BYTES = (1, 2, 4)
MAX_FRAME_SAMPLES = 4096
MAX_BLOCK_SIZE = 64
MAX_LEAVES = 128
MAX_CODE_BITS = 32


class BohFormatError(ValueError):
    """Raised when a BOH1 stream violates its exact bounded contract."""


@dataclasses.dataclass
class Node:
    frequency: int
    symbol: Optional[int] = None
    left: Optional[int] = None
    right: Optional[int] = None

    @property
    def terminal(self) -> bool:
        return self.symbol is not None


@dataclasses.dataclass(frozen=True)
class Header:
    flags: int
    sample_bytes: int
    block_size: int
    sample_count: int
    block_count: int
    leaf_count: int
    tree_bytes: int
    entropy_bits: int
    payload_bytes: int

    @property
    def raw(self) -> bool:
        return bool(self.flags & RAW_FLAG)

    @property
    def signed(self) -> bool:
        return bool(self.flags & SIGNED_FLAG)


def _require(condition: bool, message: str) -> None:
    if not condition:
        raise BohFormatError(message)


def _to_signed(value: int, bits: int) -> int:
    sign = 1 << (bits - 1)
    return value - (1 << bits) if value & sign else value


def _pack_header(header: Header) -> bytes:
    return HEADER.pack(
        MAGIC,
        header.flags,
        header.sample_bytes,
        header.block_size,
        0,
        header.sample_count,
        header.block_count,
        header.leaf_count,
        header.tree_bytes,
        0,
        header.entropy_bits,
        header.payload_bytes,
    )


def parse_header(data: bytes) -> Header:
    _require(len(data) >= HEADER.size, "truncated BOH1 header")
    (
        magic,
        flags,
        sample_bytes,
        block_size,
        reserved0,
        sample_count,
        block_count,
        leaf_count,
        tree_bytes,
        reserved1,
        entropy_bits,
        payload_bytes,
    ) = HEADER.unpack_from(data)
    _require(magic == MAGIC, "bad BOH1 magic/version")
    _require((flags & ~KNOWN_FLAGS) == 0, "unknown BOH1 flag")
    _require(sample_bytes in SUPPORTED_SAMPLE_BYTES, "unsupported sample width")
    _require(1 <= block_size <= MAX_BLOCK_SIZE, "invalid block size")
    _require(reserved0 == 0 and reserved1 == 0, "nonzero reserved field")
    _require(sample_count <= MAX_FRAME_SAMPLES, "sample capacity exceeded")
    _require(payload_bytes == len(data) - HEADER.size, "payload size mismatch")
    return Header(
        flags,
        sample_bytes,
        block_size,
        sample_count,
        block_count,
        leaf_count,
        tree_bytes,
        entropy_bits,
        payload_bytes,
    )


def _sample_bytes(values: Iterable[int], sample_bytes: int) -> bytes:
    return b"".join(
        value.to_bytes(sample_bytes, "little", signed=False) for value in values
    )


def _read_samples(data: bytes, sample_bytes: int) -> list[int]:
    _require(len(data) % sample_bytes == 0, "misaligned sample section")
    return [
        int.from_bytes(data[index:index + sample_bytes], "little")
        for index in range(0, len(data), sample_bytes)
    ]


def _block_offsets(
    values: list[int],
    sample_bits: int,
    block_size: int,
    signed: bool,
) -> tuple[list[int], list[int]]:
    mask = (1 << sample_bits) - 1
    bases: list[int] = []
    offsets: list[int] = []
    for start in range(0, len(values), block_size):
        block = values[start:start + block_size]
        if signed:
            base = min(block, key=lambda value: _to_signed(value, sample_bits))
        else:
            base = min(block)
        bases.append(base)
        offsets.extend((value - base) & mask for value in block)
    return bases, offsets


def _build_tree(symbols: list[int]) -> tuple[list[Node], int]:
    frequencies = collections.Counter(symbols)
    nodes = [
        Node(frequency=frequencies[symbol], symbol=symbol)
        for symbol in sorted(frequencies)
    ]
    heap = [(node.frequency, index) for index, node in enumerate(nodes)]
    heapq.heapify(heap)
    if len(heap) == 1:
        return nodes, 0
    while len(heap) > 1:
        first_frequency, first = heapq.heappop(heap)
        second_frequency, second = heapq.heappop(heap)
        parent = len(nodes)
        nodes.append(Node(
            frequency=first_frequency + second_frequency,
            left=first,
            right=second,
        ))
        heapq.heappush(heap, (nodes[parent].frequency, parent))
    return nodes, heap[0][1]


def _codes(
    nodes: list[Node],
    root: int,
) -> tuple[dict[int, tuple[int, int]], int]:
    result: dict[int, tuple[int, int]] = {}
    maximum = 0

    def visit(index: int, code: int, depth: int) -> None:
        nonlocal maximum
        node = nodes[index]
        if node.terminal:
            length = max(1, depth)
            result[int(node.symbol)] = (code, length)
            maximum = max(maximum, length)
            return
        assert node.left is not None and node.right is not None
        visit(node.left, code << 1, depth + 1)
        visit(node.right, (code << 1) | 1, depth + 1)

    visit(root, 0, 0)
    return result, maximum


def _serialize_tree(
    nodes: list[Node],
    root: int,
    sample_bytes: int,
) -> bytes:
    output = bytearray()

    def visit(index: int) -> None:
        node = nodes[index]
        if node.terminal:
            output.append(1)
            output.extend(int(node.symbol).to_bytes(sample_bytes, "little"))
            return
        output.append(0)
        assert node.left is not None and node.right is not None
        visit(node.left)
        visit(node.right)

    visit(root)
    return bytes(output)


def _parse_tree(
    data: bytes,
    sample_bytes: int,
    leaf_count: int,
) -> tuple[list[Node], int]:
    cursor = 0
    nodes: list[Node] = []
    seen: set[int] = set()

    def parse(depth: int) -> int:
        nonlocal cursor
        _require(cursor < len(data), "truncated tree")
        _require(depth <= MAX_CODE_BITS, "tree depth exceeds bound")
        index = len(nodes)
        nodes.append(Node(frequency=0))
        tag = data[cursor]
        cursor += 1
        if tag == 1:
            _require(cursor + sample_bytes <= len(data), "truncated leaf symbol")
            symbol = int.from_bytes(data[cursor:cursor + sample_bytes], "little")
            cursor += sample_bytes
            _require(symbol not in seen, "duplicate tree leaf")
            seen.add(symbol)
            nodes[index].symbol = symbol
            return index
        _require(tag == 0, "invalid tree tag")
        left = parse(depth + 1)
        right = parse(depth + 1)
        nodes[index].left = left
        nodes[index].right = right
        return index

    root = parse(0)
    _require(cursor == len(data), "trailing tree bytes")
    _require(len(seen) == leaf_count, "tree leaf count mismatch")
    _require(len(nodes) == 2 * leaf_count - 1, "tree is not full binary")
    _, maximum = _codes(nodes, root)
    _require(maximum <= MAX_CODE_BITS, "tree code depth exceeds bound")
    return nodes, root


def _encode_bits(
    symbols: list[int],
    codes: dict[int, tuple[int, int]],
) -> tuple[bytes, int]:
    output = bytearray()
    accumulator = 0
    used = 0
    bit_count = 0
    for symbol in symbols:
        code, length = codes[symbol]
        for shift in range(length - 1, -1, -1):
            accumulator = (accumulator << 1) | ((code >> shift) & 1)
            used += 1
            bit_count += 1
            if used == 8:
                output.append(accumulator)
                accumulator = 0
                used = 0
    if used:
        output.append(accumulator << (8 - used))
    return bytes(output), bit_count


def _decode_bits(
    data: bytes,
    bit_count: int,
    symbol_count: int,
    nodes: list[Node],
    root: int,
) -> list[int]:
    _require(bit_count >= symbol_count, "too few entropy bits")
    _require(bit_count <= symbol_count * MAX_CODE_BITS, "entropy bound exceeded")
    _require(len(data) == (bit_count + 7) // 8, "entropy byte count mismatch")

    def bit(position: int) -> int:
        return (data[position // 8] >> (7 - (position & 7))) & 1

    output: list[int] = []
    position = 0
    root_node = nodes[root]
    while len(output) < symbol_count:
        if root_node.terminal:
            _require(position < bit_count, "truncated one-symbol entropy data")
            _require(bit(position) == 0, "nonzero one-symbol code")
            position += 1
            output.append(int(root_node.symbol))
            continue
        node_index = root
        while not nodes[node_index].terminal:
            _require(position < bit_count, "truncated entropy code")
            node = nodes[node_index]
            node_index = int(node.right if bit(position) else node.left)
            position += 1
        output.append(int(nodes[node_index].symbol))
    _require(position == bit_count, "trailing entropy code")
    for padding in range(bit_count, len(data) * 8):
        _require(bit(padding) == 0, "nonzero entropy padding")
    return output


def encode(
    values: Iterable[int],
    sample_bits: int = 16,
    block_size: int = 64,
    signed: bool = False,
) -> bytes:
    """Encode one bounded integer frame into canonical BOH1 bytes."""
    _require(sample_bits in (8, 16, 32), "unsupported sample width")
    _require(1 <= block_size <= MAX_BLOCK_SIZE, "invalid block size")
    samples = list(values)
    _require(len(samples) <= MAX_FRAME_SAMPLES, "sample capacity exceeded")
    mask = (1 << sample_bits) - 1
    _require(all(0 <= value <= mask for value in samples), "sample out of range")
    sample_bytes = sample_bits // 8
    flags = SIGNED_FLAG if signed else 0
    raw_payload = _sample_bytes(samples, sample_bytes)
    raw_header = Header(
        flags | RAW_FLAG,
        sample_bytes,
        block_size,
        len(samples),
        0,
        0,
        0,
        0,
        len(raw_payload),
    )
    raw_stream = _pack_header(raw_header) + raw_payload
    if not samples:
        return raw_stream

    bases, offsets = _block_offsets(samples, sample_bits, block_size, signed)
    if len(set(offsets)) > MAX_LEAVES:
        return raw_stream
    nodes, root = _build_tree(offsets)
    codes, maximum_depth = _codes(nodes, root)
    if maximum_depth > MAX_CODE_BITS:
        return raw_stream
    tree = _serialize_tree(nodes, root, sample_bytes)
    entropy, entropy_bits = _encode_bits(offsets, codes)
    base_bytes = _sample_bytes(bases, sample_bytes)
    payload = base_bytes + tree + entropy
    compressed_header = Header(
        flags,
        sample_bytes,
        block_size,
        len(samples),
        len(bases),
        len(codes),
        len(tree),
        entropy_bits,
        len(payload),
    )
    compressed_stream = _pack_header(compressed_header) + payload
    return compressed_stream if len(compressed_stream) < len(raw_stream) else raw_stream


def decode(data: bytes) -> list[int]:
    """Decode one exact BOH1 frame and reject malformed or trailing bytes."""
    header = parse_header(data)
    payload = data[HEADER.size:]
    raw_bytes = header.sample_count * header.sample_bytes
    if header.raw:
        _require(header.block_count == 0, "raw mode has blocks")
        _require(header.leaf_count == 0, "raw mode has leaves")
        _require(header.tree_bytes == 0, "raw mode has a tree")
        _require(header.entropy_bits == 0, "raw mode has entropy bits")
        _require(header.payload_bytes == raw_bytes, "raw payload size mismatch")
        return _read_samples(payload, header.sample_bytes)

    _require(header.sample_count > 0, "compressed empty frame")
    expected_blocks = (
        header.sample_count + header.block_size - 1
    ) // header.block_size
    _require(header.block_count == expected_blocks, "block count mismatch")
    _require(1 <= header.leaf_count <= MAX_LEAVES, "leaf count out of range")
    expected_tree_bytes = (
        (2 * header.leaf_count - 1)
        + header.leaf_count * header.sample_bytes
    )
    _require(header.tree_bytes == expected_tree_bytes, "tree size mismatch")
    entropy_bytes = (header.entropy_bits + 7) // 8
    base_bytes = header.block_count * header.sample_bytes
    _require(
        header.payload_bytes == base_bytes + header.tree_bytes + entropy_bytes,
        "compressed section sizes disagree",
    )
    bases_end = base_bytes
    tree_end = bases_end + header.tree_bytes
    bases = _read_samples(payload[:bases_end], header.sample_bytes)
    nodes, root = _parse_tree(
        payload[bases_end:tree_end],
        header.sample_bytes,
        header.leaf_count,
    )
    offsets = _decode_bits(
        payload[tree_end:],
        header.entropy_bits,
        header.sample_count,
        nodes,
        root,
    )
    mask = (1 << (8 * header.sample_bytes)) - 1
    output: list[int] = []
    for index, offset in enumerate(offsets):
        base = bases[index // header.block_size]
        output.append((base + offset) & mask)
    return output


def describe(data: bytes) -> dict[str, int | bool]:
    """Return deterministic section metadata without weakening validation."""
    header = parse_header(data)
    decode(data)
    maximum_code_bits = 0
    if not header.raw:
        base_bytes = header.block_count * header.sample_bytes
        tree_start = HEADER.size + base_bytes
        tree_end = tree_start + header.tree_bytes
        nodes, root = _parse_tree(
            data[tree_start:tree_end],
            header.sample_bytes,
            header.leaf_count,
        )
        _, maximum_code_bits = _codes(nodes, root)
    return {
        "raw_mode": header.raw,
        "signed": header.signed,
        "sample_bits": header.sample_bytes * 8,
        "block_size": header.block_size,
        "sample_count": header.sample_count,
        "block_count": header.block_count,
        "leaf_count": header.leaf_count,
        "tree_bytes": header.tree_bytes,
        "entropy_bits": header.entropy_bits,
        "maximum_code_bits": maximum_code_bits,
        "payload_bytes": header.payload_bytes,
        "total_bytes": len(data),
    }


def _load_values(path: pathlib.Path, sample_bits: int) -> list[int]:
    raw = path.read_bytes()
    sample_bytes = sample_bits // 8
    _require(len(raw) % sample_bytes == 0, "input file is not sample aligned")
    return _read_samples(raw, sample_bytes)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("input", type=pathlib.Path)
    parser.add_argument("output", type=pathlib.Path)
    parser.add_argument("--decode", action="store_true")
    parser.add_argument("--sample-bits", type=int, default=16,
                        choices=(8, 16, 32))
    parser.add_argument("--block-size", type=int, default=64)
    parser.add_argument("--signed", action="store_true")
    args = parser.parse_args()

    if args.decode:
        stream = args.input.read_bytes()
        header = parse_header(stream)
        values = decode(stream)
        args.output.write_bytes(_sample_bytes(values, header.sample_bytes))
        return 0
    values = _load_values(args.input, args.sample_bits)
    stream = encode(values, args.sample_bits, args.block_size, args.signed)
    args.output.write_bytes(stream)
    print(describe(stream))
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (OSError, BohFormatError) as exc:
        print(f"error: {exc}", file=sys.stderr)
        sys.exit(2)
