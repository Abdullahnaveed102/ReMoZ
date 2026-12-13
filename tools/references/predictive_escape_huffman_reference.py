#!/usr/bin/env python3
"""Independent bounded PEH1 integer format oracle.

PEH1 maps samples with a previous-reconstructed predictor and an absolute
error bound. Restart anchors and out-of-range residuals become exact side
values. The resulting seven-bit code stream is stored as raw samples, fixed
width codes, or one deterministic sparse-Huffman frame, whichever has the
strictly smallest payload. This model deliberately shares no implementation
code with the Chisel pipeline.
"""

from __future__ import annotations

import collections
import dataclasses
import heapq
import struct
from typing import Iterable, Optional


MAGIC = b"PEH1"
VERSION = 1
HEADER = struct.Struct("<4sBBBBHHIIIIHHII")
RAW = 0
FIXED = 1
HUFFMAN = 2
SUPPORTED_SAMPLE_BITS = (8, 16, 32)


class PehFormatError(ValueError):
    """Raised when a PEH1 stream violates the frozen format contract."""


@dataclasses.dataclass
class Node:
    frequency: int = 0
    symbol: Optional[int] = None
    left: Optional[int] = None
    right: Optional[int] = None

    @property
    def terminal(self) -> bool:
        return self.symbol is not None


@dataclasses.dataclass(frozen=True)
class Header:
    mode: int
    signed: bool
    sample_bytes: int
    frame_id: int
    sample_count: int
    error_bound: int
    restart_interval: int
    side_count: int
    leaf_count: int
    tree_bytes: int
    entropy_bits: int
    payload_bytes: int


def _require(condition: bool, message: str) -> None:
    if not condition:
        raise PehFormatError(message)


def _signed(value: int, bits: int) -> int:
    sign = 1 << (bits - 1)
    return value - (1 << bits) if value & sign else value


def _semantic(value: int, bits: int, signed: bool) -> int:
    return _signed(value, bits) if signed else value


def _sample_bytes(values: Iterable[int], width: int) -> bytes:
    return b"".join(int(value).to_bytes(width, "little") for value in values)


def _pack_header(header: Header) -> bytes:
    flags = header.mode | (int(header.signed) << 2)
    return HEADER.pack(
        MAGIC,
        flags,
        header.sample_bytes,
        VERSION,
        0,
        header.frame_id,
        0,
        header.sample_count,
        header.error_bound,
        header.restart_interval,
        header.side_count,
        header.leaf_count,
        header.tree_bytes,
        header.entropy_bits,
        header.payload_bytes,
    )


def parse_header(data: bytes) -> Header:
    _require(len(data) >= HEADER.size, "truncated PEH1 header")
    (
        magic,
        flags,
        sample_bytes,
        version,
        reserved0,
        frame_id,
        reserved1,
        sample_count,
        error_bound,
        restart_interval,
        side_count,
        leaf_count,
        tree_bytes,
        entropy_bits,
        payload_bytes,
    ) = HEADER.unpack_from(data)
    _require(magic == MAGIC and version == VERSION, "bad PEH1 magic/version")
    _require((flags & 0xF8) == 0, "unknown PEH1 flag")
    _require((flags & 0x03) <= HUFFMAN, "unknown PEH1 mode")
    _require(sample_bytes in (1, 2, 4), "unsupported sample width")
    _require(reserved0 == 0 and reserved1 == 0, "nonzero reserved field")
    _require(payload_bytes == len(data) - HEADER.size, "payload size mismatch")
    return Header(
        flags & 0x03,
        bool(flags & 0x04),
        sample_bytes,
        frame_id,
        sample_count,
        error_bound,
        restart_interval,
        side_count,
        leaf_count,
        tree_bytes,
        entropy_bits,
        payload_bytes,
    )


def _map_samples(
    values: list[int], sample_bits: int, signed: bool,
    error_bound: int, restart_interval: int,
) -> tuple[list[int], list[int], list[int]]:
    minimum = -(1 << (sample_bits - 1)) if signed else 0
    maximum = (1 << (sample_bits - 1)) - 1 if signed else (1 << sample_bits) - 1
    step = 2 * error_bound + 1
    previous = 0
    codes: list[int] = []
    sides: list[int] = []
    reconstructed: list[int] = []
    mask = (1 << sample_bits) - 1
    for index, pattern in enumerate(values):
        sample = _semantic(pattern, sample_bits, signed)
        residual = sample - previous
        quotient_magnitude = (abs(residual) + error_bound) // step
        quotient = -quotient_magnitude if residual < 0 else quotient_magnitude
        candidate = previous + quotient * step
        escape = (
            index % restart_interval == 0
            or quotient < -63
            or quotient > 63
            or candidate < minimum
            or candidate > maximum
            or abs(sample - candidate) > error_bound
        )
        if escape:
            codes.append(0)
            sides.append(pattern)
            previous = sample
        else:
            codes.append(quotient + 64)
            previous = candidate
        reconstructed.append(previous & mask)
    return codes, sides, reconstructed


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


def _codes(nodes: list[Node], root: int) -> tuple[dict[int, tuple[int, int]], int]:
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


def _serialize_tree(nodes: list[Node], root: int) -> bytes:
    output = bytearray()

    def visit(index: int) -> None:
        node = nodes[index]
        if node.terminal:
            output.extend((1, int(node.symbol)))
            return
        output.append(0)
        assert node.left is not None and node.right is not None
        visit(node.left)
        visit(node.right)

    visit(root)
    return bytes(output)


def _parse_tree(data: bytes, leaf_count: int, max_code_bits: int) -> tuple[list[Node], int]:
    cursor = 0
    nodes: list[Node] = []
    seen: set[int] = set()

    def parse(depth: int) -> int:
        nonlocal cursor
        _require(cursor < len(data), "truncated PEH1 tree")
        _require(depth <= max_code_bits, "PEH1 tree exceeds depth bound")
        index = len(nodes)
        nodes.append(Node())
        tag = data[cursor]
        cursor += 1
        if tag == 1:
            _require(cursor < len(data), "truncated PEH1 leaf")
            symbol = data[cursor]
            cursor += 1
            _require(symbol < 128 and symbol not in seen, "invalid PEH1 leaf")
            seen.add(symbol)
            nodes[index].symbol = symbol
            return index
        _require(tag == 0, "invalid PEH1 tree tag")
        nodes[index].left = parse(depth + 1)
        nodes[index].right = parse(depth + 1)
        return index

    root = parse(0)
    _require(cursor == len(data), "trailing PEH1 tree bytes")
    _require(len(seen) == leaf_count, "PEH1 leaf count mismatch")
    _require(len(nodes) == 2 * leaf_count - 1, "PEH1 tree is not full binary")
    return nodes, root


def _encode_bits(symbols: list[int], codes: dict[int, tuple[int, int]]) -> tuple[bytes, int]:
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


def _decode_bits(data: bytes, bit_count: int, count: int,
                 nodes: list[Node], root: int) -> list[int]:
    def bit(position: int) -> int:
        return (data[position // 8] >> (7 - (position & 7))) & 1

    output: list[int] = []
    position = 0
    while len(output) < count:
        if nodes[root].terminal:
            _require(position < bit_count and bit(position) == 0,
                     "invalid one-symbol PEH1 code")
            position += 1
            output.append(int(nodes[root].symbol))
            continue
        node_index = root
        while not nodes[node_index].terminal:
            _require(position < bit_count, "truncated PEH1 entropy stream")
            node = nodes[node_index]
            node_index = int(node.right if bit(position) else node.left)
            position += 1
        output.append(int(nodes[node_index].symbol))
    _require(position == bit_count, "trailing PEH1 entropy code")
    _require(all(bit(index) == 0 for index in range(bit_count, len(data) * 8)),
             "nonzero PEH1 entropy padding")
    return output


def _pack_fixed(codes: list[int]) -> bytes:
    packed = sum(code << (7 * index) for index, code in enumerate(codes))
    return packed.to_bytes((7 * len(codes) + 7) // 8, "little")


def encode(values: Iterable[int], *, sample_bits: int = 16,
           signed: bool = False, frame_id: int = 0, error_bound: int = 1,
           restart_interval: int = 64, max_code_entries: int = 64,
           max_code_bits: int = 63) -> bytes:
    """Encode one bounded frame into canonical PEH1 bytes."""
    _require(sample_bits in SUPPORTED_SAMPLE_BITS, "unsupported sample width")
    samples = list(values)
    _require(samples, "PEH1 requires a nonempty frame")
    _require(len(samples) <= 4096, "PEH1 sample capacity exceeded")
    _require(0 <= frame_id < (1 << 16), "frame id out of range")
    mask = (1 << sample_bits) - 1
    _require(all(0 <= value <= mask for value in samples), "sample out of range")
    _require(error_bound > 0 and restart_interval in range(1, len(samples) + 1),
             "invalid PEH1 predictor configuration")
    sample_bytes = sample_bits // 8
    codes, sides, _ = _map_samples(
        samples, sample_bits, signed, error_bound, restart_interval)
    raw_payload = _sample_bytes(samples, sample_bytes)
    fixed_payload = _pack_fixed(codes) + _sample_bytes(sides, sample_bytes)
    nodes, root = _build_tree(codes)
    codebook, maximum_depth = _codes(nodes, root)
    _require(len(codebook) <= max_code_entries, "PEH1 code capacity exceeded")
    _require(maximum_depth <= max_code_bits, "PEH1 code depth exceeded")
    tree = _serialize_tree(nodes, root)
    entropy, entropy_bits = _encode_bits(codes, codebook)
    huffman_payload = tree + entropy + _sample_bytes(sides, sample_bytes)

    if len(fixed_payload) < len(raw_payload):
        mode, payload = FIXED, fixed_payload
    else:
        mode, payload = RAW, raw_payload
    if len(huffman_payload) < len(payload):
        mode, payload = HUFFMAN, huffman_payload
    header = Header(
        mode, signed, sample_bytes, frame_id, len(samples), error_bound,
        restart_interval, 0 if mode == RAW else len(sides),
        len(codebook) if mode == HUFFMAN else 0,
        len(tree) if mode == HUFFMAN else 0,
        entropy_bits if mode == HUFFMAN else 0,
        len(payload),
    )
    return _pack_header(header) + payload


def decode(data: bytes, *, max_code_entries: int = 64,
           max_code_bits: int = 63) -> list[int]:
    """Decode and strictly validate one complete PEH1 file."""
    header = parse_header(data)
    sample_bits = header.sample_bytes * 8
    _require(header.sample_count > 0, "empty PEH1 frame")
    _require(header.error_bound > 0, "zero PEH1 error bound")
    _require(1 <= header.restart_interval <= header.sample_count,
             "invalid PEH1 restart interval")
    payload = data[HEADER.size:]
    if header.mode == RAW:
        _require(header.side_count == header.leaf_count == header.tree_bytes == 0,
                 "raw PEH1 metadata is nonzero")
        _require(header.entropy_bits == 0 and len(payload) ==
                 header.sample_count * header.sample_bytes,
                 "raw PEH1 size mismatch")
        return [
            int.from_bytes(payload[index:index + header.sample_bytes], "little")
            for index in range(0, len(payload), header.sample_bytes)
        ]

    _require(header.side_count <= header.sample_count, "PEH1 side count overflow")
    if header.mode == FIXED:
        _require(header.leaf_count == header.tree_bytes == header.entropy_bits == 0,
                 "fixed PEH1 metadata is nonzero")
        dense_bytes = (header.sample_count * 7 + 7) // 8
        _require(len(payload) == dense_bytes + header.side_count * header.sample_bytes,
                 "fixed PEH1 size mismatch")
        packed = int.from_bytes(payload[:dense_bytes], "little")
        codes = [(packed >> (7 * index)) & 0x7F
                 for index in range(header.sample_count)]
        _require((packed >> (7 * header.sample_count)) == 0,
                 "nonzero fixed PEH1 padding")
        side_data = payload[dense_bytes:]
    else:
        _require(1 <= header.leaf_count <= max_code_entries,
                 "PEH1 leaf count out of range")
        _require(header.tree_bytes == 3 * header.leaf_count - 1,
                 "PEH1 tree size mismatch")
        entropy_bytes = (header.entropy_bits + 7) // 8
        _require(header.sample_count <= header.entropy_bits <=
                 header.sample_count * max_code_bits,
                 "PEH1 entropy count out of range")
        expected = header.tree_bytes + entropy_bytes + \
            header.side_count * header.sample_bytes
        _require(len(payload) == expected, "Huffman PEH1 size mismatch")
        nodes, root = _parse_tree(
            payload[:header.tree_bytes], header.leaf_count, max_code_bits)
        codes = _decode_bits(
            payload[header.tree_bytes:header.tree_bytes + entropy_bytes],
            header.entropy_bits, header.sample_count, nodes, root)
        side_data = payload[header.tree_bytes + entropy_bytes:]

    sides = [
        int.from_bytes(side_data[index:index + header.sample_bytes], "little")
        for index in range(0, len(side_data), header.sample_bytes)
    ]
    _require(sum(code == 0 for code in codes) == len(sides),
             "PEH1 code/side cardinality mismatch")
    side_index = 0
    previous = 0
    mask = (1 << sample_bits) - 1
    output: list[int] = []
    step = 2 * header.error_bound + 1
    for code in codes:
        if code == 0:
            pattern = sides[side_index]
            side_index += 1
            previous = _semantic(pattern, sample_bits, header.signed)
        else:
            previous += (code - 64) * step
        output.append(previous & mask)
    return output


def describe(data: bytes) -> dict[str, int | bool | str]:
    header = parse_header(data)
    return {
        "mode": header.mode,
        "mode_name": ("raw", "fixed", "huffman")[header.mode],
        "sample_count": header.sample_count,
        "side_count": header.side_count,
        "leaf_count": header.leaf_count,
        "tree_bytes": header.tree_bytes,
        "entropy_bits": header.entropy_bits,
        "payload_bytes": header.payload_bytes,
        "compressed_bytes": len(data),
        "signed": header.signed,
    }
