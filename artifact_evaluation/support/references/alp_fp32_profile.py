#!/usr/bin/env python3
"""Independent ALP FP32 decimal-profile oracle and project byte grammar.

This file intentionally does not import or execute the upstream ALP sources.
It restates the published/upstream ALP decimal path for 1,024-value vectors:
row-group sampling, exponent/factor selection, binary32 decimal conversion,
exception substitution, frame-of-reference conversion, fixed-width packing,
and exact exception patching.  The upstream project exposes primitives rather
than a canonical file format, so ``compress``/``decompress`` use the explicitly
documented project stream below.

The profile implements both official scheme families. Decimal-friendly row
groups use scaled-integer ALP with raw-bit exceptions; high-precision row
groups use ALP-RD left/right splitting, an eight-entry left-part dictionary,
and positional left-part exceptions. The project grammar is reciprocal and
stored-bit exact for either scheme.
"""

from __future__ import annotations

import math
import struct
from dataclasses import dataclass
from typing import Iterable, Sequence


VECTOR_SIZE = 1024
ROWGROUP_VECTORS = 100
ROWGROUP_SIZE = VECTOR_SIZE * ROWGROUP_VECTORS
ROWGROUP_SAMPLE_JUMP = 12
SAMPLES_PER_VECTOR = 32
MAX_K_COMBINATIONS = 5
MAX_EXPONENT = 10
MAX_FACTOR = 9  # Upstream FACT_ARR<float> has entries 0..9 at the pinned commit.
RD_THRESHOLD_BITS = 22 * SAMPLES_PER_VECTOR
RD_CUTTING_LIMIT = 16
RD_DICTIONARY_SIZE = 8
MAGIC = 12582912.0
EXPONENTS = tuple(float(10**index) for index in range(MAX_EXPONENT + 1))
FRACTIONS = tuple(float(10 ** (-index)) for index in range(MAX_EXPONENT + 1))
FACTORS = tuple(10**index for index in range(MAX_FACTOR + 1))

MAGIC_BYTES = b"ALP1"
STREAM_VERSION = 1
FRAME_HEADER = struct.Struct("<4sBBHII")
VECTOR_HEADER = struct.Struct("<BBBBiH")
RD_HEADER = struct.Struct("<BBBB8H")
RD_VECTOR_HEADER = struct.Struct("<H")


class AlpProfileError(ValueError):
    """Malformed input, unsupported ALP-RD selection, or profile violation."""


def _f32(value: float) -> float:
    try:
        return struct.unpack("<f", struct.pack("<f", value))[0]
    except OverflowError:
        return math.copysign(math.inf, value)


def _bits(value: float) -> int:
    return struct.unpack("<I", struct.pack("<f", _f32(value)))[0]


def _from_bits(value: int) -> float:
    return struct.unpack("<f", struct.pack("<I", value & 0xFFFFFFFF))[0]


def _mul(lhs: float, rhs: float) -> float:
    return _f32(_f32(lhs) * _f32(rhs))


def _add(lhs: float, rhs: float) -> float:
    return _f32(_f32(lhs) + _f32(rhs))


def _sub(lhs: float, rhs: float) -> float:
    return _f32(_f32(lhs) - _f32(rhs))


def decode_value(encoded: int, factor: int, exponent: int) -> float:
    _validate_pair(factor, exponent)
    as_float = _f32(encoded)
    return _mul(_mul(as_float, _f32(FACTORS[factor])), _f32(FRACTIONS[exponent]))


def encode_value(value: float, factor: int, exponent: int) -> tuple[int, float, bool]:
    """Return encoded int32, reconstructed float, and exception predicate."""
    _validate_pair(factor, exponent)
    raw = _bits(value)
    exponent_field = (raw >> 23) & 0xFF
    if exponent_field == 0xFF or raw == 0x80000000:
        return 0, 0.0, True

    scaled = _mul(_mul(value, _f32(EXPONENTS[exponent])), _f32(FRACTIONS[factor]))
    if not math.isfinite(scaled):
        return 0, 0.0, True
    rounded = _sub(_add(scaled, MAGIC), MAGIC)
    if not math.isfinite(rounded) or rounded < -2147483648.0 or rounded >= 2147483648.0:
        return 0, 0.0, True
    encoded = int(rounded)
    reconstructed = decode_value(encoded, factor, exponent)
    # Upstream compares float values, after handling -0 and non-finite inputs.
    return encoded, reconstructed, reconstructed != _f32(value)


def _validate_pair(factor: int, exponent: int) -> None:
    if not (0 <= factor <= min(exponent, MAX_FACTOR) and exponent <= MAX_EXPONENT):
        raise AlpProfileError(
            f"invalid ALP FP32 factor/exponent pair ({factor}, {exponent})"
        )


def _bit_width(maximum: int, minimum: int) -> int:
    # Upstream computes the signed range in the corresponding unsigned type.
    return (((maximum & 0xFFFFFFFF) - (minimum & 0xFFFFFFFF)) & 0xFFFFFFFF).bit_length()


def _signed32(bits: int) -> int:
    bits &= 0xFFFFFFFF
    return bits if bits < 0x80000000 else bits - (1 << 32)


def _first_level_sample(values: Sequence[float]) -> list[float]:
    sampled: list[float] = []
    limit = min(len(values), ROWGROUP_SIZE)
    offset = 0
    vector_index = 0
    while offset < limit:
        count = min(VECTOR_SIZE, limit - offset)
        if vector_index % ROWGROUP_SAMPLE_JUMP == 0:
            if not (count < SAMPLES_PER_VECTOR and sampled):
                stride = max(1, math.ceil(count / SAMPLES_PER_VECTOR))
                sampled.extend(values[offset + index] for index in range(0, count, stride))
        offset += count
        vector_index += 1
    return sampled


def _candidate_cost(sample: Sequence[float], factor: int, exponent: int) -> int | None:
    encoded: list[int] = []
    exceptions = 0
    for value in sample:
        candidate, _decoded, is_exception = encode_value(value, factor, exponent)
        if is_exception:
            exceptions += 1
        else:
            encoded.append(candidate)
    if len(encoded) < 2:
        return None
    return len(sample) * _bit_width(max(encoded), min(encoded)) + exceptions * 48


@dataclass(frozen=True)
class RowGroupState:
    combinations: tuple[tuple[int, int], ...]  # (exponent, factor)
    sampled_values: int
    scheme: str
    right_bit_width: int = 0
    left_bit_width: int = 0
    dictionary: tuple[int, ...] = tuple()


def _select_rd_state(sample: Sequence[float]) -> RowGroupState:
    best_cost = math.inf
    selected_right_width = 0
    selected_left_width = 0
    selected_dictionary: tuple[int, ...] = tuple()
    for cut_bits in range(1, RD_CUTTING_LIMIT + 1):
        right_width = 32 - cut_bits
        frequencies: dict[int, int] = {}
        for value in sample:
            left = _bits(value) >> right_width
            frequencies[left] = frequencies.get(left, 0) + 1
        # Upstream sorts only by frequency after collecting an unordered map.
        # The value tie-break makes this project stream reproducible without
        # altering decoder semantics or the estimated size.
        ranked = sorted(frequencies.items(), key=lambda item: (-item[1], item[0]))
        dictionary = tuple(value for value, _count in ranked[:RD_DICTIONARY_SIZE])
        exception_count = sum(count for _value, count in ranked[RD_DICTIONARY_SIZE:])
        dictionary_size = len(dictionary)
        left_width = max(1, (dictionary_size - 1).bit_length())
        cost = (
            right_width
            + left_width
            + exception_count * 32 / len(sample)
        )
        if cost < best_cost:
            best_cost = cost
            selected_right_width = right_width
            selected_left_width = left_width
            selected_dictionary = dictionary
    return RowGroupState(
        combinations=tuple(),
        sampled_values=len(sample),
        scheme="ALP_RD",
        right_bit_width=selected_right_width,
        left_bit_width=selected_left_width,
        dictionary=selected_dictionary,
    )


def select_row_group(values: Sequence[float]) -> RowGroupState:
    sample = _first_level_sample(values)
    if not sample:
        raise AlpProfileError("ALP row group must contain at least one value")
    per_sample = min(len(sample), SAMPLES_PER_VECTOR)
    groups = math.ceil(len(sample) / per_sample)
    counts: dict[tuple[int, int], int] = {}
    best_global = per_sample * 80
    for group in range(groups):
        current = sample[group * per_sample : (group + 1) * per_sample]
        best_pair = (0, 0)
        best_cost = per_sample * 80
        for exponent in range(MAX_EXPONENT, -1, -1):
            for factor in range(min(exponent, MAX_FACTOR), -1, -1):
                cost = _candidate_cost(current, factor, exponent)
                if cost is None:
                    continue
                if cost < best_cost or (
                    cost == best_cost
                    and (exponent > best_pair[0] or (
                        exponent == best_pair[0] and factor > best_pair[1]
                    ))
                ):
                    best_pair = (exponent, factor)
                    best_cost = cost
                    best_global = min(best_global, cost)
        counts[best_pair] = counts.get(best_pair, 0) + 1
    if best_global >= RD_THRESHOLD_BITS:
        return _select_rd_state(sample)
    ranked = sorted(counts.items(), key=lambda item: (-item[1], -item[0][0], -item[0][1]))
    return RowGroupState(
        combinations=tuple(pair for pair, _count in ranked[:MAX_K_COMBINATIONS]),
        sampled_values=len(sample),
        scheme="ALP",
    )


def select_vector(values: Sequence[float], state: RowGroupState) -> tuple[int, int]:
    if state.scheme != "ALP" or not state.combinations:
        raise AlpProfileError("vector parameter selection requires an ALP decimal row group")
    if len(state.combinations) == 1:
        return state.combinations[0]
    stride = max(1, math.ceil(len(values) / SAMPLES_PER_VECTOR))
    sample = values[::stride]
    best_pair = state.combinations[0]
    best_cost = _candidate_cost(sample, best_pair[1], best_pair[0])
    assert best_cost is not None
    worse = 0
    for pair in state.combinations[1:]:
        cost = _candidate_cost(sample, pair[1], pair[0])
        if cost is None or cost >= best_cost:
            worse += 1
            if worse == 2:
                break
        else:
            best_pair, best_cost, worse = pair, cost, 0
    return best_pair


def _pack_lsb(values: Iterable[int], width: int) -> bytes:
    accumulator = 0
    bits = 0
    output = bytearray()
    mask = (1 << width) - 1 if width else 0
    for value in values:
        accumulator |= (value & mask) << bits
        bits += width
        while bits >= 8:
            output.append(accumulator & 0xFF)
            accumulator >>= 8
            bits -= 8
    if bits:
        output.append(accumulator & 0xFF)
    return bytes(output)


def _unpack_lsb(payload: bytes, count: int, width: int) -> list[int]:
    values: list[int] = []
    accumulator = 0
    bits = 0
    offset = 0
    mask = (1 << width) - 1 if width else 0
    while len(values) < count:
        while bits < width:
            if offset >= len(payload):
                raise AlpProfileError("truncated ALP fixed-width payload")
            accumulator |= payload[offset] << bits
            bits += 8
            offset += 1
        values.append(accumulator & mask)
        accumulator >>= width
        bits -= width
    if accumulator or any(payload[offset:]):
        raise AlpProfileError("non-canonical nonzero ALP padding")
    return values


def _encode_alp_vector(
    vector: Sequence[float], state: RowGroupState
) -> bytes:
    exponent, factor = select_vector(vector, state)
    encoded: list[int] = []
    exceptions: list[tuple[int, int]] = []
    for position, value in enumerate(vector):
        integer, _decoded, is_exception = encode_value(value, factor, exponent)
        if is_exception:
            exceptions.append((position, _bits(value)))
            encoded.append(0)
        else:
            encoded.append(integer)
    exception_positions = {position for position, _raw in exceptions}
    replacement = next(
        (value for index, value in enumerate(encoded)
         if index not in exception_positions),
        0,
    )
    encoded = [replacement if index in exception_positions else value
               for index, value in enumerate(encoded)]
    base = min(encoded)
    width = _bit_width(max(encoded), base)
    deltas = [((value & 0xFFFFFFFF) - (base & 0xFFFFFFFF)) & 0xFFFFFFFF
              for value in encoded]
    output = bytearray(
        VECTOR_HEADER.pack(factor, exponent, width, 0, base, len(exceptions))
    )
    output.extend(_pack_lsb(deltas, width))
    for position, raw in exceptions:
        output.extend(struct.pack("<HI", position, raw))
    return bytes(output)


def _encode_rd_vector(
    vector: Sequence[float], state: RowGroupState
) -> bytes:
    right_width = state.right_bit_width
    left_width = state.left_bit_width
    right_mask = (1 << right_width) - 1
    dictionary_map = {value: index for index, value in enumerate(state.dictionary)}
    right_parts: list[int] = []
    left_codes: list[int] = []
    exceptions: list[tuple[int, int]] = []
    for position, value in enumerate(vector):
        raw = _bits(value)
        right_parts.append(raw & right_mask)
        left = raw >> right_width
        code = dictionary_map.get(left, len(state.dictionary))
        left_codes.append(code)
        if code >= len(state.dictionary):
            exceptions.append((position, left))
    output = bytearray(RD_VECTOR_HEADER.pack(len(exceptions)))
    output.extend(_pack_lsb(right_parts, right_width))
    output.extend(_pack_lsb(left_codes, left_width))
    for position, left in exceptions:
        output.extend(struct.pack("<HH", position, left))
    return bytes(output)


def compress(values: Sequence[float]) -> bytes:
    if not values or len(values) % VECTOR_SIZE:
        raise AlpProfileError(
            "ALP-FP32 profile requires a nonempty multiple of 1024 values"
        )
    if len(values) > ROWGROUP_SIZE:
        raise AlpProfileError(
            "the first hardware profile accepts one ALP row group at a time"
        )
    state = select_row_group(values)
    scheme = 0 if state.scheme == "ALP" else 1
    output = bytearray(FRAME_HEADER.pack(
        MAGIC_BYTES,
        STREAM_VERSION,
        scheme,
        0,
        len(values),
        len(values) // VECTOR_SIZE,
    ))
    if scheme == 1:
        padded_dictionary = state.dictionary + (0,) * (
            RD_DICTIONARY_SIZE - len(state.dictionary)
        )
        output.extend(RD_HEADER.pack(
            state.right_bit_width,
            state.left_bit_width,
            len(state.dictionary),
            0,
            *padded_dictionary,
        ))
    for vector_start in range(0, len(values), VECTOR_SIZE):
        vector = values[vector_start : vector_start + VECTOR_SIZE]
        output.extend(
            _encode_alp_vector(vector, state)
            if scheme == 0
            else _encode_rd_vector(vector, state)
        )
    return bytes(output)


def _decode_alp_vector(
    payload: bytes, offset: int
) -> tuple[list[float], int]:
    if offset + VECTOR_HEADER.size > len(payload):
        raise AlpProfileError("truncated ALP vector header")
    factor, exponent, width, reserved, base, exception_count = (
        VECTOR_HEADER.unpack_from(payload, offset)
    )
    offset += VECTOR_HEADER.size
    _validate_pair(factor, exponent)
    if reserved or width > 32 or exception_count > VECTOR_SIZE:
        raise AlpProfileError("invalid ALP vector metadata")
    packed_bytes = (VECTOR_SIZE * width + 7) // 8
    if offset + packed_bytes + exception_count * 6 > len(payload):
        raise AlpProfileError("truncated ALP vector record")
    deltas = _unpack_lsb(
        payload[offset : offset + packed_bytes], VECTOR_SIZE, width
    )
    offset += packed_bytes
    vector = [
        decode_value(
            _signed32((base & 0xFFFFFFFF) + delta),
            factor,
            exponent,
        )
        for delta in deltas
    ]
    seen: set[int] = set()
    for _exception in range(exception_count):
        position, raw = struct.unpack_from("<HI", payload, offset)
        offset += 6
        if position >= VECTOR_SIZE or position in seen:
            raise AlpProfileError("invalid or duplicate ALP exception position")
        seen.add(position)
        vector[position] = _from_bits(raw)
    return vector, offset


def _decode_rd_vector(
    payload: bytes,
    offset: int,
    right_width: int,
    left_width: int,
    dictionary: tuple[int, ...],
) -> tuple[list[float], int]:
    if offset + RD_VECTOR_HEADER.size > len(payload):
        raise AlpProfileError("truncated ALP-RD vector header")
    (exception_count,) = RD_VECTOR_HEADER.unpack_from(payload, offset)
    offset += RD_VECTOR_HEADER.size
    right_bytes = (VECTOR_SIZE * right_width + 7) // 8
    left_bytes = (VECTOR_SIZE * left_width + 7) // 8
    if offset + right_bytes + left_bytes + exception_count * 4 > len(payload):
        raise AlpProfileError("truncated ALP-RD vector record")
    right_parts = _unpack_lsb(
        payload[offset : offset + right_bytes], VECTOR_SIZE, right_width
    )
    offset += right_bytes
    left_codes = _unpack_lsb(
        payload[offset : offset + left_bytes], VECTOR_SIZE, left_width
    )
    offset += left_bytes
    left_parts = [dictionary[code] if code < len(dictionary) else 0
                  for code in left_codes]
    seen: set[int] = set()
    miss_code = len(dictionary) & ((1 << left_width) - 1)
    for _exception in range(exception_count):
        position, left = struct.unpack_from("<HH", payload, offset)
        offset += 4
        if position >= VECTOR_SIZE or position in seen:
            raise AlpProfileError("invalid or duplicate ALP-RD exception position")
        if left >= (1 << (32 - right_width)):
            raise AlpProfileError("ALP-RD exception left part exceeds cut width")
        if left_codes[position] != miss_code:
            raise AlpProfileError("noncanonical ALP-RD exception dictionary code")
        seen.add(position)
        left_parts[position] = left
    if any(code >= len(dictionary) and position not in seen
           for position, code in enumerate(left_codes)):
        raise AlpProfileError("unpatched ALP-RD dictionary miss")
    # For an eight-entry dictionary upstream stores miss code 8 in a
    # three-bit stream; it truncates to zero and relies on the explicit
    # exception positions to patch the true left part.  The exception records,
    # not the packed code, therefore define the miss set.
    vector = [
        _from_bits((left << right_width) | right)
        for left, right in zip(left_parts, right_parts)
    ]
    return vector, offset


def decompress(payload: bytes) -> list[float]:
    if len(payload) < FRAME_HEADER.size:
        raise AlpProfileError("truncated ALP frame header")
    magic, version, scheme, flags, sample_count, vector_count = (
        FRAME_HEADER.unpack_from(payload)
    )
    if (
        magic != MAGIC_BYTES
        or version != STREAM_VERSION
        or scheme not in (0, 1)
        or flags != 0
    ):
        raise AlpProfileError("unsupported or malformed ALP frame header")
    if (
        not sample_count
        or sample_count % VECTOR_SIZE
        or sample_count > ROWGROUP_SIZE
        or vector_count != sample_count // VECTOR_SIZE
    ):
        raise AlpProfileError("noncanonical ALP frame extent")
    offset = FRAME_HEADER.size
    right_width = 0
    left_width = 0
    dictionary: tuple[int, ...] = tuple()
    if scheme == 1:
        if offset + RD_HEADER.size > len(payload):
            raise AlpProfileError("truncated ALP-RD row-group header")
        rd = RD_HEADER.unpack_from(payload, offset)
        offset += RD_HEADER.size
        right_width, left_width, dictionary_size, reserved = rd[:4]
        if (
            reserved
            or not 16 <= right_width <= 31
            or not 1 <= left_width <= 3
            or not 1 <= dictionary_size <= RD_DICTIONARY_SIZE
            or left_width != max(1, (dictionary_size - 1).bit_length())
        ):
            raise AlpProfileError("invalid ALP-RD row-group metadata")
        dictionary = tuple(rd[4 : 4 + dictionary_size])
        if len(set(dictionary)) != len(dictionary):
            raise AlpProfileError("duplicate ALP-RD dictionary entry")
        if any(value >= (1 << (32 - right_width)) for value in dictionary):
            raise AlpProfileError("ALP-RD dictionary value exceeds cut width")
        if any(rd[4 + dictionary_size :]):
            raise AlpProfileError("nonzero unused ALP-RD dictionary slot")
    output: list[float] = []
    for _ in range(vector_count):
        if scheme == 0:
            vector, offset = _decode_alp_vector(payload, offset)
        else:
            vector, offset = _decode_rd_vector(
                payload,
                offset,
                right_width,
                left_width,
                dictionary,
            )
        output.extend(vector)
    if offset != len(payload):
        raise AlpProfileError("trailing bytes after ALP frame")
    return output
