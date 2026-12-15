#!/usr/bin/env python3
"""Independent selected-profile model of upstream SZp FP32 fast mode 1.

The profile deliberately fixes one OpenMP thread, LP64 little-endian host
fields, absolute error mode, non-random-access traversal, and block size 64.
Those choices make the upstream stream deterministic while preserving its
floating-point quantize -> delta -> sign/magnitude -> fixed-width algorithm.
The sample count remains out-of-band, exactly as in the upstream API.

The reciprocal is rounded to binary32 before widening to binary64, matching
the C expression ``double inver_bound = 1 / absErrBound`` for a float bound.
Accepted frames retain upstream bytes exactly. A frame is rejected if the
actual upstream reconstruction fails the exact stored binary32 absolute bound;
finite input and Int32 indices alone do not establish that guarantee. No raw
fallback, altered index, larger bound, or new stream marker is introduced.
"""

from __future__ import annotations

import math
import struct
from typing import Iterable, Sequence


BLOCK_SIZE = 64
HEADER_BYTES = 12  # binary32 error bound plus one LP64 thread offset


def _f32(value: float) -> float:
    return struct.unpack("<f", struct.pack("<f", value))[0]


def _require_finite_f32(value: float, name: str) -> float:
    try:
        stored = _f32(value)
    except OverflowError as error:
        raise ValueError(f"{name} must be finite binary32") from error
    if not math.isfinite(stored):
        raise ValueError(f"{name} must be finite binary32")
    return stored


def _binary32_units(value: float) -> int:
    """Exact signed magnitude in units of 2**-149, with no rounded subtract."""
    word = struct.unpack("<I", struct.pack("<f", value))[0]
    exponent, fraction = (word >> 23) & 255, word & 0x7FFFFF
    if exponent == 255:
        raise ValueError("exact SZp error proof requires finite binary32")
    magnitude = fraction if exponent == 0 else ((1 << 23) | fraction) << (exponent - 1)
    return -magnitude if word >> 31 else magnitude


def _reconstruct_quantized(value: int, precision: float) -> float:
    # C inverse explicitly converts its Int32 index to float, then performs a
    # float multiply. Both rounding points are part of the upstream algorithm.
    try:
        restored = _f32(_f32(value) * precision)
    except OverflowError as error:
        raise ValueError("SZp reconstruction is not finite binary32") from error
    if not math.isfinite(restored):
        raise ValueError("SZp reconstruction is not finite binary32")
    return restored


def _pack_msb_fields(values: Sequence[int], width: int) -> bytes:
    if not values or width == 0:
        return b""
    output = bytearray((len(values) * width + 7) // 8)
    cursor = 0
    for value in values:
        for bit in range(width - 1, -1, -1):
            if (value >> bit) & 1:
                output[cursor // 8] |= 1 << (7 - cursor % 8)
            cursor += 1
    return bytes(output)


def _unpack_msb_fields(payload: bytes, count: int, width: int) -> list[int]:
    values: list[int] = []
    cursor = 0
    for _ in range(count):
        value = 0
        for _ in range(width):
            value = (value << 1) | (
                (payload[cursor // 8] >> (7 - cursor % 8)) & 1
            )
            cursor += 1
        values.append(value)
    used = count * width
    if used % 8 and payload and payload[-1] & ((1 << (8 - used % 8)) - 1):
        raise ValueError("nonzero padding in packed SZp field")
    return values


def _quantize(samples: Iterable[float], error_bound: float) -> tuple[float, list[int]]:
    precision = _require_finite_f32(error_bound, "error bound")
    if precision <= 0.0:
        raise ValueError("error bound must be positive")
    try:
        reciprocal = _f32(1.0 / float(precision))
    except OverflowError as error:
        raise ValueError("SZp binary32 reciprocal overflows for this error bound") from error
    if not math.isfinite(reciprocal):
        raise ValueError("SZp binary32 reciprocal must be finite")
    bound_units = _binary32_units(precision)
    quantized: list[int] = []
    for index, sample in enumerate(samples):
        stored = _require_finite_f32(sample, "sample")
        value = int(float(stored) * reciprocal)  # C cast truncates toward zero
        if not -(1 << 31) <= value < (1 << 31):
            raise OverflowError("SZp quantized value does not fit int32")
        restored = _reconstruct_quantized(value, precision)
        if abs(_binary32_units(stored) - _binary32_units(restored)) > bound_units:
            raise ValueError(
                f"SZp strict absolute error bound violated at sample {index}; "
                "upstream reconstruction is outside the supported domain"
            )
        quantized.append(value)
    if not quantized:
        raise ValueError("SZp selected profile requires at least one sample")
    return precision, quantized


def _upstream_magnitude_width(maximum: int) -> int:
    """Reproduce the pinned C expression int(log2f(maximum)) plus one.

    Conversion of a large uint32 magnitude to binary32 can round a value just
    below a power of two up to that power. In that narrow interval upstream
    emits one more bit than mathematical bit_length. The selected profile
    excludes signed-delta overflow, so only widths through 31 are relevant.
    """

    width = maximum.bit_length()
    if 25 <= width <= 31:
        next_power = 1 << width
        half_ulp_below = 1 << (width - 25)
        if maximum >= next_power - half_ulp_below:
            return width + 1
    return width


def compress(samples: Iterable[float], error_bound: float) -> bytes:
    """Emit upstream-identical bytes only after exact reconstruction proof.

    A ValueError rejects the entire frame when the upstream reconstruction
    exceeds the stored bound. No partial frame is returned. Int32 index/delta
    arithmetic outside the selected upstream domain raises OverflowError.
    """

    precision, quantized = _quantize(samples, error_bound)
    output = bytearray(struct.pack(">f", precision))
    output.extend(struct.pack("<Q", 0))  # offsets_perthread_arr[0]
    output.extend(struct.pack("<i", quantized[0]))

    prior = quantized[0]
    for start in range(1, len(quantized), BLOCK_SIZE):
        block = quantized[start : start + BLOCK_SIZE]
        deltas: list[int] = []
        for current in block:
            delta = current - prior
            if not -0x7FFFFFFF <= delta <= 0x7FFFFFFF:
                raise OverflowError("upstream SZp signed-int32 delta or magnitude would overflow")
            deltas.append(delta)
            prior = current

        magnitudes = [abs(value) for value in deltas]
        width = _upstream_magnitude_width(max(magnitudes, default=0))
        output.append(width)
        if width == 0:
            continue

        signs = [1 if value < 0 else 0 for value in deltas]
        output.extend(_pack_msb_fields(signs, 1))

        whole_bytes, remainder = divmod(width, 8)
        for magnitude in magnitudes:
            upper = magnitude >> remainder
            for byte in range(whole_bytes):
                output.append((upper >> (8 * byte)) & 0xFF)
        if remainder:
            mask = (1 << remainder) - 1
            output.extend(
                _pack_msb_fields(
                    [magnitude & mask for magnitude in magnitudes], remainder
                )
            )
    return bytes(output)


def decompress(payload: bytes, sample_count: int) -> list[float]:
    """Validate and decode one selected-profile stream."""

    if sample_count < 1:
        raise ValueError("sample_count must be positive")
    if len(payload) < HEADER_BYTES + 4:
        raise ValueError("truncated SZp header")
    precision = struct.unpack_from(">f", payload, 0)[0]
    if not math.isfinite(precision) or precision <= 0.0:
        raise ValueError("invalid SZp error bound")
    if struct.unpack_from("<Q", payload, 4)[0] != 0:
        raise ValueError("selected profile requires the single-thread zero offset")

    cursor = HEADER_BYTES
    prior = struct.unpack_from("<i", payload, cursor)[0]
    cursor += 4
    quantized = [prior]

    while len(quantized) < sample_count:
        count = min(BLOCK_SIZE, sample_count - len(quantized))
        if cursor >= len(payload):
            raise ValueError("truncated SZp block width")
        width = payload[cursor]
        cursor += 1
        if width > 32:
            raise ValueError("invalid SZp magnitude width")

        if width == 0:
            quantized.extend([prior] * count)
            continue

        sign_bytes = (count + 7) // 8
        if cursor + sign_bytes > len(payload):
            raise ValueError("truncated SZp sign map")
        signs = _unpack_msb_fields(payload[cursor : cursor + sign_bytes], count, 1)
        cursor += sign_bytes

        whole_bytes, remainder = divmod(width, 8)
        upper_length = whole_bytes * count
        remainder_length = (remainder * count + 7) // 8
        if cursor + upper_length + remainder_length > len(payload):
            raise ValueError("truncated SZp magnitude payload")
        upper = payload[cursor : cursor + upper_length]
        cursor += upper_length
        lows = (
            _unpack_msb_fields(
                payload[cursor : cursor + remainder_length], count, remainder
            )
            if remainder
            else [0] * count
        )
        cursor += remainder_length

        for index in range(count):
            high = 0
            for byte in range(whole_bytes):
                high |= upper[index * whole_bytes + byte] << (8 * byte)
            magnitude = (high << remainder) | lows[index]
            if magnitude > 0x7FFFFFFF:
                raise OverflowError("decoded SZp delta magnitude exceeds signed-int32 domain")
            if signs[index] and magnitude == 0:
                raise ValueError("noncanonical negative-zero SZp delta")
            delta = -magnitude if signs[index] else magnitude
            current = prior + delta
            if not -(1 << 31) <= current < (1 << 31):
                raise OverflowError("decoded SZp quantized value overflows int32")
            quantized.append(current)
            prior = current

    if cursor != len(payload):
        raise ValueError("trailing bytes after selected SZp stream")
    return [_reconstruct_quantized(value, precision) for value in quantized]


__all__ = ["BLOCK_SIZE", "HEADER_BYTES", "compress", "decompress"]
