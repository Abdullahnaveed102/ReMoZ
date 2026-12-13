"""Explicit conservative SZp configuration; not enabled by the default catalog.

Select the largest binary32 power of two p <= the exact positive decimal
tolerance E, with a finite binary32 reciprocal. E and encoded p are distinct.
This does not remove the native profile's input/index/delta domain restrictions.
"""
from decimal import Decimal, InvalidOperation
from fractions import Fraction
import struct


class PrecisionSelectionError(ValueError):
    """The request has no supported conservative binary32 precision."""


def _power(exponent: int) -> Fraction:
    return Fraction(1 << exponent) if exponent >= 0 else Fraction(1, 1 << -exponent)


def _word_value(word: int) -> float:
    return struct.unpack("<f", struct.pack("<I", word))[0]


def _rounded_request_word(request: Fraction) -> int | None:
    maximum = Fraction.from_float(_word_value(0x7F7FFFFF))
    if request > maximum:
        return None  # Exact decimal request may exceed binary32; encoded p cannot.
    approximate = struct.unpack("<I", struct.pack("<f", float(request)))[0]
    candidates = range(max(0, approximate - 1), min(0x7F7FFFFF, approximate + 1) + 1)
    return min(candidates, key=lambda word: (abs(Fraction.from_float(_word_value(word)) - request), word & 1))


def select_precision(requested_bound: str) -> dict:
    if not isinstance(requested_bound, str) or not requested_bound.strip():
        raise PrecisionSelectionError("requested bound must be a decimal string")
    try:
        decimal = Decimal(requested_bound)
    except InvalidOperation as error:
        raise PrecisionSelectionError("requested bound is not a decimal number") from error
    if not decimal.is_finite() or decimal <= 0:
        raise PrecisionSelectionError("requested bound must be positive and finite")
    # Bound textual complexity before constructing a potentially enormous integer.
    if len(requested_bound) > 256 or abs(decimal.adjusted()) > 1000:
        raise PrecisionSelectionError("decimal request exceeds supported textual range")
    exact = Fraction(decimal)
    exponent = exact.numerator.bit_length() - exact.denominator.bit_length()
    if _power(exponent) > exact:
        exponent -= 1
    exponent = min(exponent, 127)  # Largest finite binary32 power of two.
    if exponent < -127:
        raise PrecisionSelectionError("no precision at or below request has a finite binary32 reciprocal")
    word = 0x00400000 if exponent == -127 else (exponent + 127) << 23
    reciprocal_exponent = -exponent
    reciprocal_word = 0x00400000 if reciprocal_exponent == -127 else (reciprocal_exponent + 127) << 23
    precision = _power(exponent)
    assert Fraction.from_float(_word_value(word)) == precision <= exact
    assert Fraction.from_float(_word_value(reciprocal_word)) == 1 / precision
    rounded_word = _rounded_request_word(exact)
    return {
        "policy": "largest-finite-reciprocal-binary32-power-of-two-not-above-exact-request",
        "requested_bound": requested_bound,
        "requested_exact_fraction": str(exact),
        "requested_bound_bits_hex": None if rounded_word is None else f"0x{rounded_word:08x}",
        "precision_exponent": exponent,
        "precision_bits_hex": f"0x{word:08x}",
        "numeric_control_bits": word,
        "precision_value": _word_value(word),
        "precision_exact_fraction": str(precision),
        "reciprocal_bits_hex": f"0x{reciprocal_word:08x}",
        "precision_no_greater_than_exact_request": True,
        "finite_binary32_reciprocal": True,
    }
