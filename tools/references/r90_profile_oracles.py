#!/usr/bin/env python3
"""Text-only bridge to independent retained BOH1/PEH1 software oracles.

Invoked by the R90 Scala gate. No hardware code is imported. Output is two
comma-separated rows: encoded bytes, and independently decoded stored samples.
"""
from __future__ import annotations

import argparse
import block_offset_huffman_reference as boh
import predictive_escape_huffman_reference as peh


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("codec", choices=("boh", "peh"))
    parser.add_argument("bits", type=int)
    parser.add_argument("signed", type=int)
    parser.add_argument("values")
    args = parser.parse_args()
    source = [int(word) for word in args.values.split(",")]
    if args.codec == "boh":
        # Same bounded alphabet policy as the recorded current production
        # profiles; wide high-diversity frames retain exact raw fallback.
        boh.MAX_LEAVES = 32 if args.bits == 32 else 128
        encoded = boh.encode(source, args.bits, 64, bool(args.signed))
        recovered = boh.decode(encoded)
        assert recovered == source
    else:
        encoded = peh.encode(source, sample_bits=args.bits,
                             signed=bool(args.signed), frame_id=901,
                             error_bound=1, restart_interval=64,
                             max_code_entries=128, max_code_bits=127)
        recovered = peh.decode(encoded, max_code_entries=128,
                               max_code_bits=127)
        def numeric(word: int) -> int:
            return word - (1 << args.bits) if args.signed and word & (1 << (args.bits - 1)) else word
        assert all(abs(numeric(a) - numeric(b)) <= 1
                   for a, b in zip(source, recovered))
    print(",".join(map(str, encoded)))
    print(",".join(map(str, recovered)))


if __name__ == "__main__":
    main()
