"""ReMoZ | Screen archived implementations and size a user-supplied integer sample.

This small command-line example deliberately has fewer adapters than the
research selector. Sample values never go into logs, subprocesses or files.
"""
import argparse
import csv
import json
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[1]
INDEX = ROOT / "tools/catalog.json"
sys.path.insert(0, str(ROOT / "tools/references"))
import block_delta_pack_reference as bdp
import block_offset_huffman_reference as boh
import predictive_escape_huffman_reference as peh
import quantized_sparse_map_reference as qsm
import sparsemap_reference as spm

CATALOG = json.loads(INDEX.read_text())
ADAPTERS = {"spm", "bdp", "boh", "qsm", "peh"}


def rows(path):
    with path.open() as stream:
        return list(csv.DictReader(stream))


def costs(device):
    """Only include pairs with two passing directions in the archived results."""
    return CATALOG["costs"][device]


def size(codec, data, bits, signed):
    width = bits//8
    def words(raw, sign):
        return [int.from_bytes(raw[i:i+width], "little", signed=sign)
                for i in range(0, len(raw), width)]
    if codec in ("bdp", "spm", "qsm"):
        model = {"bdp":bdp, "spm":spm, "qsm":qsm}[codec]
        payload = model.compress(data, bits, 64, 1 if codec == "qsm" else signed)
        _, restored = model.decompress(payload)
    else:
        stored = words(data, False)
        if codec == "boh":
            previous = boh.MAX_LEAVES
            try:
                boh.MAX_LEAVES = 32 if bits == 32 else 128
                payload = boh.encode(stored, bits, 64, signed)
                decoded = boh.decode(payload)
            finally:
                boh.MAX_LEAVES = previous
        elif codec == "peh":
            # The first predictor interval cannot extend beyond the frame.
            payload = peh.encode(stored, sample_bits=bits, signed=signed, frame_id=901,
                                 error_bound=1, restart_interval=min(64, len(stored)), max_code_entries=128,
                                 max_code_bits=127)
            decoded = peh.decode(payload, max_code_entries=128, max_code_bits=127)
        else:
            raise ValueError("Unsupported sample adapter")
        restored = b"".join(x.to_bytes(width, "little") for x in decoded)
    limit = int(codec in ("qsm", "peh"))
    if len(restored) != len(data) or any(abs(a-b) > limit for a,b in
                                        zip(words(data, signed), words(restored, signed))):
        raise ValueError("Reference round trip failed: "+codec)
    return len(payload)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("datatype", help="Exact identifier in compressors/profiles.csv")
    p.add_argument("--device", choices=("u280","v80","zcu104"), default="u280")
    p.add_argument("--max-luts", type=int)
    p.add_argument("--error", type=int, choices=(0,1), default=0,
                   help="Integer absolute error. 1 also allows QSM/PEH if supported.")
    sample = p.add_mutually_exclusive_group()
    sample.add_argument("--sample", type=Path, help="1–4096 complete little-endian integers")
    sample.add_argument("--demo", action="store_true", help="Synthetic 4096-element sparse input")
    p.add_argument("--modules", action="store_true", help="Show representative module instances")
    args = p.parse_args()
    profiles = rows(ROOT/"compressors/profiles.csv")
    if args.datatype not in {r["datatype"] for r in profiles}:
        p.error("Unknown datatype. See compressors/profiles.csv.")
    if args.max_luts is not None and args.max_luts < 0:
        p.error("Negative budget")
    data = None
    if args.sample or args.demo or args.error:
        if not args.datatype.startswith(("uint","sint")):
            p.error("Sample sizing and error-one requests support integers only")
        bits = int(args.datatype[4:])
        width = bits//8
        if args.demo:
            data = b"".join((7 if i%23 == 0 else 0).to_bytes(width,"little") for i in range(4096))
        elif args.sample:
            with args.sample.open("rb") as f:
                data = f.read(4096*width+1)
            if not 0 < len(data) <= 4096*width or len(data)%width:
                p.error("Supply 1–4096 whole integer values")
    pairs = costs(args.device)
    eligible = []
    for row in profiles:
        codec = row["codec"]
        key = codec+":"+row["datatype"]
        if row["datatype"] != args.datatype or key not in pairs:
            continue
        if row["fidelity"] != "exact" and not (args.error and codec in ("qsm","peh")):
            continue
        lut = pairs[key]["luts"]
        if args.max_luts is not None and lut > args.max_luts:
            continue
        if data is not None and codec not in ADAPTERS:
            continue
        encoded = size(codec, data, bits, args.datatype.startswith("sint")) if data else 0
        eligible.append((encoded, lut, codec, key))
    print(args.device, "250 MHz archived encoder + decoder costs; not an integrated fit check.")
    if data:
        print("Software frame sizes only. Candidate adapters:", ", ".join(sorted(ADAPTERS)))
    if not eligible:
        print("No eligible pair with matching evidence.")
        return 2
    for encoded, _, codec, key in sorted(eligible):
        ratio = f" {len(data)/encoded:.3f}x ({encoded} bytes)" if encoded else ""
        print(key+ratio, " ".join(f"{k}={v:g}" for k,v in pairs[key].items()))
        if args.modules:
            for direction in ("compress","decompress"):
                types = CATALOG["modules"].get(codec, {}).get(direction, [])
                print("  Representative",direction,"types (not order):",", ".join(types) or "not indexed")
    return 0


if __name__ == "__main__":
    sys.exit(main())
