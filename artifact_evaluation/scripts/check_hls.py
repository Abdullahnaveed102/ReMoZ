"""ReMoZ | Verify supplied AMD Zstd cores and optionally exercise them in XSim.

The shared cores are external dependencies. A hash check needs no FPGA tools.
The simulation compares fresh outputs with the five synthetic SZ3 FP32 cases
that were independently decoded during qualification.
"""
import argparse
import hashlib
import json
from fractions import Fraction
from pathlib import Path
import re
import shutil
import struct
import subprocess
import sys

HERE = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(HERE.parent / "tools"))
import remoz

HLS = HERE / "hls"
PINS = json.loads((HLS / "expected.json").read_text())
DIRECTIONS = {"encoder":309, "decoder":168}
PAIRS = ("sz3:ieee_binary32", "sz3:sint32", "mgard:ieee_binary32", "hpez:ieee_binary32")


def require(ok, message):
    if not ok:
        raise ValueError(message)


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def verify(root):
    require(root.is_dir() and not root.is_symlink(), f"Expected external core directory: {root}")
    files = {}
    for side, count in DIRECTIONS.items():
        folder = root / side
        require(folder.is_dir() and not folder.is_symlink(), f"Missing or linked: {folder}")
        children = sorted(folder.iterdir())
        expected = PINS["files"][side]
        require(len(expected) == count, f"Bad {side} reference count")
        require({f.name for f in children} == set(expected), f"Missing or unexpected {side} files")
        for path in children:
            require(path.is_file() and not path.is_symlink() and path.suffix in (".v",".dat"),
                    f"Not a plain Verilog or ROM file: {path}")
            require(digest(path) == expected[path.name], f"Wrong hash: {path}")
        files[side] = children
    return files


# The cases cover a full frame, extreme inputs and the endpoints of the
# positive finite binary32 range for the error bound. No dataset is used.

def bits(value: float) -> int:
    return struct.unpack("<I", struct.pack("<f", value))[0]


def dyadic(word: int) -> Fraction:
    exponent = (word >> 23) & 255
    if exponent == 255:
        raise ValueError("nonfinite word in finite dyadic checker")
    significand = word & 0x7fffff
    scale = -149
    if exponent:
        significand |= 1 << 23
        scale = exponent - 150
    if word >> 31:
        significand = -significand
    return Fraction(significand * (1 << max(0, scale)), 1 << max(0, -scale))


def fixtures() -> list[dict]:
    extremes = [0, 0x80000000, 1, 0x80000001, 0x007fffff, 0x807fffff,
                0x00800000, 0x80800000, 0x7f7fffff, 0xff7fffff,
                bits(1), bits(-1), bits(0.1), bits(-0.1), bits(2**24), bits(-(2**24))]
    return [
        dict(name="smooth_fractional_production_4096", frame_id=0x9000,
             bound_bits=bits(0.125), words=[bits(((i % 128) - 64) * 0.1 + ((i % 7) - 3) * 0.013) for i in range(4096)]),
        dict(name="finite_extremes_64", frame_id=0x9001,
             bound_bits=bits(0.1), words=extremes * 4),
        dict(name="minimum_positive_subnormal_bound_64", frame_id=0x9002,
             bound_bits=1, words=[1, 2, 0x80000001, 0x80000002, 0x00800000, 0x80800000, bits(1), bits(-1)] * 8),
        dict(name="maximum_finite_bound_64", frame_id=0x9003,
             bound_bits=0x7f7fffff, words=extremes * 4),
        dict(name="opposite_maximum_finite_pair_2", frame_id=0x9004,
             bound_bits=bits(0.125), words=[0xff7fffff, 0x7f7fffff]),
    ]


def hex_words(path: Path, values: list[int]) -> None:
    path.write_text("".join(f"{value:08x}\n" for value in values), encoding="ascii")


def check_words(source: list[int], actual: list[int], bound: int, label: str) -> dict:
    if len(source) != len(actual):
        raise ValueError(f"{label}: sample count mismatch {len(actual)} != {len(source)}")
    errors = []
    for index, (left, right) in enumerate(zip(source, actual)):
        if (right >> 23) & 255 == 255:
            raise ValueError(f"{label}: finite sample {index} reconstructed as nonfinite")
        error = abs(dyadic(left) - dyadic(right))
        if error > dyadic(bound):
            raise ValueError(f"{label}: sample {index} exceeds exact error bound; source={left:08x} actual={right:08x} error={float(error)}")
        errors.append(error)
    return dict(maximum_absolute_error=float(max(errors, default=Fraction(0))),
                changed_words=sum(a != b for a, b in zip(source, actual)),
                all_within_exact_dyadic_error_bound=True)


def launch(work, program, *args):
    log = work / (program + ".stdout")
    with log.open("xb") as stream:
        subprocess.run([program, *args], cwd=work, stdout=stream,
                       stderr=subprocess.STDOUT, timeout=1800, check=True)
    text = log.read_text(errors="replace")
    require(not re.search(r"(?im)^\s*(?:fatal|error):|cannot open.*\.dat", text), f"See {log}")
    return text


def link(rtl, row, core, folder, simulate):
    side = row["id"].split(":")[-1]
    require(row["passed"] and len(row["files"]) == 1, row["id"])
    name, sha = next(iter(row["files"].items()))
    top = rtl / name
    require(top.resolve() == top and top.is_relative_to(rtl) and digest(top) == sha, name)
    sources = sorted(top.parent.glob("*.v"))
    require(all(f.is_file() and not f.is_symlink() for f in sources), name)
    folder.mkdir()
    # Generated memories use relative $readmemh names, resolved in the run directory.
    for f in core:
        if f.suffix == ".dat":
            shutil.copyfile(f, folder / f.name)
            require(digest(folder / f.name) == PINS["files"][side][f.name], f.name)
        else:
            sources.append(f)
    args = ["--relax"]
    if simulate and side == "decoder":
        args.extend(["-d", "R90_INVERSE"])
    args.extend(sources)
    target = row["top"]
    if simulate:
        args.extend(["--sv", HLS / "sz3_fp32_tb.sv"])
        target = "r90_sz3_fp32_amd_gate_tb"
    launch(folder, "xvlog", *args)
    launch(folder, "xelab", "--relax", "--mt", "4", "--debug", "off", target, "-s", "linked")
    return {"top": row["top"], "sha256": sha, "linked": True}


def simulate_pair(folder, side, cases, stream=None):
    counts = [len(c["words"]) for c in cases]
    sizes = [543, 192, 183, 167, 124]
    words = [word for c in cases for word in c["words"]]
    inverse = side == "decoder"
    hex_words(folder / "sample_counts.hex", counts)
    hex_words(folder / "bounds.hex", [c["bound_bits"] for c in cases])
    hex_words(folder / "frame_ids.hex", [c["frame_id"] for c in cases])
    hex_words(folder / "input_sizes.hex", sizes if inverse else counts)
    hex_words(folder / "input.hex", list(stream) if inverse else words)
    text = launch(folder, "xsim", "linked", "--runall", "--onerror", "quit",
                  "--testplusarg", f"FRAMES={len(cases)}", "--testplusarg", "BACKEND_RESET=1")
    record = re.search(r"EXACT_RTL_PASS\s+(.+)", text)
    require(record, f"No simulation pass marker: {folder}")
    metrics = dict(re.findall(r"(\w+)=(\d+)", record[1]))
    expected = counts if inverse else sizes
    require(int(metrics["frames"]) == len(cases) and int(metrics["outputs"]) == sum(expected)
            and metrics["partial_reset"] == metrics["backend_active_reset"] == "1"
            and min(int(metrics[k]) for k in ("output_stalls","result_stalls")) > 0, record[1])
    require([int(line,16) for line in (folder/"output_sizes.hex").read_text().splitlines()]
            == expected, f"Frame boundaries differ: {side}")
    for name, sha in PINS["sz3"].items():
        if (name == "reconstructed_fp32.hex") == inverse:
            require(digest(folder / name) == sha, f"Reference mismatch: {name}")
    if inverse:
        restored = [int(s,16) for s in (folder/"reconstructed_fp32.hex").read_text().splitlines()]
        require(len(restored) == len(words), "Reconstructed length mismatch")
        start = 0
        for case, length in zip(cases, counts):
            check_words(case["words"], restored[start:start+length], case["bound_bits"], case["name"])
            start += length
    return record[1]


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("backend", type=Path, help="Directory containing encoder/ and decoder/")
    p.add_argument("--rtl", type=Path, help="Output of emit.py all or codecs")
    p.add_argument("--output", type=Path, help="New private simulation directory")
    args = p.parse_args()
    if bool(args.rtl) != bool(args.output):
        p.error("Specify --rtl and --output together")
    cores = verify(args.backend.absolute())
    print("PASS: 309 encoder and 168 decoder files;", PINS["backend"], flush=True)
    if not args.rtl:
        return
    for tool in ("xvlog","xelab","xsim"):
        require(shutil.which(tool), f"Add {tool} to PATH")
    rtl = args.rtl.resolve()
    report = json.loads((rtl/"report.json").read_text())
    fingerprint = remoz.fingerprint(remoz.sources())
    require(report["source_hash"] == fingerprint, "RTL comes from another source revision")
    rows = {r["id"]:r for r in report["results"]}
    require(len(rows) == len(report["results"]), "Duplicate emit record")
    out = args.output.resolve()
    out.mkdir(parents=True, exist_ok=False)
    result = {}
    stream = None
    for pair in PAIRS:
        for side in DIRECTIONS:
            name = pair + ":" + side
            folder = out / name.replace(":", "-")
            run_sim = pair == "sz3:ieee_binary32"
            result[name] = link(rtl, rows[name], cores[side], folder, run_sim)
            if run_sim:
                result[name]["simulation"] = simulate_pair(folder, side, fixtures(), stream)
                if side == "encoder":
                    stream = (folder/"compressed.sz3.concat").read_bytes()
            print("PASS", name, result[name].get("simulation", "link only"), flush=True)
    verify(args.backend.absolute())
    receipt = dict(backend=PINS["backend"], source_hash=remoz.checked_fingerprint(fingerprint),
                   results=result, frames=5, samples=4290, checks="SZ3 FP32 only: hashes and exact bounds")
    (out/"report.json").write_text(json.dumps(receipt, indent=2)+"\n")


if __name__ == "__main__":
    main()
