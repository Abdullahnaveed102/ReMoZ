"""ReMoZ | Re-encode and decode the public FP32 views locally, in memory.

Check software outputs against archived hashes. With --rtl, also compare
both Verilated directions with the software references, beat by beat.
"""
import argparse
from collections import Counter
import csv
from fractions import Fraction
import hashlib
import json
from pathlib import Path
import struct
import subprocess
import sys
from layout import ROOT, SUPPORT

import replay
sys.path.insert(0, str(SUPPORT))
from datasets.prepare import verify

sys.path.insert(0, str(SUPPORT/"references"))
import binary32_odd_lattice_frame_format as bol
from binary32_odd_lattice_block_format import BlockMode
import szp_fp32_profile as szp
from szp_precision import select_precision


def digest(data):
    return hashlib.sha256(data).hexdigest()


class FrameSimulation:
    """Build each top once; submit only in-memory input and oracle bytes."""

    def __init__(self, output):
        self.folder = output.resolve()
        root = ROOT
        if self.folder.is_relative_to(root) and not self.folder.is_relative_to(root / ".work"):
            raise ValueError("Keep generated files under .work/ or outside the repository")
        self.folder.mkdir(parents=True, exist_ok=False)
        self.binaries = {}
        self.rows = []
        self.source_hash = None

    def build(self, codec, direction):
        root = ROOT
        out = self.folder / f"{codec}-{direction}"
        target = f"{codec}:ieee_binary32:{direction}"
        subprocess.run([sys.executable, "-B", "tools/emit.py", target, str(out)],
                       cwd=root, check=True)
        report = json.loads((out / "report.json").read_text())
        if self.source_hash is None:
            self.source_hash = report["source_hash"]
        replay.require(self.source_hash == report["source_hash"], "source changed during export")
        top, = report["results"]
        path, = top["files"]
        flags = "-std=c++17 -D" + codec.upper()
        if direction == "encoder":
            flags += " -DENCODE"
        cmd = ["verilator", "--cc", "--exe", "--build", "-j", "2", "-Wno-fatal",
               "--top-module", top["top"], "--prefix", "Vframe", "--Mdir", "obj",
               "-CFLAGS", flags, path, str(SUPPORT / "experiments/frame.cpp")]
        log = out / "build.log"
        with log.open("x") as stream:
            proc = subprocess.run(cmd, cwd=out, stdout=stream, stderr=subprocess.STDOUT)
        replay.require(proc.returncode == 0, f"Verilator build: {log}")
        return out / "obj/Vframe"

    def check(self, codec, view, tol, bits, raw, encoded, restored):
        row = dict(codec=codec, view=view, tolerance=tol, encoded_bytes=len(encoded))
        for direction, payload in (("encoder", raw + encoded), ("decoder", encoded + restored)):
            key = (codec, direction)
            if key not in self.binaries:
                self.binaries[key] = self.build(*key)
            cmd = [str(self.binaries[key]), str(len(encoded)), str(bits)]
            proc = subprocess.run(cmd, input=payload, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
            replay.require(proc.returncode == 0 and proc.stdout.strip().isdigit(),
                           f"{codec}/{direction}/{view}/{tol}: {proc.stderr.decode(errors='replace')}")
            row[direction + "_cycles"] = int(proc.stdout)
        self.rows.append(row)

    def report(self):
        replay.require(Counter(r["codec"] for r in self.rows) == {"szp": 24, "bol1": 28},
                       "incomplete hardware frame matrix")
        mismatches = []
        for record in replay.rows("bol1"):
            tol = record["configured_bound_label"]
            group = [r for r in self.rows if r["codec"] == "bol1" and r["tolerance"] == tol]
            counts = [sum(r[d + "_cycles"] for r in group) for d in ("encoder", "decoder")]
            expected = [int(record[d + "_total_cycles"]) for d in ("encoder", "inverse")]
            status = "match" if counts == expected else f"changed; archived totals {expected}"
            if counts != expected:
                mismatches.append(tol)
            rates = "/".join(f"{n / int(record['sample_count']):.2f}" for n in counts)
            print(f"BOL1 {tol}: {rates} cycles/value (encode/decode), {status}")
        with (self.folder / "frames.csv").open("x", newline="") as stream:
            writer = csv.DictWriter(stream, fieldnames=list(self.rows[0]))
            writer.writeheader()
            writer.writerows(self.rows)
        replay.require(not mismatches, "Table 6 cycle totals: " + ", ".join(mismatches))
        print("RTL: 52 encoder streams and 52 decoded frames matched the software references.")


def check_szp(frames, rtl=None):
    records = replay.keyed("szp","view","tolerance")
    totals = Counter()
    replay.require(set(records)=={(view,e) for view in frames for e in ("1e-4","1e-3","1e-2")},
                   "SZp public view matrix")
    for (view,tol), row in records.items():
        source = struct.unpack("<4096f", frames[view])
        policy = select_precision(tol)
        p = policy["precision_value"]
        encoded = szp.compress(source, p)
        totals[tol] += len(encoded)
        restored = szp.decompress(encoded, len(source))
        maximum = max(abs(Fraction(a)-Fraction(b)) for a,b in zip(source,restored,strict=True))
        replay.require(digest(encoded)==row["encoded_sha256"]
                       and len(encoded)==int(row["compressed_bytes"])
                       and digest(struct.pack("<4096f", *restored))==row["reconstructed_sha256"]
                       and maximum==Fraction(row["max_error"])<=p<=Fraction(tol)
                       and policy["precision_exponent"]==int(row["precision_exponent"]), view+" at "+tol)
        if rtl:
            bits, = struct.unpack("<I", struct.pack("<f", p))
            rtl.check("szp", view, tol, bits, frames[view], encoded, struct.pack("<4096f", *restored))
    print("SZp: 24/24 software round trips, matching bytes, words and exact errors.", flush=True)
    for tol in ("1e-4", "1e-3", "1e-2"):
        print(f"SZp {tol}: {sum(map(len, frames.values())) / totals[tol]:.3f}x")


def check_bol1(frames, rtl=None):
    records = replay.keyed("bol1_frames","view_id","error_bound_decimal")
    bounds = {e: r for (e,), r in replay.keyed("bol1", "configured_bound_label").items()}
    views = {name for name in frames if name.startswith(("exaalt_","cesm_"))}
    replay.require(len(views)==7 and len(bounds)==4 and
                   set(records)=={(view,e) for view in views for e in bounds},"BOL1 public view matrix")
    totals = Counter()
    raw_blocks = Counter()
    for (view,tol),row in records.items():
        raw = frames[view]
        source = struct.unpack("<4096I", raw)
        word = int(row["error_bound_bits_hex"],16)
        replay.require(digest(raw)==row["source_sha256"] and
                       struct.pack("<f",float(tol))==struct.pack("<I",word), view+" bound")
        encoded = bol.encode_frame(source,64,word)
        decoded = bol.decode_frame(encoded.payload)
        bol.validate_bounded_reconstruction(source,decoded.reconstructed_words,word)
        packed = struct.pack("<4096I", *decoded.reconstructed_words)
        modes = Counter(x.mode for x in encoded.blocks)
        replay.require(digest(encoded.payload)==row["observed_encoded_sha256"] and
                       digest(packed)==row["observed_reconstructed_sha256"] and
                       len(encoded.payload)==int(row["compressed_bytes"]) and
                       modes[BlockMode.RAW]==int(row["raw_block_count"]) and
                       modes[BlockMode.NUMERIC_LATTICE]==int(row["numeric_block_count"]),
                       view+" at "+tol)
        totals[tol] += len(encoded.payload)
        raw_blocks[tol] += modes[BlockMode.RAW]
        if rtl:
            rtl.check("bol1", view, tol, word, raw, encoded.payload, packed)
    print("BOL1: 28/28 software round trips, matching RTL byte/word hashes and block choices.")
    source_bytes = sum(len(frames[v]) for v in views)
    for e, record in bounds.items():
        replay.require(totals[e] == int(record["encoded_bytes"]) and
                       raw_blocks[e] == int(record["raw_blocks"]), "Table 6 at " + e)
        print(f"BOL1 {e}: {source_bytes / totals[e]:.3f}x, raw blocks: {raw_blocks[e]}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("archives", type=Path)
    parser.add_argument("--rtl", type=Path, metavar="NEW_DIR", help="Export and simulate both codecs")
    args = parser.parse_args()
    frames = verify(args.archives)
    rtl = FrameSimulation(args.rtl) if args.rtl else None
    if rtl:
        subprocess.run([sys.executable, "-B", "tools/remoz.py", "build"],
                       cwd=ROOT, check=True)
    check_szp(frames, rtl)
    check_bol1(frames, rtl)
    if rtl:
        rtl.report()
