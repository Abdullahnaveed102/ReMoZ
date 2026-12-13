"""ReMoZ | Run representative encoder and decoder tests by codec family.

Use --codec to select one or more families. The suite map below identifies
the unit under test, from a single stage to a complete frame.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import re
import subprocess
import sys

import remoz


# Test names double as a source index. Staged tests do not cover external HLS.
SUITES = {
    "alp": ["AlpFp32FrameCompressor4096", "AlpFp32FrameDecompressor4096"],
    "bdp": ["BlockDeltaPackCodec"],
    "boh": ["BlockOffsetHuffmanRoundTrip"],
    "bol1": ["Binary32OddLatticeFrameRoundTrip"],
    "ccsds121": ["Ccsds121UInt16Codec"],
    "hpez": ["HpezBinary32InterpolationPredictor"],
    "lz4": ["Lz4SimpleIntCodec"],
    "mgard": ["MgardFp32RawIndexCodec64"],
    "peh": ["PredictiveEscapeHuffmanCodec"],
    "qsm": ["QuantizedSparseMapSimpleIntCompressor", "QuantizedSparseMapSimpleIntDecompressor"],
    "snappy": ["SnappySimpleIntCodec"],
    "sperr": ["SperrFp32TwoDimensionalProfile", "SperrSyntheticTile"],
    "spm": ["SparseMapSimpleIntCodec"],
    "streamvbyte": ["StreamVByteSimpleIntRoundTrip"],
    "sz3": ["Sz3StagedCodec", "Sz3Binary32StagedCodec"],
    "szp": ["SzpFp32Codec"],
    "szx": ["SzxFp32Compressor", "SzxFp32Decompressor"],
    "zfp": ["ZfpSimpleIntCodec"],
    "zxi1": ["SzxSimpleIntRoundTrip"],
}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--codec", choices=sorted(SUITES), action="append")
    parser.add_argument("--jobs", type=int, choices=range(1, 5), default=1)
    args = parser.parse_args()
    snapshot = remoz.fingerprint(remoz.sources())
    args.output.mkdir(parents=True, exist_ok=False)
    jobs, skipped = [], []
    for codec in sorted(set(args.codec or SUITES)):
        names = list(SUITES[codec])
        if codec == "hpez":
            if os.getenv("REMOZ_HPEZ_TRACE") and os.getenv("REMOZ_SPERR_INPUT"):
                names.append("HpezFp32ProjectContainer16x16")
            else:
                skipped.append("HPEZ project container: missing external trace/input")
        if codec == "sperr":
            if os.getenv("REMOZ_SPERR_GOLDEN") and os.getenv("REMOZ_SPERR_INPUT"):
                names.append("SperrFp32PweCodec256")
            else:
                skipped.append("SPERR upstream byte parity: missing external input and golden files")
        for name in names:
            path = remoz.ROOT / "compressors/src/test/scala" / codec / (name+"Spec.scala")
            body = path.read_text()
            package = re.search(r"(?m)^package ([\w.]+)", body).group(1)
            # LZ4 and Snappy define encoder, decoder and round-trip suites together.
            suites = re.findall(r"(?m)^(?:final )?class (\w+Spec)\b", body)
            if not suites:
                raise ValueError(f"No test class in {path}")
            jobs.extend((codec, package+"."+suite) for suite in suites)

    def run(job):
        codec, suite = job
        log = args.output/(suite+".log")
        cmd = [sys.executable, "-B", str(remoz.ROOT/"tools/remoz.py"), "test", suite]
        with log.open("x") as output:
            rc = subprocess.run(cmd, stdout=output, stderr=subprocess.STDOUT).returncode
        text = log.read_text(errors="replace")
        match = re.search(r"Tests: succeeded (\d+), failed 0, canceled 0, ignored 0, pending 0", text)
        count = int(match.group(1)) if match else 0
        ok = rc == 0 and count > 0 and "All tests passed." in text
        print("PASS" if ok else "FAIL", codec, suite, count, flush=True)
        return dict(codec=codec, suite=suite, passed=ok, tests=count, status=rc)

    # Start the slow staged SZ3 simulations while the shorter suites run.
    jobs.sort(key=lambda item: item[0] != "sz3")
    with ThreadPoolExecutor(args.jobs) as pool:
        data = list(pool.map(run, jobs))
    result = dict(tests=data, external_skipped=skipped, source_hash=remoz.checked_fingerprint(snapshot))
    (args.output/"report.json").write_text(json.dumps(result, indent=2)+"\n")
    for item in skipped:
        print("NOT RUN:", item)
    return int(not data or not all(r["passed"] for r in data))


if __name__ == "__main__":
    sys.exit(main())
