"""ReMoZ | Verify typed codec pairs against their independent Scala/Python models.

The SZ3 FP32 file path also needs external Zstd RTL. It is not in this batch.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
import csv
import json
from pathlib import Path
import subprocess
import sys

import remoz


def select(codec, dtype):
    pair = f"{codec} {dtype}"
    if codec in ("bdp", "spm", "qsm", "zxi1"):
        return ("StreamedIntegerProfiles", "streamed integer independent-oracle gates",
                f"{pair} encoder and inverse at the exact production block capacity")
    if codec in ("lz4", "snappy"):
        return ("StoredBitLzProfiles", "exact stored-bit production LZ gates",
                f"{pair} exact encoder and inverse with 4096 BYTE capacity")
    if codec in ("peh", "boh"):
        return ("HuffmanIntegerProfiles", "production-depth Huffman independent-oracle gates",
                f"{pair} complete encoder and inverse at 4096 samples")
    if codec == "ccsds121":
        return ("CcsdsIntegerProfiles", "CCSDS121 maximal multiblock gates",
                f"{dtype} exact oracle encoder and inverse for64blocks under stalls/reset")
    if codec == "streamvbyte":
        return ("StreamVByteUInt32", "StreamVByte UInt32 exact production gates",
                "both independent-oracle directions at4096values including partialgroups and reset")
    raise ValueError(pair)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("output", type=Path, help="New report directory")
    p.add_argument("--jobs", type=int, choices=range(1, 7), default=1)
    p.add_argument("--codec", action="append")
    args = p.parse_args()
    snapshot = remoz.fingerprint(remoz.sources())
    with (remoz.ROOT/"compressors/profiles.csv").open() as stream:
        pairs = [(r["codec"], r["datatype"]) for r in csv.DictReader(stream)
                 if r["profile"] == "typed" and r["codec"] != "sz3"]
    if len(pairs) != 45:
        p.error("Unexpected typed configuration count")
    if args.codec:
        if set(args.codec)-{c for c,_ in pairs}:
            p.error("No standalone typed oracle for this codec")
        pairs = [pair for pair in pairs if pair[0] in args.codec]
    args.output.mkdir(parents=True, exist_ok=False)

    def run(pair):
        codec, dtype = pair
        suite, behavior, test = select(codec, dtype)
        profile = codec + "_" + dtype
        command = [sys.executable, "-B", str(remoz.ROOT/"tools/remoz.py"), "test",
                   f"modularhwcomp.pipelines.qualification.R90{suite}Spec", "--only",
                   f"R90 {behavior} should qualify {test}"]
        log = args.output/(profile+".log")
        with log.open("x") as output:
            status = subprocess.run(command, stdout=output, stderr=subprocess.STDOUT).returncode
        text = log.read_text(errors="replace")
        passed = (status == 0 and "Tests: succeeded 1, failed 0, canceled 0" in text
                  and f"R90 QUEUE_READY {profile} " in text)
        print(profile, "PASS" if passed else "FAIL", flush=True)
        return dict(profile=profile, passed=passed, status=status)

    with ThreadPoolExecutor(args.jobs) as pool:
        reports = list(pool.map(run, pairs))
    result = dict(tests=reports, source_hash=remoz.checked_fingerprint(snapshot))
    (args.output/"report.json").write_text(json.dumps(result, indent=2)+"\n")
    return int(not all(r["passed"] for r in reports))


if __name__ == "__main__":
    sys.exit(main())
