"""ReMoZ | Generate Verilog for a module or a compressor configuration.

Select a target from emitters.csv. Each export gets a directory and log;
report.json records the expected top and the matching Verilog file.
"""
import argparse
import csv
import hashlib
import json
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
import re
import subprocess
import sys

import remoz


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("target", help="codec:datatype:direction, module:Name, codecs, modules or all")
    parser.add_argument("output", type=Path, help="New directory")
    parser.add_argument("--jobs", type=int, choices=range(1, 7), default=1)
    args = parser.parse_args()
    snapshot = remoz.fingerprint(remoz.sources())
    with (remoz.ROOT / "tools/emitters.csv").open() as stream:
        rows = [r for r in csv.DictReader(stream) if args.target in
                (r["id"], "all", "modules" if r["id"].startswith("module:") else "codecs")]
    if not rows:
        parser.error("Unknown target. See tools/emitters.csv.")
    args.output.mkdir(parents=True, exist_ok=False)

    def emit(row):
        name = row["id"].replace(":", "-")
        if not re.fullmatch(r"[a-zA-Z0-9_-]+", name):
            raise ValueError(name)
        out = args.output / name
        command = [sys.executable, "-B", str(remoz.ROOT/"tools/remoz.py"), "run",
                   "--output", str(out), row["entry"], *row["args"].split()]
        with (args.output / (name+".log")).open("x") as log:
            status = subprocess.run(command, stdout=log, stderr=subprocess.STDOUT).returncode
        pattern = re.compile(rb"(?m)^\s*module\s+" + re.escape(row["top"].encode()) + rb"\s*[(#;]")
        files = {str(f.relative_to(args.output)): hashlib.sha256(f.read_bytes()).hexdigest()
                 for f in out.rglob("*.v") if pattern.search(f.read_bytes())}
        ok = status == 0 and len(files) == 1
        print("PASS" if ok else "FAIL", row["id"], flush=True)
        return dict(id=row["id"], top=row["top"], files=files, passed=ok, returncode=status)

    with ThreadPoolExecutor(args.jobs) as pool:
        outputs = list(pool.map(emit, rows))
    report = dict(results=outputs, source_hash=remoz.checked_fingerprint(snapshot))
    (args.output/"report.json").write_text(json.dumps(report,indent=2)+"\n")
    return int(not all(r["passed"] for r in outputs))


if __name__ == "__main__":
    sys.exit(main())
