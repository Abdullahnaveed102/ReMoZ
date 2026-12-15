"""ReMoZ | Run the module tests listed in library/tests.csv.

Choose a public module, filter suites by name or run the full index.
Shared suites run in full. The report lists missing external inputs separately.
"""
import argparse
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor
import csv
import json
import os
from pathlib import Path
import re
import subprocess
import sys

import remoz


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--jobs", type=int, choices=range(1, 7), default=1)
    p.add_argument("--output", type=Path, required=True, help="Fresh report directory")
    select = p.add_mutually_exclusive_group()
    select.add_argument("--module", help="Exact module name from library/modules.csv")
    select.add_argument("--filter", help="Regular expression on fully qualified suite")
    args = p.parse_args()
    suites = None
    if args.module is not None:
        with (remoz.ROOT / "library/modules.csv").open() as stream:
            index = {row["module"]: row["test_suites"] for row in csv.DictReader(stream)}
        if args.module not in index:
            p.error("Unknown module. See library/modules.csv.")
        suites = set(index[args.module].split(";"))
    jobs = defaultdict(list)
    external = []
    with (remoz.ROOT/"library/tests.csv").open() as f:
        for row in csv.DictReader(f):
            suite, name = row["suite"], row["test"]
            if suites is not None and suite not in suites:
                continue
            if args.filter and not re.search(args.filter, suite):
                continue
            if row["inputs"] == "HPEZ trace" and not os.environ.get("REMOZ_HPEZ_TRACE"):
                external.append([suite, name])
                continue
            isolated = name if row["run_mode"] == "isolated" else ""
            jobs[suite, isolated].append(name)
    if not jobs:
        p.error("No runnable tests matched")
    snapshot = remoz.fingerprint(remoz.sources())
    args.output.mkdir(parents=True, exist_ok=False)

    def run(item):
        index, ((suite, _), tests) = item
        log = args.output/f"{index:03}-{suite}.log"
        command = [sys.executable, "-B", str(remoz.ROOT/"tools/remoz.py"), "test", suite]
        for name in tests:
            command.extend(["--only", name])
        with log.open("x") as output:
            code = subprocess.run(command, stdout=output, stderr=subprocess.STDOUT).returncode
        match = re.search(r"Tests: succeeded (\d+), failed (\d+), canceled (\d+)", log.read_text(errors="replace"))
        passed = code == 0 and match is not None and tuple(map(int, match.groups())) == (len(tests), 0, 0)
        print(index, "PASS" if passed else "FAIL", len(tests), suite, flush=True)
        return dict(suite=suite, tests=tests, passed=passed, log=log.name, exit_code=code)

    # Launch long arithmetic simulations first; retain stable log indices.
    ordered = sorted(enumerate(jobs.items()), key=lambda job: "Binary32MulRneIterative" not in job[1][0][0])
    with ThreadPoolExecutor(args.jobs) as pool:
        rows = list(pool.map(run, ordered))
    passed = sum(len(r["tests"]) for r in rows if r["passed"])
    failed = sum(len(r["tests"]) for r in rows if not r["passed"])
    report = dict(passed=passed, failed_or_unconfirmed=failed, external=external, runs=rows,
                  sources=remoz.checked_fingerprint(snapshot))
    (args.output/"report.json").write_text(json.dumps(report, indent=2)+"\n")
    print("Passed:", passed, "Failed or unconfirmed:", failed, "Not run (external):", len(external))
    return int(failed != 0)


if __name__ == "__main__":
    sys.exit(main())
