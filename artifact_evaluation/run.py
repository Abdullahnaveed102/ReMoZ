"""Run a ReMoZ contribution or a single experiment, without invoking Vivado."""
import argparse
import csv
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import time

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent / "support/scripts"))
from layout import EXPERIMENTS, ROOT, SUPPORT
import replay

SCRIPTS = SUPPORT / "scripts"
TOOLS = ROOT / "tools"
FIELDS = ("experiment", "check", "expected", "observed", "method", "status")
STUDIES = {"C1.E2": ("interfaces",), "C2.E1": ("extension", "lifetime"), "C3.E1": ("dispatch",)}
CYCLES = {"C3.E1": ("alp",), "C3.E2": ("fifo", "multiply"), "C3.E3": ("divider", "prefetch")}


def execute(script, *args, log, env=None):
    """Keep the full tool output next to the summary, including failed runs."""
    command = [sys.executable, "-B", str(script), *map(str, args)]
    print(f"  {script.name}: {log}", flush=True)
    with log.open("x") as stream:
        result = subprocess.run(command, stdout=stream, stderr=subprocess.STDOUT,
                                cwd=ROOT, env=env)
    if result.returncode:
        raise ValueError(f"{script.name} exited {result.returncode}; see {log}")


def report(folder):
    return json.loads((folder / "report.json").read_text())


def cycle_metrics(case, rows):
    """Extract values for the reviewer from the checked, per-workload simulation rows."""
    if case in ("fifo", "multiply"):
        expected = {"fifo_64x32_response2": 386, "fifo_64x32_response3": 259,
                    "binary32_mul_rne_iterative": 7936, "binary32_mul_rne": 260}
        for row in rows:
            name = row["profile_id" if case == "fifo" else "physical_case"]
            yield name + " batch cycles", expected[name], int(row["batch_cycles"])
    elif case == "alp":
        for direction in ("encoder", "decoder"):
            counts = {r["variant"]: int(r["cycles"]) for r in rows if r["direction"] == direction
                      and r["workload"] == "natural-rd" and r["stalls"] == "false"}
            yield direction + " RD cycles saved", 8192, counts["modular"] - counts["streamed"]
            yield direction + " RD cycles behind fusion", 4, counts["streamed"] - counts["fused"]
    elif case == "divider":
        counts = {r["variant"]: int(r["cycles"]) for r in rows
                  if r["codec"] == "qsm" and r["workload"] == "low_activity"}
        for variant, expected in (("qpc1-early", 32409), ("qpc3-early", 23257)):
            yield "QSM low activity " + variant + " cycles", expected, counts[variant]
    elif case == "prefetch":
        for codec, expected in (("lz4", 13.78), ("snappy", 14.70)):
            base, fast = [sum(int(r[k + "_config_to_result_cycles"]) for r in rows if r["codec"] == codec)
                          for k in ("baseline", "prefetched")]
            yield codec + " synthetic reduction (%)", expected, round(100 * (base - fast) / base, 2)


def simulate(code, folder, args, record):
    jobs = ("--jobs", args.jobs)
    if code in STUDIES:
        flags = [arg for case in STUDIES[code] for arg in ("--case", case)]
        out = folder / "studies"
        execute(SCRIPTS / "experiments.py", out, *flags, log=folder / "studies.log")
        runs = report(out)["runs"]
        replay.require(tuple(r["case"] for r in runs) == STUDIES[code], "study coverage")
        for run in runs:
            record(run["case"] + " tests", run["expected"], run["observed"], "Simulation")

    if code in CYCLES:
        flags = [arg for case in CYCLES[code] for arg in ("--case", case)]
        public = code == "C3.E1" and args.archives
        if public:
            flags.extend(["--archives", args.archives])
        out = folder / "cycles"
        execute(SCRIPTS / "measure.py", out, *flags, *jobs, log=folder / "cycles.log")
        cases = report(out)["cases"]
        counts = {"fifo": 2, "multiply": 2, "alp": 48 if public else 24, "divider": 40, "prefetch": 6}
        for case in CYCLES[code]:
            data = cases[case]
            record(case + " verified measurements", counts[case], len(data["measurements"]), "Simulation")
            for metric in cycle_metrics(case, data["measurements"]):
                record(*metric, "Simulation")
        return

    if code == "C1.E1":
        out = folder / "modules"
        flags = [] if args.full else ["--module", "BlockCollector"]
        execute(TOOLS / "check_modules.py", "--output", out, *flags, *jobs, log=folder / "modules.log")
        record("Module tests passed", 424 if args.full else 1, report(out)["passed"], "Simulation")
    elif code == "C1.E3":
        out = folder / "reuse"
        execute(SCRIPTS / "reuse.py", out, *jobs, log=folder / "reuse.log")
        data = report(out)["measured"]
        record("Types used", 120, data["used"], "RTL census")
        record("Types shared in release", 49, data["shared"], "RTL census")
    elif code == "C2.E1":
        log = folder / "spm.log"
        env = dict(os.environ, REMOZ_SPM_WORDS="0,3,0,8,0,0,5", REMOZ_SPM_BLOCK="4")
        execute(TOOLS / "remoz.py", "test", "modularhwcomp.pipelines.sparsemap.SpmConstructionExampleSpec",
                log=log, env=env)
        lines = log.read_text().splitlines()
        record("SPM frame and reconstruction", True,
               "SPM1: 7 UInt16 samples, block 4, 28 complete frame bytes" in lines
               and "Restored: 0, 3, 0, 8, 0, 0, 5" in lines, "Simulation")
        if args.full:
            for name, key, count in (("codecs", "codec", 19), ("typed", "profile", 45)):
                out = folder / name
                execute(TOOLS / f"check_{name}.py", out, *jobs, log=folder / f"{name}.log")
                passed = {r[key] for r in report(out)["tests"] if r["passed"]}
                record(name + " covered", count, len(passed), "Simulation")
    elif code == "C2.E2":
        if args.archives is None:
            record("Public round trips", 52, "supply --archives", "Simulation", skip=True)
            return
        out = folder / "frames"
        execute(SCRIPTS / "public_frames.py", args.archives, "--rtl", out, log=folder / "frames.log")
        with (out / "frames.csv").open() as stream:
            rows = list(csv.DictReader(stream))
        for name, count in (("bol1", 28), ("szp", 24)):
            record(name + " round trips", count, sum(r["codec"] == name for r in rows), "Simulation")
    elif code == "C2.E3":
        execute(SCRIPTS / "checks.py", "Checks.test_control_rankings", "Checks.test_standalone_catalog",
                "Checks.test_infeasible", log=folder / "selector.log")
        record("Portable rankings", 120, sum(bool(r["portable_order"]) for r in replay.rows("selection_controls")),
               "Software")


def experiment(code, base, args):
    folder = base.joinpath(*code.split("."))
    folder.mkdir(parents=True)
    print(f"\n{code}  {EXPERIMENTS[code].name[3:].replace('_', ' ')}", flush=True)
    with (folder / "summary.csv").open("x", newline="") as stream:
        writer = csv.writer(stream)
        writer.writerow(FIELDS)

        def record(label, expected, observed, method, skip=False):
            if skip:
                status = "SKIP"
            else:
                match = (observed <= float(expected[3:]) if str(expected).startswith("<= ")
                         else observed == expected)
                status = "PASS" if match else "FAIL"
            writer.writerow((code, label, expected, observed, method, status))
            stream.flush()
            print(f"  {status} [{method}] {label}: {observed}")
            if status == "FAIL":
                raise ValueError(f"{label}: expected {expected}, got {observed}")

        method = "Inventory" if code in ("C1.E1", "C2.E1") else "Replay"
        try:
            for label, expected, observed in replay.SECTIONS[code]():
                record(label, expected, observed, method)
            if not args.replay:
                method = "Execution"
                simulate(code, folder, args, record)
        except (OSError, ValueError, KeyError, ZeroDivisionError) as exc:
            writer.writerow((code, "Experiment", "complete", str(exc), method, "FAIL"))
            raise


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("target", choices=["all", "C1", "C2", "C3", *EXPERIMENTS])
    p.add_argument("--replay", action="store_true", help="Check inventories and archived results only")
    p.add_argument("--archives", type=Path, help="Public input directory for C2.E2 and C3.E1")
    p.add_argument("--full", action="store_true", help="Include longer C1.E1 and C2.E1 regressions")
    p.add_argument("--jobs", type=int, choices=(1, 2, 3), default=1, help="Concurrent simulations or exports")
    p.add_argument("--output", type=Path, help="New directory under .work/ or outside the repository")
    args = p.parse_args()
    selected = [k for k in EXPERIMENTS if args.target in ("all", k[:2], k)]
    if args.replay and (args.full or args.archives):
        p.error("--replay cannot run --full or --archives")
    if args.full and not {"C1.E1", "C2.E1"}.intersection(selected):
        p.error("--full applies to C1.E1 and C2.E1")
    if args.archives:
        args.archives = args.archives.resolve()
        if not args.archives.is_dir() or not {"C2.E2", "C3.E1"}.intersection(selected):
            p.error("--archives requires a directory and C2.E2 or C3.E1")
    work = Path(os.environ.get("REMOZ_WORK", ROOT / ".work")).resolve()
    base = args.output.resolve() if args.output else work / "ae"
    for path in (work, base):
        if path.is_relative_to(ROOT) and not path.is_relative_to(ROOT / ".work"):
            p.error("Use .work/ or an external directory for outputs and REMOZ_WORK")
    os.environ["REMOZ_WORK"] = str(work)
    if args.output:
        if base.exists():
            p.error(f"Output directory already exists: {base}")
        base.mkdir(parents=True)
    else:
        base.mkdir(parents=True, exist_ok=True)
        base = Path(tempfile.mkdtemp(prefix="run-", dir=base))
    print("Results:", base, flush=True)
    start = time.monotonic()
    if not args.replay:
        # Do not inherit private fixtures or change the portable test set.
        for key in ("REMOZ_HPEZ_TRACE", "REMOZ_SPERR_INPUT", "REMOZ_SPERR_GOLDEN"):
            os.environ.pop(key, None)
        if {"C1.E1", "C2.E1"}.intersection(selected):
            execute(TOOLS / "remoz.py", "build", log=base / "build.log")
    for code in selected:
        experiment(code, base, args)
    print(f"\nCompleted in {time.monotonic() - start:.1f}s. Results: {base}")


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, KeyError, ZeroDivisionError) as error:
        sys.exit(f"FAIL: {error}")
