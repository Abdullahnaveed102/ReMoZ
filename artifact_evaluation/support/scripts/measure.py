"""Run the paper's cycle comparisons using the current Chisel implementations.

Each ScalaTest suite gets a separate working directory. Only the comparison
step reads historical counts; simulations never use them as input.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
import csv
from itertools import product
import json
import os
from pathlib import Path
import struct
import subprocess
import sys
import time

from layout import ROOT, SUPPORT
import replay
from replay import require

sys.path.insert(0, str(ROOT / "tools"))
import remoz

EXTRA = SUPPORT / "experiments"
# Exact ScalaTest names keep the two module experiments small.
SUITES = {
    "fifo": ("characterization.ParameterSweepPerformanceSpec", 2, [
        f"R71 existing-module parameter sweeps should measure and verify fifo_64x32_response{credits} across all six traffic regimes"
        for credits in (2, 3)]),
    "multiply": ("characterization.MatchedModulePerformanceSpec", 2, [
        "R70 exact-profile module performance should separate pipelined FP32 multiply latency from stream acceptance intervals",
        "R70 exact-profile module performance should measure the exact iterative FP32 multiply alternative"]),
    "alp": ("experiments.R85AlpCompleteFrameSpec", 6, []),
    "divider": ("experiments.DividerComparisonSpec", 8, []),
    "prefetch": ("pipelines.lz.LzInverseCycleCharacterizationSpec", 1, [
        "the selected production shared-LZ inverse recipes should compare matched complete inverses with and without shared prefetch"]),
}


def alp_inputs(folder, archives):
    sys.path.insert(0, str(SUPPORT))
    sys.path.insert(0, str(SUPPORT / "references"))
    from datasets.prepare import verify
    import alp_fp32_profile as alp

    frames = verify(archives)
    folder.mkdir()
    for label, key in (("cesm", "cesm_atm_cldhgh_frame0000"),
                       ("hurricane", "hurricane_isabel_cloud_f48_frame0000")):
        raw = frames[key]
        encoded = alp.compress(struct.unpack("<4096f", raw))
        require(struct.pack("<4096f", *alp.decompress(encoded)) == raw, label)
        (folder / (label + ".f32")).write_bytes(raw)
        (folder / (label + ".alp1")).write_bytes(encoded)


def simulate(case, folder, fingerprint, archives):
    suite, count, tests = SUITES[case]
    folder.mkdir()
    work = folder / "sim"
    work.mkdir()

    # Only the synthetic LZ workloads are enabled. Do not inherit dataset
    # overrides, user class paths or private fixtures from the parent shell.
    root = ROOT
    env = dict(HOME=str(folder), LANG="C.UTF-8",
               PATH=str(root / "tools/serialized_make") + os.pathsep + os.environ["PATH"])
    if "JAVA_HOME" in os.environ:
        env["JAVA_HOME"] = os.environ["JAVA_HOME"]
    if case == "prefetch":
        env["RUN_LZ_INVERSE_PREFETCH_CHARACTERIZATION"] = "1"
    env["MODULAR_MATCHED_PERFORMANCE_OUTPUT"] = str(folder)
    env["MODULAR_PARAMETER_SWEEP_OUTPUT"] = str(folder)
    classes = remoz.WORK / "classes" / fingerprint
    cp = [classes, root/"library/src/main/resources", root/"library/src/test/resources",
          *remoz.dependencies()]
    cmd = ["java", "-XX:ActiveProcessorCount=4", "-Xmx8g", "-Xss16m",
           f"-Duser.home={folder}", "-cp", os.pathsep.join(map(str, cp)),
           "org.scalatest.tools.Runner", "-oW", "-s", "modularhwcomp." + suite]
    for name in tests:
        cmd.extend(["-t", name])
    log = folder / "simulation.log"
    print(f"Running {case}: {log}", flush=True)
    try:
        if case == "alp" and archives:
            alp_inputs(work / "frames", archives)
        with log.open("x") as stream:
            proc = subprocess.run(cmd, env=env, cwd=work, stdout=stream, stderr=subprocess.STDOUT)
    finally:
        if case == "alp" and archives:
            for label, suffix in product(("cesm", "hurricane"), (".f32", ".alp1")):
                (work / "frames" / (label + suffix)).unlink(missing_ok=True)
    output = log.read_text(errors="replace")
    expected = f"Tests: succeeded {count}, failed 0, canceled 0, ignored 0, pending 0"
    require(proc.returncode == 0 and expected in output.splitlines() and
            "All tests passed." in output, f"{case}: see {log}")
    return output


def index(records, keys, expected):
    by_key = {tuple(r[k] for k in keys): r for r in records}
    require(len(by_key) == len(records), "duplicate " + "/".join(keys))
    require(set(by_key) == set(expected), "missing or unexpected " + "/".join(keys))
    return by_key


def observations(log, marker):
    rows = []
    for line in log.splitlines():
        if line.startswith(marker + "|"):
            fields = line.split("|")[1:]
            row = dict(field.split("=", 1) for field in fields)
            require(len(fields) == len(row), marker + ": duplicate field")
            rows.append(row)
    return rows


def module_cycles(case, folder):
    with (folder / "measured_cycles.csv").open() as stream:
        records = [r for r in csv.DictReader(stream) if r["scenario"] == "continuous256"]
    if case == "fifo":
        a, b = ("fifo_64x32_response2", "fifo_64x32_response3")
        key = "profile_id"
        ref, = replay.rows("fifo")
        reference = [int(ref[k + "_batch_cycles"]) for k in ("baseline", "candidate")]
    else:
        a, b = ("binary32_mul_rne_iterative", "binary32_mul_rne")
        key = "physical_case"
        ref = replay.keyed("multiply", key)
        reference = [int(ref[k,]["continuous_finite_batch_cycles"]) for k in (a, b)]
    table = index(records, [key], [(a,), (b,)])
    for row in records:
        require(all(int(row[k]) == 256 for k in ("useful_count", "input_transfers", "output_transfers")),
                case + ": incomplete transfer count")
    cycles = [int(table[k,]["batch_cycles"]) for k in (a, b)]
    require(cycles == reference, f"{case}: measured {cycles}, archived {reference}")
    return records, f"{cycles[0]:,} -> {cycles[1]:,} cycles ({cycles[0]/cycles[1]:.2f}x)"


def alp_cycles(log, public):
    records = observations(log, "R85_ALP_FRAME")
    inputs = ["natural-rd", "decimal-tenths"] + (["cesm", "hurricane"] if public else [])
    directions = ["encoder", "decoder"]
    variants = ["modular", "streamed", "fused"]
    keys = ["direction", "variant", "workload", "stalls"]
    table = index(records, keys, product(directions, variants, inputs, ["true", "false"]))
    archive = replay.keyed("alp_schedule", *keys)
    for key, row in table.items():
        ref = archive[key]
        require(row["status"] == "PASS" and row["cycles"] == ref["cycles"]
                and row["bytes"] == ref["encoded_bytes"], f"ALP: {key}: {row}, archived {ref}")
    for direction, name in product(directions, inputs):
        serial, stream, fused = [int(table[direction, v, name, "false"]["cycles"]) for v in variants]
        expected = (0, 0) if name == "decimal-tenths" else (8192, 4)
        require((serial-stream, stream-fused) == expected, f"ALP: {direction}/{name}")
    return records, f"{len(table)} measurements match; RD saves 8,192 cycles, 4 behind fusion"


def divider_cycles(log):
    records = observations(log, "DIVIDER")
    variants = ["qpc1-fixed", "qpc3-fixed", "qpc1-early", "qpc3-early"]
    workloads = [("binary", "1", "false"), ("binary", "1", "true"), ("low_activity", "1", "false"),
                 ("high_dynamic", "1", "false"), ("high_dynamic", "7", "false")]
    expected = [(c, v, *w) for c, v, w in product(["qsm", "zxi1"], variants, workloads)]
    table = index(records, ["codec", "variant", "workload", "control", "stalls"], expected)
    for (codec, _, name, control, _), row in table.items():
        ref = table[codec, "qpc1-fixed", name, control, "false"]
        require(int(row["cycles"]) > 0 and int(row["bytes"]) > 0 and len(row["sha256"]) == 64
                and row["sha256"] == ref["sha256"] and row["bytes"] == ref["bytes"],
                f"divider output differs: {row}")
    scalar, radix = [table["qsm", v, "low_activity", "1", "false"]["cycles"] for v in variants[2:]]
    require(int(radix) < int(scalar), "QSM low-activity schedule comparison")
    for codec in ("qsm", "zxi1"):
        fixed, early = [int(table[codec, v, "binary", "1", "false"]["cycles"])
                        for v in ("qpc1-fixed", "qpc1-early")]
        require(early < fixed, codec + " binary early exits")
    return records, f"40 byte-checked frames; QSM low activity, early exits: {scalar} -> {radix} cycles"


def prefetch_cycles(log):
    records = observations(log, "LZ_PREFETCH_CYCLE_RESULT")
    inputs = ["pseudo_random_4096", "repetitive_4096", "mixed_repeat_4096"]
    codecs = ["lz4", "snappy"]
    table = index(records, ["codec", "workload"], product(codecs, inputs))
    reductions = []
    for c in codecs:
        group = [table[c, w] for w in inputs]
        for row in group:
            require(int(row["source_bytes"]) == 4096 and int(row["compressed_bytes"]) > 0,
                    f"prefetch: {row}")
        base, fast = [sum(int(r[k + "_config_to_result_cycles"]) for r in group)
                      for k in ("baseline", "prefetched")]
        require(0 < fast < base, f"{c} prefetch: {base} -> {fast}")
        reductions.append(f"{c} {(base-fast)/base:.2%}")
    return records, "synthetic inverse cycle reductions: " + ", ".join(reductions)


def measure(case, args, fingerprint):
    folder = args.output / case
    start = time.monotonic()
    log = simulate(case, folder, fingerprint, args.archives)
    if case == "alp":
        rows, summary = alp_cycles(log, args.archives is not None)
    elif case == "divider":
        rows, summary = divider_cycles(log)
    elif case == "prefetch":
        rows, summary = prefetch_cycles(log)
    else:
        rows, summary = module_cycles(case, folder)
        rows = [{k: v for k, v in r.items() if not k.endswith("_edges")} for r in rows]
    elapsed = round(time.monotonic() - start, 1)
    print(f"PASS {case} ({elapsed}s): {summary}", flush=True)
    return case, dict(seconds=elapsed, summary=summary, measurements=rows)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="New directory for logs and report.json")
    parser.add_argument("--case", choices=SUITES, action="append", help="Repeat to select studies; default: all")
    parser.add_argument("--archives", type=Path, help="Include verified CESM and Hurricane frames in ALP")
    parser.add_argument("--jobs", type=int, choices=(1, 2, 3), default=1, help="Concurrent JVMs")
    args = parser.parse_args()
    cases = args.case or list(SUITES)
    if len(cases) != len(set(cases)) or (args.archives and "alp" not in cases):
        parser.error("Select each case once; --archives requires alp")
    args.output = args.output.resolve()
    if args.output.is_relative_to(ROOT) and not args.output.is_relative_to(ROOT / ".work"):
        parser.error("Keep generated files under .work/ or outside the repository")
    args.output.mkdir(parents=True)
    fingerprint = remoz.fingerprint(remoz.sources(EXTRA))
    subprocess.run([sys.executable, "-B", str(ROOT / "tools/remoz.py"),
                    "--extra-sources", str(EXTRA), "build"], check=True)
    with ThreadPoolExecutor(args.jobs) as workers:
        results = dict(workers.map(lambda c: measure(c, args, fingerprint), cases))
    report = dict(scala_sha256=remoz.checked_fingerprint(fingerprint, EXTRA), cases=results)
    target = args.output / "report.json"
    target.write_text(json.dumps(report, indent=2) + "\n")
    print("Report:", target)


if __name__ == "__main__":
    main()
