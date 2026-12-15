"""ReMoZ | Run the composition and scheduling experiments.

Each group writes a log. Check the test counts and the lifetime monitor's
response to early release before reporting success in report.json.
"""
import argparse
import json
import re
from pathlib import Path
import subprocess
import sys
from layout import ROOT, SUPPORT

EXTRA = SUPPORT/"experiments"
RUNNER = [sys.executable, "-B", str(ROOT/"tools/remoz.py"), "--extra-sources", str(EXTRA)]
sys.path.insert(0, str(ROOT/"tools"))
import remoz

CASES = {
    "interfaces": (116, [
        "experiments.r84.R84MethodologyBaselineSpec",
        "experiments.r85.R85InterfaceEvolutionSpec",
    ]),
    "extension": (11, [
        "experiments.ContributorTaggedXorSpec",
        "experiments.SignedVarIntHeldOutGraphSpec",
        "experiments.Fp32MultiplySlotSubstitutionSpec",
    ]),
    "lifetime": (25, [
        "experiments.R83CompositionReviewSpec",
        "experiments.R84Bol1PhysicalCompositionSpec",
        "testutil.ReadyValidLifecycleMonitorMutationSpec",
        "formats.zstd.AmdZstdPhysicalStreamAdaptersSpec",
    ]),
    "dispatch": (3, ["experiments.R85AlpStreamedProtocolSpec"]),
}


def check_case(name, folder):
    count, suites = CASES[name]
    cmd = [*RUNNER, "test"]
    cmd.extend("modularhwcomp."+s for s in suites)
    log = folder/(name+".log")
    with log.open("x") as stream:
        status = subprocess.run(cmd, stdout=stream, stderr=subprocess.STDOUT).returncode
    text = log.read_text(errors="replace")
    expected = f"Tests: succeeded {count}, failed 0, canceled 0, ignored 0, pending 0"
    ok = status == 0 and expected in text and "All tests passed." in text
    if name == "lifetime":
        # Compare all four cells of the early-release experiment, not just the exit code.
        records = [dict(pair.split("=",1) for pair in line.split("|")[1:])
                   for line in text.splitlines() if line.startswith("R83_LIFETIME|")]
        ok = ok and len(records)==4 and {(r["mutation"], r["stalled"]) for r in records} == {
            (a,b) for a in ("false","true") for b in ("false","true")}
        for r in records:
            fault = r["mutation"] == "true"
            ok = ok and r["static_compatible"]=="true" and r["expected_bytes"]=="18"
            ok = ok and r["early_release_detected"]==r["mutation"]
            ok = ok and r["observed_bytes"] == ("6" if fault else "18")
            ok = ok and (int(r["completion_cycle"]) < 0) == fault
    print("PASS" if ok else "FAIL", name, log.name, flush=True)
    match = re.search(r"Tests: succeeded (\d+),", text)
    return dict(case=name, expected=count, observed=int(match[1]) if match else None,
                passed=ok, status=status, suites=suites)


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("output", type=Path, help="New report directory")
    p.add_argument("--case", choices=CASES, action="append")
    args = p.parse_args()
    snapshot = remoz.fingerprint(remoz.sources(EXTRA))
    subprocess.run([*RUNNER, "build"], check=True)
    args.output.mkdir(parents=True, exist_ok=False)
    runs = [check_case(name,args.output) for name in dict.fromkeys(args.case or CASES)]
    report = dict(source_hash=remoz.checked_fingerprint(snapshot, EXTRA), runs=runs)
    (args.output/"report.json").write_text(json.dumps(report, indent=2)+"\n")
    sys.exit(int(not all(r["passed"] for r in runs)))
