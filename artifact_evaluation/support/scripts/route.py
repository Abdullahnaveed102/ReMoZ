"""Preview a recorded 250 MHz implementation. Only --run invokes Vivado."""
import argparse
import csv
from functools import cache
import hashlib
import json
import math
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys

from layout import ROOT, SUPPORT
import replay
from replay import PARTS, require

sys.path.insert(0, str(ROOT / "tools"))
import remoz
import check_hls


@cache
def routes():
    categories = {r["module"]: r["category"] for r in replay.modules()}
    return replay.routing(categories, replay.profiles(), verbose=False)


def settings(target, device):
    row = routes()[target, device]
    side = target.split(":")[-1] if target.rsplit(":", 1)[0] in check_hls.PAIRS else "none"
    require(row["zstd"] == side, "external core mismatch")
    return row


def commands(row, rtl, out, repeat):
    def vivado(script, log, *args):
        return ["vivado", "-mode", "batch", "-log", log + ".log", "-journal", log + ".jou",
                "-source", str(SUPPORT / "physical" / script), "-tclargs", *map(str, args)]
    return [
        vivado("run_ooc_timing.tcl", "implement", "design", rtl, row["period_ns"], out / "route",
               row["top"], row["part"], "clock", "reset", row["timing"], repeat,
               row["strategy"], row["flatten"]),
        vivado("audit_post_route_checkpoint.tcl", "reopen", out / "route/design_4.0ns_post_route.dcp",
               out / "audit", "design"),
    ]


def inputs(export, device):
    report = json.loads((export / "report.json").read_text())
    require(report["source_hash"] == remoz.fingerprint(remoz.sources()), "stale Scala export")
    require(len(report["results"]) == 1, "export a single target")
    entry, = report["results"]
    row = settings(entry["id"], device)
    require(entry["passed"] and entry["returncode"] == 0 and row["top"] == entry["top"], "unverified top")
    relative, = entry["files"]
    rtl = export / relative
    require(rtl == rtl.resolve() and rtl.is_relative_to(export) and rtl.suffix == ".v"
            and hashlib.sha256(rtl.read_bytes()).hexdigest() == entry["files"][relative],
            "Verilog changed after export")
    return row, rtl


def plan(export, device, out):
    row, rtl = inputs(export, device)
    require(row["zstd"] == "none", "requires external Zstd RTL")
    return commands(row, rtl, out, 1)


def check_version(text, device):
    version, build = replay.VIVADO[device]
    require(re.search(rf"\bv{re.escape(version)}\b", text) and re.search(rf"\bSW Build {build}\b", text),
            f"{device} requires Vivado {version} (SW Build {build})")


def net_count(path):
    text = path.read_text()

    def count(label):
        value, = re.findall(r"# of " + label + r"\.*\s*:\s*([\d,]+)\s*:", text)
        return int(value.replace(",", ""))

    total = count("routable nets")
    # Vivado omits the fully routed count when every connection is local.
    if total == 0:
        require(count("logical nets") == count("nets not needing routing") > 0,
                "inconsistent local net counts")
    else:
        require(total == count("fully routed nets"), "incomplete nets")
    require(count("nets with routing errors") == 0, "routing errors")
    return total


def audit(out, row, repeat):
    """Compare the routed design with its reopened checkpoint, not just the tool exit code."""
    def read(name):
        with (out / name).open() as stream:
            item, = csv.DictReader(stream)
        return item

    summary = read("route/design_4.0ns_summary.csv")
    reopened = read("audit/design_post_route_audit.csv")
    expected = dict(period_ns=row["period_ns"], part=row["part"], timing_model=row["timing"],
                    implementation_run=str(repeat), implementation_strategy=row["strategy"],
                    flatten_hierarchy=row["flatten"])
    require(expected.items() <= summary.items(), "routing configuration")
    require(reopened["clock_count"] == "1" and all(r[k] == "0" for r in (summary, reopened)
            for k in ("drc_errors", "drc_critical_warnings")), "clock or design-rule check")
    slacks = float(summary["wns_ns"]), float(summary["hold_wns_ns"])
    require(all(math.isfinite(s) and s >= 0 for s in slacks) and
            slacks == (float(reopened["setup_wns_ns"]), float(reopened["hold_wns_ns"])), "setup or hold")
    total = net_count(out / "route/design_4.0ns_route_status.rpt")
    require(total == net_count(out / "audit/design_route_status.rpt") and
            (total > 0 or row["top"] in {"ZigZagEncoder", "ZigZagDecoder"}), "routed net count")
    print(f"Setup {slacks[0]} ns, hold {slacks[1]} ns, {total} routed nets. Reports: {out}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("export", type=Path)
    parser.add_argument("device", choices=PARTS)
    parser.add_argument("output", type=Path)
    parser.add_argument("--repeat", type=int, choices=(1, 2), default=1)
    parser.add_argument("--cores", type=Path, help="Private Zstd core directory for dependent tops")
    parser.add_argument("--run", action="store_true", help="Start Vivado (requires device support)")
    args = parser.parse_args()
    out = args.output.resolve()
    if out.is_relative_to(ROOT) and not out.is_relative_to(ROOT / ".work"):
        parser.error("Choose a directory under .work/ or outside the repository")
    row, rtl = inputs(args.export.resolve(), args.device)
    sources = []
    if row["zstd"] != "none":
        if not args.cores or out.is_relative_to(ROOT):
            parser.error("Use --cores and a private output directory outside the repository")
        sources = check_hls.verify(args.cores.absolute())[row["zstd"]]
    elif args.cores:
        parser.error("This export does not use an external core")
    calls = commands(row, out / "linked/top.v" if sources else rtl, out, args.repeat)
    if not args.run:
        print("Preview only; add --run to invoke Vivado", row["vivado"], "in", out)
        if sources:
            print("Verified external files to stage:", len(sources))
        for call in calls:
            print(shlex.join(call))
        return
    env = os.environ.copy()
    env.pop("MODULAR_ADDITIONAL_VERILOG_DIRS", None)
    version = subprocess.check_output(["vivado", "-version"], env=env, text=True)
    check_version(version, args.device)
    out.mkdir(parents=True, mode=0o700)
    if sources:
        # Vivado resolves ROM initialization files relative to the working directory.
        linked = out / "linked"
        linked.mkdir()
        for src in [*rtl.parent.glob("*.v"), *sources]:
            dest = (out if src.suffix == ".dat" else linked) / ("top.v" if src == rtl else src.name)
            require(not dest.exists() and not src.is_symlink(), f"Unexpected input: {src.name}")
            shutil.copyfile(src, dest)
    for call in calls:
        subprocess.run(call, cwd=out, env=env, check=True)
    audit(out, row, args.repeat)


if __name__ == "__main__":
    try:
        main()
    except (ValueError, KeyError, OSError, subprocess.CalledProcessError) as exc:
        sys.exit(f"Route: {exc}")
