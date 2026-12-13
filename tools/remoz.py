#!/usr/bin/env python3
"""ReMoZ | Compile the library and run Chisel tests or Verilog emitters.

The default build reads the library, compressors and examples. Use
--extra-sources to compile an experiment in a separate cache entry.
REMOZ_WORK selects the directory for dependencies, classes and simulations.
"""
import argparse
import csv
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile
from urllib.request import urlopen

ROOT = Path(__file__).resolve().parents[1]
WORK = Path(os.environ.get("REMOZ_WORK", ROOT / ".work")).resolve()
JARS = WORK / "jars"
LOCK = ROOT / "tools/dependencies.lock"
GROUPS = ["library", "library/common", "compressors", "examples"]


def dependencies(mirror=None, download=False):
    jars = []
    for coordinate, digest in json.loads(LOCK.read_text()).items():
        group, artifact, version = coordinate.split(":")
        rel = f"{group.replace('.', '/')}/{artifact}/{version}/{artifact}-{version}.jar"
        if not re.fullmatch(r"[0-9a-f]{64}", digest) or not re.fullmatch(
            r"(?:[A-Za-z0-9_.-]+/)+[A-Za-z0-9_.-]+\.jar", rel
        ) or ".." in Path(rel).parts:
            raise ValueError("Invalid dependency pin")
        target = JARS / Path(rel).name
        if target in jars or target.is_symlink():
            raise ValueError(f"Unsafe or duplicate jar: {target}")
        if not target.exists():
            if mirror:
                content = (Path(mirror) / rel).read_bytes()
            elif download:
                with urlopen("https://repo.maven.apache.org/maven2/" + rel, timeout=45) as stream:
                    content = stream.read(64 * 1024 * 1024)
            else:
                raise SystemExit("Run deps --mirror PATH or deps --download first.")
            if hashlib.sha256(content).hexdigest() != digest:
                raise ValueError(f"Checksum mismatch: {rel}")
            JARS.mkdir(parents=True, exist_ok=True)
            with target.open("xb") as out:
                out.write(content)
        if hashlib.sha256(target.read_bytes()).hexdigest() != digest:
            raise ValueError(f"Unexpected jar: {target}")
        jars.append(target)
    if len(jars) != 38:
        raise ValueError("Incomplete dependency list")
    return jars


def sources(extra=None):
    files = list((ROOT / "library/common/hardfloat").glob("*.scala"))
    roots = [ROOT / group for group in GROUPS]
    if extra is not None:
        if not (extra / "src/test/scala").is_dir():
            raise ValueError(f"Missing extra test sources: {extra}")
        # Resolve before sorting so a CLI path and a programmatic path share the cache.
        roots.append(extra.resolve())
    for group in roots:
        for kind in ["main", "test"]:
            files.extend((group / "src" / kind / "scala").rglob("*.scala"))
    return sorted(files)


def fingerprint(files):
    pin = hashlib.sha256(LOCK.read_bytes())
    for path in files:
        pin.update(os.path.relpath(path, ROOT).encode() + b"\0")
        pin.update(hashlib.sha256(path.read_bytes()).digest())
    return pin.hexdigest()


def checked_fingerprint(initial, extra=None):
    if initial != fingerprint(sources(extra)):
        raise RuntimeError("Scala inputs changed during this run; repeat with a stable source tree")
    return initial


def execute(action, args):
    jars = dependencies()
    files = sources(args.extra_sources)
    classes = WORK / "classes" / fingerprint(files)
    home = WORK / "home"
    home.mkdir(exist_ok=True, parents=True)
    env = {"HOME": str(home), "LANG": "C.UTF-8",
           "PATH": str(ROOT / "tools/serialized_make") + os.pathsep + os.environ["PATH"]}
    for key in ("REMOZ_SPM_WORDS", "REMOZ_SPM_BLOCK", "JAVA_HOME"):
        if key in os.environ:
            env[key] = os.environ[key]
    # FIRRTL traverses long expression trees in the ALP decoder.
    java = ["java", "-XX:-UsePerfData", "-XX:ActiveProcessorCount=4", "-Xmx8g", "-Xss16m", f"-Duser.home={home}"]
    cp = os.pathsep.join(map(str, jars))
    if action == "build":
        classes.parent.mkdir(parents=True, exist_ok=True)
        if not classes.exists():
            plugin = next(f for f in jars if f.name.startswith("chisel3-plugin_"))
            with tempfile.TemporaryDirectory(dir=classes.parent) as tmp:
                dest = Path(tmp) / "out"
                dest.mkdir()
                cmd = [*java, "-cp", cp, "scala.tools.nsc.Main", "-classpath", cp,
                       f"-Xplugin:{plugin}", "-language:reflectiveCalls", "-d", str(dest)]
                # Keep the command below the kernel's argument limit on long checkout paths.
                paths = Path(tmp) / "inputs.txt"
                paths.write_text("".join(f"{os.path.relpath(p, ROOT)}\n" for p in files))
                subprocess.run([*cmd, "@"+str(paths)], check=True, env=env, cwd=ROOT)
                dest.rename(classes)
        print(f"Built {len(files)} sources: {classes.name}")
        return
    if not classes.is_dir():
        raise SystemExit("Run build after changing sources.")
    cp = os.pathsep.join([str(classes), str(ROOT/"library/src/main/resources"),
                          str(ROOT/"library/src/test/resources"), cp])
    if action in ("smoke", "test"):
        suites = args.suites if action == "test" else [
            "modularhwcomp.blocking.BlockCollectorSpec",
            "modularhwcomp.pipelines.sparsemap.SpmConstructionExampleSpec",
        ]
        command = ["org.scalatest.tools.Runner", "-oW"]
        for name in suites:
            if not re.fullmatch(r"modularhwcomp\.[\w.]+", name):
                raise ValueError("Expected a fully qualified ScalaTest suite")
            command += ["-s", name]
        for test in getattr(args, "only", []):
            if len(suites) != 1:
                raise ValueError("--only takes exactly one suite")
            command += ["-t", test]
    else:
        command = [args.entry, *args.arguments]
    # Give each simulation a private test_run_dir, also when run concurrently.
    run = (args.output.resolve() if getattr(args, "output", None)
           else Path(tempfile.mkdtemp(prefix="run-", dir=WORK)) / "simulation")
    run.mkdir()
    if action == "test" and any(".qualification.R90" in name for name in suites):
        # The datatype test records a digest over its source tree and build.
        # Reconstruct this layout only in the run directory, never in the checkout.
        hw = run.parent / "hardware_modules_scala"
        hw.mkdir()
        shutil.copyfile(ROOT / "build.sbt", hw / "build.sbt")
        for src in files:
            if src.is_relative_to(ROOT) and "/src/test/" not in src.as_posix():
                dest = hw / "src/main" / src.relative_to(ROOT)
                dest.parent.mkdir(parents=True, exist_ok=True)
                shutil.copyfile(src, dest)
        shutil.copytree(ROOT/"tools/references", run.parent/"evaluation/scripts")
    if action == "test" and "REMOZ_HPEZ_TRACE" in os.environ and any(
        "Hpez" in n or "SparseLookup" in n for n in suites
    ):
        data = Path(os.environ["REMOZ_HPEZ_TRACE"]).read_bytes()
        if hashlib.sha256(data).hexdigest() != "d0900949a51b26b3c4b15f28bf0ec2a0a3cb6480a15cd1a2cb841476bc937ee0":
            raise ValueError("Wrong optional HPEZ trace")
        trace = run/"src/test/resources/hpez/hpez_q2_reference_trace.csv"
        trace.parent.mkdir(parents=True)
        trace.write_bytes(data)
    if action == "test" and "REMOZ_SPERR_INPUT" in os.environ and any(
        "Sperr" in n or "Hpez" in n for n in suites
    ):
        locations = [
            (Path(os.environ["REMOZ_SPERR_INPUT"]), "compressors/00_original/SPERR/test_data/16x16.float",
             "fa155b1b1cdf4ab8c24d4dda377c5a307d8b0e23b7a0a1919f7b4202932a8f26")]
        if "REMOZ_SPERR_GOLDEN" in os.environ:
            for suffix, digest in [
                ("sperr", "95a2ef8fcdb0f67d9ede159cb2ed195bf9da93c6fb1bc20ad582d2c5fa7aeead"),
                ("reconstructed.f32", "99abc8ff7293ca5b5b99cbb9613cc90097887852802dcab42c52a6f750c3e36a")
            ]:
                file = "official_16x16_pwe_0p01."+suffix
                locations.append((Path(os.environ["REMOZ_SPERR_GOLDEN"])/file,
                                  "evaluation/results/sperr_fp32_2d_reference_20260906/"+file, digest))
        for origin, name, digest in locations:
            raw = origin.read_bytes()
            if hashlib.sha256(raw).hexdigest() != digest:
                raise ValueError(f"Unexpected SPERR input: {origin}")
            dest = run.parent/name
            dest.parent.mkdir(parents=True, exist_ok=True)
            with dest.open("xb") as out:
                out.write(raw)
    print(f"Working directory: {run}", flush=True)
    subprocess.run([*java, "-cp", cp, *command], cwd=run, env=env, check=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--extra-sources", type=Path, help="Optional Scala project to compile alongside the hardware")
    commands = parser.add_subparsers(dest="action", required=True)
    group = commands.add_parser("deps").add_mutually_exclusive_group()
    group.add_argument("--mirror", type=Path)
    group.add_argument("--download", action="store_true")
    for key in ("build", "smoke", "profiles"):
        commands.add_parser(key)
    test = commands.add_parser("test")
    test.add_argument("suites", nargs="+")
    test.add_argument("--only", action="append", default=[], help="Exact ScalaTest test name")
    app = commands.add_parser("run")
    app.add_argument("--output", type=Path)
    app.add_argument("entry")
    app.add_argument("arguments", nargs=argparse.REMAINDER)
    args = parser.parse_args()
    if args.action == "deps":
        print(f"Verified {len(dependencies(args.mirror, args.download))} Maven artifacts.")
    elif args.action == "profiles":
        with (ROOT/"compressors/profiles.csv").open() as f:
            for r in csv.DictReader(f):
                print(r["codec"], r["datatype"], r["fidelity"], r["profile"])
    else:
        execute(args.action, args)


if __name__ == "__main__":
    try:
        main()
    except subprocess.CalledProcessError as error:
        raise SystemExit(error.returncode)
