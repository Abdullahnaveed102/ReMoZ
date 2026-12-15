"""Rebuild the public-module census from the reachable instances of 38 Chisel tops."""
import argparse
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor
from functools import cache
import csv
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys
from layout import ROOT

from replay import require, rows

sys.path.insert(0, str(ROOT / "tools"))
import remoz


def read_index(name):
    with (ROOT / name).open() as stream:
        return list(csv.DictReader(stream))


def targets():
    tops = read_index("compressors/tops.csv")
    entries = {f"{r['codec']}:{r['datatype']}:{r['direction']}": r["top"] for r in tops}
    emitters = {r["id"]: r["top"] for r in read_index("tools/emitters.csv")}
    require(len(entries) == len(tops) == 38 and entries.items() <= emitters.items(),
            "representative emitters")
    return entries


def export(target, out, source_hash):
    folder = out / target.replace(":", "-")
    subprocess.run([sys.executable, "-B", "tools/emit.py", target, str(folder)],
                   cwd=ROOT, check=True)
    report = json.loads((folder / "report.json").read_text())
    entry, = report["results"]
    require(report["source_hash"] == source_hash and entry["passed"] and entry["id"] == target,
            f"export of {target}")
    path, = entry["files"]
    rtl = folder / path
    require(hashlib.sha256(rtl.read_bytes()).hexdigest() == entry["files"][path], target)
    return rtl


@cache
def binding(file, number):
    # A contract mixin gives the emitted module an anonymous name. Its
    # source locator points to the Module(new ConcreteType(...) ...) call.
    source, = (ROOT / "compressors/src/main/scala").rglob(file)
    lines = source.read_text().splitlines()
    start = number - 1
    ctor = re.search(r"\bModule\(\s*new\s+(\w+)\b", "\n".join(lines[start:start+2]))
    require(ctor is not None, f"unresolved anonymous class at {file}:{number}")
    return ctor[1]


def hierarchy(path, top):
    """Traverse the Verilog that Chisel emits, not the list of source imports."""
    definition = re.compile(r"^module\s+([\w$]+)\s*[#(]")
    instance = re.compile(r"^\s+([A-Za-z_$][\w$]*)\s+([\w$]+)\s*\(")
    modules = {}
    for source in sorted(path.parent.glob("*.v")):
        parent = None
        with source.open() as stream:
            for line in stream:
                if match := definition.match(line):
                    parent = match[1]
                    require(parent not in modules, "duplicate module " + parent)
                    modules[parent] = []
                elif line.lstrip().startswith("endmodule"):
                    parent = None
                elif parent and (match := instance.match(line)):
                    modules[parent].append((*match.groups(), line))
        require(parent is None, f"unterminated module in {source}")

    def walk(module, prefix, ancestors):
        require(module in modules and module not in ancestors, f"incomplete hierarchy at {prefix}")
        for child, name, line in modules[module]:
            if child in modules:  # External IP has no local implementation to count.
                site = prefix + "/" + name
                kind = child
                if re.search(r"_Anon(?:_\d+)*$", child):
                    loc = re.search(r"@\[([\w]+\.scala) (\d+):", line)
                    require(loc is not None, "no source locator for " + child)
                    kind = binding(loc[1], int(loc[2]))
                yield kind, site
                yield from walk(child, site, ancestors | {module})

    return walk(top, top, set())


def census(paths):
    public = {r["module"] for r in read_index("library/modules.csv")}
    records = []
    for target, top in targets().items():
        family, _, side = target.split(":")
        direction = {"encoder": "compress", "decoder": "decompress"}[side]
        for child, path in hierarchy(paths[target], top):
            # Chisel disambiguates repeated definitions by appending _1, _2, ...
            base = child
            while base not in public and re.search(r"_\d+$", base):
                base = base.rsplit("_", 1)[0]
            if base in public:
                records.append((family, direction, base, path))
    return sorted(records)


def summarize(records):
    families = defaultdict(set)
    for family, _, module, _ in records:
        families[module].add(family)
    pairs = {(m, c) for m, codecs in families.items() for c in codecs}
    return dict(instances=len(records), used=len(families),
                shared=sum(len(users) > 1 for users in families.values())), pairs


def report(folder, measured, fingerprint):
    columns = ["codec_id", "direction", "source_type", "hierarchical_instance_path"]
    archived = [tuple(r[k] for k in columns) for r in rows("reuse")]
    old, before = summarize(archived)
    new, after = summarize(measured)
    with (folder / "instances.csv").open("x", newline="") as stream:
        writer = csv.writer(stream)
        writer.writerow(columns)
        writer.writerows(measured)
    delta = dict(added=sorted(after - before), removed=sorted(before - after))
    result = dict(source_hash=fingerprint, measured=new, archived=old, **delta)
    (folder / "report.json").write_text(json.dumps(result, indent=2) + "\n")
    for label, group in (("Current RTL", new), ("Paper", old)):
        print(f"{label}: {group['used']} types, {group['shared']} shared, {group['instances']} instances")
    for kind, changes in delta.items():
        for module, codec in changes:
            print(f"  {kind}: {codec} / {module}")
    require(len({(c, d, site) for c, d, _, site in measured}) == len(measured),
            "duplicate instance path")
    require({m for m, _ in before} == {m for m, _ in after} and new["shared"] >= old["shared"],
            "module set or cross-family coverage changed; inspect report.json")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, help="New output directory")
    parser.add_argument("--jobs", type=int, choices=(1, 2, 3), default=1)
    args = parser.parse_args()
    out = args.output.resolve()
    if out.is_relative_to(ROOT) and not out.is_relative_to(ROOT / ".work"):
        parser.error("Use .work/ or an output directory outside the repository")
    out.mkdir(parents=True)
    fingerprint = remoz.fingerprint(remoz.sources())
    subprocess.run([sys.executable, "-B", str(ROOT / "tools/remoz.py"), "build"], check=True)
    entries = targets()
    with ThreadPoolExecutor(args.jobs) as pool:
        generated = pool.map(lambda t: export(t, out, fingerprint), entries)
        measured = census(dict(zip(entries, generated, strict=True)))
    report(out, measured, remoz.checked_fingerprint(fingerprint))


if __name__ == "__main__":
    main()
