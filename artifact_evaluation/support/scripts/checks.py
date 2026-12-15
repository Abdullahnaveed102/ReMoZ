"""ReMoZ | Offline consistency and rejection tests for the portable artifact."""
import csv
from collections import defaultdict
import hashlib
import math
import os
from pathlib import Path
import random
import re
import subprocess
import sys
import tempfile
import unittest

import catalog
import measure
import replay
import reuse
import route
from layout import AE, EXPERIMENTS, ROOT, SUPPORT

sys.path.insert(0, str(SUPPORT))
sys.path.insert(0, str(SUPPORT/"references"))
from datasets.prepare import checked, select

sys.path.insert(0, str(ROOT/"tools"))
import recommend
import remoz
from szp_precision import select_precision


def table(name):
    with (ROOT/name).open() as f:
        return list(csv.DictReader(f))


class Checks(unittest.TestCase):
    def test_experiment_index(self):
        self.assertEqual(set(EXPERIMENTS), set(replay.SECTIONS))
        for folder in EXPERIMENTS.values():
            self.assertTrue((folder / "README.md").is_file(), folder)
            self.assertTrue((folder.parent / "README.md").is_file(), folder.parent)
        guides = [ROOT / group / "README.md" for group in ("library", "compressors", "examples", "tools")]
        for page in [ROOT / "README.md", *guides, *AE.rglob("*.md")]:
            for link in re.findall(r"\]\(([^)]+)\)", page.read_text()):
                if "://" in link:
                    continue
                name, _, anchor = link.partition("#")
                target = page.parent / name if name else page
                self.assertTrue(target.exists(), (page, link))
                if anchor:
                    headings = re.findall(r"^#+ (.+)$", target.read_text(), re.M)
                    self.assertIn(anchor, [text.lower().replace(" ", "-") for text in headings], page)

    def test_launcher(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "review"
            command = [sys.executable, "-B", str(AE / "run.py"), "all", "--replay", "--output", str(out)]
            proc = subprocess.run(command, cwd=tmp, capture_output=True, text=True)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(len(list(out.rglob("summary.csv"))), 9)
            for code in EXPERIMENTS:
                with out.joinpath(*code.split("."), "summary.csv").open() as stream:
                    rows = list(csv.DictReader(stream))
                self.assertTrue(rows)
                for row in rows:
                    self.assertEqual((row["experiment"], row["status"]), (code, "PASS"))
                    self.assertIn(row["method"], {"Inventory", "Replay"})
            # Repeating a command must not overwrite a completed run.
            self.assertNotEqual(subprocess.run(command, cwd=tmp, capture_output=True).returncode, 0)

    def test_route_previews(self):
        total = 0
        for run in replay.rows("routing_repeats"):
            for name in run["exports"].split(";"):
                row = route.settings(name, run["target"])
                build, reopen = route.commands(row, Path("top.v"), Path("out"), run["repeat"])
                self.assertEqual(build[-12:], ["design", "top.v", "4.0", "out/route", run["top"],
                                 run["part"], "clock", "reset", run["timing"], run["repeat"],
                                 run["strategy"], run["flatten"]])
                self.assertEqual(reopen[-3:], ["out/route/design_4.0ns_post_route.dcp", "out/audit", "design"])
                for call in (build, reopen):
                    self.assertTrue(Path(call[call.index("-source")+1]).is_file())
                total += 1
        self.assertEqual(total, 2 * 279 * 3)
        with self.assertRaises(ValueError):
            route.check_version("Vivado v2023.2 SW Build 4029153", "v80")
        with self.assertRaises(ValueError):
            route.check_version("Vivado v2025.2 SW Build 40291530", "v80")

    def test_experiment_paths(self):
        extra = SUPPORT/"experiments"
        combined = remoz.sources(extra)
        self.assertEqual(combined, remoz.sources(Path(os.path.relpath(extra))))
        self.assertEqual(set(combined) - set(remoz.sources()), set(extra.rglob("*.scala")))
        self.assertFalse(any(path.is_relative_to(SUPPORT) for path in remoz.sources()))

    def test_standalone_catalog(self):
        self.assertEqual(recommend.INDEX.read_bytes(), catalog.render().encode())

    def test_targets(self):
        # The export list follows the profile index, then the module index.
        ids = [f"{r['codec']}:{r['datatype']}:{d}" for r in table("compressors/profiles.csv")
               for d in ("encoder", "decoder")]
        ids.extend("module:" + r["module"] for r in table("library/modules.csv"))
        self.assertEqual(len(set(ids)), 279)
        self.assertEqual([r["id"] for r in table("tools/emitters.csv")], ids)

    def test_sources_and_suites(self):
        def declared(row, field, qualified=None):
            source = (ROOT / row["source"]).read_text()
            pattern = r"(?m)^\s*(?:(?:final|abstract|sealed|private|case) )*class\s+"
            name = row[field].split(".")[-1]
            self.assertRegex(source, pattern + re.escape(name) + r"\b", row["source"])
            if qualified:
                package = re.search(r"(?m)^package ([\w.]+)", source)[1]
                self.assertEqual(row[qualified], package + "." + name)

        categories = defaultdict(set)
        for r in table("library/modules.csv"):
            declared(r, "module", "scala_class")
            for suite in r["test_suites"].split(";"):
                categories[suite].add(r["category"])
        tests = table("library/tests.csv")
        self.assertEqual(len(categories), 129)
        self.assertEqual(set(categories), {r["suite"] for r in tests})
        self.assertEqual(len(tests), 427)
        self.assertEqual(len({(r["suite"], r["test"]) for r in tests}), len(tests))
        for r in tests:
            declared(r, "suite", "suite")
            self.assertEqual(r["category"], ";".join(sorted(categories[r["suite"]])))
            self.assertIn(r["run_mode"], {"grouped", "isolated"})
            self.assertIn(r["inputs"], {"built-in", "HPEZ trace"})
        for r in table("compressors/tops.csv"):
            declared(r, "top")

    def test_census_profiles(self):
        profiles = replay.profiles()
        self.assertEqual({r["profile"] for r in profiles}, {"representative", "typed"})
        primary = [r for r in profiles if r["profile"] == "representative"]
        self.assertEqual(len(primary), 19)
        self.assertEqual({r["codec"] for r in primary}, {r["codec"] for r in profiles})
        expected = {f"{r['codec']}:{r['datatype']}:{direction}" for r in primary
                    for direction in ("encoder", "decoder")}
        self.assertEqual(set(reuse.targets()), expected)

    def test_incomplete_experiments(self):
        for parse in (measure.divider_cycles, measure.prefetch_cycles, lambda s: measure.alp_cycles(s, True)):
            with self.assertRaisesRegex(ValueError, "missing or unexpected"):
                parse("All tests passed.")
        with self.assertRaisesRegex(ValueError, "duplicate"):
            measure.index([{"key": "a"}] * 2, ["key"], [("a",)])

    def test_routing_tables(self):
        replay.routing({r["module"]: r["category"] for r in table("library/modules.csv")},
                       table("compressors/profiles.csv"))
        all_ids = {r["codec"]+":"+r["datatype"] for r in table("compressors/profiles.csv")}
        for dev in replay.PARTS:
            pairs = recommend.costs(dev)
            self.assertEqual(set(pairs),all_ids)
            self.assertTrue(all(math.isfinite(v) and v>=0 for r in pairs.values() for v in r.values()))

    def test_no_unqualified_pairs(self):
        enc, dec = [r for r in replay.rows("compressor_routes")
                    if r["codec"] == "alp" and r["target"] == "u280"]
        for override in ({"status": "REVIEW"}, {"target": "v80"}, {"period_ns": "5.0"},
                         {"setup_ns": "-0.01"}, {"hold_ns": "-0.01"}):
            self.assertEqual(catalog.pair_costs([enc, dict(dec, **override)], "u280"), {})
        self.assertEqual(catalog.pair_costs([enc], "u280"), {})
        with self.assertRaisesRegex(ValueError, "duplicate direction"):
            catalog.pair_costs([enc, dec, enc], "u280")

    def test_integer_reference_models(self):
        rng = random.Random(19)
        for bits in (8,16,32):
            sample = rng.randbytes(129*(bits//8))
            for signed in (False,True):
                for codec in sorted(recommend.ADAPTERS):
                    if signed and codec=="qsm":
                        continue
                    with self.subTest(bits=bits,signed=signed,codec=codec):
                        self.assertGreater(recommend.size(codec,sample,bits,signed),0)

    def test_peh_restart_at_frame_boundary(self):
        # Check both sides of the 64-value restart interval, including a one-word frame.
        for n in (1, 63, 64, 65):
            for bits in (8, 16, 32):
                raw = (1 << (bits - 1)).to_bytes(bits // 8, "little") * n
                for signed in (False, True):
                    with self.subTest(n=n, bits=bits, signed=signed):
                        self.assertGreater(recommend.size("peh", raw, bits, signed), 0)

    def test_control_rankings(self):
        # Rebuild the two 64-word inputs and compare the order within the
        # five adapters shipped by the standalone selector.
        scenarios = set()
        for row in replay.rows("selection_controls"):
            self.assertEqual(row["top_k"], "10")
            self.assertEqual(row["max_absolute_error"], {"bounded": "1", "exact": ""}[row["fidelity"]])
            if not row["objective"]:
                self.assertTrue(row["constraint"])
                self.assertFalse(row["portable_order"] or row["order"])
                continue
            self.assertFalse(row["constraint"])
            dtype, device = row["datatype"], row["target"]
            objective, mode = row["objective"], row["fidelity"]
            self.assertIn(objective, {"area", "ratio"})
            key = (dtype, device, objective, mode, row["pattern"])
            self.assertNotIn(key, scenarios)
            scenarios.add(key)
            bits = int(dtype[4:])
            sign = 1 << (bits - 1)
            edges = (0, 2*sign-1, 1, 2*sign-2, sign, sign-1)
            words = [(17 if i % 11 == 0 else 0) if row["pattern"] == "sparse"
                     else edges[i % len(edges)] for i in range(64)]
            data = b"".join(v.to_bytes(bits//8, "little") for v in words)
            candidates = []
            for profile, cost in recommend.costs(device).items():
                codec, dt = profile.split(":")
                if dt != dtype or codec not in recommend.ADAPTERS:
                    continue
                if mode == "exact" and codec in {"qsm", "peh"}:
                    continue
                size = recommend.size(codec, data, bits, dtype.startswith("sint"))
                score = (size, cost["luts"]) if objective == "ratio" else (cost["luts"], size)
                candidates.append((*score, profile))
            expected = row["portable_order"].split(";")
            with self.subTest(request=key):
                self.assertTrue(expected)
                self.assertEqual([p for _, _, p in sorted(candidates)], expected)
        self.assertEqual(len(scenarios), 120)

    def test_infeasible(self):
        proc = subprocess.run([sys.executable,"-B",str(ROOT/"tools/recommend.py"),
                               "uint16","--max-luts","0"], capture_output=True,text=True)
        self.assertEqual(proc.returncode,2)
        self.assertIn("No eligible pair",proc.stdout)

    def test_invalid_bounds(self):
        for text in ("0","-1","NaN","1e-1000"):
            with self.assertRaises(ValueError):
                select_precision(text)

    def test_selection_guard(self):
        data = bytes(4098*4)
        spec = dict(selection=dict(policy="value_independent_centered_contiguous",
                                   sample_count=4096,start_sample=1),
                    view_sha256=hashlib.sha256(data[4:-4]).hexdigest())
        self.assertEqual(len(select(data,spec)),16384)
        spec["selection"]["start_sample"] = 0
        with self.assertRaises(ValueError):
            select(data,spec)
        with self.assertRaises(ValueError):
            checked(b"bad",3,hashlib.sha256(b"abc").hexdigest())

    def test_duplicate_rows(self):
        with self.assertRaisesRegex(ValueError,"duplicate keys"):
            replay.keyed("szp","view")


if __name__=="__main__":
    unittest.main(verbosity=2)
