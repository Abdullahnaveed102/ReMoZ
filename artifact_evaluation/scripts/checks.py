"""ReMoZ | Offline consistency and rejection tests for the portable artifact."""
import csv
import hashlib
import math
import os
from pathlib import Path
import random
import subprocess
import sys
import unittest

import catalog
import replay

sys.path.insert(0, str(replay.HERE))
sys.path.insert(0, str(replay.HERE/"references"))
from datasets.prepare import checked, select

ROOT = replay.HERE.parent
sys.path.insert(0, str(ROOT/"tools"))
import recommend
import remoz
from szp_precision import select_precision


def table(name):
    with (ROOT/name).open() as f:
        return list(csv.DictReader(f))


class Checks(unittest.TestCase):
    def test_experiment_paths(self):
        extra = replay.HERE/"experiments"
        combined = remoz.sources(extra)
        self.assertEqual(combined, remoz.sources(Path(os.path.relpath(extra))))
        self.assertEqual(set(combined) - set(remoz.sources()), set(extra.rglob("*.scala")))
        self.assertFalse(any(path.is_relative_to(replay.HERE) for path in remoz.sources()))

    def test_standalone_catalog(self):
        self.assertEqual(recommend.INDEX.read_bytes(), catalog.render().encode())

    def test_targets(self):
        ids = {"module:"+r["module"] for r in table("library/modules.csv")}
        ids.update(f"{r['codec']}:{r['datatype']}:{d}" for r in table("compressors/profiles.csv")
                   for d in ("encoder","decoder"))
        rows = table("tools/emitters.csv")
        self.assertEqual(279,len(rows))
        self.assertEqual(ids,{r["id"] for r in rows})

    def test_sources_and_suites(self):
        suites = {r["suite"] for r in table("library/tests.csv")}
        self.assertEqual(len(suites),129)
        for r in table("library/modules.csv"):
            self.assertTrue((ROOT/r["source"]).is_file())
            self.assertTrue(set(r["suites"].split(";")) <= suites)
        for r in table("compressors/tops.csv"):
            self.assertTrue((ROOT/r["source"]).is_file())

    def test_no_unqualified_pairs(self):
        all_ids = {r["codec"]+":"+r["datatype"] for r in table("compressors/profiles.csv")}
        for dev,excluded in [("u280",{"boh:sint32"}),("v80",set()),("zcu104",{"boh:uint16"})]:
            pairs = recommend.costs(dev)
            self.assertEqual(set(pairs),all_ids-excluded)
            self.assertTrue(all(math.isfinite(v) and v>=0 for r in pairs.values() for v in r.values()))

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
