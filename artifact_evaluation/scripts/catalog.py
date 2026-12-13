"""ReMoZ | Build the standalone selector index from the archived tables.

Pair encoder and decoder costs by target and configuration. Attach the
representative module types for each direction, not a connection order.
"""
from collections import defaultdict
import csv
import json
from pathlib import Path

AE = Path(__file__).resolve().parents[1]
COSTS = ("luts", "ffs", "bram_tiles", "dsps", "uram")


def rows(path):
    with path.open() as stream:
        return list(csv.DictReader(stream))


def costs(device):
    """Sum separately implemented directions. Never infer an absent direction."""
    files = AE / "results"
    groups = defaultdict(list)
    for r in rows(files/"representative_routes.csv"):
        if r["device"] == device and r["qualified_at_observed_epoch"] == "True":
            groups[r["profile_id"]].append(r)
    result = {}
    for profile, pair in groups.items():
        if len(pair) == 2 and {r["direction"] for r in pair} == {"compress", "decompress"}:
            result[profile] = {k: sum(float(r[k]) for r in pair) for k in COSTS}
    qualified = {r["codec_id"]+":"+r["datatype"] for r in rows(files/"typed_routes.csv")
                 if r["functional"] == r[device+"_pair"] == "PASS"}
    for r in rows(files/"typed_costs.csv"):
        key = r["profile_id"]
        if r["target"] == device and key in qualified:
            if key in result:
                raise ValueError("Duplicate pair: "+key)
            result[key] = {k:float(r[k]) for k in COSTS}
    return result


def render():
    modules = defaultdict(lambda: defaultdict(set))
    for r in rows(AE/"results/reuse.csv"):
        modules[r["codec_id"]][r["direction"]].add(r["source_type"])
    names = {k: {d: sorted(v) for d,v in sorted(groups.items())} for k,groups in sorted(modules.items())}
    pairs = {dev: dict(sorted(costs(dev).items())) for dev in ("u280", "v80", "zcu104")}
    return json.dumps(dict(costs=pairs, modules=names), indent=2, allow_nan=False)+"\n"


if __name__ == "__main__":
    print(render(), end="")
