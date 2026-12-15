"""ReMoZ | Build the standalone selector index from the archived tables.

Pair encoder and decoder costs by target and configuration. Attach the
representative module types for each direction, not a connection order.
"""
from collections import defaultdict
import csv
import json
from layout import reference

COSTS = ("luts", "ffs", "bram_tiles", "dsps", "uram")


def rows(path):
    with path.open() as stream:
        return list(csv.DictReader(stream))


def pair_costs(routes, device):
    """Only count a pair if both directions meet 250 MHz on the same target."""
    groups = defaultdict(dict)
    for r in routes:
        if r["target"] != device:
            continue
        key = r["codec"] + ":" + r["datatype"]
        side = r["direction"]
        if side not in {"encoder", "decoder"} or side in groups[key]:
            raise ValueError(f"Invalid or duplicate direction: {key}:{side}")
        groups[key][side] = r
    result = {}
    for key, pair in groups.items():
        if len(pair) == 2 and all(r["status"] == "PASS" and float(r["period_ns"]) == 4
                                  and float(r["setup_ns"]) >= 0 and float(r["hold_ns"]) >= 0
                                  for r in pair.values()):
            result[key] = {k: sum(float(r[k]) for r in pair.values()) for k in COSTS}
    return result


def costs(device):
    return pair_costs(rows(reference("compressor_routes")), device)


def render():
    modules = defaultdict(lambda: defaultdict(set))
    for r in rows(reference("reuse")):
        modules[r["codec_id"]][r["direction"]].add(r["source_type"])
    names = {k: {d: sorted(v) for d,v in sorted(groups.items())} for k,groups in sorted(modules.items())}
    pairs = {dev: dict(sorted(costs(dev).items())) for dev in ("u280", "v80", "zcu104")}
    return json.dumps(dict(costs=pairs, modules=names), indent=2, allow_nan=False)+"\n"


if __name__ == "__main__":
    print(render(), end="")
