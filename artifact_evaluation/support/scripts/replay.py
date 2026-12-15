"""ReMoZ | Recalculate paper summaries from retained observations, without an FPGA.

Read the archived tables and source inventories. Print results by paper
section without invoking a simulator, implementation tool or FPGA.
"""
from collections import Counter, defaultdict
import csv
from fractions import Fraction
import math
from statistics import mean, stdev

from layout import ROOT, reference

PARTS = {"u280": "xcu280-fsvh2892-2L-e", "v80": "xcv80-lsva4737-2MHP-e-S",
         "zcu104": "xczu7ev-ffvc1156-2-e"}
VIVADO = {"u280": ("2023.2", "4029153"), "zcu104": ("2023.2", "4029153"),
          "v80": ("2025.2", "6299465")}
ROUTE_FIELDS = ("target", "status", "period_ns", "setup_ns", "hold_ns", "luts", "ffs",
                "bram_tiles", "uram", "dsps", "timing", "strategy", "flatten", "top",
                "part", "vivado", "zstd")


def require(condition, context):
    if not condition:
        raise ValueError("Evidence mismatch: "+context)


def rows(name):
    with reference(name).open() as stream:
        return list(csv.DictReader(stream))


def keyed(name, *keys):
    records = rows(name)
    result = {tuple(r[k] for k in keys):r for r in records}
    require(len(records)==len(result), name+" duplicate keys")
    return result


def modules():
    with (ROOT/"library/modules.csv").open() as stream:
        modules = list(csv.DictReader(stream))
    ids = {r["module"] for r in modules}
    categories = Counter(r["category"] for r in modules)
    require(len(ids)==len(modules)==149 and len(categories)==8, "Table 1")
    return modules


def profiles():
    with (ROOT/"compressors/profiles.csv").open() as stream:
        configs = list(csv.DictReader(stream))
    families = {r["codec"] for r in configs}
    require(len(families)==19 and len({(r["codec"],r["datatype"]) for r in configs})==len(configs)==65, "Table 2")
    return configs


def inventory():
    data = modules()
    with (ROOT/"library/tests.csv").open() as stream:
        portable = [r for r in csv.DictReader(stream) if r["inputs"] == "built-in"]
    require(len(portable) == 424, "portable module test inventory")
    return [("Public module types", 149, len(data)), ("Categories", 8, len({r["category"] for r in data})),
            ("Portable tests listed", 424, len(portable))]


def construction():
    data = profiles()
    return [("Codec families", 19, len({r["codec"] for r in data})),
            ("Configurations listed", 65, len(data))]


def reuse():
    ids = {r["module"] for r in modules()}
    families = {r["codec"] for r in profiles()}
    users = defaultdict(set)
    for r in rows("reuse"):
        users[r["source_type"]].add(r["codec_id"])
    shared = sum(len(v)>1 for v in users.values())
    require(set(users)<=ids and set.union(*users.values())==families and len(users)==120 and shared==48, "reuse")
    return [("Types used", 120, len(users)), ("Types shared in Fig. 3", 48, shared)]


def interfaces():
    graphs = keyed("graphs", "case")
    edges = sum(int(r["edges"]) for r in graphs.values())
    require(len(graphs) == 15 and edges == 35, "Table 3")
    return [("Composition graphs", 15, len(graphs)), ("Direct connections", 35, edges)]


def routing(categories, configs, *, verbose=True):
    modules = keyed("module_routes", "module", "target")
    codecs = keyed("compressor_routes", "codec", "datatype", "direction", "target")
    require(set(modules) == {(m, d) for m in categories for d in PARTS}, "module routes")
    require(all(r["category"] == categories[m] for (m, _), r in modules.items()), "module categories")
    require(set(codecs) == {(r["codec"], r["datatype"], side, d) for r in configs
                            for side in ("encoder", "decoder") for d in PARTS}, "codec routes")
    summaries = {("module:" + m, d): r for (m, d), r in modules.items()}
    summaries.update({(f"{c}:{dt}:{side}", d): r for (c, dt, side, d), r in codecs.items()})
    with (ROOT / "tools/emitters.csv").open() as stream:
        tops = {r["id"]: r["top"] for r in csv.DictReader(stream)}

    pending = summaries.copy()
    runs = keyed("routing_repeats", "target", "exports", "repeat")
    groups = {(d, names) for d, names, _ in runs}
    require(len(groups) == 753 and len(runs) == 1506, "physical route count")
    for d, names in sorted(groups):
        require((d, names, "1") in runs and (d, names, "2") in runs, "repeat numbers: " + names)
        a, b = (runs[d, names, n] for n in ("1", "2"))
        require(dict(a, repeat="2") == b, "route repeat: " + names)
        require(a["part"] == PARTS[d] and a["status"] == "PASS" and a["period_ns"] == "4.0"
                and a["clocks"] == "1" and a["timing"] in {"internal", "interface"}, names)
        require(a["vivado"] == VIVADO[d][0] and a["flatten"] in {"rebuilt", "none", "full"}
                and a["strategy"] in {"closure", "closure_netdelay", "explore", "boh_place2", "default"},
                "Vivado configuration: " + names)
        require(all(a[k] == "0" for k in ("drc_errors", "drc_critical", "setup_failed",
                "hold_failed", "unconstrained_internal_endpoints")), "route checks: " + names)
        if a["timing"] == "interface":
            require(a["pulse_ns"] == a["pulse_failed"] == "NA", "interface pulse: " + names)
        else:
            require(a["pulse_failed"] == "0" and float(a["pulse_ns"]) >= 0, "pulse: " + names)
        for k in ("setup_ns", "hold_ns", "luts", "ffs", "bram_tiles", "uram", "dsps"):
            value = float(a[k])
            require(math.isfinite(value) and value >= 0, names + " " + k)
        for name in names.split(";"):
            summary = pending.pop((name, d), None)
            require(summary and tops[name] == a["top"] and all(summary[k] == a[k]
                    for k in ROUTE_FIELDS), "route summary: " + name)
    require(not pending, "missing route repeats")
    alternatives(runs)
    for d in PARTS:
        require(sum(dev == d for dev, _ in groups) == 251, d + " physical routes")
        if verbose:
            print(f"   {d}: 149 modules, 65 encoder/decoder pairs at 250 MHz; 251 routes matched across two runs")
    return summaries


def alternatives(runs):
    settings = keyed("routing_alternatives", "target", "exports", "repeat", "strategy", "flatten")
    selected, missed = set(), set()
    for (d, names, rep, _, _), row in settings.items():
        key = d, names, rep
        reference = runs[key]
        if row["selected"] == "yes":
            require(row == dict(reference, selected="yes"), "selected setting: " + names)
            selected.add(key)
        else:
            require(row["selected"] == "no" and row["status"] == "REVIEW" and
                    float(row["setup_ns"]) < 0 and int(row["setup_failed"]) > 0 and
                    all(row[k] == reference[k] for k in ("part", "period_ns", "top", "timing",
                        "vivado", "zstd")), "alternate setting: " + names)
            missed.add(key)
    require(len(settings) == 18 and selected == missed and len(selected) == 8,
            "alternate placement coverage")


def scheduling():
    schedule = keyed("alp_schedule","direction","variant","workload","stalls")
    for direction in ("encoder","decoder"):
        group = [schedule[direction,v,"natural-rd","false"] for v in ("modular","streamed","fused")]
        serial,stream,fused = [int(r["cycles"]) for r in group]
        require(len({r["encoded_bytes"] for r in group})==1 and serial-stream==8192 and stream-fused==4, direction)
    print("6.3: ALP-RD both directions: 8,192 cycles saved, four behind fusion")
    data = defaultdict(dict)
    for r in rows("alp_board"):
        key = tuple(r[k] for k in ("direction","workload","timing_scope","variant"))
        idx = int(r["invocation_repetition"])
        require(idx not in data[key], "duplicate ALP invocation")
        data[key][idx] = float(r["host_original_MBps"])
    require(len(data)==48 and all(set(v)=={1,2,3} for v in data.values()),"ALP timing groups")
    gaps = []
    area = keyed("alp_resources","direction","variant")
    for direction in ("compress","decompress"):
        for workload in ("cesm","hurricane"):
            groups = [list(data[direction,workload,"resident",v].values()) for v in ("modular","streamed","fused")]
            delta = abs(1-mean(groups[1])/mean(groups[2]))*100
            gaps.append(delta)
            require(delta<=1.1,"ALP resident gap")
            print("  ",direction,workload,"MB/s (serial, streamed, fused):",
                  ", ".join(f"{mean(g):.2f} ± {stdev(g):.2f}" for g in groups),f"gap {delta:.3f}%")
        cost = [float(area[direction,v]["kernel_luts"]) for v in ("streamed","fused")]
        print("  ",direction,"streamed linked LUT change:",f"{100*(cost[0]/cost[1]-1):+.2f}%")
    spm = keyed("spm", "mode")
    require(set(spm) == {("resident",), ("pcie_inclusive",)}, "SPM measurements")
    for r in spm.values():
        print("   SPM", r["mode"], "fused rate change:",
              f"{100*(float(r['fused_host_GBps'])/float(r['standard_host_GBps'])-1):+.2f}%")
    return [("ALP-RD cycles saved per direction", 8192, serial-stream),
            ("ALP-RD cycles behind fusion", 4, stream-fused),
            ("Max U280 resident gap (%)", "<= 1.1", round(max(gaps), 4))]


def implementation():
    tables = routing({r["module"]: r["category"] for r in modules()}, profiles())
    n = sum(name.startswith("module:") for name, _ in tables)
    counts = [("Module routes", 447, n), ("Codec-direction routes", 390, len(tables) - n),
              ("Implementation repeats", 1506, len(rows("routing_repeats")))]
    fifo, = rows("fifo")
    mul = {r["physical_case"]:int(r["continuous_finite_batch_cycles"]) for r in rows("multiply")}
    fifo_gain = int(fifo["baseline_batch_cycles"])/int(fifo["candidate_batch_cycles"])
    mul_gain = mul["binary32_mul_rne_iterative"]/mul["binary32_mul_rne"]
    require((round(fifo_gain,2),round(mul_gain,2))==(1.49,30.52),"implementation alternatives")
    print(f"6.4: FIFO {fifo_gain:.2f}x and multiplier {mul_gain:.2f}x batch speedup")
    return counts + [("FIFO batch speedup", 1.49, round(fifo_gain, 2)),
                     ("Multiplier batch speedup", 30.52, round(mul_gain, 2))]


def shared():
    gains = [float(r["pipelined_multiply_host_logical_GBps_mean"])/float(r["iterative_host_logical_GBps_mean"])
             for r in rows("alp_arithmetic") if r["timing_boundary"]=="resident"]
    board = keyed("divider_board","codec","workload","mode","architecture")
    for c in ("qsm1","zxi1"):
        before, after = [float(board[c,"xpcs_control1","resident",a]["host_GBps_mean"])
                         for a in ("qpc1_fixed","qpc1_early")]
        gains.append(after/before)
    require(sorted(round(g,2) for g in gains)==[1.34,2.02,2.07,2.38],"arithmetic")
    print("6.5: resident arithmetic speedups:",", ".join(f"{g:.2f}x" for g in gains))
    for r in rows("divider_cycles"):
        require(r["output_parity"]=="byte-exact" and r["qpc1_early_cycles"]==r["qpc3_early_cycles"],"divider")
    for w in ("xpcs_control1","low_activity_control1","high_dynamic_control1","high_dynamic_control7"):
        rates = [1000*float(board["qsm1",w,mode,a]["host_GBps_mean"])
                 for mode in ("resident","pcie_inclusive") for a in ("qpc1_early","qpc3_early")]
        print("   QSM",w,"MB/s:",*(f"{x:.2f}" for x in rates))
    lz = keyed("prefetch","codec","stalls")
    metrics = [("Minimum resident speedup", 1.34, round(min(gains), 2)),
               ("Maximum resident speedup", 2.38, round(max(gains), 2))]
    for c,expected in (("lz4",8.28),("snappy",4.57)):
        r = lz[c,"false"]
        pct = 100*(1-int(r["prefetch_cycles"])/int(r["baseline_cycles"]))
        require(int(r["frames"])==24 and round(pct,2)==expected, c)
        metrics.append((c + " inverse cycle reduction (%)", expected, round(pct, 2)))
        print("  ",c,"inverse cycle reduction:",f"{pct:.2f}%")
    return metrics


def numerical():
    bol = rows("bol1")
    require(len(bol)==4 and all(r["exact_bound_pass"]=="true" and
            int(r["numeric_blocks"])+int(r["raw_blocks"])==int(r["total_blocks"])==448 for r in bol),"BOL1 bounds")
    require(sum(int(r["numeric_blocks"]) for r in bol)==1764,"BOL1 numeric blocks")
    print("6.6: BOL1 numerical blocks: 1,764/1,792")
    frames = keyed("bol1_frames", "view_id", "error_bound_decimal")
    require(len(frames) == 28, "BOL1 cases")
    metrics = [("Numerical blocks", 1764, sum(int(r["numeric_blocks"]) for r in bol))]
    for r, expected in zip(bol, (1.884, 2.382, 3.123, 4.550), strict=True):
        tol = r["configured_bound_label"]
        group = [v for (_, e), v in frames.items() if e == tol]
        require(len(group) == 7 and sum(int(v["compressed_bytes"]) for v in group) == int(r["encoded_bytes"])
                and sum(int(v["numeric_block_count"]) for v in group) == int(r["numeric_blocks"]), "BOL1 frames")
        ratio = int(r["source_bytes"])/int(r["encoded_bytes"])
        require(round(ratio, 3) == expected, "BOL1 ratio")
        metrics.append(("BOL1 ratio " + tol, expected, round(ratio, 3)))
        costs = [int(r[k+"_total_cycles"])/int(r["sample_count"]) for k in ("encoder","inverse")]
        print(f"   {r['configured_bound_label']} {ratio:.3f}x {costs[0]:.2f}/{costs[1]:.2f} cycles/value")
    data = keyed("szp","tolerance","view")
    require(len(data)==24,"SZp cases")
    for tol,expected in (("1e-4",1.779),("1e-3",2.223),("1e-2",2.709)):
        group = [r for (t,_),r in data.items() if t==tol]
        require(len(group)==8,"SZp views")
        for r in group:
            p = Fraction(2)**int(r["precision_exponent"])
            require(Fraction(r["max_error"])<=p<=Fraction(tol)<2*p and
                    r["status"]=="ACCEPTED" and r["parity"]=="PASS","SZp parity or bound")
        ratio = sum(int(r["source_bytes"]) for r in group)/sum(int(r["compressed_bytes"]) for r in group)
        require(round(ratio,3)==expected, "SZp ratio")
        metrics.append(("SZp ratio " + tol, expected, round(ratio, 3)))
        print(f"   SZp {tol}: {ratio:.3f}x")
    for direction in ("encoder","decoder"):
        for mode in ("resident","pcie_inclusive"):
            rates = [float(r["MBps"]) for r in rows("szp_board") if r["direction"]==direction and
                     r["mode"]==mode and int(r["repetitions"])==3]
            require(len(rates)==8,"SZp board repetitions")
            print(f"   SZp {direction} {mode}: {min(rates):.2f}–{max(rates):.2f} MB/s")
    return metrics


def guidance():
    counts = keyed("selection_totals","request","winner")
    require(sum(int(r["wins"]) for r in counts.values())==64 and
            int(counts["exact_ratio","boh:uint16"]["wins"])==20 and
            int(counts["bounded_e1_ratio","qsm:uint16"]["wins"])==28,"sample selection")
    controls = rows("selection_controls")
    require(len(controls)==132 and all(r["status"]=="PASS" for r in controls)
            and sum(not r["order"] for r in controls)==12,"guidance controls")
    print("6.7: 64 archived decisions; 132 controls, 12 without recommendations")
    return [("XPCS decisions", 64, sum(int(r["wins"]) for r in counts.values())),
            ("Control records", 132, len(controls))]


SECTIONS = {
    "C1.E1": inventory, "C1.E2": interfaces, "C1.E3": reuse,
    "C2.E1": construction, "C2.E2": numerical, "C2.E3": guidance,
    "C3.E1": scheduling, "C3.E2": implementation, "C3.E3": shared,
}


if __name__ == "__main__":
    print("Archive reanalysis only. No new hardware measurements.")
    for code, section in SECTIONS.items():
        for label, expected, observed in section():
            print(f"{code} {label}: {observed}")
