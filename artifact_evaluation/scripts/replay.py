"""ReMoZ | Recalculate paper summaries from retained observations, without an FPGA.

Read the archived tables and source inventories. Print results by paper
section without invoking a simulator, implementation tool or FPGA.
"""
from collections import Counter, defaultdict
import csv
from fractions import Fraction
import json
from pathlib import Path
from statistics import mean, stdev

HERE = Path(__file__).resolve().parents[1]


def require(condition, context):
    if not condition:
        raise ValueError("Evidence mismatch: "+context)


def rows(name):
    with (HERE/"results"/(name+".csv")).open() as stream:
        return list(csv.DictReader(stream))


def keyed(name, *keys):
    records = rows(name)
    result = {tuple(r[k] for k in keys):r for r in records}
    require(len(records)==len(result), name+" duplicate keys")
    return result


def inventory():
    with (HERE.parent/"library/modules.csv").open() as stream:
        modules = list(csv.DictReader(stream))
    ids = {r["module"] for r in modules}
    categories = Counter(r["category"] for r in modules)
    require(len(ids)==len(modules)==149 and len(categories)==8, "Table 1")
    with (HERE.parent/"compressors/profiles.csv").open() as stream:
        configs = list(csv.DictReader(stream))
    families = {r["codec"] for r in configs}
    require(len(families)==19 and len({(r["codec"],r["datatype"]) for r in configs})==len(configs)==65, "Table 2")
    users = defaultdict(set)
    for r in rows("reuse"):
        users[r["source_type"]].add(r["codec_id"])
    shared = sum(len(v)>1 for v in users.values())
    require(set(users)<=ids and set.union(*users.values())==families and len(users)==120 and shared==48, "reuse")
    graphs = rows("graphs")
    require(len(graphs)==15 and sum(int(r["edges"]) for r in graphs)==35, "Table 3")
    print("6.1–2:",len(ids),"modules;", len(configs),"profiles;",len(families),"families;",
          len(users),"used;", shared,"shared; 35 direct edges in 15 scopes")
    devices = ("u280","v80","zcu104")
    observed = keyed("module_routes","module","target")
    require(set(observed)=={(name,dev) for name in ids for dev in devices},"module routes")
    for k,r in observed.items():
        hold = r["hold"]
        exempt = hold=="not-applicable-interface-path" and r["timing"]=="interface"
        require(r["status"]=="PASS" and float(r["setup"])>=0 and (exempt or float(hold)>=0),str(k))
    for dev in devices:
        reps = [r for r in rows("representative_routes") if r["device"]==dev]
        typed = rows("typed_routes")
        require(len(reps)==38 and len(typed)==46,dev+" coverage")
        misses = [r["profile_id"]+"/"+r["direction"] for r in reps if r["qualified_at_observed_epoch"]!="True"]
        missing = [r["codec_id"]+":"+r["datatype"] for r in typed if r[dev+"_pair"]!="PASS"]
        print("  ", dev, "149 module records pass; representative direction exceptions:",misses,
              "typed pair exceptions:",missing)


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
    area = keyed("alp_resources","direction","variant")
    for direction in ("compress","decompress"):
        for workload in ("cesm","hurricane"):
            groups = [list(data[direction,workload,"resident",v].values()) for v in ("modular","streamed","fused")]
            delta = abs(1-mean(groups[1])/mean(groups[2]))*100
            require(delta<=1.1,"ALP resident gap")
            print("  ",direction,workload,"MB/s (serial, streamed, fused):",
                  ", ".join(f"{mean(g):.2f} ± {stdev(g):.2f}" for g in groups),f"gap {delta:.3f}%")
        cost = [float(area[direction,v]["kernel_luts"]) for v in ("streamed","fused")]
        print("  ",direction,"streamed linked LUT change:",f"{100*(cost[0]/cost[1]-1):+.2f}%")
    for r in rows("spm"):
        print("   SPM", r["mode"], "fused rate change:",
              f"{100*(float(r['fused_host_GBps'])/float(r['standard_host_GBps'])-1):+.2f}%")


def shared():
    fifo, = rows("fifo")
    mul = {r["physical_case"]:int(r["continuous_finite_batch_cycles"]) for r in rows("multiply")}
    fifo_gain = int(fifo["baseline_batch_cycles"])/int(fifo["candidate_batch_cycles"])
    mul_gain = mul["binary32_mul_rne_iterative"]/mul["binary32_mul_rne"]
    require((round(fifo_gain,2),round(mul_gain,2))==(1.49,30.52),"implementation alternatives")
    print(f"6.4: FIFO {fifo_gain:.2f}x and multiplier {mul_gain:.2f}x batch speedup")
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
    for c,expected in (("lz4",8.28),("snappy",4.57)):
        r = lz[c,"false"]
        pct = 100*(1-int(r["prefetch_cycles"])/int(r["baseline_cycles"]))
        require(int(r["frames"])==24 and round(pct,2)==expected, c)
        print("  ",c,"inverse cycle reduction:",f"{pct:.2f}%")


def numerical():
    bol = rows("bol1")
    require(len(bol)==4 and all(r["exact_bound_pass"]=="true" and
            int(r["numeric_blocks"])+int(r["raw_blocks"])==int(r["total_blocks"])==448 for r in bol),"BOL1 bounds")
    require(sum(int(r["numeric_blocks"]) for r in bol)==1764,"BOL1 numeric blocks")
    print("6.6: BOL1 numerical blocks: 1,764/1,792")
    for r in bol:
        ratio = int(r["source_bytes"])/int(r["encoded_bytes"])
        costs = [int(r[k+"_total_cycles"])/int(r["sample_count"]) for k in ("encoder","inverse")]
        print(f"   {r['configured_bound_label']} {ratio:.3f}x {costs[0]:.2f}/{costs[1]:.2f} cycles/value")
    data = keyed("szp","tolerance","view")
    require(len(data)==24,"SZp cases")
    for tol,expected in (("1e-4",1.779),("1e-3",2.223),("1e-2",2.709)):
        group = [r for (t,_),r in data.items() if t==tol]
        require(len(group)==8,"SZp views")
        for r in group:
            p = Fraction(2)**int(r["p"])
            require(Fraction(r["max_error"])<=p<=Fraction(tol)<2*p and
                    r["status"]=="ACCEPTED" and r["parity"]=="PASS","SZp parity or bound")
        ratio = sum(int(r["source_bytes"]) for r in group)/sum(int(r["compressed_bytes"]) for r in group)
        require(round(ratio,3)==expected, "SZp ratio")
        print(f"   SZp {tol}: {ratio:.3f}x")
    for direction in ("encoder","decoder"):
        for mode in ("resident","pcie_inclusive"):
            rates = [float(r["MBps"]) for r in rows("szp_board") if r["direction"]==direction and
                     r["mode"]==mode and int(r["repetitions"])==3]
            require(len(rates)==8,"SZp board repetitions")
            print(f"   SZp {direction} {mode}: {min(rates):.2f}–{max(rates):.2f} MB/s")


def guidance():
    counts = keyed("selection_totals","request","winner")
    require(sum(int(r["wins"]) for r in counts.values())==64 and
            int(counts["exact_ratio","boh:uint16"]["wins"])==20 and
            int(counts["bounded_e1_ratio","qsm:uint16"]["wins"])==28,"sample selection")
    controls = rows("selection_controls")
    require(len(controls)==132 and all(r["status"]=="PASS" for r in controls)
            and sum(not r["order"] for r in controls)==12,"guidance controls")
    print("6.7: 64 archived decisions; 132 controls, 12 without recommendations")


if __name__ == "__main__":
    print("Archive reanalysis only. No new hardware measurements.")
    for section in (inventory, scheduling, shared, numerical, guidance):
        section()
