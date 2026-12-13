"""ReMoZ | Re-encode and decode the public FP32 views locally, in memory.

Compare complete software outputs with retained hashes. This run needs no
vendor tools; it does not measure cycles, timing or board throughput.
"""
import argparse
from collections import Counter
from fractions import Fraction
import hashlib
from pathlib import Path
import struct
import sys

import replay
sys.path.insert(0, str(replay.HERE))
from datasets.prepare import verify

sys.path.insert(0, str(replay.HERE/"references"))
import binary32_odd_lattice_frame_format as bol
from binary32_odd_lattice_block_format import BlockMode
import szp_fp32_profile as szp
from szp_precision import select_precision


def digest(data):
    return hashlib.sha256(data).hexdigest()


def check_szp(frames):
    records = replay.keyed("szp","view","tolerance")
    replay.require(set(records)=={(view,e) for view in frames for e in ("1e-4","1e-3","1e-2")},
                   "SZp public view matrix")
    for (view,tol), row in records.items():
        source = struct.unpack("<4096f", frames[view])
        policy = select_precision(tol)
        p = policy["precision_value"]
        encoded = szp.compress(source, p)
        restored = szp.decompress(encoded, len(source))
        maximum = max(abs(Fraction(a)-Fraction(b)) for a,b in zip(source,restored,strict=True))
        replay.require(digest(encoded)==row["encoded_sha256"]
                       and len(encoded)==int(row["compressed_bytes"])
                       and digest(struct.pack("<4096f", *restored))==row["reconstructed_sha256"]
                       and maximum==Fraction(row["max_error"])<=p<=Fraction(tol)
                       and policy["precision_exponent"]==int(row["p"]), view+" at "+tol)
    print("SZp: 24/24 software round trips, matching bytes, words and exact errors.", flush=True)


def check_bol1(frames):
    records = replay.keyed("bol1_frames","view_id","error_bound_decimal")
    bounds = {r["configured_bound_label"]:r for r in replay.rows("bol1")}
    views = {name for name in frames if name.startswith(("exaalt_","cesm_"))}
    replay.require(len(views)==7 and len(bounds)==4 and
                   set(records)=={(view,e) for view in views for e in bounds},"BOL1 public view matrix")
    totals = Counter()
    for (view,tol),row in records.items():
        raw = frames[view]
        source = struct.unpack("<4096I", raw)
        word = int(row["error_bound_bits_hex"],16)
        replay.require(digest(raw)==row["source_sha256"] and
                       struct.pack("<f",float(tol))==struct.pack("<I",word), view+" bound")
        encoded = bol.encode_frame(source,64,word)
        decoded = bol.decode_frame(encoded.payload)
        bol.validate_bounded_reconstruction(source,decoded.reconstructed_words,word)
        packed = struct.pack("<4096I", *decoded.reconstructed_words)
        modes = Counter(x.mode for x in encoded.blocks)
        replay.require(digest(encoded.payload)==row["observed_encoded_sha256"] and
                       digest(packed)==row["observed_reconstructed_sha256"] and
                       len(encoded.payload)==int(row["compressed_bytes"]) and
                       modes[BlockMode.RAW]==int(row["raw_block_count"]) and
                       modes[BlockMode.NUMERIC_LATTICE]==int(row["numeric_block_count"]),
                       view+" at "+tol)
        totals[tol] += len(encoded.payload)
    replay.require(all(totals[e]==int(r["encoded_bytes"]) for e,r in bounds.items()), "Table 6 bytes")
    print("BOL1: 28/28 software round trips, matching RTL byte/word hashes and block choices.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("archives", type=Path)
    frames = verify(parser.parse_args().archives)
    check_szp(frames)
    check_bol1(frames)
