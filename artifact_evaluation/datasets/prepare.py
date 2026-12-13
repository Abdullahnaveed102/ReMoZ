"""Verify user-supplied public benchmark archives and select the paper's FP32 frames.

No downloads, tar extraction to disk or detector-data access. With no output
argument, only validate the fields. Raw samples always stay outside the release.
"""
import argparse
import hashlib
import json
import math
from pathlib import Path
import tarfile

HERE = Path(__file__).resolve().parent


def checked(payload, size, sha):
    if len(payload) != size or hashlib.sha256(payload).hexdigest() != sha:
        raise ValueError("Length or SHA-256 mismatch")
    return payload


def select(raw, info):
    window = info["selection"]
    start = window["start_sample"]
    n = window["sample_count"]
    if (window["policy"] != "value_independent_centered_contiguous" or n != 4096
            or start != (len(raw)//4 - n)//2 or start < 0):
        raise ValueError("Expected the bounded center slice")
    return checked(raw[start*4:(start+n)*4], n*4, info["view_sha256"])


def verify(folder):
    data = {}
    for src in json.loads((HERE / "fields.json").read_text()):
        path = folder / src["source_url"].split("/")[-1]
        if src["dtype"] != "binary32le" or path.stat().st_size != src["source_bytes"]:
            raise ValueError(f"Unexpected type or archive size: {path}")
        checked(path.read_bytes(), src["source_bytes"], src["source_sha256"])
        with tarfile.open(path, "r:gz") as archive:
            for field in src["fields"]:
                size = 4 * math.prod(src["shape"])
                candidates = [m for m in archive if Path(m.name).name == field["member"]]
                if len(candidates) != 1 or not candidates[0].isfile() or candidates[0].size != size:
                    raise ValueError("Missing, ambiguous or malformed field: "+field["member"])
                with archive.extractfile(candidates[0]) as stream:
                    field_data = checked(stream.read(size+1),field["field_bytes"],field["field_sha256"])
                name = field["name"]
                if Path(name).name != name or name in data:
                    raise ValueError("Invalid view ID")
                data[name] = select(field_data, field)
                print("Verified", name, src["dtype"], src["shape"], field["selection"]["start_sample"])
    if len(data) != 8:
        raise ValueError("Expected eight public fields")
    return data


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("archives", type=Path)
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    frames = verify(args.archives)
    if args.output:
        if args.output.resolve().is_relative_to(HERE.parents[1]):
            parser.error("Choose a private directory outside the release")
        args.output.mkdir(mode=0o700, parents=True, exist_ok=False)
        for key, frame in frames.items():
            with (args.output/(key+".dat")).open("xb") as output:
                output.write(frame)
