#!/usr/bin/env python3
"""Compares two runs of bench.LoadTest that wrote their answers to a folder each.

    python3 bench/compare.py /tmp/before /tmp/after

Exits with 1 when an answer is not the same: a faster report has to say what the slower one said.
"""
import filecmp
import pathlib
import sys

before, after = map(pathlib.Path, sys.argv[1:3])


def results(folder):
    lines = (folder / "results.txt").read_text().splitlines()[1:]
    # req/s, p50, p99, MB for each request, KB of the answer, status, path
    return {fields[6]: fields for fields in map(str.split, lines)}


old, new = results(before), results(after)
print(f"{'p50 ms':>16} {'MB/request':>18}")
for path, was in old.items():
    now = new.get(path)
    if now:
        print(f"{was[1]:>7} ->{now[1]:>6} {was[3]:>9} ->{now[3]:>6}  {path}")

names = sorted(file.name for file in before.iterdir() if file.name != "results.txt")
_, different, missing = filecmp.cmpfiles(before, after, names, shallow=False)
for name in different:
    print(f"Another answer: {name}")
for name in missing:
    print(f"Only in one run: {name}")
if different or missing:
    sys.exit(1)
print(f"All {len(names)} answers are the same")
