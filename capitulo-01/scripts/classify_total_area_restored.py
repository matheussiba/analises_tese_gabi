#!/usr/bin/env python3
"""Classify ``total_area_restored_m2_std`` into ``total_area_restored_classes``.

Each cell is split by ``;`` into segments. Within a segment, all controlled
class tokens are detected; if the segment contains a `` to `` connector the
detected tokens are interpreted as the endpoints of a range and **all classes
in between are added cumulatively**. ``Not reported`` (or an empty cell) maps
to ``Not reported``. Classes are emitted in the canonical size sequence.

Output: ``data/outputs/total-area-restored-classes.xlsx`` with three columns
(``id``, ``total_area_restored_m2_std``, ``total_area_restored_classes``)
for ``status_final == "yes"`` rows, sorted by ``id``.
"""

from __future__ import annotations

import argparse
import re
from pathlib import Path

import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_CSV = ROOT / "data" / "extraction-rs-gabi-clean.csv"
DEFAULT_OUT = ROOT / "data" / "outputs" / "total-area-restored-classes.xlsx"

STD_COL = "total_area_restored_m2_std"
ID_COL = "id"
STATUS_COL = "status_final"
OUT_COL = "total_area_restored_classes"

NOT_REPORTED = "Not reported"

# Canonical size sequence
SEQUENCE: list[str] = [
    "Very small restored area",
    "Small restored area",
    "Medium restored area",
    "Large restored area",
    "Very large restored area",
]

# Keyword detectors. Lookbehinds prevent ``Small`` / ``Large`` from matching
# inside ``Very small`` / ``Very large``.
KEYWORDS: list[tuple[re.Pattern[str], int]] = [
    (re.compile(r"\bvery\s+large\s+restored\s+area\b", re.I), 4),
    (re.compile(r"(?<!very\s)\blarge\s+restored\s+area\b", re.I), 3),
    (re.compile(r"\bmedium\s+restored\s+area\b", re.I), 2),
    (re.compile(r"\bvery\s+small\s+restored\s+area\b", re.I), 0),
    (re.compile(r"(?<!very\s)\bsmall\s+restored\s+area\b", re.I), 1),
]


def classify(value: object) -> str:
    if pd.isna(value):
        return NOT_REPORTED
    text = str(value).strip()
    if not text:
        return NOT_REPORTED

    if text.lower() == "not reported":
        return NOT_REPORTED

    found: set[int] = set()
    for segment in re.split(r"\s*;\s*", text):
        if not segment.strip():
            continue
        matches: list[int] = []
        for regex, idx in KEYWORDS:
            if regex.search(segment):
                matches.append(idx)
        if not matches:
            continue
        if re.search(r"\bto\b", segment, re.I):
            lo, hi = min(matches), max(matches)
            for k in range(lo, hi + 1):
                found.add(k)
        else:
            for k in matches:
                found.add(k)

    if not found:
        return NOT_REPORTED

    return "; ".join(SEQUENCE[i] for i in sorted(found))


def id_sort_key(value: str):
    s = str(value).strip()
    m = re.match(r"^([A-Za-z]*)(\d+)$", s)
    if not m:
        return (s, 0)
    prefix, number = m.groups()
    return (prefix.lower(), int(number))


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--csv", default=str(DEFAULT_CSV))
    parser.add_argument("--out", default=str(DEFAULT_OUT))
    args = parser.parse_args()

    csv_path = Path(args.csv)
    out_path = Path(args.out)
    out_path.parent.mkdir(parents=True, exist_ok=True)

    df = pd.read_csv(csv_path, dtype=str).fillna("")
    df = df[df[STATUS_COL].str.strip().str.lower().eq("yes")].copy()

    df[OUT_COL] = df[STD_COL].apply(classify)

    df = df.sort_values(by=ID_COL, key=lambda s: s.map(id_sort_key)).reset_index(drop=True)

    out = df[[ID_COL, STD_COL, OUT_COL]]
    out.to_excel(out_path, index=False)
    print(f"Wrote {len(out)} rows to {out_path}")

    blanks = (out[OUT_COL].str.strip() == "").sum()
    print(f"Blank classifications: {blanks}")

    counts = (
        out[OUT_COL]
        .str.split(";")
        .explode()
        .str.strip()
        .replace("", pd.NA)
        .dropna()
        .value_counts()
    )
    print("\nClass counts (counting each row once per class):")
    print(counts.to_string())


if __name__ == "__main__":
    main()
