#!/usr/bin/env python3
"""Classify ``years_of_degradation_std`` into ``years_of_degradation_classes``.

Each cell is split by ``;`` into segments. Within a segment, all controlled
class tokens are detected; if the segment contains a `` to `` connector the
detected tokens are interpreted as the endpoints of a range and **all classes
in between are added cumulatively**. ``No degradation reported`` (or an empty
cell) maps to ``Not reported``. Classes are output ordered by the temporal
sequence.

Output: ``data/outputs/years-of-degradation-classes.xlsx`` with three columns
(``id``, ``years_of_degradation_std``, ``years_of_degradation_classes``)
for ``status_final == "yes"`` rows, sorted by ``id``.
"""

from __future__ import annotations

import argparse
import re
from pathlib import Path

import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_CSV = ROOT / "data" / "extraction-rs-gabi-clean.csv"
DEFAULT_OUT = ROOT / "data" / "outputs" / "years-of-degradation-classes.xlsx"

STD_COL = "years_of_degradation_std"
ID_COL = "id"
STATUS_COL = "status_final"
OUT_COL = "years_of_degradation_classes"

NOT_REPORTED = "Not reported"

# Temporal sequence (canonical order)
SEQUENCE: list[str] = [
    "No degradation",
    "Very short-term degradation",
    "Short-term degradation",
    "Medium-term degradation",
    "Moderate-term degradation",
    "Long-term degradation",
    "Very long-term degradation",
    "Century-scale degradation",
]

# Keyword detectors. The negative lookbehinds keep ``Short-term`` and
# ``Long-term`` from matching inside ``Very short-term`` / ``Very long-term``.
KEYWORDS: list[tuple[re.Pattern[str], int]] = [
    (re.compile(r"\bcentury[-\s]scale\b", re.I), 7),
    (re.compile(r"\bvery\s+long[-\s]term\b", re.I), 6),
    (re.compile(r"(?<!very\s)\blong[-\s]term\b", re.I), 5),
    (re.compile(r"\bmoderate[-\s]term\b", re.I), 4),
    (re.compile(r"\bmedium[-\s]term\b", re.I), 3),
    (re.compile(r"\bvery\s+short[-\s]term\b", re.I), 1),
    (re.compile(r"(?<!very\s)\bshort[-\s]term\b", re.I), 2),
    (re.compile(r"\bno\s+degradation\b", re.I), 0),
]


def classify(value: object) -> str:
    if pd.isna(value):
        return NOT_REPORTED
    text = str(value).strip()
    if not text:
        return NOT_REPORTED

    lower = text.lower()
    if lower == "not reported" or "no degradation reported" in lower:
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
