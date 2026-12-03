#!/usr/bin/env python3
"""Standardize years of degradation into duration classes."""

from __future__ import annotations

import argparse
import re
from pathlib import Path

import pandas as pd

SOURCE_COL = "years of degradation"
STD_COL = "years_of_degradation_std"
STATUS_COL = "status_final"

CLASS_ORDER = [
    "No degradation (0 yr)",
    "Very short-term degradation (1-2 yr)",
    "Short-term degradation (3-5 yr)",
    "Medium-term degradation (6-10 yr)",
    "Moderate-term degradation (11-20 yr)",
    "Long-term degradation (21-50 yr)",
    "Very long-term degradation (51-100 yr)",
    "Century-scale degradation (>100 yr)",
]


def normalize_text(text: object) -> str:
    if pd.isna(text):
        return ""
    s = str(text).strip()
    s = s.replace(",", ".").replace("–", "-").replace("—", "-")
    return re.sub(r"\s+", " ", s)


def class_for_value(value: float) -> str:
    if value <= 0:
        return CLASS_ORDER[0]
    if value <= 2:
        return CLASS_ORDER[1]
    if value <= 5:
        return CLASS_ORDER[2]
    if value <= 10:
        return CLASS_ORDER[3]
    if value <= 20:
        return CLASS_ORDER[4]
    if value <= 50:
        return CLASS_ORDER[5]
    if value <= 100:
        return CLASS_ORDER[6]
    return CLASS_ORDER[7]


def class_range(values: list[float], force_century: bool = False) -> str:
    if force_century:
        return "Century-scale degradation (>100 yr)"
    vals = [v for v in values if v >= 0]
    if not vals:
        return ""
    lo = class_for_value(min(vals))
    hi = class_for_value(max(vals))
    if lo == hi:
        return lo
    return f"{lo} to {hi}"


def extract_numbers(text: str) -> list[float]:
    return [float(x) for x in re.findall(r"\d+(?:\.\d+)?", text)]


def categorize_segment(segment: str) -> str:
    txt = normalize_text(segment).lower()
    if not txt:
        return ""

    if txt in {"no", "na", "n/a", "none"}:
        return "No degradation reported"

    if re.search(r"\bzero\b", txt):
        return "No degradation (0 yr)"

    if re.search(r"centur|200 years|mais de 200", txt):
        return "Century-scale degradation (>100 yr)"

    if re.search(r"beginning of the 20th|early 1900|since early 1900|pouco depois de 1900", txt):
        return "Century-scale degradation (>100 yr)"

    if re.search(r"several decades|d[eé]cadas|decades|longa degrada", txt):
        return "Long-term degradation (21-50 yr)"

    if re.search(r"severe decades|pre-1980|long history", txt):
        return "Long-term degradation (21-50 yr)"

    if re.search(r"high severity point mechanical disturbance|abrupt 100%|isolated disturbance", txt):
        nums = extract_numbers(txt)
        return class_range(nums or [0])

    nums = extract_numbers(txt)
    if not nums:
        return "Review"

    # Expressions like ">=20" and "> 20" should start at the threshold.
    if re.search(r">=\s*20|>\s*20", txt):
        nums.append(50)
    if re.search(r"<\s*1", txt):
        nums.append(0)
    if re.search(r"<\s*15", txt):
        nums.append(0)

    return class_range(nums)


def standardize_cell(value: object) -> str:
    raw = normalize_text(value)
    if not raw:
        return "Not reported"
    segments = [s.strip() for s in raw.split(";")]
    mapped: list[str] = []
    for segment in segments:
        category = categorize_segment(segment)
        if category and category not in mapped:
            mapped.append(category)
    return "; ".join(mapped) if mapped else "Review"


def sort_key(value: object) -> tuple[int, int | str]:
    s = str(value)
    if re.fullmatch(r"\d+", s):
        return (0, int(s))
    m = re.fullmatch(r"a(\d+)", s, flags=re.IGNORECASE)
    if m:
        return (1, int(m.group(1)))
    return (2, s)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--table", type=Path, required=True)
    parser.add_argument("--skiprows", type=int, default=0)
    args = parser.parse_args()

    df = pd.read_csv(args.input, skiprows=args.skiprows, dtype=str, encoding="utf-8").fillna("")
    for col in ("id", STATUS_COL, SOURCE_COL):
        if col not in df.columns:
            raise SystemExit(f"Missing column: {col}")

    mask = df[STATUS_COL].str.lower().str.strip() == "yes"
    df.loc[mask, STD_COL] = df.loc[mask, SOURCE_COL].map(standardize_cell)
    df.loc[~mask, STD_COL] = ""

    table = df.loc[mask, ["id", STD_COL]].copy()
    table["_sort"] = table["id"].map(sort_key)
    table = table.sort_values("_sort").drop(columns="_sort")

    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.table.parent.mkdir(parents=True, exist_ok=True)
    df.to_csv(args.output, index=False, encoding="utf-8")
    table.to_csv(args.table, index=False, encoding="utf-8")

    print(f"Rows status_final=yes: {len(table)}")
    print(f"Review rows: {(table[STD_COL] == 'Review').sum()}")
    print(f"Wrote {args.output}")
    print(f"Wrote {args.table}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
