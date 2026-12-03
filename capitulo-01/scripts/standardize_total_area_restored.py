#!/usr/bin/env python3
"""Standardize total restored area (m2) into area-size classes."""

from __future__ import annotations

import argparse
import re
from pathlib import Path

import pandas as pd

SOURCE_COL = "total area restored (m2)"
STD_COL = "total_area_restored_std"
STATUS_COL = "status_final"

CLASSES = [
    "Very small restored area (<1 ha)",
    "Small restored area (1-10 ha)",
    "Medium restored area (10-100 ha)",
    "Large restored area (100-1,000 ha)",
    "Very large restored area (>1,000 ha)",
]


def normalize_text(value: object) -> str:
    if pd.isna(value):
        return ""
    s = str(value).strip()
    s = s.replace("²", "2").replace("–", "-").replace("—", "-")
    return re.sub(r"\s+", " ", s)


def parse_number(token: str) -> float:
    token = token.strip()
    if "," in token and "." in token:
        return float(token.replace(",", ""))
    if "," in token:
        parts = token.split(",")
        if all(len(p) == 3 for p in parts[1:]):
            return float(token.replace(",", ""))
        return float(token.replace(",", "."))
    if "." in token:
        parts = token.split(".")
        if len(parts) > 2 or (len(parts) == 2 and len(parts[1]) == 3 and len(parts[0]) > 1):
            return float(token.replace(".", ""))
    return float(token)


def area_class_m2(value_m2: float) -> str:
    ha = value_m2 / 10_000.0
    if ha < 1:
        return CLASSES[0]
    if ha <= 10:
        return CLASSES[1]
    if ha <= 100:
        return CLASSES[2]
    if ha <= 1000:
        return CLASSES[3]
    return CLASSES[4]


def class_range(values_m2: list[float]) -> str:
    vals = [v for v in values_m2 if v > 0]
    if not vals:
        return "Not reported"
    lo = area_class_m2(min(vals))
    hi = area_class_m2(max(vals))
    if lo == hi:
        return lo
    return f"{lo} to {hi}"


def numbers_near_unit(text: str, unit_pattern: str, factor: float) -> list[float]:
    out: list[float] = []
    pat = re.compile(rf"(\d+(?:[.,]\d+)*(?:\.\d+)?)\s*(?:to|-|a|e|and)?\s*(\d+(?:[.,]\d+)*(?:\.\d+)?)?\s*{unit_pattern}", re.IGNORECASE)
    for m in pat.finditer(text):
        out.append(parse_number(m.group(1)) * factor)
        if m.group(2):
            out.append(parse_number(m.group(2)) * factor)
    return out


def extract_area_values(segment: str) -> list[float]:
    txt = normalize_text(segment).lower()

    values: list[float] = []
    for m in re.finditer(r"(\d+(?:[.,]\d+)?)\s*million ha", txt):
        values.append(parse_number(m.group(1)) * 1_000_000 * 10_000.0)
    txt = re.sub(r"\d+(?:[.,]\d+)?\s*million ha", " ", txt)

    values.extend(numbers_near_unit(txt, r"(?:ha|hectares?)\b", 10_000.0))
    values.extend(numbers_near_unit(txt, r"(?:km2|km²|km\^2|square kilometers?)\b", 1_000_000.0))
    values.extend(numbers_near_unit(txt, r"(?:m2|m²|m\^2)\b", 1.0))

    # If no explicit unit exists, the source column is in m2.
    if not values and re.search(r"\d", txt):
        nums = [parse_number(x) for x in re.findall(r"\d+(?:[.,]\d+)*(?:\.\d+)?", txt)]
        values.extend(nums)

    return values


def categorize_segment(segment: str) -> str:
    txt = normalize_text(segment).lower()
    if not txt or txt in {"no", "na", "n/a", "none"}:
        return "Not reported"

    if "several hectares" in txt:
        return "Small restored area (1-10 ha)"
    if "sub-1km" in txt or "sub-1 km" in txt:
        return "Very small restored area (<1 ha) to Medium restored area (10-100 ha)"
    if "secondary fragments surrounding" in txt:
        return "Not reported"
    if "landscapes in the buffer zones" in txt:
        return "Not reported"

    return class_range(extract_area_values(txt))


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
    return "; ".join(mapped) if mapped else "Not reported"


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
    print(f"Not reported: {(table[STD_COL] == 'Not reported').sum()}")
    print(f"Wrote {args.output}")
    print(f"Wrote {args.table}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
