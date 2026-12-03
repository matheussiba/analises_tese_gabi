#!/usr/bin/env python3
"""Standardize previous land use descriptions into English categories."""

from __future__ import annotations

import argparse
import re
from pathlib import Path

import pandas as pd

SOURCE_COL = "previous land use"
STD_COL = "previous_land_use_std"
STATUS_COL = "status_final"


def normalize_text(text: object) -> str:
    if pd.isna(text):
        return ""
    s = str(text).strip()
    s = s.replace("’", "'").replace("–", "-").replace("—", "-")
    return re.sub(r"\s+", " ", s)


def has_any(text: str, patterns: list[str]) -> bool:
    return any(re.search(p, text, flags=re.IGNORECASE) for p in patterns)


def categorize_segment(segment: str) -> str:
    raw = normalize_text(segment)
    txt = raw.lower()
    if not txt:
        return ""

    # Very specific use types first.
    if has_any(txt, [r"\bmining\b", r"\bmine\b", r"\bquarry\b", r"minera"]):
        return "Mining/quarry"

    if has_any(txt, [r"sandbar", r"sand dune", r"landslide", r"hurricane", r"natural fire"]):
        return "Natural disturbance"

    if has_any(txt, [r"untouched", r"primary forest before", r"old-growth"]):
        return "Undisturbed/primary forest"

    if has_any(txt, [r"artificial gaps?", r"removing all trees", r"experimental gap"]):
        return "Experimental forest gap/clearing"

    if has_any(txt, [r"slash[- ]?and[- ]?burn", r"cutting and burning", r"cut and burned"]):
        if has_any(txt, [r"pasture", r"cattle", r"graz"]):
            return "Slash-and-burn agriculture and pasture"
        return "Slash-and-burn agriculture"

    if has_any(txt, [r"shifting cultivation", r"migratory group"]):
        if has_any(txt, [r"logging"]):
            return "Logging/wood extraction and shifting cultivation"
        return "Shifting cultivation"

    if has_any(txt, [r"\bfire\b", r"\bfires\b", r"wildfire", r"burned forest", r"burning regime", r"cleared and burned"]):
        if has_any(txt, [r"pasture", r"cattle", r"graz"]):
            return "Pasture/grazing and fire disturbance"
        if has_any(txt, [r"agricultur", r"crop", r"cultivat", r"maize", r"corn"]):
            return "Agriculture and fire disturbance"
        if has_any(txt, [r"logging", r"timber", r"fuelwood"]):
            return "Logging/wood extraction and fire disturbance"
        return "Fire/burned area"

    if has_any(txt, [r"abandoned pasture", r"former pasture", r"pastagem abandonada"]):
        return "Abandoned pasture"

    if has_any(txt, [r"pasture", r"cattle", r"goat", r"livestock", r"graz", r"ranching"]):
        if has_any(txt, [r"agricultur", r"crop", r"cultivat", r"corn", r"maize", r"coffee", r"tea", r"sugarcane", r"banana", r"plantation", r"farms?"]):
            return "Agriculture and pasture"
        if has_any(txt, [r"degraded", r"grassland", r"urochloa", r"brachiaria", r"panicum"]):
            return "Degraded pasture/grassland"
        return "Pasture/grazing"

    if has_any(txt, [r"selective logging", r"logging", r"logged", r"timber harvesting", r"fuelwood", r"clearcut harvesting", r"clear-cut logging"]):
        return "Logging/wood extraction"

    if has_any(txt, [r"clear[- ]?cut", r"clearance", r"cleared forest", r"complete clearance", r"total vegetation suppression", r"deforestation", r"felled lands", r"cleared rainforest"]):
        if has_any(txt, [r"plantation", r"pinus", r"eucalyptus", r"rubber"]):
            return "Tree plantation/clear-cut"
        return "Clear-cut/deforestation"

    if has_any(txt, [r"eucalyptus harvest", r"pinus", r"rubber plantation", r"tree plantation"]):
        return "Tree plantation"

    if has_any(txt, [r"monoculture", r"commercial", r"intensive", r"large-scale", r"soybean", r"sugarcane", r"tea", r"coffee", r"banana", r"cardamom", r"cotton"]):
        return "Intensive agriculture"

    if has_any(txt, [r"subsistence", r"small farms?", r"smallholdings?", r"low-intensity", r"traditional", r"family"]):
        if has_any(txt, [r"pasture", r"cattle"]):
            return "Smallholder agriculture and pasture"
        return "Smallholder/subsistence agriculture"

    if has_any(txt, [r"agricultur", r"cultivat", r"crop", r"maize", r"corn", r"cassava", r"rice", r"beans", r"farmland", r"farmed"]):
        return "Agriculture (unspecified)"

    if has_any(txt, [r"degraded", r"marginal land", r"grassland", r"weed", r"elephant grass"]):
        return "Degraded land/grassland"

    if has_any(txt, [r"multiple historic", r"mosaic", r"different histories", r"human occupation", r"anthropogenic pressure", r"land-use change"]):
        return "Mixed/unspecified land use"

    return "Review"


def standardize_cell(value: object) -> str:
    raw = normalize_text(value)
    if not raw:
        return ""
    # Semicolon marks separate areas/sites; standardize each segment independently.
    segments = [s.strip() for s in raw.split(";")]
    mapped: list[str] = []
    for seg in segments:
        cat = categorize_segment(seg)
        if cat and cat not in mapped:
            mapped.append(cat)
    return "; ".join(mapped)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--audit", type=Path, required=True)
    parser.add_argument("--skiprows", type=int, default=0)
    args = parser.parse_args()

    df = pd.read_csv(args.input, skiprows=args.skiprows, dtype=str, encoding="utf-8").fillna("")
    for col in (STATUS_COL, SOURCE_COL):
        if col not in df.columns:
            raise SystemExit(f"Missing column: {col}")

    mask = df[STATUS_COL].str.lower().str.strip() == "yes"
    df.loc[mask, STD_COL] = df.loc[mask, SOURCE_COL].map(standardize_cell)
    df.loc[~mask, STD_COL] = ""

    audit = (
        df.loc[mask, ["id", SOURCE_COL, STD_COL]]
        .drop_duplicates()
        .sort_values([STD_COL, "id"], na_position="last")
    )
    args.audit.parent.mkdir(parents=True, exist_ok=True)
    audit.to_csv(args.audit, index=False, encoding="utf-8")

    review = audit[audit[STD_COL].str.contains("Review", na=False)]
    print(f"Rows status_final=yes: {int(mask.sum())}")
    print(f"Standardized: {(df.loc[mask, STD_COL].str.strip() != '').sum()}/{int(mask.sum())}")
    print(f"Review rows: {len(review)}")
    if len(review):
        print(review[["id", SOURCE_COL, STD_COL]].to_string(index=False, max_colwidth=160))

    args.output.parent.mkdir(parents=True, exist_ok=True)
    df.to_csv(args.output, index=False, encoding="utf-8")
    print(f"Wrote {args.output}")
    print(f"Wrote {args.audit}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
