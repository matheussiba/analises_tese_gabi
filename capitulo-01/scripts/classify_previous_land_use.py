#!/usr/bin/env python3
"""Classify ``previous_land_use_std`` into ``previous_land_use_classes``.

The classifier scans each cell with a controlled list of keyword/regex rules.
Every rule that matches contributes its target class to the output (in the
order they were declared, deduplicated). Multi-value cells separated by
``;``, ``and`` or ``/`` work naturally because each keyword is matched
independently against the full cell text.

Output: ``data/outputs/previous-land-use-classes.xlsx`` with three columns
(``id``, ``previous_land_use_std``, ``previous_land_use_classes``) for the
``status_final == "yes"`` rows, sorted by id.
"""

from __future__ import annotations

import argparse
import re
from pathlib import Path

import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_CSV = ROOT / "data" / "extraction-rs-gabi-clean.csv"
DEFAULT_OUT = ROOT / "data" / "outputs" / "previous-land-use-classes.xlsx"

STD_COL = "previous_land_use_std"
ID_COL = "id"
STATUS_COL = "status_final"
OUT_COL = "previous_land_use_classes"

# Rule order = display order in the output. Each rule is (regex, class_label).
# A class label may be triggered by multiple regexes; deduplication is done
# at the row level while preserving first-seen order.
RULES: list[tuple[str, str]] = [
    # Slash-and-burn must be checked before generic "agriculture" so that
    # "Slash-and-burn agriculture" yields BOTH Slash-and-burn and Agriculture
    # via separate keyword matches (it does, see "agriculture" rule below).
    (r"\bslash[-\s]?and[-\s]?burn\b", "Slash-and-burn"),
    (r"\bshifting\s+cultivation\b", "Shifting cultivation"),
    # Agriculture-family
    (r"\bintensive\s+agriculture\b", "Agriculture"),
    (r"\bsmallholder\b", "Agriculture"),
    (r"\bsubsistence\b", "Agriculture"),
    (r"\bagriculture\b", "Agriculture"),
    (r"\bagricultural\b", "Agriculture"),
    # Pasture/grazing-family
    (r"\bpasture\b", "Pasture / grazing"),
    (r"\bgrazing\b", "Pasture / grazing"),
    (r"\bdegraded\s+land\b", "Pasture / grazing"),
    (r"\bdegraded\s+grassland\b", "Pasture / grazing"),
    (r"\bgrassland\b", "Pasture / grazing"),
    # Logging / wood extraction
    (r"\blogging\b", "Logging / wood extraction"),
    (r"\bwood\s+extraction\b", "Logging / wood extraction"),
    # Deforestation / clear-cut
    (r"\bclear[-\s]?cut(?:ting)?\b", "Deforestation / clear-cut"),
    (r"\bdeforestation\b", "Deforestation / clear-cut"),
    # Fire disturbance
    (r"\bfire(?:s)?\b", "Fire disturbance"),
    (r"\bburn(?:ed|ing|t)?\s+area\b", "Fire disturbance"),
    (r"\bburned\b", "Fire disturbance"),
    # Mining / quarry
    (r"\bmining\b", "Mining / quarry"),
    (r"\bquarry\b", "Mining / quarry"),
    # Tree plantation
    (r"\btree\s+plantation\b", "Tree plantation"),
    (r"\bplantation\b", "Tree plantation"),
    # Natural disturbance / experimental forest gap
    (r"\bnatural\s+disturbance\b", "Natural disturbance"),
    (r"\bforest\s+gap\b", "Natural disturbance"),
    (r"\bexperimental\b", "Natural disturbance"),
    # Primary / undisturbed forest
    (r"\bundisturbed\b", "Primary/undisturbed forest"),
    (r"\bprimary\s+forest\b", "Primary/undisturbed forest"),
    # Mixed/unspecified land use - only when "mixed" appears as a free token
    # (e.g. "Mixed/unspecified land use"). Do not match "(unspecified)" alone.
    (r"\bmixed\b", "Mixed/unspecified land use"),
]

COMPILED = [(re.compile(pat, flags=re.IGNORECASE), cls) for pat, cls in RULES]


def classify(value: object) -> str:
    if pd.isna(value):
        return ""
    text = str(value).strip()
    if not text:
        return ""
    matches: list[tuple[int, str]] = []
    for regex, cls in COMPILED:
        for m in regex.finditer(text):
            matches.append((m.start(), cls))
    matches.sort(key=lambda x: x[0])
    seen: list[str] = []
    for _, cls in matches:
        if cls not in seen:
            seen.append(cls)
    return "; ".join(seen)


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
    class_counts = (
        out[OUT_COL]
        .str.split(";")
        .explode()
        .str.strip()
        .replace("", pd.NA)
        .dropna()
        .value_counts()
    )
    print("\nClass counts (counting each row once per class):")
    print(class_counts.to_string())


if __name__ == "__main__":
    main()
