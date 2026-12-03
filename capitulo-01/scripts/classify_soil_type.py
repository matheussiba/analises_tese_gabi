#!/usr/bin/env python3
"""Classify ``soil_type_std`` into ``soil_type_classes``.

The classifier scans each cell with a controlled list of keyword/regex rules,
emitting all matching functional/ecological soil categories. Multi-value cells
(separated by ``and``, ``;``, ``,``, ``/`` or phrases like ``with``) are
handled naturally because every keyword is matched independently.

Ordering of the output classes follows the *functional priority* implied by
the user-provided examples (taxonomic groups first, textural groups next,
fertility/functional descriptors after, ``Mixed soils`` always before
``Other/unspecified``). Within the same rank the order in which categories
first appear in the original text is preserved.

Output: ``data/outputs/soil-type-classes.xlsx`` with three columns
(``id``, ``soil_type_std``, ``soil_type_classes``) for ``status_final = yes``
rows, sorted by ``id``.
"""

from __future__ import annotations

import argparse
import re
from pathlib import Path

import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_CSV = ROOT / "data" / "extraction-rs-gabi-clean.csv"
DEFAULT_OUT = ROOT / "data" / "outputs" / "soil-type-classes.xlsx"

STD_COL = "soil_type_std"
ID_COL = "id"
STATUS_COL = "status_final"
OUT_COL = "soil_type_classes"

# Class names ----------------------------------------------------------------
C_HIGH    = "Highly weathered tropical soils"
C_YOUNG   = "Young/moderately developed soils"
C_HYDRO   = "Hydromorphic/wet soils"
C_SANDY   = "Sandy soils"
C_CLAY    = "Clay-rich soils"
C_VOLCAN  = "Volcanic soils"
C_CALC    = "Calcareous/limestone soils"
C_SHALLOW = "Shallow/rocky soils"
C_ALLUV   = "Alluvial soils"
C_LATER   = "Lateritic soils"
C_LOWFER  = "Low fertility / acidic soils"
C_MIXED   = "Mixed soils"
C_OTHER   = "Other/unspecified"
C_NOREP   = "Not reported"

# Class ordering rank (taxonomic groups < textural < functional < mixed < other)
CLASS_RANK: dict[str, int] = {
    C_HIGH: 1, C_YOUNG: 1, C_HYDRO: 1, C_VOLCAN: 1,
    C_CALC: 1, C_SHALLOW: 1, C_ALLUV: 1,
    C_SANDY: 2, C_CLAY: 2, C_LATER: 2,
    C_LOWFER: 3,
    C_MIXED: 4,
    C_OTHER: 5,
    C_NOREP: 6,
}

# Keyword rules: (regex, class_label) -----------------------------------------
RULES: list[tuple[str, str]] = [
    # ----- Highly weathered tropical soils -----
    (r"\bferralsols?\b|\bferralic\b|\bxanthic\s+ferralsol", C_HIGH),
    (r"\boxisols?\b", C_HIGH),
    (r"\blatos+ols?\b|\blatossolos?\b|\blatossolo\b", C_HIGH),
    (r"\bacrisols?\b", C_HIGH),
    (r"\blixisols?\b", C_HIGH),
    (r"\bultisols?\b|\bultissolos?\b|\bultissolo\b", C_HIGH),
    (r"\bargisols?\b|\bargissolos?\b|\bargissolo\b", C_HIGH),
    (r"\bpodzolic\b|\bpodzols?\b", C_HIGH),
    (r"\bkandiudox\b|\bkandiudult\b|\bkandihumult\b", C_HIGH),
    (r"\bhapludox\b|\bpaleudult\b|\btroporthent\b", C_HIGH),
    # ----- Young/moderately developed soils -----
    (r"\bcambisols?\b", C_YOUNG),
    (r"\binceptisols?\b|\bdystropepts?\b", C_YOUNG),
    (r"\bluvisols?\b", C_YOUNG),
    (r"\balfisols?\b", C_YOUNG),
    (r"\bnitisols?\b|\bnitosols?\b", C_YOUNG),
    # ----- Hydromorphic/wet soils -----
    (r"\bgleysols?\b|\bgleisols?\b|\bgleyic\b", C_HYDRO),
    (r"\bfloodplain\b|\bpoorly\s+drained\b|\bhydromorphic\b", C_HYDRO),
    # ----- Volcanic soils (before "sandy"/"clay" so "andisol" is not lost) ---
    (r"\band[io]sols?\b|\bandossolos?\b", C_VOLCAN),
    (r"\bvolcanic\b", C_VOLCAN),
    (r"\bbasaltic\b", C_VOLCAN),
    (r"\btuffs?\b|\bplutonic\b", C_VOLCAN),
    # ----- Calcareous/limestone soils -----
    (r"\blimestone\b", C_CALC),
    (r"\bcalcareous\b|\bcalcaric\b", C_CALC),
    (r"\balkaline\b", C_CALC),
    (r"\brendzin[ae]s?\b|\brenzines?\b|\brendzic\b|\bcarstic\b", C_CALC),
    # ----- Shallow/rocky soils -----
    (r"\bleptosols?\b", C_SHALLOW),
    (r"\blith(?:ic|olic|alic)\b|\blithosols?\b", C_SHALLOW),
    (r"\brocky\b|\bshallow\b", C_SHALLOW),
    # ----- Alluvial soils -----
    (r"\balluvi(?:al|um)\b", C_ALLUV),
    (r"\bfluvial\s+deposits?\b|\balluvial\s+deposits?\b", C_ALLUV),
    (r"\bfluventic\b|\bfluvic\b", C_ALLUV),
    # ----- Sandy soils -----
    (r"\bsandbar\b", C_SANDY),
    (r"\bregic\s+sand\b", C_SANDY),
    (r"\bsandy\s+silt\s+loams?\b", C_SANDY),
    (r"\bsandy\s+loams?\b", C_SANDY),
    (r"\bcoarse\s+sands?\b", C_SANDY),
    (r"\bsandy\b", C_SANDY),
    # ----- Clay-rich soils -----
    (r"\bclay[-\s]rich\b", C_CLAY),
    (r"\bclayey\b", C_CLAY),
    (r"\bsilty[-\s]clay\b", C_CLAY),
    (r"\blateritic\s+clay\b", C_CLAY),
    (r"\bkaolinitic\s+clay\b", C_CLAY),
    (r"\bpatches\s+of\s+clay\b", C_CLAY),
    (r"\bclay\b", C_CLAY),
    # ----- Lateritic soils -----
    (r"\blaterit(?:e|ic)\b", C_LATER),
    (r"\biron\s+oxide", C_LATER),
    # ----- Low fertility / acidic soils -----
    (r"\blow\s+fertility\b|\bless\s+fertile\b", C_LOWFER),
    (r"\bphosphorus[-\s]poor\b", C_LOWFER),
    (r"\baluminum[-\s]rich\b|\brich\s+in\s+aluminum\b", C_LOWFER),
    (r"\bdystrophic\b|\bdistrofic[oa]?\b|\bdystroph(?:ic)?\b", C_LOWFER),
    (r"\bacidic\b|\bhighly\s+acidic\b|\bacid\s+(?:soils?|red|lithosols?)\b",
     C_LOWFER),
]

COMPILED: list[tuple[re.Pattern[str], str]] = [
    (re.compile(p, flags=re.IGNORECASE), c) for p, c in RULES
]

# Distinct taxon groups for the Mixed-soils trigger --------------------------
TAXON_PATTERNS: list[tuple[str, str]] = [
    (r"\boxisols?\b|\bferralsols?\b|\bferralic\b|\bhapludox\b"
     r"|\bkandiudox\b|\btroporthent\b", "oxisol_ferralsol"),
    (r"\blatos+ols?\b|\blatossolos?\b|\blatossolo\b", "latosol"),
    (r"\bacrisols?\b", "acrisol"),
    (r"\blixisols?\b", "lixisol"),
    (r"\bultisols?\b|\bultissolos?\b|\bultissolo\b|\bpaleudult\b"
     r"|\bkandiudult\b|\bkandihumult\b", "ultisol"),
    (r"\bargisols?\b|\bargissolos?\b|\bargissolo\b", "argisol"),
    (r"\bpodzolic\b|\bpodzols?\b", "podzol"),
    (r"\bcambisols?\b", "cambisol"),
    (r"\binceptisols?\b|\bdystropepts?\b", "inceptisol"),
    (r"\bluvisols?\b", "luvisol"),
    (r"\balfisols?\b", "alfisol"),
    (r"\bnitisols?\b|\bnitosols?\b", "nitisol"),
    (r"\bgleysols?\b|\bgleisols?\b", "gleysol"),
    (r"\band[io]sols?\b|\bandossolos?\b", "andisol"),
    (r"\bleptosols?\b", "leptosol"),
    (r"\blithosols?\b|\blith(?:ic|olic|alic)\b", "lithosol"),
    (r"\bregosols?\b", "regosol"),
    (r"\bentisols?\b|\bneosols?\b", "entisol"),
    (r"\bvertisols?\b", "vertisol"),
    (r"\bhistosols?\b", "histosol"),
    (r"\bmollisols?\b", "mollisol"),
    (r"\brendzin[ae]s?\b|\brenzines?\b", "rendzina"),
    (r"\borganosols?\b", "organosol"),
]

TAXON_COMPILED = [
    (re.compile(p, flags=re.IGNORECASE), k) for p, k in TAXON_PATTERNS
]


def classify(value: object) -> str:
    if pd.isna(value):
        return C_NOREP
    text = str(value).strip()
    if not text:
        return C_NOREP
    lowered = text.lower()
    if lowered in ("no", "na", "n/a", "not reported"):
        return C_NOREP

    matches: list[tuple[int, str]] = []
    for regex, cls in COMPILED:
        for m in regex.finditer(text):
            matches.append((m.start(), cls))

    if not matches:
        return C_OTHER

    # Distinct taxon groups for Mixed trigger
    taxon_set: set[str] = set()
    for regex, key in TAXON_COMPILED:
        if regex.search(text):
            taxon_set.add(key)

    # First-seen position per class (so ordering inside the same rank is stable)
    first_pos: dict[str, int] = {}
    for pos, cls in matches:
        if cls not in first_pos or pos < first_pos[cls]:
            first_pos[cls] = pos

    if len(taxon_set) >= 2:
        first_pos[C_MIXED] = max(first_pos.values()) + 1

    ordered = sorted(
        first_pos.keys(),
        key=lambda c: (CLASS_RANK.get(c, 99), first_pos[c])
    )
    return "; ".join(ordered)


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
