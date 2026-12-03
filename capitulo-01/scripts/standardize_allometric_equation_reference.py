#!/usr/bin/env python3
"""Standardize ``allometric equation reference`` into ``allometric_equation_reference_std``.

Output format per citation: ``Author et al (YEAR)``. Multiple citations in the
same cell are joined with ``"; "``. Special cases:

* Empty / ``NA`` / ``N/A`` / ``no`` -> ``Not reported``
* Cells mentioning destructive sampling -> ``Destructive method``

Output: ``data/outputs/allometric-equation-reference-standardization.xlsx``
with three columns (``id``, ``allometric equation reference`` (raw),
``allometric_equation_reference_std``) for ``status_final == "yes"`` rows,
sorted by ``id``.
"""

from __future__ import annotations

import argparse
import re
from pathlib import Path

import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_CSV = ROOT / "data" / "extraction-rs-gabi-clean.csv"
DEFAULT_OUT = (
    ROOT / "data" / "outputs" / "allometric-equation-reference-standardization.xlsx"
)

RAW_COL = "allometric equation reference"
STD_COL = "allometric_equation_reference_std"
ID_COL = "id"
STATUS_COL = "status_final"

NOT_REPORTED = "Not reported"
DESTRUCTIVE = "Destructive method"

YEAR_RX = re.compile(r"(?:19|20)\d{2}")


def _standardize_single(ref: str) -> str | None:
    """Normalize a single citation. Return ``None`` if the segment is empty."""
    s = ref.strip()
    if not s:
        return None

    # Collapse whitespace and remove line breaks
    s = re.sub(r"\s+", " ", s)
    # Replace `&` with ` and `
    s = re.sub(r"\s*&\s*", " and ", s)
    # Replace standalone " e " (Portuguese conjunction) with " and "
    s = re.sub(r"\s+e\s+", " and ", s)
    # Strip a leading conjunction left over from list connectors (e.g. "e Brown...")
    s = re.sub(r"^(?:e|and)\s+", "", s, flags=re.IGNORECASE)
    # Remove the period from `et al.` (leave any surrounding comma untouched)
    s = re.sub(r"\bet\s+al\.", "et al", s)
    s = re.sub(r"\s+", " ", s).strip()

    if not s:
        return None

    m = YEAR_RX.search(s)
    if not m:
        # No recoverable year: return the cleaned author string as-is
        return s

    year = m.group(0)
    prefix = s[: m.start()].rstrip(" ,(.;")

    # If the prefix has an unbalanced opening parenthesis (e.g. a stray
    # introductory phrase like "criam sua propria eq (Hughes et al"), keep
    # only what comes after the last opening paren so the output is the
    # citation itself.
    if prefix.count("(") > prefix.count(")"):
        prefix = prefix[prefix.rfind("(") + 1 :].strip()

    prefix = re.sub(r"\s+", " ", prefix).strip(" ,;")
    if not prefix:
        return None

    return f"{prefix} ({year})"


def standardize(value: object) -> str:
    if pd.isna(value):
        return NOT_REPORTED
    text = str(value).strip()
    if not text:
        return NOT_REPORTED

    lowered = text.lower()
    if lowered in ("na", "n/a", "no", "none", "not reported"):
        return NOT_REPORTED
    if "destructive" in lowered:
        return DESTRUCTIVE

    text = re.sub(r"\s+", " ", text)

    parts: list[str] = []
    for segment in re.split(r"\s*;\s*", text):
        std = _standardize_single(segment)
        if std:
            parts.append(std)

    if not parts:
        return NOT_REPORTED

    return "; ".join(parts)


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

    df[STD_COL] = df[RAW_COL].apply(standardize)
    df = df.sort_values(by=ID_COL, key=lambda s: s.map(id_sort_key)).reset_index(drop=True)

    out = df[[ID_COL, RAW_COL, STD_COL]]
    out.to_excel(out_path, index=False)
    print(f"Wrote {len(out)} rows to {out_path}")

    blanks = (out[STD_COL].str.strip() == "").sum()
    print(f"Blank standardisations: {blanks}")

    # Per-citation distribution (after splitting by `;`)
    counts = (
        out[STD_COL]
        .str.split(";")
        .explode()
        .str.strip()
        .replace("", pd.NA)
        .dropna()
        .value_counts()
    )
    print(f"\nTop 15 standardised citations (out of {len(counts)} unique):")
    print(counts.head(15).to_string())


if __name__ == "__main__":
    main()
