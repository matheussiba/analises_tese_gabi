"""Build a per-plot standardisation table for restoration_age_years_std,
AGB_ton_ha_std and AGC_t_ha_std.

Key rule (user request): when a cell contains one or more ';', each segment is
ONE PLOT/SITE.  The output must keep the same number of values separated by
';' and MUST NOT collapse them into a mean.

Other separators that we treat similarly (one value per occurrence):
    " and ", " e ", " y " between numbers
    ", " (comma + space) between numbers (only used when the cell has no ';',
        so we never confuse it with the Brazilian decimal separator)
    ". " before a capital letter or digit (full-stop between sub-phrases)
    Portuguese age labels like "X anos de idade:" or "X years:" used inside
    descriptive cells

Ranges ("X to Y", "X a Y", "X-Y", "between X and Y") and inequalities
("< X", "> Y", "up to X") are preserved verbatim.

Numbers normalised to "." as decimal separator; trailing zeros removed.

Output:  data/output/extraction-rs-standardizations.xlsx
Sheets:
    standardizations        id ascending, only status_final == "yes"
    rules                   short description of the parsing rules
    review_cases            rows flagged for manual review
"""

from __future__ import annotations

import re
from pathlib import Path

import pandas as pd

BASE = Path(r"G:\My Drive\PHD\05-Projetos\260319-Gabi-RevSist\rs-phd-gabi-r-analysis")
SRC = BASE / "data" / "extraction-rs-gabi-clean.csv"
OUT_DIR = BASE / "data" / "output"
OUT = OUT_DIR / "extraction-rs-standardizations.xlsx"

# ---------------------------------------------------------------------------
# Patterns
# ---------------------------------------------------------------------------

NOT_REPORTED_PAT = re.compile(
    r"^\s*(no|n\.?\s*a\.?|none|not\s*reported(?:\s+.*)?|not\s*assessed(?:\s+.*)?|"
    r"na\s*\(.*\))\s*\.?\s*$",
    re.IGNORECASE,
)

# "X (range of) years/anos: " labels used as sub-phrase separators
LABEL_SEP_PAT = re.compile(
    r"(?:<\s*|>\s*)?\d+(?:\.\d+)?"
    r"(?:\s*(?:to|-)\s*(?:<\s*|>\s*)?\d+(?:\.\d+)?)?"
    r"\s*-?\s*(?:years?|yrs?|y\b|anos?|meses?|months?)"
    r"(?:\s*old)?(?:\s*de\s*idade)?\s*[:\-]",
    re.IGNORECASE,
)

# Stand-alone age tokens to strip from biomass cells (annotations only).
# Allows "10-yr", "5 years", "12 to 14 yr" etc.
AGE_TOKEN_PAT = re.compile(
    r"(?:<\s*|>\s*)?\d+(?:\.\d+)?"
    r"(?:\s*(?:to|-)\s*(?:<\s*|>\s*)?\d+(?:\.\d+)?)?"
    r"\s*-?\s*(?:years?|yrs?|y\b|anos?|meses?|months?)"
    r"(?:\s*old)?(?:\s*de\s*idade)?",
    re.IGNORECASE,
)

RANGE_PAT = re.compile(
    r"(<?\s*~?\s*\d+(?:[.,]\d+)?)\s*(?:to|until|a(?:t[ée])?)\s*(>?\s*~?\s*\d+(?:[.,]\d+)?)",
    re.IGNORECASE,
)

NUM_PAT = re.compile(r"~?\s*([<>]?\s*\d+(?:[.,]\d+)?)")

# Words we want to strip from age cells (units / fillers)
AGE_FILLERS = re.compile(
    r"\b(?:years?|yrs?|anos?|meses?|months?|old|continuous|chronosequence|"
    r"focus\s+on|four\s+categories\s+of\s+age|four\s+age\s+ranges?|up\s+to)\b",
    re.IGNORECASE,
)


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

def normalize_num(token: str) -> str:
    """Canonicalise a numeric token.  Keep optional <,> prefix."""
    s = str(token).strip()
    op = ""
    s = s.lstrip("~").strip()
    if s and s[0] in "<>":
        op = s[0] + " "
        s = s[1:].strip()
    if not s:
        return op.strip()
    s = s.replace(",", ".")
    if s.count(".") > 1:
        parts = s.split(".")
        # If the last part has 1-2 digits, treat as decimal; otherwise as thousands.
        if len(parts[-1]) in (1, 2):
            s = "".join(parts[:-1]) + "." + parts[-1]
        else:
            s = "".join(parts)
    try:
        n = float(s)
    except ValueError:
        return (op + s).strip()
    if n == int(n):
        return (op + str(int(n))).strip()
    return (op + f"{n:g}").strip()


def preprocess(text: str) -> str:
    """Generic text normalisations (used for both biomass and age)."""
    text = text.replace("\u2013", "-").replace("\u2014", "-")
    # Portuguese-style thousands separator with spaces (e.g. "10 370" -> "10370")
    text = re.sub(r"(?<!\d)(\d{1,3})\s(\d{3})(?!\d)", r"\1\2", text)
    # Portuguese "a" between numbers as "to"
    text = re.sub(r"(\d)\s+a\s+(\d)", r"\1 to \2", text)
    # "between X and Y" → "X to Y"
    text = re.sub(
        r"between\s+(\d+(?:[.,]\d+)?)\s+and\s+(\d+(?:[.,]\d+)?)",
        r"\1 to \2",
        text,
        flags=re.IGNORECASE,
    )
    # Hyphen between digits → " to "
    text = re.sub(r"(\d)\s*-\s*(?=\d)", r"\1 to ", text)
    # "less than X" → "< X"
    text = re.sub(r"\bless\s+than\s+(\d)", r"< \1", text, flags=re.IGNORECASE)
    # "From X" prefix → "X"
    text = re.sub(r"\bfrom\s+(\d)", r"\1", text, flags=re.IGNORECASE)
    # ", and"/", or" before a number → ";"
    text = re.sub(r",\s+(?=and\s+\d|and\s+[<>]|or\s+\d)", "; ", text, flags=re.IGNORECASE)
    return text


def split_cell(proc: str) -> list[str]:
    """Apply all separator conversions and return the segments."""
    # "X and Y" / "X e Y" / "X y Y" between numbers (or < > prefixed numbers).
    proc = re.sub(
        r"(\d+(?:[.,]\d+)?)\s+(?:and|e|y)\s+(?=~?[<>]?\s*\d)",
        r"\1; ",
        proc,
        flags=re.IGNORECASE,
    )

    # Convert ", " (comma followed by space) between numbers to "; ".
    # This is unambiguous because Brazilian decimals have NO space after comma.
    proc = re.sub(
        r"(\d+(?:[.,]\d+)?)\s*,\s+(?=~?[<>]?\s*\d)",
        r"\1; ",
        proc,
    )

    # ". " preceded by a word character and followed by a capital letter or
    # digit becomes ";" (sub-phrase / new sentence).
    proc = re.sub(r"(\w)\.\s+(?=~?[A-Z\u00c0-\u00dd\d])", r"\1; ", proc)
    # Free-standing ". " (space + dot + space) acting as a sentence
    # separator between a number and the next capital letter/digit.
    proc = re.sub(r"\s+\.\s+(?=~?[A-Z\u00c0-\u00dd\d])", "; ", proc)

    return [seg.strip().rstrip(".").rstrip(":").strip() for seg in proc.split(";")]


def parse_segment(seg: str) -> str | None:
    """Extract a single value from a segment (range, inequality or number)."""
    if not seg:
        return None
    # Drop leading conjunctions
    seg = re.sub(r"^\s*(?:and|e|y|or)\s+", "", seg, flags=re.IGNORECASE)
    # If segment has a colon, take only the part AFTER the last colon.  This
    # strips labels such as "AR-15:", "Northeastern:", "Sítio Oyacachi:".
    if ":" in seg:
        seg = seg.rsplit(":", 1)[1]
    # If segment starts with a label followed by " - " (dash with spaces) and
    # then a number (e.g. "10-yr Secondary Forests - 47.83"), drop the label.
    m = re.match(r"^\s*[^\d<>]+?\s+-\s+(?=~?[<>]?\s*\d)", seg)
    if m:
        seg = seg[m.end():]
    seg = seg.strip()
    if not seg:
        return None

    # Range pattern
    m = RANGE_PAT.search(seg)
    if m:
        x = normalize_num(m.group(1))
        y = normalize_num(m.group(2))
        return f"{x} to {y}"

    # Single number with optional < or >
    m = NUM_PAT.search(seg)
    if m:
        return normalize_num(m.group(1))
    return None


AGE_PAREN_PAT = re.compile(
    r"^\s*(?:<\s*|>\s*)?\d+(?:[.,]\d+)?"
    r"(?:\s*(?:to|-)\s*(?:<\s*|>\s*)?\d+(?:[.,]\d+)?)?"
    r"\s*(?:years?|yrs?|y|anos?|meses?|months?)"
    r"(?:\s*old)?(?:\s*de\s*idade)?\s*$",
    re.IGNORECASE,
)


def extract_from_parens(text: str) -> list[str]:
    """For prose cells whose values live inside parentheses (e.g. plot-level
    biomass with units), return a list of the first numeric value of each
    paren group, ignoring paren groups whose content is just an age annotation."""
    paren_matches = re.findall(r"\(([^)]*)\)", text)
    out: list[str] = []
    for pg in paren_matches:
        pg = pg.strip()
        if not pg:
            continue
        if AGE_PAREN_PAT.match(pg):
            continue
        m = NUM_PAT.search(pg)
        if m:
            out.append(normalize_num(m.group(1)))
    return out


def parse_biomass(text: str) -> tuple[str, str]:
    """Return (std, status)."""
    text = text.strip()
    if not text:
        return ("", "Empty")
    if NOT_REPORTED_PAT.match(text):
        return ("Not reported", "Not reported")

    # Decide whether to keep paren content: only strip parens if there are
    # still numbers OUTSIDE the parens.
    no_paren = re.sub(r"\([^)]*\)", " ", text)
    if re.search(r"\d", no_paren):
        working = no_paren
    else:
        working = text

    proc = preprocess(working)
    proc = LABEL_SEP_PAT.sub(";", proc)
    proc = AGE_TOKEN_PAT.sub(" ", proc)

    segments = split_cell(proc)
    values = [v for v in (parse_segment(s) for s in segments) if v]

    # Special case: prose cell with no `;`, but several paren groups each
    # containing a non-age numeric value (e.g. id=250).
    if ";" not in text and re.search(r"[A-Za-z]{3,}", text):
        paren_vals = extract_from_parens(text)
        if len(paren_vals) >= 2 and len(paren_vals) > len(values):
            return ("; ".join(paren_vals), "Review (paren values)")

    status = "OK"
    if not values:
        return ("Review (no numbers)", "Review")
    word_count = len(re.findall(r"[A-Za-z\u00c0-\u00ff]{3,}", text))
    if word_count > 6 and len(values) == 1:
        status = "Review (text)"
    if re.search(r"\bg\s*m-?2|g/m\u00b2|g\s*m\u207b\u00b2", text, re.IGNORECASE):
        status = "Review (units g/m\u00b2)"
    if re.search(
        r"taxa\s*anual|annual\s*rate|Mg/ha/year|per\s*year|yr\s*[-\u207b]?1\b",
        text,
        re.IGNORECASE,
    ):
        status = "Review (rate)"
    if re.search(r"modeled|asymptot|plateau", text, re.IGNORECASE):
        status = "Review (modeled)"

    return ("; ".join(values), status)


def parse_age(text: str) -> tuple[str, str]:
    """Return (std, status) for the age cell.  Units are stripped but
    numeric values are preserved."""
    text = text.strip()
    if not text:
        return ("", "Empty")
    if NOT_REPORTED_PAT.match(text):
        return ("Not reported", "Not reported")

    no_paren = re.sub(r"\([^)]*\)", " ", text)
    if re.search(r"\d", no_paren):
        working = no_paren
    else:
        working = text
    proc = preprocess(working)
    proc = AGE_FILLERS.sub(" ", proc)
    segments = split_cell(proc)
    values = [v for v in (parse_segment(s) for s in segments) if v]

    status = "OK"
    if not values:
        return ("Review (no numbers)", "Review")
    if re.search(r"\bmeses?\b|\bmonths?\b", text, re.IGNORECASE):
        status = "Review (months)"

    return ("; ".join(values), status)


def id_sort_key(value: str) -> tuple:
    s = str(value).strip()
    m = re.match(r"^(\D*)(\d+)([A-Za-z]*)$", s)
    if m:
        prefix, num, suffix = m.group(1), int(m.group(2)), m.group(3)
        return (0 if not prefix else 1, prefix, num, suffix)
    return (2, s, 0, "")


# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------

def main() -> None:
    df = pd.read_csv(SRC, dtype=str).fillna("")
    yes = df[df["status_final"].str.lower().str.strip() == "yes"].copy()
    yes["_sort"] = yes["id"].apply(id_sort_key)
    yes = yes.sort_values("_sort").drop(columns="_sort").reset_index(drop=True)

    agb_col = next(c for c in df.columns if c.startswith("AGB estimate"))
    agc_col = next(c for c in df.columns if c.startswith("AGC estimate"))
    pub_col = "pub_year_std" if "pub_year_std" in df.columns else None

    age_results = yes["age"].apply(parse_age)
    yes["restoration_age_years_std"] = age_results.apply(lambda p: p[0])
    yes["age_status"]                 = age_results.apply(lambda p: p[1])
    yes["age_raw"]                    = yes["age"]

    agb_results = yes[agb_col].apply(parse_biomass)
    yes["AGB_ton_ha_std"] = agb_results.apply(lambda p: p[0])
    yes["AGB_status"]     = agb_results.apply(lambda p: p[1])
    yes["AGB_raw"]        = yes[agb_col]

    agc_results = yes[agc_col].apply(parse_biomass)
    yes["AGC_t_ha_std"] = agc_results.apply(lambda p: p[0])
    yes["AGC_status"]   = agc_results.apply(lambda p: p[1])
    yes["AGC_raw"]      = yes[agc_col]

    keep_cols = [
        "id",
        "pub_year_std" if pub_col else None,
        "restoration_age_years_std",
        "age_status",
        "age_raw",
        "AGB_ton_ha_std",
        "AGB_status",
        "AGB_raw",
        "AGC_t_ha_std",
        "AGC_status",
        "AGC_raw",
    ]
    keep_cols = [c for c in keep_cols if c is not None]
    output = yes[keep_cols].copy()

    review_mask = (
        output["age_status"].str.startswith("Review")
        | output["AGB_status"].str.startswith("Review")
        | output["AGC_status"].str.startswith("Review")
    )
    review_cases = output[review_mask].copy()

    rules = pd.DataFrame(
        {
            "column": [
                "restoration_age_years_std",
                "AGB_ton_ha_std",
                "AGC_t_ha_std",
            ],
            "rule": [
                "Each ';' separates one age value (one plot/site).  Ranges "
                "like 'X to Y', '< X' and '> Y' are preserved.  Portuguese 'a' "
                "and Spanish/English 'between X and Y' are normalised to "
                "'X to Y'.  'X and Y'/'X e Y'/'X, Y' between numbers act as "
                "additional separators (only when ';' is absent).  "
                "Units (years/anos/meses/months) and parenthetical annotations "
                "are stripped.",
                "Same rules as age.  Parenthetical annotations such as "
                "'(8 years)', '(active)', '(Aerial Seeding)' are stripped "
                "before parsing so they don't pollute the value list.  "
                "'no'/'NA'/'Not reported' -> 'Not reported'.  Cells whose only "
                "value comes from prose are flagged with status 'Review "
                "(text)'.  Cells using g/m\u00b2 units or expressing rates "
                "(Mg/ha/year, taxa anual) are flagged 'Review (units)' or "
                "'Review (rate)' respectively.  Cells described only via "
                "modelled/plateau curves are flagged 'Review (modeled)'.",
                "Same logic as AGB_ton_ha_std.",
            ],
        }
    )

    OUT_DIR.mkdir(parents=True, exist_ok=True)
    target = OUT
    try:
        with pd.ExcelWriter(target, engine="openpyxl") as writer:
            output.to_excel(writer, sheet_name="standardizations", index=False)
            review_cases.to_excel(writer, sheet_name="review_cases", index=False)
            rules.to_excel(writer, sheet_name="rules", index=False)
    except PermissionError:
        target = OUT_DIR / "extraction-rs-standardizations-updated.xlsx"
        with pd.ExcelWriter(target, engine="openpyxl") as writer:
            output.to_excel(writer, sheet_name="standardizations", index=False)
            review_cases.to_excel(writer, sheet_name="review_cases", index=False)
            rules.to_excel(writer, sheet_name="rules", index=False)
        print(f"NOTE: original file was locked, wrote to {target.name} instead.")

    print(f"Wrote {len(output)} rows to:")
    print(f"  {target}")
    print()
    print("=== Sample (first 10 rows) ===")
    sample_cols = [
        "id",
        "restoration_age_years_std",
        "AGB_ton_ha_std",
        "AGB_status",
        "AGC_t_ha_std",
        "AGC_status",
    ]
    print(output[sample_cols].head(10).to_string(index=False))

    def summarise(value_col: str, status_col: str) -> None:
        s = output[value_col].astype(str)
        filled = (s.str.strip() != "").sum()
        not_rep = (s == "Not reported").sum()
        review = output[status_col].str.startswith("Review").sum()
        print(
            f"  {value_col:30s}  filled={filled:3d}  not_reported={not_rep:3d}  "
            f"flagged_for_review={review:3d}"
        )

    print("\n=== Fill / status summary ===")
    summarise("restoration_age_years_std", "age_status")
    summarise("AGB_ton_ha_std", "AGB_status")
    summarise("AGC_t_ha_std", "AGC_status")
    print(f"\nReview cases written to 'review_cases' sheet ({len(review_cases)} rows).")


if __name__ == "__main__":
    main()
