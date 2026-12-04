"""Build the publication spreadsheet (Read.me + Table + Equations) for the systematic review.

Layout follows Review_plantation_regeneration_v_GCB.xlsx: a Read.me sheet with short column
codes and descriptions, and a Table sheet whose header colours mark thematic groups.

Only the columns used by qmd/figuras-rs.qmd and qmd/slides-rs.qmd are kept. For each variable
the most processed version is exported (_classes > _std > _raw). Cell values are copied unchanged.
"""
from __future__ import annotations

import re
import unicodedata
from pathlib import Path

import pandas as pd
from openpyxl import Workbook
from openpyxl.styles import Alignment, Border, Font, PatternFill, Side
from openpyxl.utils import get_column_letter

ROOT = Path(__file__).resolve().parents[1]
CSV = ROOT / "data" / "extraction-rs-gabi-clean.csv"
XLSX_SRC = ROOT / "data" / "paper-before-submission" / "review_restoration_biomass_assessment.xlsx"
REFS = Path(__file__).with_name("included_studies_references.txt")
OUT = ROOT / "data" / "paper-before-submission" / "Review_restoration_biomass_assessment_v_publication.xlsx"

FONT_NAME = "Calibri"
FONT_SIZE = 11

GROUPS = {
    "id":      ("Study identification",              None),
    "site":    ("Study site and environment",         "D9D9D9"),
    "rest":    ("Restoration and land-use history",   "F8CBAD"),
    "samp":    ("Sampling design",                    "FFE699"),
    "est":     ("Biomass estimation method",          "C6E0B4"),
    "out":     ("Biomass / carbon estimates",         "BDD7EE"),
    "err":     ("Uncertainty reporting",              "FFFF99"),
}

# (code, source column in the extraction CSV, description, group)
COLUMNS = [
    ("id", "id", "Number ID of each included paper (same ID used in the review figures)", "id"),
    ("ref", None, "Full reference of the included paper", "id"),
    ("year", "pub_year_std", "Publication year", "id"),
    ("source", "source", "Information source from which the paper was retrieved (WoS, Zanini, Cook Patron, manual)", "id"),

    ("cont", "continent", "Continent", "site"),
    ("countr", "country", "Country where the research was carried out (one value per site, separated by ';')", "site"),
    ("coord", "coordinates_dd_std", "Site coordinates in decimal degrees (latitude, longitude); multiple sites separated by ';'", "site"),
    ("biome", "biome", "Biome according to Dinerstein et al. (2017)", "site"),
    ("rainfall", "precipitation_year_mm_std", "Mean annual precipitation (mm)", "site"),
    ("temp", "mean_temperature_celcius_std", "Mean annual temperature (°C)", "site"),
    ("elev", "mean_elevation_m_std", "Mean elevation (m a.s.l.)", "site"),
    ("soil", "soil_type_classes", "Soil type, grouped into classes", "site"),

    ("rest_type", "method", "Restoration type: Naturally regenerating forests, Restoration plantings, or Both", "rest"),
    ("age", "restoration_age_years_std", "Age of the restored forest (years); one value per observation, separated by ';'", "rest"),
    ("plot_ages", "plot_ages_new", "Age of each sampled plot (years) followed by the number of plots with that age, e.g. '17 (9x)'", "rest"),
    ("prev_use", "previous_land_use_classes", "Previous land use / land cover, grouped into classes", "rest"),
    ("degr_time", "years_of_degradation_classes", "Duration of degradation before restoration, grouped into classes", "rest"),
    ("area_rest", "total_area_restored_classes", "Total restored area, grouped into size classes", "rest"),
    ("ref_area", "reference area", "Whether a reference (non-restored) area was evaluated", "rest"),

    ("n_areas", "n areas (restored) evaluated", "Number of restored areas (replicates) evaluated; one value per observation, separated by ';'", "samp"),
    ("plot_size", "plot size (m2)", "Plot size (m²)", "samp"),
    ("area_samp", "total area sampled/ site (m2)", "Total area sampled per site (m²)", "samp"),
    ("samp_int", "Divisao", "Sampling intensity: sampled area / total restored area (%)", "samp"),
    ("incl_crit", "criteria_of_plant_individuals_inclusion_classes", "Inclusion criteria for vegetation measurements (minimum DBH or other threshold), grouped into classes", "samp"),
    ("life_forms", "life forms evaluated", "Plant life forms and compartments measured", "samp"),
    ("other_comp", "other_compartments_analyzed_regard_to_carbon_std", "Whether carbon compartments other than aboveground biomass were analysed (Yes/No)", "samp"),
    ("other_comp_desc", "other_compartments_analyzed_description_std", "Description of the other carbon compartments analysed", "samp"),

    ("biom_method", "method for biomass assessment", "Method used to assess biomass", "est"),
    ("eq_ref", "allometric_equation_reference_std", "Reference(s) of the allometric equation(s) used", "est"),
    ("eq_id", "equation id", "ID(s) of the allometric equation(s) used; details in the Equations sheet", "est"),
    ("eq_origin", "equations developed from restored, conserved or secondary forests areas", "Forest type in which the allometric equation was developed (restored, conserved, secondary forests)", "est"),
    ("eq_region", "same region of the experiment", "Geographic match between the equation origin and the study site (same area, biome, country, continent, global)", "est"),
    ("wd", "wood density inclusion", "Whether wood density was included in the biomass estimate", "est"),
    ("wd_origin", "WD_origin_class", "Source of the wood density values", "est"),
    ("dbh", "DBH inclusion", "Whether diameter (DBH) was included in the biomass estimate", "est"),
    ("height", "height inclusion", "Whether tree height was included in the biomass estimate", "est"),
    ("ccf", "carbon conversion factor inclusion (%)_ std", "Carbon fraction used to convert biomass into carbon (%)", "est"),
    ("sp_data", "data by species are reported", "Whether biomass data are reported by species", "est"),

    ("agb", "AGB_estimate_ton_per_ha_std", "Aboveground biomass (Mg/ha); one value per observation, separated by ';'", "out"),
    ("agb_se", "AGB_SE_std", "Standard error of AGB (Mg/ha)", "out"),
    ("agb_sd", "AGB_SD_std", "Standard deviation of AGB (Mg/ha)", "out"),
    ("agb_ci", "AGB_95% Confidence Interval_std", "95% confidence interval of AGB (Mg/ha)", "out"),
    ("agc", "AGC_estimate_ton_per_ha_std", "Aboveground carbon (Mg C/ha); one value per observation, separated by ';'", "out"),
    ("agc_se", "AGC_SE_std", "Standard error of AGC (Mg C/ha)", "out"),
    ("agc_sd", "AGC_SD_std", "Standard deviation of AGC (Mg C/ha)", "out"),
    ("agc_ci", "AGC_95% Confidence Interval_std", "95% confidence interval of AGC (Mg C/ha)", "out"),

    ("err_rep", "Reported_AGB_AGC_Error", "Whether an error/uncertainty was reported for AGB, AGC, both, or none", "err"),
    ("err_type", "Error_Type", "Type of uncertainty reported (allometric/model, within-plot sampling, among-plot/landscape, multiple)", "err"),
    ("err_metric", "Error_Metric", "Error metric reported (standard error, standard deviation, confidence interval, ...)", "err"),
    ("err_abs", "Absolute_Error_Mg_ha", "Absolute error value (Mg/ha)", "err"),
    ("err_rel", "Relative_Error_Percent", "Relative error (%)", "err"),
]

# Equations sheet: (code, header in 'fase-equações' row 2, description)
EQ_COLUMNS = [
    ("eq_id", "#", "Equation ID (referenced by eq_id in the Table sheet)"),
    ("eq_ref", "allometric equation reference", "Reference of the allometric equation"),
    ("eq_desc", "description of the equation", "Description of the equation"),
    ("equation", "equation", "Equation"),
    ("eq_wd", "wood density inclusion", "Whether the equation includes wood density"),
    ("eq_dbh", "DBH inclusion", "Whether the equation includes diameter (DBH)"),
    ("eq_height", "height inclusion", "Whether the equation includes tree height"),
    ("eq_built_from", "equation constructed from", "Plant group used to build the equation"),
    ("eq_components", "equation constructed from - description (components considered)", "Biomass components considered in the equation"),
    ("eq_n_ind", "sample size (n individuals)", "Number of individuals used to build the equation"),
    ("eq_n_sp", "n species for constructed eq", "Number of species used to build the equation"),
    ("eq_err_type", "uncertainty source reported (error). Responda com: standard error; RMSE; RSE; etc", "Uncertainty metric reported for the equation"),
    ("eq_err_value", "uncertainty source reported (error) - value", "Uncertainty value reported for the equation"),
    ("eq_biome", "Biome", "Biome / forest region where the equation was developed"),
    ("eq_forest_age", "age of the forest (years)", "Age of the forest where the equation was developed (years)"),
    ("eq_forest_type", "equations developed from restored, conserved or secondary forests areas", "Forest type where the equation was developed"),
    ("eq_country", "country", "Country where the equation was developed"),
    ("eq_type", "equation type", "Equation type (e.g. mixed species, species-specific, life form)"),
]


# --------------------------------------------------------------------------- references
def norm(text) -> str:
    if text is None or (isinstance(text, float) and pd.isna(text)):
        return ""
    s = unicodedata.normalize("NFKD", str(text).lower())
    s = "".join(c for c in s if not unicodedata.combining(c))
    s = re.sub(r"[^a-z0-9\s]", " ", s)
    return re.sub(r"\s+", " ", s).strip()


def title_of(ref: str) -> str:
    """Title portion of a Nature-style reference: text between the author block and the journal."""
    body = re.sub(r"\(\d{4}\)\.\s*$", "", ref).strip()
    m = (re.match(r"^.+?\bet al\.\s+(.+)$", body)
         or re.match(r"^.+&\s+[^,]+,\s*(?:[A-Z]\.\s*)+\s+(.+)$", body)
         or re.match(r"^[^,]+,\s*(?:[A-Z]\.\s*)+\s+(.+)$", body))
    return m.group(1) if m else body


def match_refs(refs: list[str], df: pd.DataFrame) -> dict[int, str]:
    """Map each data row index to its reference by title-token overlap (one-to-one)."""
    titles = {i: set(norm(t).split()) for i, t in df["Article Title"].items()}
    scores = []
    for r in refs:
        rt = set(norm(title_of(r)).split())
        for i, tt in titles.items():
            if rt and tt:
                scores.append((len(rt & tt) / len(tt), r, i))
    scores.sort(key=lambda x: -x[0])
    out, used_r = {}, set()
    for s, r, i in scores:
        if i in out or r in used_r or s < 0.6:
            continue
        out[i] = r
        used_r.add(r)
    return out


# --------------------------------------------------------------------------- formatting
def cell_value(v):
    """Return the value unchanged; pure numbers become numeric only when the text round-trips exactly."""
    if v is None or (isinstance(v, float) and pd.isna(v)):
        return None
    s = str(v)
    if re.fullmatch(r"-?\d+", s) and not re.fullmatch(r"-?0\d+", s):
        return int(s)
    if re.fullmatch(r"-?\d+\.\d*[1-9]", s) and repr(float(s)) == s:
        return float(s)
    return s


THIN = Side(style="thin", color="BFBFBF")
BORDER = Border(left=THIN, right=THIN, top=THIN, bottom=THIN)
FONT = Font(name=FONT_NAME, size=FONT_SIZE)
FONT_B = Font(name=FONT_NAME, size=FONT_SIZE, bold=True)


def fill(hex_):
    return PatternFill("solid", fgColor=hex_) if hex_ else PatternFill(fill_type=None)


def write_table(ws, headers, fills, rows, widths):
    for c, (h, f) in enumerate(zip(headers, fills), 1):
        cell = ws.cell(1, c, h)
        cell.font, cell.fill, cell.border = FONT_B, fill(f), BORDER
        cell.alignment = Alignment(horizontal="center", vertical="center", wrap_text=True)
    for r, row in enumerate(rows, 2):
        for c, v in enumerate(row, 1):
            cell = ws.cell(r, c, cell_value(v))
            cell.font, cell.border = FONT, BORDER
            cell.alignment = Alignment(vertical="top", wrap_text=False)
    for c, w in enumerate(widths, 1):
        ws.column_dimensions[get_column_letter(c)].width = w
    ws.freeze_panes = "B2"
    ws.auto_filter.ref = f"A1:{get_column_letter(len(headers))}{len(rows) + 1}"
    ws.row_dimensions[1].height = 30


def col_width(code, values):
    lens = [len(str(v)) for v in values if v is not None and not (isinstance(v, float) and pd.isna(v))]
    longest = max([len(code)] + lens) if lens else len(code)
    return max(8, min(longest + 2, 45))


# --------------------------------------------------------------------------- main
def main() -> None:
    df = pd.read_csv(CSV, dtype=str, low_memory=False)
    df = df[df["status_final"].str.strip().str.lower() == "yes"].copy()

    refs = [l.strip() for l in REFS.read_text(encoding="utf-8").splitlines() if l.strip()]
    ref_map = match_refs(refs, df)
    missing = [i for i in df.index if i not in ref_map]
    if missing or len(ref_map) != len(refs):
        raise SystemExit(f"Reference matching incomplete: {len(ref_map)}/{len(refs)}; unmatched rows {missing}")
    df["__ref"] = pd.Series(ref_map)
    df["__order"] = df["__ref"].map({r: k for k, r in enumerate(refs)})
    df = df.sort_values("__order")

    table_cols = [c[0] for c in COLUMNS]
    data = pd.DataFrame({code: (df["__ref"] if src is None else df[src]) for code, src, _, _ in COLUMNS})

    # Equations used by the included studies, in the order of the source sheet
    eq_raw = pd.read_excel(XLSX_SRC, sheet_name="fase-equações", header=None, dtype=str)
    eq_hdr = [str(h).strip() if pd.notna(h) else "" for h in eq_raw.iloc[1]]
    eq = eq_raw.iloc[2:].copy()
    eq.columns = range(eq.shape[1])
    eq_idx = {h: k for k, h in enumerate(eq_hdr)}
    used_ids = {p.strip() for v in df["equation id"].dropna() for p in str(v).split(";") if p.strip()}
    eq = eq[eq[eq_idx["#"]].astype(str).str.strip().isin(used_ids)]
    eq_data = pd.DataFrame({code: eq[eq_idx[h]].values for code, h, _ in EQ_COLUMNS})
    if set(eq_data["eq_id"].str.strip()) != used_ids:
        raise SystemExit("Some equation IDs used in the Table are missing from the equations sheet")

    wb = Workbook()

    # Read.me
    ws = wb.active
    ws.title = "Read.me"
    r = 1
    ws.cell(r, 1, "Colour legend").font = FONT_B
    r += 1
    for name, colour in GROUPS.values():
        a = ws.cell(r, 1, name)
        a.font, a.fill, a.border = FONT, fill(colour), BORDER
        r += 1
    r += 1
    for title, cols, group_of in (
        ("Table sheet", COLUMNS, lambda c: c[3]),
        ("Equations sheet", [(c, h, d, "est") for c, h, d in EQ_COLUMNS], lambda c: c[3]),
    ):
        h1, h2 = ws.cell(r, 1, title), ws.cell(r, 2, "Description")
        for h in (h1, h2):
            h.font, h.border = FONT_B, BORDER
        r += 1
        for col in cols:
            a, b = ws.cell(r, 1, col[0]), ws.cell(r, 2, col[2])
            a.font, b.font = FONT, FONT
            a.fill = fill(GROUPS[group_of(col)][1])
            a.border = b.border = BORDER
            r += 1
        r += 1
    notes = [
        "Values are reported as extracted from each paper. Multiple values within a cell are separated by ';' "
        "and are aligned by position across columns (e.g. the n-th age matches the n-th AGB value).",
        "Empty cells: information not reported or not applicable.",
    ]
    ws.cell(r, 1, "Notes").font = FONT_B
    for n in notes:
        r += 1
        c = ws.cell(r, 1, n)
        c.font = FONT
    ws.column_dimensions["A"].width = 34
    ws.column_dimensions["B"].width = 110

    # Table
    ws = wb.create_sheet("Table")
    rows = data[table_cols].values.tolist()
    widths = [col_width(c, data[c]) for c in table_cols]
    widths[table_cols.index("ref")] = 60
    write_table(ws, table_cols, [GROUPS[c[3]][1] for c in COLUMNS], rows, widths)

    # Equations
    ws = wb.create_sheet("Equations")
    eq_cols = [c[0] for c in EQ_COLUMNS]
    write_table(ws, eq_cols, [GROUPS["est"][1]] * len(eq_cols), eq_data.values.tolist(),
                [col_width(c, eq_data[c]) for c in eq_cols])

    wb.save(OUT)
    print(f"Wrote {OUT}")
    print(f"Table: {len(rows)} studies x {len(table_cols)} columns; Equations: {len(eq_data)}")


if __name__ == "__main__":
    main()
