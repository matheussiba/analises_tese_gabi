# PhD Gabi — Systematic Review Data Analysis

R/Quarto project for cleaning, standardizing, and analyzing data extracted from a systematic review on aboveground biomass and carbon in tropical and subtropical forest restoration.

## Data layout

```
data/
├── extraction-rs-gabi.csv          # Source spreadsheet (do not overwrite via ETL)
├── references/                     # Criteria and mapping tables
│   ├── ref-criterios.csv
│   ├── ref-exclusion-codes.csv
│   └── manual-exclusion-overrides.csv
└── output/                         # Generated files (ETL)
    ├── extraction-rs-gabi-clean.xlsx   # Main file for Excel work
    ├── extraction-rs-gabi-clean.csv
    └── etl-exclusion-unmapped.csv
```

## Project structure

| Path | Description |
|------|-------------|
| `qmd/01-etl-exclusion-justification.qmd` | ETL: standardize `exclusion_justification` |
| `qmd/01-investigacao dados.qmd` | Exploratory data investigation |
| `qmd/02-figuras-rs.qmd` | Systematic review figures |
| `R/map_exclusion_justification.R` | Exclusion code mapping function |
| `plans/` | ETL plans and progress |

## Screening

- **Full-text inclusion:** `status_final == "yes"`
- Extraction columns (`continent` onward) are mainly filled for included studies.

## Run exclusion ETL

```r
quarto::quarto_render("qmd/01-etl-exclusion-justification.qmd")
```

Output: `data/output/extraction-rs-gabi-clean.xlsx` (sheet `extraction`: `id`, `Article Title`, columns from `status_phase_1` onward).

See [`plans/etl-extraction-rs-gabi.md`](plans/etl-extraction-rs-gabi.md).
