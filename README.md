# Ten Facts about the Job Market for Twenty-Somethings — Replication Package

This repository contains the public replication materials for **Ten Facts about the Job Market for Twenty-Somethings**:
the analysis code, the data documentation needed to obtain and prepare the inputs, and
the figures and tables the analysis produces. It was generated on 2026-12-23.

## Research question

How has the employment of Americans ages 22 to 29 changed since 2019, for whom, and through which labor-force margins?

## Deliverables

| Fact | Output | Script | Data |
|---|---|---|---|
| 1 | `fact01_employment_by_age` | `03`, `06` | sheet `fact01` |
| 2 | `fact02_employment_by_degree` | `03`, `06` | sheet `fact02` |
| 3 | `fact03_employment_by_sex_degree` | `03`, `06` | sheet `fact03` |
| 4 | `fact04_employment_young_vs_older` | `03`, `06` | sheet `fact04` |
| 5 | `fact05_women_labor_force_by_age` | `03`, `06` | sheet `fact05` |
| 6 | `fact06_employment_change_by_status` | `03`, `06` | sheet `fact06` |
| 7 | `fact07_leaving_and_finding_work` | `04`, `06` | `fact07_job_flows.csv` |
| 8 | `fact08_school_enrollment_by_work` | `03`, `06` | sheet `fact08` |
| 9 | `fact09_ai_exposure` (table) | `05` | `fact09_ai_exposure.csv` |
| 10 | `fact10a_employment_by_two_year_age_since_2016`, `fact10b_employment_by_two_year_age_2026` | `03`, `06` | sheets `fact10a`, `fact10b` |
- Figures are in `output/figures/` (PNG and SVG). The Fact 9 table and the data are in `output/tables/`; the sheets are in `figure_data.xlsx`, whose README sheet gives each figure's title, note and definition.
- The figures can be redrawn from the data in this repository without any download: run `Rscript code/06_figures.R`. Rebuilding the data needs the IPUMS CPS extract described in `DATA.md`.

## What is here

- `code/` — analysis scripts. The pipeline entry point is `code/run_all.R`, which sets a
  clean environment and seed, resolves paths, and runs the numbered scripts in order.
- `output/figures/` and `output/tables/` — the figures and tables in the publication.
- `DATA.md` — the datasets used, their sources and vintages, and how each was used. Raw
  input data are generally **not** included; `DATA.md` documents how to obtain them.
- `CITATION.cff` — how to cite this work.

## How to replicate

1. Obtain the input data as described in `DATA.md` and place it where the scripts expect.
2. Install the R packages listed at the top of `code/run_all.R`.
3. From the repository root, run `Rscript code/run_all.R` (toggle the script flags at the
   top of `run_all.R` to control which steps run).
4. Outputs are written to `output/`.

## Notes

Raw input data are excluded by default for size, licensing, or confidentiality reasons.
See `DATA.md` for access instructions. Please open an issue if a step does not reproduce.
