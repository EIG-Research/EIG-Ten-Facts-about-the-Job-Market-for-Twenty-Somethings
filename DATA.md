# Data

| Dataset | Source | Vintage | Used for | In this repository |
|---|---|---|---|---|
| CPS basic monthly files | IPUMS CPS, University of Minnesota, [cps.ipums.org](https://cps.ipums.org) | January 2015 to November 2026 | Everything | No: IPUMS does not allow redistribution of the microdata |
| AI exposure scores by occupation | Eloundou et al. (2024), carried to `OCC2010` by [EIG-Research/ai-cps-exposure](https://github.com/EIG-Research/ai-cps-exposure) | GPT-4 beta | Fact 9 | Yes: `data/reference/exposure/` |

October 2025 was not collected, because of the federal government shutdown. It is left as a gap.

## Getting the CPS data

**With the IPUMS API**

1. Register for IPUMS CPS and create a key at <https://account.ipums.org/api_keys>.
2. Set it as the environment variable `IPUMS_API_KEY`.
3. In `code/run_all.R`, set `01_download_data.R` and `02_build_panel.R` to `TRUE`, then run `Rscript code/run_all.R`.

**By hand**

1. On the IPUMS CPS website, select the samples listed in `code/ipums_samples.csv` and the variables below. Choose fixed-width text (`.dat`).
2. Put the data file and its DDI codebook (`.xml`) in `data/raw/cps/`.
3. In `code/run_all.R`, set `02_build_panel.R` to `TRUE`, then run `Rscript code/run_all.R`.

## Variables

| Variable | Used as |
|---|---|
| `YEAR`, `MONTH` | Month |
| `MISH` | Rotation group, to link people between months |
| `CPSID`, `CPSIDP`, `CPSIDV` | Household id (bootstrap clusters), person id (row order), validated person id (links) |
| `WTFINL` | Person weight, for every rate except the flows |
| `LNKFW1MWT` | Weight for people linked to the next month (Fact 7) |
| `EMPSTAT` | Employed (10, 12), unemployed (20–22), not in the labor force (30–36); the armed forces are excluded |
| `AGE`, `SEX` | Groups |
| `EDUC` | Bachelor's degree or higher: 111, 123–125 |
| `SCHLCOLL` | Enrolled in high school or college: 1–4 |
| `OCC2010` | Occupation, for the exposure scores |

IPUMS revises its files from time to time, so a new download may give slightly different numbers.

## Citations

IPUMS asks users to cite the version of the data they download; the current citation is at <https://cps.ipums.org/cps/citation.shtml>.

Eloundou, Tyna, Sam Manning, Pamela Mishkin, and Daniel Rock. 2024. "GPTs Are GPTs: Labor Market Impact Potential of LLMs." *Science* 384 (6702): 1306–1308.
