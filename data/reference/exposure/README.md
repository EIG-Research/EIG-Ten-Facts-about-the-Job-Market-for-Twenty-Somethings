# AI exposure scores by occupation

`gpt4_beta_occ2010.csv`: 473 rows, one per IPUMS `OCC2010` occupation.

| Column | Meaning |
|---|---|
| `occ2010` | IPUMS `OCC2010` code |
| `gpt4_beta` | GPT-4-annotated beta exposure score, 0 to 1 (Eloundou et al. 2024); blank for the 8 occupations without a score |

The score was carried from its original occupation codes to `OCC2010` by the public repository [EIG-Research/ai-cps-exposure](https://github.com/EIG-Research/ai-cps-exposure), whose README documents the crosswalk. The two columns are copied unchanged from its `ai_exposure_occ2010.dta`.

Eloundou, Tyna, Sam Manning, Pamela Mishkin, and Daniel Rock. 2024. "GPTs Are GPTs: Labor Market Impact Potential of LLMs." *Science* 384 (6702): 1306–1308.
