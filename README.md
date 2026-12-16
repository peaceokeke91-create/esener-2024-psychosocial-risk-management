# ESENER 2024: organisational factors and gaps in psychosocial risk management

R code for the analyses in:

Okeke PC, Musa IA. Organisational factors associated with psychosocial hazards and preventive risk management gaps in European workplaces: evidence from ESENER 2024. Manuscript prepared for the International Archives of Occupational and Environmental Health.

## About the study

The analyses use the establishment-level file of ESENER 2024, the fourth European Survey of Enterprises on New and Emerging Risks run by EU-OSHA (41,458 interviews in 30 countries). The primary outcome is the absence of a formal stress action plan among establishments with 20 or more employees that report at least one of four psychosocial hazards. Associated organisational factors are estimated with multilevel logistic regression and a random intercept for country.

The script also covers hazard-specific preventive gaps in establishments of all sizes, the sensitivity analyses, multiple imputation of missing covariates, country heterogeneity (random slopes and a two-stage random-effects meta-analysis) and tests of effect modification by establishment size and respondent type.

## Contents

| Path | What it holds |
| --- | --- |
| `esener_iaoeh_analysis.R` | The full analysis, from recoding to figures |
| `data/` | Empty apart from a note. The ESENER file goes here (see below) |
| `results/` | Tables and notes written by the script in the run behind the manuscript |
| `LICENSE`, `CITATION.cff`, `.zenodo.json` | Licence and citation details |

## Data

The microdata are not part of this repository and cannot be passed on. ESENER 2024 is distributed by the GESIS Data Archive as study ZA9058 (https://doi.org/10.4232/1.14721) under the GESIS usage regulations. To reproduce the results, register with GESIS, download the Stata file and save it as `data/ZA9058_v2-0-0.dta`. The analyses used the file with that name.

Each run writes the study number, version and DOI stored inside the file to `results/dataset_version.txt`, so the version that was actually read is kept with the output. The variables the script reads are listed in `data/README.md`.

## Software

The analyses were run in R 4.6.2 on Windows 11 with these packages:

| Package | Version |
| --- | --- |
| haven | 2.5.5 |
| dplyr | 1.2.1 |
| tidyr | 1.3.2 |
| survey | 4.5 |
| lme4 | 2.1-0 |
| sandwich | 3.1-3 |
| MASS | 7.3-66 |
| mice | 3.19.0 |
| ggplot2 | 4.0.4 |

The script installs any package that is missing. The full session information is in `results/sessionInfo.txt`.

## Running the script

1. Download or clone the repository and open the folder in RStudio, or set the working directory to the folder.
2. Save the ESENER file in `data/` as described above.
3. Run `source("esener_iaoeh_analysis.R")`.

Tables, figures and notes are written to `results/`. The multiple imputation is the slowest step (20 imputed datasets by default). Setting `n_imp <- 0` near the top of the script skips it; nothing else depends on it.

## Output files

Items in the manuscript and the files that hold them:

| Manuscript item | File |
| --- | --- |
| Fig. 1, flow diagram | `fig0_flow_diagram`; counts in `table0_analytic_samples.csv` |
| Table 1 | `table1c_characteristics_by_gap.csv` |
| Table 2 | `table2_prevalence_by_size.csv` |
| Fig. 2 | `fig1_gap_by_size` |
| Table 3 | `table3_primary_multilevel_OR.csv`; country variance, ICC and MOR in `table3_country_variance.csv` |
| Table 4 | `table7_matched_gap_models.csv` |
| Fig. 3 | `fig6_country_forest`; estimates in `table9b_country_specific_OR.csv` and `table9c_random_effects_pooled.csv` |
| Online Resource 1 | `table0_analytic_samples.csv`, `table1b_countries.csv` |
| Online Resource 2 | `table3b_missingness.csv`, `table3c_included_vs_excluded.csv`, `table3d_multiple_imputation.csv` |
| Online Resource 3 | `table5_rep_elected_vs_employer.csv`, `table6_exposure_response.csv`, `table7_matched_gap_models.csv` |
| Online Resource 4 | `table8_sensitivity.csv`, `table9d_pooled_by_method.csv` |
| Online Resource 5 | `table9a_random_slopes.csv`, `table9b_country_specific_OR.csv`, `table9c_random_effects_pooled.csv` |
| Online Resource 6 | `table9e_interaction_tests.csv`, `table9f_stratified_OR.csv` |
| Online Resource 7 | `table4_standardised_predictions.csv`, `table2b_plan_by_hazard_count.csv` |

Other files: `table1_sample.csv` describes all establishments by size, sector, interview mode and respondent role; `figure_legends.txt` holds the caption wording; `dataset_version.txt` and `sessionInfo.txt` record the data file and software used. The script also draws `fig2_forest_primary`, `fig3_country_effects`, `fig4_plan_by_hazard_count` and `fig5_tiered_gap_by_size`, which are not used in the manuscript. Figures are written as PNG, PDF and TIFF and are not stored in `results/`.

## Notes

- The stress action plan and the other formal items (Q300 to Q303a) are asked only of establishments with 20 or more employees, so for these items the 10-49 size band of the survey is really 20-49. The exported tables label it that way.
- The random seed is set to 20241119 at the top of the script and used again for the imputation.
- Results were produced with the package versions listed above. Other versions may change the last decimals.

## Licence

The code is released under the MIT licence (see `LICENSE`). The ESENER data are not covered by it and remain subject to the GESIS usage regulations.

## Citation

Please cite the article and the archived version of this code. Citation details are in `CITATION.cff` and in the cite box on the GitHub page of the repository.

## Contact

Peace Chinenye Okeke (corresponding author), peaceokeke91@gmail.com
