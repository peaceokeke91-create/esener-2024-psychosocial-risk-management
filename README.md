# ESENER 2024: psychosocial risk management in European establishments

R code and aggregate results for a study of safety management arrangements and gaps in psychosocial risk control, based on ESENER 2024, the fourth European Survey of Enterprises on New and Emerging Risks run by EU-OSHA (41,458 establishments in 30 countries).

## Contents

| Path | What it holds |
| --- | --- |
| `esener_main_analysis.R` | Data preparation, primary multilevel model, hazard-matched gaps, sensitivity analyses, multiple imputation and country estimates |
| `esener_additional_analyses.R` | Further analyses (sections A to G), including those on what risk assessments cover |
| `esener_figures.R` | Draws Figures 1 to 4 as 1000 dpi TIFF files and PDF files |
| `table*.csv`, `figure_legends.txt`, `dataset_version.txt`, `sessionInfo.txt` | Output of the main script |
| `ESENER_additional_results/` | Output of the additional script, with its own version and session records |
| `LICENSE`, `CITATION.cff` | Licence and citation details |

## Data

The microdata are not included and cannot be passed on. ESENER 2024 is distributed by the GESIS Data Archive as study ZA9058, version 2.0.0 (https://doi.org/10.4232/1.14721), under the GESIS usage regulations. To reproduce the results, register with GESIS and download the Stata file, `ZA9058_v2-0-0.dta`.

The metadata stored inside that file reads version 1.1.0 (2026-02-17), which is what `dataset_version.txt` records. The DOI carried by the same file is registered as version 2.0.0.

## Running the scripts

**Main script.** Create a folder named `data` in the repository folder and save the Stata file there. Set the repository folder as the working directory and run `source("esener_main_analysis.R")`. Output is written to a new `results` folder. Multiple imputation is the slowest step; setting `n_imp <- 0` near the top of the script skips it.

**Additional script.** Save the Stata file in your Downloads folder, open `esener_additional_analyses.R` in RStudio and click Source. It does not depend on the main script. Output is written to `Downloads/ESENER_additional_results`, and the run has finished when "Done" appears.

**Figure script.** Save the Stata file in your Downloads folder, open `esener_figures.R` in RStudio and click Source. It does not depend on the other scripts. Figures 1 to 4 are written to `Downloads/ESENER_figures`.

## Software

The results were produced in R 4.6.2 on Windows 11.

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

All three scripts install any package that is missing.

## Where the results are

| Manuscript item | Files |
| --- | --- |
| Figs 1 to 4 (drawings) | `esener_figures.R` |
| Fig. 2 | `table0_analytic_samples.csv` |
| Table 2 | `table1c_characteristics_by_gap.csv` |
| Table 3 | `table2_prevalence_by_size.csv` |
| Table 4 | `table3_primary_multilevel_OR.csv`, `table3_country_variance.csv` |
| Table 5 and Fig. 3 | `ESENER_additional_results/addE_assessment_coverage.csv`, `addF_coverage_predicted.csv` |
| Table 6 | `ESENER_additional_results/addG_specificity.csv`, `addG_coverage_matched_gaps.csv`, `addG_coverage_pooled.csv` |
| Table 7 | `ESENER_additional_results/addD_score_OR.csv`, `addD_score_predicted.csv` |
| Table 8 | `ESENER_additional_results/addA_matched_gaps_20plus.csv`, `addC_no_plan_no_measure.csv` |
| Fig. 4 | `table9b_country_specific_OR.csv`, `table9c_random_effects_pooled.csv` |
| Table S1 | `table0_analytic_samples.csv`, `table1b_countries.csv` |
| Table S2 | `table3b_missingness.csv`, `table3c_included_vs_excluded.csv`, `table3d_multiple_imputation.csv` |
| Table S3 | `table5_rep_elected_vs_employer.csv`, `table6_exposure_response.csv`, `table7_matched_gap_models.csv` |
| Table S4 | `table8_sensitivity.csv`, `table9d_pooled_by_method.csv` |
| Table S5 | `table9a_random_slopes.csv`, `table9b_country_specific_OR.csv`, `table9c_random_effects_pooled.csv` |
| Table S6 | `table9e_interaction_tests.csv`, `table9f_stratified_OR.csv` |
| Table S7 | `table4_standardised_predictions.csv`, `table2b_plan_by_hazard_count.csv` |
| Table S8 | `ESENER_additional_results/addB_sensitivity_all_terms.csv` |
| Table S9 | `ESENER_additional_results/addF_coverage_sensitivity.csv`, `addF_coverage_predicted.csv` |
| Table S10 | `ESENER_additional_results/addG_*.csv` |

## Notes

- The stress action plan and the other formal items (Q300 to Q303a) are asked only of establishments with 20 or more employees, so for these items the 10-49 size band of the survey is really 20-49.
- The random seed is set to 20241119.
- Other package versions may change the last decimals.

## Licence

The code is released under the MIT licence (see `LICENSE`). The ESENER data are not covered by it and remain subject to the GESIS usage regulations.

## Contact

Peace Chinenye Okeke, peaceokeke91@gmail.com
