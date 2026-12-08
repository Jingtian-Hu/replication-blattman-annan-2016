# Replication and extension of Blattman and Annan (2016)

Jingtian Hu. POLS GU4724 Experimental Research, Columbia University, Fall 2026. Replication Assignment.

Blattman, Christopher, and Jeannie Annan. 2016. "Can Employment Reduce Lawlessness and Rebellion? A Field Experiment with High-Risk Men in a Fragile State." *American Political Science Review* 110 (1): 1–17. https://doi.org/10.1017/S0003055415000520

The essay reproduces Tables 3 and 4 of the article and extends the analysis following Gerber and Green (2012), *Field Experiments: Design, Analysis, and Interpretation*.

## Contents

```
run_all.R                one command that reruns the analysis and rebuilds the PDF
replication.Rmd          essay source (R Markdown); reads results/results.rds
Hu_Replication_Assignment_GU4724.pdf   the essay as submitted (knitted from replication.Rmd), with appendix and full code listing
code/
  analysis.R             the only script the essay depends on; writes results/results.rds
  exploratory/           side analyses that are not reported in the essay (see below)
data/
  analysis_final.dta     authors' analysis file (1,274 respondents x 3,105 variables)
  LMA final.do           authors' Stata do-file; analysis.R reads the covariate lists from it
  LMA_analysis_final_codebook.xls   authors' codebook
  published_estimates.csv   estimates printed in Tables 3 and 4 of the article (replication check only)
docs/
  IPA Liberia Data Documentation.pdf
  Baseline Survey-July 2009.pdf
results/
  results.rds            every number, table and figure input used by the essay
  session_info.txt       R and package versions of the run that produced results.rds
```

The article itself is not redistributed here; it is available at the DOI above.

## Main findings

**Replication.** All reported cells of Tables 3 and 4 are reproduced; the largest discrepancy is 0.0005.

Inference beyond the replication uses randomization inference throughout: p-values test the sharp null of no effect, and 95% confidence intervals invert tests of a constant effect. The authors' village-clustered standard errors appear only where their estimates are reproduced and in the comparison of inference methods.

**New findings** (Sections 2 and 3 of the essay). The article already reports that total hours of work were unchanged, that illicit hours fell while farm hours rose, and that few men left illicit work altogether. The extensions build on those results.

1. *Where the hours changed.* The share of men doing any illicit work is unchanged, while the share working more than 20 or 30 illicit hours a week falls by about 7 percentage points. The cutoffs were not specified in advance; all six are shown, and with a Bonferroni correction across them the fall at 30 hours is at the margin of significance (adjusted p = 0.050).
2. *For whom.* The fall in mining is concentrated among men whose main income was mining at baseline (-12.6 hours a week against 0.3 among others in a regression with the interaction and block indicators; interaction RI p = 0.010). Six interactions were examined, so the Bonferroni threshold is 0.008 and the result is exploratory.
3. *Mechanisms.* The article reports no significant effects on socialization outcomes. Those null results are precise: for peer group quality, aggressive behavior, approval of violence and theft the 95% confidence intervals lie within about ±0.2 SD. A weakening of ties to commanders cannot be excluded (-0.12 SD, interval reaching -0.24).

**Robustness** (Section 4; none of these changes the published conclusions).

- *Noncompliance.* Of 586 offered men, 154 never attended and one man attended without an offer. The offer raised attendance by 0.765. The CACE on illicit hours is -3.70 a week, about a quarter of what Compliers would have worked without the program (14.5 hours). It reaches zero only if the offer alone cut Never-Takers' illicit work by 11.6 hours a week, two thirds of what they worked.
- *Attrition.* Missingness is 8.5% without an offer and 7.7% with one and is not predicted by treatment-by-covariate interactions. Inverse-probability weighting and trimming bounds leave the estimates almost unchanged. The authors tracked a random half of the men not found in the first round before the other half; using that half as a double sample lowers effective missingness from 8.1% to 4.9%, leaves the estimates in place and roughly halves the width of the extreme-value bounds.
- *Balance.* The joint balance test in the authors' do-file (assignment on all covariates, no block dummies, village-clustered F) rejects decisively under conventional inference (F = 20.5 among the 1,123 men). Against its randomization distribution the same statistic has p = 0.39; tests that respect the blocked design give RI p = 0.21 and 0.29.
- *Inference, specification, assignment coding.* Randomization inference, unclustered HC2 standard errors, seven alternative specifications (covariate sets, the Lin estimator, block inverse-probability weights) and assignment coded by the initial lottery draw give similar estimates. The estimates do not differ detectably between the two program sites.

**Limits** (Section 5; these qualify the published conclusions).

- No single recruitment proxy survives a Bonferroni or a simulation-based (Westfall-Young) correction, so the recruitment result rests on the summary index, as the authors' own reading of Table 4 implies.
- The design has 80% power for effects of about 0.18 control-group SD. The null on mining hours cannot exclude a reduction of 3.4 hours a week, 33% of the control mean, and the spillover test has little power.
- The effect on illicit hours is less secure than the effect on farming: its p-value lies between 0.038 and 0.055 across the three methods of inference, its RI p-value exceeds 0.05 in four of the seven specifications, and extreme-value bounds for attrition include zero.
- Outcomes are self-reported, and the CACE applies to the three quarters of men who attend when offered.

## How to reproduce

Software used: R 4.3.3 with haven 2.5.4, dplyr 1.1.4, tidyr 1.3.1, ggplot2 3.4.4, estimatr 1.0.2, randomizr 2.0.1, ri2 0.5.0, knitr 1.45, kableExtra 1.4.0, patchwork 1.2.0, rmarkdown 2.25, and a LaTeX distribution for the PDF.

From this folder, one command reproduces everything from the raw files:

```
Rscript run_all.R            # runs code/analysis.R (about 7 minutes), then knits the essay and saves it as Hu_Replication_Assignment_GU4724.pdf
```

The two steps can also be run separately:

```
Rscript code/analysis.R                                    # writes results/results.rds and results/session_info.txt
Rscript -e 'rmarkdown::render("replication.Rmd")'          # writes replication.pdf; run_all.R renames it to Hu_Replication_Assignment_GU4724.pdf
```

What makes the run reproducible:

- **Raw inputs only.** `analysis.R` reads the authors' data file and do-file exactly as archived on Harvard Dataverse and checks their MD5 checksums (`analysis_final.dta`: `d72a61c3d9d9fe2dad2d585aa52c0e27`; `LMA final.do`: `2e5e6cbb42b7355051f86752b208b791`). No data are typed into the code.
- **The authors' specification is read, not retyped.** The covariate list and the outcome lists of Tables 3 and 4 are parsed from the globals defined in `LMA final.do`.
- **One seed.** All random draws (randomization inference, permutation tests) follow from `set.seed(20261119)` at the top of `analysis.R`. Running the script twice gives identical `results.rds` contents.
- **No numbers typed into the essay.** Every number, table and figure in `replication.Rmd` is computed from `results/results.rds`. The file knits from the stored results; if `results/results.rds` is missing it runs `code/analysis.R` first.
- **Versions recorded.** `results/session_info.txt` lists the R and package versions of the archived run.

Randomization inference uses 10,000 within-block re-draws of offers. Set `SIMS` in the environment for a quick run, for example `SIMS=1000 Rscript code/analysis.R`; p-values then differ slightly from the essay.

## Where each result comes from

| Essay | Section of `code/analysis.R` | Objects in `results.rds` |
|---|---|---|
| 1 Design and replication; Figure 1; Table 1 | 1, 7d | `flow_detail`, `pub_check`, `max_abs_dev` |
| 2 What the program changed, and for whom; Figures 2, 3; Table 2 | 6, 7e, 10a, 10b | `tbud`, `thr`, `var_test`, `hte`, `sub`, `sub3` |
| 3 Mechanisms; Figure 4 | 10e | `chan` |
| 4 Robustness, summary; Figure 5 | 3, 4, 7a, 8 | `ri_tab`, `se_cmp`, `spec`, `att_tab` |
| 4.1 Noncompliance; Tables 3, 4; Figure 6 | 2, 3c, 10c, 10d | `shares`, `pi_nt`, `first_stage`, `comp_y0`, `cace_alt`, `takeup`, `takeup_fit`, `prof8`, `excl` |
| 4.2 Attrition; Figure 7; Figure A3 | 4, 7c | `att_rates`, `att_fit`, `att_F`, `att_tab`, `miss_full`, `miss_ds`, `trk`, `trk_test`, `late_int` |
| 4.3 Inference, specification, assignment coding; Figures 8, 9, 10, A1, A2; Tables 5, A1, A2, A4 | 3, 3b, 7a, 8, 9, 10g | `balance`, `balance_authors`, `balance_ipw`, `std_diff`, `block_tab`, `ri_tab`, `ri_null`, `se_cmp`, `spec`, `dist_dat`, `repl_F`, `repl_bal`, `n_repl_all`, `site_tab`, `site_n` |
| 5 Limits; Figure 11; Table A3 | 5, 7b, 10f | `mc`, `mde`, `spill`, `spill_n` |
| 6 Conclusion | 10c | `takeup_miner` |

## Data

Source: Blattman, Christopher, and Jeannie Annan. Replication data for "Can Employment Reduce Lawlessness and Rebellion?" Innovations for Poverty Action, Harvard Dataverse, https://doi.org/10.7910/DVN/11R0LX (released under CC0). The files in `data/` and `docs/` are unmodified copies from that archive.

Analysis sample: men (`female == 0`) interviewed at endline (`sample == 1`), N = 1,025 of 1,123 men, in 68 randomization blocks and 107 villages.

| Variable | Meaning |
|---|---|
| `assigned_final` | Offered a place in the program (authors' assignment indicator; used throughout) |
| `assigned_initial` | Drawn in the initial lottery, before places were re-offered (robustness check) |
| `offered` | Offer actually delivered |
| `treated_1d`, `treated_graduate`, `treated_totdays` | Attended at least one day; graduated; days attended |
| `S_*` | Randomization block dummies (site x rank x community) |
| `cluster` | Baseline village (clustering unit for standard errors) |
| `satp` | Program site (0 = Bong, 1 = Sinoe) |
| `unfound_phase1`, `phase2`, `phase3` | Endline tracking phases |
| `actillicit4whrs_v27d_end`, `actminingact4whrs7d_end`, `actownagricultural4whrs7d_end` | Weekly hours in illicit extraction, mining, farming |
| `agrengagednowdum_end`, `economic_index1_end`, `mobil_ic_z_end` | Engaged in agriculture; income index; mercenary recruitment index |

Baseline covariates are the 86 variables in the do-file's `controls_main` list (after dropping collinear columns, as Stata does).

## Exploratory scripts

The scripts in `code/exploratory/` print to the console and are independent of `analysis.R`. Run them from this folder, for example `Rscript code/exploratory/replacement_balance.R`. None of their results is reported in the essay unless noted.

| Script | Question | Result |
|---|---|---|
| `replacement_balance.R` | Were the 100 men offered places after others declined a random subset of men not drawn at first? | Balanced on 7 of 8 prognostic covariates; 18 points more likely to report illicit work at baseline. A shorter version is in the essay (Table A4). |
| `replacement_second_lottery.R` | What do the men offered places later reveal when compared with men never offered? Do results hold in blocks without replacement? | Engagement in agriculture +0.21 (permutation p = 0.006), recruitment index -0.38 (p = 0.05) in 22 blocks; in the 670 men from blocks without replacement the main estimates are unchanged. |
| `spillover_within_and_across_villages.R` | Do outcomes of offered and non-offered men, or of men in other villages of the same block, vary with village saturation? | No distance data exist. Among offered men the recruitment index is lower where more co-villagers were offered places (RI p = 0.033, one of 16 tests); other exposure measures are null. Takes several minutes. |
| `additional_checks.R` | Partial treatment, bounds on effect variance, Bayesian updating, and first versions of the power, site and test-statistic checks | CACE bounds are tight (-3.70 to -3.89) because only 26 men attended without graduating; variance bounds are wide; the remaining checks appear in the essay in final form. |

## Notes

- Standard errors clustered by village with `se_type = "stata"` reproduce the published ITT standard errors; `iv_robust` with `CR0` reproduces the published TOT standard errors.
- The published cells used for the comparison in Table 1 are stored in `data/published_estimates.csv`, transcribed from Tables 3 and 4 of the article. They are used only to check the replication (largest absolute difference 0.0005).
- Men not found at endline are coded `sample == 0`. Attrition analyses use all 1,123 men less those who died.
- Assignment probabilities differ across blocks. Averages taken across blocks without block fixed effects (Complier and Never-Taker means, the Never-Taker share, balance statistics, outcome distributions) use block inverse-probability weights and the blocks that contain both offered and non-offered men.
- Randomization inference for regression estimators uses the Frisch-Waugh-Lovell form of the estimate; for the Lin and inverse-probability-weighted specifications, whose design matrix or weights depend on the assignment, the estimator is recomputed for every re-draw. The initial lottery, the tracking order and the interference test use separate random streams.
- The interference test measures each man's exposure by the share of other men in his village offered places, counting all men in the village, including those not found at endline. Its randomization inference re-draws offers among all men from a separate random stream, so that adding or removing it leaves every other result unchanged.
