# Heart Failure in Indonesia’s National Health Insurance (JKN), 2015-2024

ARC Working Paper No. 17, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/17/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-017-heart-failure/releases/tag/v1) (ARC-WP-017-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Heart failure is a chronic condition with frequent hospital admissions and early death. Drug therapy, dose titration and regular monitoring aim to prevent another admission (McDonagh et al., 2021). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), is the world’s largest single-payer scheme (Agustina et al., 2019). Little is known from JKN claims about the number of people served for heart failure, patterns of outpatient and hospital care, outcomes after admission, claims costs or equality of care. The analysis described heart failure in JKN claims from 2015 to 2024. Eight questions covered how many patients JKN served and how the number changed, who the patients were, how patients reached hospital, what care patients received, what happened after a first admission, spending, equality and comparison with other cardiovascular conditions.

<details><summary>Abstract</summary>

Background. Heart failure is a chronic condition with frequent hospital admissions and early death. Drug therapy, dose titration and regular monitoring aim to prevent another admission (McDonagh et al., 2021). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), is the world’s largest single-payer scheme (Agustina et al., 2019). Little is known from JKN claims about the number of people served for heart failure, patterns of outpatient and hospital care, outcomes after admission, claims costs or equality of care. The analysis described heart failure in JKN claims from 2015 to 2024. Eight questions covered how many patients JKN served and how the number changed, who the patients were, how patients reached hospital, what care patients received, what happened after a first admission, spending, equality and comparison with other cardiovascular conditions.

Methods. The analysis used the regular sample of BPJS Kesehatan Sample Data, a one per cent sample of households. The sample included 47,251 patients with 355,194 hospital claims coded I50 or hypertensive heart disease with heart failure (ICD-10), weighted to the national projection. Outcomes after a first admission, the route into care and admission rates came from raw claims and membership rows in the sample. The 95% confidence intervals account for the survey design. Spending was the verified amount of hospital claims. The descriptive analysis compares the exhibits with seven hypotheses.

Findings. The weighted number of patients served rose from 606,210 in 2017 to 1,183,884 in 2024 after a fall of 9.3% in 2020, and the served rate rose from 322.5 to 426.1 per 100,000 members. Of the patients, 56.6% are aged 55 to 74, and 60.3% appear in hospital outpatient care only. Death in hospital ends 8.13% of the inpatient episodes, 70.7% of the adults with a first admission were alive one year after the discharge year and 46.3% six years after, and 16.0% were readmitted within 30 days and 48.0% within one year. Of the patients discharged alive, 77.6% had an outpatient visit within 30 days, 3.0% in primary care alone. The verified amount of hospital claims reached IDR 4.54 trillion in 2024, with 77.3% for inpatient claims and the highest 5% of patients accounting for 44.3% of the amount. The served rate is 6,094.5 per 100,000 members in the non-worker segment and 894.7 in the regionally subsidised segment.

Interpretation. JKN serves a fast-growing number of patients for heart failure, mostly in hospital outpatient care. Patients admitted to hospital often die or return to hospital, while a quarter of first admissions follow a year with no primary care. The number served is a lower bound on the burden because people managed in primary care or never diagnosed leave no hospital claim. Death in hospital is a lower bound on death after a diagnosis. Claims lack ejection fraction, drug dose and date of death. Recorded survival is an upper bound because the death record is incomplete in the early years. The admission diagnosis is empty in the claims of 2015 and 2016, so the early counts are lower bounds. Four indicators would show whether care improves: readmission within 30 days and one year by segment and island group, the share of discharged patients seen within 30 days, the share of first admissions that follow a year with no primary care, and death in hospital within 30 days by age and severity.

Keywords: heart failure; national health insurance; claims data; readmission; survival; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `HF_JKN_Analysis.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (28 scripts in R, with the style files of the render; 33 files in all). |
| `outputs/` | 2 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 206 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `digest`, `dplyr`, `duckdb`, `ggalluvial`, `ggplot2`, `ggrepel`, `gt`, `jsonlite`, `knitr`, `patchwork`, `ragg`, `rmapshaper`, `scales`, `sf`, `stringr`, `survey`, `survival`, `svglite`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/00b_extract_outcomes.R`.
5. The render reads intermediate files written by the analysis steps (`fkrtl_cohort_claims.rds`, `fkrtl_cohort_dx.rds`, `fkrtl_hf_candidates.rds`, `fkrtl_icd3.rds`, `fktp_cohort_visits.rds`, `fktp_icd3.rds` and others); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render HF_JKN_Analysis.qmd`. The header comment of `HF_JKN_Analysis.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/17/ and update the suppression first.

## Disclosure control in the code

No count of people, claims, episodes or deaths under 10 may reach the paper, and the code enforces the rule each time
the paper is rendered, not only in this version:

- `code/R/sdc.R` is sourced by the number register: a registered count of 1 to 9 prints as "fewer than 10" in the text
  (numbers that are not counts of people, such as medians of days or numbers of checks, are listed in `SDC_KEEP`), and
  `sdc_fold()` folds the categories of a bar chart that hold fewer than 10 into a larger category;
- `paper/disclosure/gate.py` runs after every render (post-render step in `paper/_quarto.yml`). In every table it
  writes a count under 10 as `<10`, a value computed from it as `n<10`, and a further cell as `withheld` where a total
  or another printed number would reveal the hidden count by subtraction; it then stops the render with an error when a
  count under 10 is still written in the text or in a figure label. The phrases it accepts (proportions, category labels,
  definitions) are listed in `paper/disclosure/allow.json`;
- `.github/workflows/disclosure.yml` runs the same gate on every push and pull request (`gate.py --tree .`).

The gate needs Python 3 with `beautifulsoup4` (`pip install -r paper/disclosure/requirements.txt`).

## Disclosure check of the tables

Every table of the analysis was checked before it entered `outputs/`, and anything the check could not verify was left out. A table is kept only when it holds aggregates, with no row-level or person-level column; when every row that carries a number also carries the raw number of people it describes and that number is 10 or more; when every count cell is 10 or more; when no share implies a group of fewer than 10 people; and when no cell can be recovered by subtracting it from a total or from another published number of the paper or of another table.

<details><summary>Tables in outputs/ (2)</summary>

- `outputs/tables/J6b_trend_test.csv`
- `outputs/tables/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (206)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `followup/fu_cohort.csv`
- `followup/fu_curve.csv`
- `followup/fu_strata.csv`
- `followup/ra_lapse.csv`
- `followup/ra_strata.csv`
- `outcomes/adm_repeat_share.csv`
- `outcomes/adm_trend.csv`
- `outcomes/adm_year.csv`
- `outcomes/age_mix.csv`
- `outcomes/back.csv`
- `outcomes/back_group.csv`
- `outcomes/before.csv`
- `outcomes/cohort.csv`
- `outcomes/death_record.csv`
- `outcomes/death_record_group.csv`
- `outcomes/death_record_year.csv`
- `outcomes/def.csv`
- `outcomes/flow_nodes.csv`
- `outcomes/flow_steps.csv`
- `outcomes/flow_summary.csv`
- `outcomes/gap.csv`
- `outcomes/hr.csv`
- `outcomes/inc.csv`
- `outcomes/inc_allages.csv`
- `outcomes/inc_pooled.csv`
- `outcomes/inc_std_year.csv`
- `outcomes/km.csv`
- `outcomes/km_group.csv`
- `outcomes/km_nolapse.csv`
- `outcomes/km_year.csv`
- `outcomes/markov.csv`
- `outcomes/markov_entry.csv`
- `outcomes/mort_std.csv`
- `outcomes/strata.csv`
- `outcomes/trend_test.csv`
- `outcomes/xcheck.csv`
- `outcomes/xcheck_cells.csv`
- `outcomes/year_ci.csv`
- `pathway/path_dist.csv`
- `pathway/path_flow3.csv`
- `pathway/path_outcome.csv`
- `pathway/path_regular.csv`
- `pathway/path_steps.csv`
- `pathway/path_summary.csv`
- `pathway/sankey_links.csv`
- `pathway/sankey_nodes.csv`
- `tables/A1_year_total.csv`
- `tables/A1_year_type.csv`
- `tables/A2_cum_annual.csv`
- `tables/A2_prev_rate.csv`
- `tables/A2_prev_rate_tab.csv`
- `tables/A3_incidence.csv`
- `tables/A3b_subtype.csv`
- `tables/A3b_subtype_tab.csv`
- `tables/A4_year_age.csv`
- `tables/A4_year_age_wide.csv`
- `tables/A5_age_sex.csv`
- `tables/A5_pyramid.csv`
- `tables/A6_sex.csv`
- `tables/A7_geo_island.csv`
- `tables/A7_geo_prov.csv`
- `tables/B1_fktp_year.csv`
- `tables/B1_fktp_year_tab.csv`
- `tables/B2_coverage.csv`
- `tables/C1_care_level.csv`
- `tables/C2_care_year.csv`
- `tables/C3_sev_age.csv`
- `tables/C3_sev_fkl23.csv`
- `tables/C4_los_band.csv`
- `tables/C4_los_type.csv`
- `tables/C4_los_year.csv`
- `tables/C5_kelas_rs.csv`
- `tables/C5_ownership.csv`
- `tables/C6_dx_top.csv`
- `tables/D1_referrer_type.csv`
- `tables/D2_referral_geo.csv`
- `tables/D2_referral_geo_tab.csv`
- `tables/D3_referral_rate.csv`
- `tables/E1_mf_geo.csv`
- `tables/E1_mf_geo_tab.csv`
- `tables/E3_service_deserts.csv`
- `tables/F0_cardiac_context.csv`
- `tables/F0_cardiac_context_tab.csv`
- `tables/F0_cohort.csv`
- `tables/F1_cfr_age.csv`
- `tables/F1_cfr_age_tab.csv`
- `tables/F1_cfr_sex.csv`
- `tables/F1_cfr_type.csv`
- `tables/F2_cfr_sev.csv`
- `tables/F3_mort30_age.csv`
- `tables/F3_mort30_age_tab.csv`
- `tables/F3_mort30_sex.csv`
- `tables/F4_cfr_year.csv`
- `tables/F5_mort_overall.csv`
- `tables/F5_readmit.csv`
- `tables/F5_readmit_age.csv`
- `tables/F5_readmit_tab.csv`
- `tables/F5_readmit_year.csv`
- `tables/F6_table1.csv`
- `tables/G1_comorbid.csv`
- `tables/G2_comorbid_count.csv`
- `tables/H1_cost_year.csv`
- `tables/H1_cost_year_tab.csv`
- `tables/H2_cost_age.csv`
- `tables/H2_cost_age_tab.csv`
- `tables/H3_cost_icu.csv`
- `tables/H3_cost_island.csv`
- `tables/H3_cost_setting.csv`
- `tables/H4_cbg_top.csv`
- `tables/H5_pareto.csv`
- `tables/H5_vhc.csv`
- `tables/H5_vhc_tab.csv`
- `tables/I1_equity_seg.csv`
- `tables/I1_equity_seg_tab.csv`
- `tables/I2_served_island.csv`
- `tables/I3_served_prov.csv`
- `tables/I4_kelas_pt.csv`
- `tables/I4_served_age.csv`
- `tables/I5_repr_sex.csv`
- `tables/I_conc_index.csv`
- `tables/I_served_rate_seg.csv`
- `tables/I_ses_gradient.csv`
- `tables/J1_km.csv`
- `tables/J1b_death_record_year.csv`
- `tables/J1b_km_no_lapse_censoring.csv`
- `tables/J1b_km_year.csv`
- `tables/J1b_km_year_tab.csv`
- `tables/J1c_hazard_ratios.csv`
- `tables/J2_km_conditions.csv`
- `tables/J3_mort30_conditions.csv`
- `tables/J3b_mort30_age.csv`
- `tables/J4_readmit_conditions.csv`
- `tables/J4b_readmit_groups.csv`
- `tables/J4b_readmit_tab.csv`
- `tables/J4b_readmit_year.csv`
- `tables/J5_back_to_care.csv`
- `tables/J5_back_to_care_tab.csv`
- `tables/J5_followup_groups.csv`
- `tables/J5_followup_tab.csv`
- `tables/J5b_back_to_care.csv`
- `tables/J5b_back_to_care_tab.csv`
- `tables/J6_every_admission.csv`
- `tables/J6_outcome_trend.csv`
- `tables/J6_outcome_trend_tab.csv`
- `tables/J6c_admissions_year.csv`
- `tables/J6c_admissions_year_tab.csv`
- `tables/J6d_admissions_trend.csv`
- `tables/J7_definitions.csv`
- `tables/J8_reconciliation.csv`
- `tables/J8b_reconciliation_cells.csv`
- `tables/K1_markov.csv`
- `tables/K1_markov_entry.csv`
- `tables/K1_referral_chain.csv`
- `tables/K1b_markov_matrix.csv`
- `tables/K2_first_record_route.csv`
- `tables/K3_primary_care_before.csv`
- `tables/K3_primary_care_before_tab.csv`
- `tables/K4_flow_nodes.csv`
- `tables/K5_pathway_table.csv`
- `tables/K5_pathways.csv`
- `tables/K6_pathway_flow.csv`
- `tables/K6_pathway_year.csv`
- `tables/K7_pathway_regularity.csv`
- `tables/L1_inc_all_groups.csv`
- `tables/L1_inc_segment.csv`
- `tables/L2_inc_age_sex_island.csv`
- `tables/L3_service_all_groups.csv`
- `tables/L3_service_segment.csv`
- `tables/L4_outcome_all_groups.csv`
- `tables/L4_outcome_segment.csv`
- `tables/L5_outcome_island.csv`
- `tables/L6_age_mix.csv`
- `tables/L6_pathway_groups.csv`
- `tables/L7_death_record_group.csv`
- `tables/L8_pathway_groups_tab.csv`
- `tables/M1_inc_segment_year.csv`
- `tables/M2_gap_year.csv`
- `tables/M3_mort30_segment_year.csv`
- `tables/M3_segment_year_tab.csv`
- `tables/P10_typology.csv`
- `tables/P11_survival_3y_by_period.csv`
- `tables/P12_year_ci.csv`
- `tables/P13_pyramid_ci.csv`
- `tables/P14_visits_dist.csv`
- `tables/P1_outpatient_profile.csv`
- `tables/P2_outpatient_visits.csv`
- `tables/P2b_outpatient_gaps.csv`
- `tables/P3_setting_by_year.csv`
- `tables/P4_curve.csv`
- `tables/P4_time_to_first_admission.csv`
- `tables/P5_outpatient_spend.csv`
- `tables/P6_outpatient_only_share.csv`
- `tables/P7_death_recorded_by_group.csv`
- `tables/P8_served_rates.csv`
- `tables/P9_flow_counts.csv`
- `tables/S1_sens_pathway.csv`
- `tables/X1_cascade.csv`
- `tables/X1_cascade_tab.csv`
- `tables/X2_rj_intensity.csv`
- `tables/X2b_ri_intensity.csv`
- `tables/X3_decomp_cbg.csv`
- `tables/X3b_cfr_icu.csv`
- `tables/X4_icu_year.csv`
- `tables/X5_y2024.csv`
- `tables/case_rule_effect.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Heart Failure in Indonesia’s National Health Insurance (JKN), 2015-2024* (ARC Working Paper No. 17, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/17/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
