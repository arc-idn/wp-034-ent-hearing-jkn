# Ear, nose and throat disease in Indonesia’s health insurance, 2015-2024

ARC Working Paper No. 34, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/34/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-034-ent-hearing-jkn/releases/tag/v1) (ARC-WP-034-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Ear, nose and throat (ENT) disease is common, and hearing loss alone affects about one person in five worldwide (GBD 2019 Hearing Loss Collaborators, 2021; Monasta et al., 2012). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for most ear, nose and throat care in Indonesia. Little is known from JKN claims about the number of members served, the conditions that bring members to care, the surgery the scheme pays for, the cost of care or the equality of access between members and between provinces. The analysis used JKN claims from 2015 to 2024 to describe ear, nose and throat disease. Eight questions covered the size and trend of the served population, patient profile and geography, the pathway into care, the main conditions, surgery, hospital stay and comorbidity, cost, and inequality.

<details><summary>Abstract</summary>

Background. Ear, nose and throat (ENT) disease is common, and hearing loss alone affects about one person in five worldwide (GBD 2019 Hearing Loss Collaborators, 2021; Monasta et al., 2012). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for most ear, nose and throat care in Indonesia. Little is known from JKN claims about the number of members served, the conditions that bring members to care, the surgery the scheme pays for, the cost of care or the equality of access between members and between provinces. The analysis used JKN claims from 2015 to 2024 to describe ear, nose and throat disease. Eight questions covered the size and trend of the served population, patient profile and geography, the pathway into care, the main conditions, surgery, hospital stay and comorbidity, cost, and inequality.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, about one per cent of members, weighted for national projections. A patient was a member with at least one primary-care or hospital claim coded ICD-10 H60 to H95 or J30 to J35, or a hospital claim in an ear, nose and throat surgical case-mix group. The cohort included 228,726 patients among 2,590,751 members. The analysis described served patients per 100,000 members, the route into care, surgery, length of stay, comorbidity among 95,301 patients with a hospital claim, hospital spending based on the verified amount, and inequality by membership segment and province. An anchor gate compared the sample with 89 published national values. The descriptive analysis interprets the exhibits against seven hypotheses in the framework.

Findings. The weighted number of patients served rose from 1.14 million in 2015 to 4.19 million in 2024, and the served rate rose from 728 to 1,507 per 100,000 members. Vertigo and inner-ear disease accounted for 34.6% of patients, otitis media for 22.7% and hearing loss for 3.1%. The primary care only group accounted for 58.7% of patients. Weighted surgical episodes rose from 53,659 in 2017 to 103,720 in 2024. Tonsil and adenoid work accounted for 60.0% of episodes, and the day-case share rose from 6.8% to 24.6%. Hospital spending based on the verified amount rose from IDR 556 billion in 2015 to IDR 2,695 billion in 2024. Inpatient claims accounted for 62.6% of hospital spending based on the verified amount, and the top 10 per cent of patients for 51.5%. The cumulative served rate was 7.2 times higher in Bali than in Papua. Salaried members were served at 3.3 times the rate of the nationally subsidised segment and received surgery at 5.3 times the rate. The weighted roster of the sample exceeded the published membership by 8.2% to 22.6%, so the weighted levels are orders of magnitude.

Interpretation. JKN claims show a rapidly growing number of members served for ear, nose and throat disease, mostly in primary care, mostly for conditions of balance and of the middle ear, and with unequal access between segments and provinces. The served rate is a floor under the disease because members who do not seek care and members whose diagnosis is not coded are absent. Hearing aids are not fee-for-service claim items, so the recorded share of hearing loss counts diagnostic contact, not treatment. The gaps between segments and between provinces are both wider for surgery than for consultation. The claims contain no audiogram, symptom score or record of hearing devices. Linking claims to the supply of hearing devices and tracking the served rate, the surgical rate and the day-case share by province and segment would allow monitoring of access to ear, nose and throat care.

Keywords: otitis media; hearing loss; vertigo; tonsillectomy; national health insurance; claims data; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_ent_hearing_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (16 scripts in R, with the style files of the render; 20 files in all). |
| `outputs/` | 9 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 93 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

**JKN membership and use statistics (public).** National totals of members and services come from the public statistics of the National Social Security Council (DJSN).

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `ggrepel`, `gt`, `jsonlite`, `knitr`, `lubridate`, `scales`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/sql_engine/01_engine_ent_hearing.R`, `code/R/sql_engine/02_anchor_gate.R`.
5. The render reads intermediate files written by the analysis steps (`ent_hearing_jkn_aggregates.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_ent_hearing_EN.qmd`. The header comment of `report_ent_hearing_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/34/ and update the suppression first.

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

<details><summary>Tables in outputs/ (9)</summary>

- `outputs/tables/T09_diagnostic_mix.csv`
- `outputs/tables/T10_served_prevalence.csv`
- `outputs/tables/T11_incidence.csv`
- `outputs/tables/T17_care_route.csv`
- `outputs/tables/T18_island_patients.csv`
- `outputs/tables/T36_primary_care_year.csv`
- `outputs/tables/T63_named_gaps.csv`
- `outputs/tables/framework_fig1.csv`
- `outputs/tables/prev-year_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (93)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/T02_membership_level.csv`
- `tables/T03_province_share.csv`
- `tables/T04_papua_adjudication.csv`
- `tables/T05_ward_class_share.csv`
- `tables/T06_utilisation_level.csv`
- `tables/T07_utilisation_rate.csv`
- `tables/T08_cohort_flow.csv`
- `tables/T12_subgroup_year.csv`
- `tables/T13_stable_cohort.csv`
- `tables/T14_table1.csv`
- `tables/T15_table1_denominators.csv`
- `tables/T16_representation.csv`
- `tables/T19_island_rate.csv`
- `tables/T20_province_rate.csv`
- `tables/T21_district_distribution.csv`
- `tables/T22_member_facility.csv`
- `tables/T23_member_facility_province.csv`
- `tables/T24_surgery_volume.csv`
- `tables/T25_surgery_type.csv`
- `tables/T26_surgery_type_year.csv`
- `tables/T27_surgery_tier.csv`
- `tables/T28_daycase.csv`
- `tables/T29_dx_to_surgery.csv`
- `tables/T30_surgery_rate_province.csv`
- `tables/T31_otitis_paediatric.csv`
- `tables/T32_csom.csv`
- `tables/T33_hearing_year.csv`
- `tables/T34_hearing_age.csv`
- `tables/T35_vertigo_year.csv`
- `tables/T37_primary_care_diagnosis.csv`
- `tables/T38_setting_split.csv`
- `tables/T39_utilisation_by_level.csv`
- `tables/T40_los_group.csv`
- `tables/T41_los_class.csv`
- `tables/T42_referral_rate.csv`
- `tables/T43_referrer_type.csv`
- `tables/T44_referral_geography.csv`
- `tables/T45_emergency.csv`
- `tables/T46_inhospital_deaths.csv`
- `tables/T47_mortality.csv`
- `tables/T48_comorbidity.csv`
- `tables/T49_comorbidity_count.csv`
- `tables/T50_visit_gap.csv`
- `tables/T51_cost_year.csv`
- `tables/T51a_claimed_verified_year.csv`
- `tables/T52_cost_setting.csv`
- `tables/T53_pareto.csv`
- `tables/T54_case_mix_groups.csv`
- `tables/T55_surgery_cost_year.csv`
- `tables/T56_surgery_cost_per_episode.csv`
- `tables/T57_surgery_los.csv`
- `tables/T58_ownership.csv`
- `tables/T59_equity_segment.csv`
- `tables/T60_equity_segment_surgery.csv`
- `tables/T61_concentration_index.csv`
- `tables/T62_reading_rules.csv`
- `tables/T64_reproducibility.csv`
- `tables/T65_engine_metadata.csv`
- `tables/cohort_fig1.csv`
- `tables/comorbid_fig1.csv`
- `tables/corrections.csv`
- `tables/cost-perpatient_fig1.csv`
- `tables/cost-setting_fig1.csv`
- `tables/cost-year_fig1.csv`
- `tables/coverage_fig1.csv`
- `tables/csom_fig1.csv`
- `tables/daycase_fig1.csv`
- `tables/district_fig1.csv`
- `tables/emergency_fig1.csv`
- `tables/hearing_fig1.csv`
- `tables/hypothesis_verdict.csv`
- `tables/incidence_fig1.csv`
- `tables/island-rate_fig1.csv`
- `tables/los_fig1.csv`
- `tables/mfgeo_fig1.csv`
- `tables/pareto_fig1.csv`
- `tables/prov-rate_fig1.csv`
- `tables/referral_fig1.csv`
- `tables/repr_fig1.csv`
- `tables/revision_history.csv`
- `tables/segshare_fig1.csv`
- `tables/ses-surg_fig1.csv`
- `tables/ses_fig1.csv`
- `tables/strata_fig1.csv`
- `tables/subgrp_fig1.csv`
- `tables/surg-cost_fig1.csv`
- `tables/surg-prov_fig1.csv`
- `tables/surg-vol_fig1.csv`
- `tables/surgtier_fig1.csv`
- `tables/surgtype_fig1.csv`
- `tables/table1_fig1.csv`
- `tables/util_fig1.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Ear, nose and throat disease in Indonesia’s health insurance, 2015-2024* (ARC Working Paper No. 34, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/34/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
