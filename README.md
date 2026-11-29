# Pneumonia in Indonesia’s National Health Insurance, 2015-2024

ARC Working Paper No. 6, version 1 (29 November 2026). ARC Research Center, Infectious Disease. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/6/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-006-pneumonia/releases/tag/v1) (ARC-WP-006-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Pneumonia and other lower respiratory infections are a leading cause of death in young children and older adults. Indonesia accounts for a large share of the childhood burden (GBD 2016 Lower Respiratory Infections Collaborators, 2018; McAllister et al., 2019). The national insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for hospital care and primary-care capitation around pneumonia. Little is known from JKN claims about the number of people served for pneumonia, patient characteristics, care used, the severity and outcome of hospital care, cost or equality of use. The study used eight research questions to describe pneumonia and acute lower respiratory infection in JKN claims from 2015 to 2024.

<details><summary>Abstract</summary>

Background. Pneumonia and other lower respiratory infections are a leading cause of death in young children and older adults. Indonesia accounts for a large share of the childhood burden (GBD 2016 Lower Respiratory Infections Collaborators, 2018; McAllister et al., 2019). The national insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for hospital care and primary-care capitation around pneumonia. Little is known from JKN claims about the number of people served for pneumonia, patient characteristics, care used, the severity and outcome of hospital care, cost or equality of use. The study used eight research questions to describe pneumonia and acute lower respiratory infection in JKN claims from 2015 to 2024.

Methods. The study used the regular sample (a 1% household sample) of the BPJS Kesehatan Sample Data, weighted for national projections. A case is a patient with at least one primary-care or hospital claim coded ICD-10 J12 to J18 or J20 to J22. The cohort contains 130,987 patients among 2,590,751 members. The analysis described annual counts of patients served, the served rate per 100,000 members and patient profiles by age, sex and diagnostic group. Diagnostic codes were compared with the community surveys of 2018 and 2023. Other measures included primary care and hospital use, length of stay, severity, case fatality in hospital, readmission within 30 days and conditions recorded with pneumonia. The analysis used the verified amount for hospital cost and described representation and served rate by membership segment, province and island. Descriptive analysis tested the framework hypotheses.

Findings. The weighted number of patients served rose from 750,622 in 2015 to 1,927,677 in 2024, after falling to 964,794 in 2021. The served rate was 680 per 100,000 members in 2023. Children younger than five years made up 13.2% of patients versus 1.7% of members, while adults aged 60 years and older made up 23.8% of patients versus 16.7% of members. The unspecified code J18 accounted for 95.8% of hospital claims with pneumonia in 2024. The community surveys used two different questions and showed 2.01% in 2018 and 0.48% in 2023. Of the patients, 56.9% appeared in hospital claims only, 33.6% in primary-care claims only and 9.5% at both levels. The median stay was 4 days. Case fatality in hospital was 8.9%, 1.7% among children aged 1 to 4 years and 15.4% among adults aged 60 years and older. Of the admissions, 4.6% were followed by a pneumonia admission within 30 days. Among patients with a hospital claim, 25.5% had hypertension recorded and 22.1% had chronic obstructive pulmonary disease recorded. The verified amount of hospital claims was IDR 8.1 trillion in 2024. Inpatient claims accounted for 96.2% of the amount, and the highest 10% of patients carried 51.0% of the amount. The served rate was 19.95 per 1,000 members in the national-budget subsidised segment, against 53.17 among self-paying members. The rate was 1,712 per 100,000 in Maluku-Papua, against 3,540 in Sumatra.

Interpretation. JKN claims describe a large, growing and unequally distributed population served for pneumonia, concentrated in infants and older adults. The claims cannot name the cause or show whether the population served is the population in need. Claims record contact with claim-filing services. Nearly all hospital claims carry an unspecified diagnosis. The community surveys cannot establish a trend. Case fatality counts deaths in hospital only, and served rates by province and segment describe use, not need. Pathogen and imaging results, an immunisation record linked to claims, counts of all visits and household wealth would allow monitoring of the share of pneumonia preventable by vaccination, outcomes after discharge and equity of access.

Keywords: pneumonia; lower respiratory infection; national health insurance; claims data; hospital care; case fatality; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_pneumonia_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (17 scripts in R, with the style files of the render; 21 files in all). |
| `outputs/` | 8 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 97 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `forcats`, `ggplot2`, `gt`, `haven`, `jsonlite`, `knitr`, `lubridate`, `openxlsx`, `ragg`, `readxl`, `rmapshaper`, `scales`, `sf`, `survey`, `svglite`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values; `ARC_DATAVERSE` points to the folder that holds the data files.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`.
5. The render reads intermediate files written by the analysis steps (`djsn_members.rds`, `fkrtl_pn_claims.rds`, `fktp_pn_claims.rds`, `member_latest.rds`, `member_pn.rds`, `pneumonia_comparability_age.rds` and others); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_pneumonia_EN.qmd`. The header comment of `report_pneumonia_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/6/ and update the suppression first.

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

<details><summary>Tables in outputs/ (8)</summary>

- `outputs/age_dist.csv`
- `outputs/geo_island.csv`
- `outputs/inp_by_age.csv`
- `outputs/tables/age_dist.csv`
- `outputs/tables/cohort_flow.csv`
- `outputs/tables/framework_fig1.csv`
- `outputs/tables/inp_by_age.csv`
- `outputs/tables/prev_year_total.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (97)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `age_sex.csv`
- `cbg_top.csv`
- `cfr_by_age.csv`
- `cfr_by_group.csv`
- `cfr_inp.csv`
- `cohort_flow.csv`
- `comorbid.csv`
- `comorbid_count.csv`
- `cost_by_age.csv`
- `cost_group.csv`
- `cost_median_year.csv`
- `cost_setting.csv`
- `cost_year.csv`
- `coverage.csv`
- `district_prev.csv`
- `dx_detail.csv`
- `emergency_year.csv`
- `fktp_dx.csv`
- `fktp_year.csv`
- `genpop_dist.csv`
- `genpop_prov.csv`
- `genpop_seg.csv`
- `geo_prov.csv`
- `icu_proxy.csv`
- `incidence.csv`
- `j18_share_year.csv`
- `los.csv`
- `los_class.csv`
- `mf_geo.csv`
- `mort_inhosp.csv`
- `mort_pstv18.csv`
- `ownership.csv`
- `pareto.csv`
- `prev_year.csv`
- `prev_year_total.csv`
- `readmission.csv`
- `referral_geo.csv`
- `referral_rate_year.csv`
- `referrer_type.csv`
- `repr_index.csv`
- `served_rate_island.csv`
- `served_rate_prov.csv`
- `ses_gradient.csv`
- `ses_gradient_inp.csv`
- `setting_split.csv`
- `severity_dist.csv`
- `strata_patient.csv`
- `table1.csv`
- `table1_n.csv`
- `tables/age_sex.csv`
- `tables/cbg_top.csv`
- `tables/cfr_by_age.csv`
- `tables/cfr_by_group.csv`
- `tables/comorbid.csv`
- `tables/comorbid_count.csv`
- `tables/comparability.csv`
- `tables/cost_by_age.csv`
- `tables/cost_group.csv`
- `tables/cost_setting.csv`
- `tables/cost_year.csv`
- `tables/cost_year_tab.csv`
- `tables/coverage.csv`
- `tables/dx_detail.csv`
- `tables/emergency_year.csv`
- `tables/fktp_year.csv`
- `tables/immun_coverage.csv`
- `tables/j18_share.csv`
- `tables/los.csv`
- `tables/los_class.csv`
- `tables/mf_geo.csv`
- `tables/mort_inhosp.csv`
- `tables/ownership.csv`
- `tables/pareto.csv`
- `tables/prev_year.csv`
- `tables/readmission.csv`
- `tables/referral_geo.csv`
- `tables/referral_rate.csv`
- `tables/referrer_type.csv`
- `tables/repr_index.csv`
- `tables/riskesdas_prev.csv`
- `tables/served_rate_island.csv`
- `tables/served_rate_prov.csv`
- `tables/service_deserts.csv`
- `tables/service_deserts_tab.csv`
- `tables/ses_gradient.csv`
- `tables/ses_gradient_inp.csv`
- `tables/setting_split.csv`
- `tables/severity_dist.csv`
- `tables/table1.csv`
- `tables/table1_n.csv`
- `tables/treatment_gap.csv`
- `tables/util_year.csv`
- `tables/vaccine_preventable.csv`
- `util_year.csv`
- `vprev.csv`
- `vprev_summary.csv`

</details>

## How to cite

ARC Research Center, Infectious Disease (2026). *Pneumonia in Indonesia’s National Health Insurance, 2015-2024* (ARC Working Paper No. 6, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/6/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
