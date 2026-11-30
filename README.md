# Congenital Anomalies in National Health Insurance, 2015-2024

ARC Working Paper No. 44, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 3 (Mothers, children and older people).

- Paper page: https://arcinstitute.or.id/working-papers/44/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-044-congenital-anomalies-jkn/releases/tag/v1) (ARC-WP-044-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Congenital anomalies cause an estimated 240,000 deaths among newborns within 28 days of birth each year. Heart defects are the most common severe type (van der Linde et al., 2011; World Health Organization, 2023). Indonesia counts about 50,000 newborns with a congenital heart defect a year, and few centres perform paediatric cardiac surgery (Rahmat & Wardana, 2025). Little is known from national health insurance scheme (JKN) claims about how many patients with a congenital anomaly JKN serves, at what age patients first reach JKN, how often claims record a surgical correction, what care costs and whether access is equal across membership segments and provinces.

<details><summary>Abstract</summary>

Background. Congenital anomalies cause an estimated 240,000 deaths among newborns within 28 days of birth each year. Heart defects are the most common severe type (van der Linde et al., 2011; World Health Organization, 2023). Indonesia counts about 50,000 newborns with a congenital heart defect a year, and few centres perform paediatric cardiac surgery (Rahmat & Wardana, 2025). Little is known from national health insurance scheme (JKN) claims about how many patients with a congenital anomaly JKN serves, at what age patients first reach JKN, how often claims record a surgical correction, what care costs and whether access is equal across membership segments and provinces.

Methods. The analysis used the 2015 to 2024 regular sample of the BPJS Kesehatan Sample Data, a one per cent sample of JKN households weighted to national projections. The cohort comprises 25,912 patients with a claim coded Q00 to Q99 in hospital or primary care or with a hospital claim for a cardiac or cleft correction package. The cohort represents 1,828,981 weighted patients. The paper describes the number and profile of patients served, age at first claim, geography, recorded corrections, care setting and referral, hospital stay, deaths in hospital, other diseases, the amount verified by BPJS Kesehatan, and equity across membership segments and provinces. The paper reports weighted estimates without tests of significance.

Findings. JKN served 272,061 weighted patients in 2024, compared with 233,036 in 2015, while the rate per 100,000 members fell to 97.9 from 148.6 because membership grew faster than the number of patients. Among patients with a recorded age, 9.3% made the first claim before the first birthday and 64.4% at 16 years or more. Among weighted patients, 47.2% had only hospital claims and 35.0% only primary-care claims. Claims record 51,795 weighted correction episodes in 2024, at a rate of 186 per million members. Claims recorded a correction for 10.4% of patients with a heart defect and 28.6% of patients with a cleft, while 81.5% of weighted patients with a correction package had no congenital code. Inpatient case fatality was 3.79%, highest in the chromosomal group at 23.61%, and the cleft group recorded fewer than 10 deaths. The verified amount for hospital claims totalled IDR 11,785.7 billion over ten years. Corrections made up 39.7% of the amount, and the costliest 10 per cent of patients accounted for 60.2%. The correction rate per 100,000 members was 160 in non-subsidised segments and 33 in subsidised segments.

Interpretation. Claims record patients who reach JKN late and mostly in hospital. Corrections and spending are concentrated in a few segments, provinces and patients. The number of patients is a lower bound of the number of people with an anomaly. Many patients with recorded corrections have no congenital code. Interpreting the correction series as a series of congenital corrections therefore requires a congenital code alongside the package.

Keywords: congenital anomalies; birth defects; congenital heart disease; national health insurance; claims data; surgical correction; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_congenital_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (18 scripts in R, with the style files of the render; 22 files in all). |
| `outputs/` | 1 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 44 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `lubridate`, `ragg`, `rmapshaper`, `sf`, `svglite`, `tibble`, `tidyr`, `tidyselect`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/engine_congenital.R`.
5. The render reads intermediate files written by the analysis steps (`congenital_anomalies_jkn_aggregates.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_congenital_EN.qmd`. The header comment of `report_congenital_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/44/ and update the suppression first.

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

<details><summary>Tables in outputs/ (1)</summary>

- `outputs/tables/F1_age_at_presentation.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (44)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A1_served_prev_per100k.csv`
- `tables/A2_diagnostic_subgroups.csv`
- `tables/A2_stable_cohort.csv`
- `tables/A3_age_sex.csv`
- `tables/A4_geo_island.csv`
- `tables/A4_geo_prov.csv`
- `tables/A5_correction_rate.csv`
- `tables/A5b_proc_type_year.csv`
- `tables/A5c_correction_coverage.csv`
- `tables/A5c_correction_coverage_tab.csv`
- `tables/A6_staged_procedures.csv`
- `tables/A7_daycase_share.csv`
- `tables/A8_dx_to_correction.csv`
- `tables/B1_fktp_dx.csv`
- `tables/B2_coverage.csv`
- `tables/C1_setting.csv`
- `tables/C2_los_class.csv`
- `tables/C2_surg_los.csv`
- `tables/C3_ownership.csv`
- `tables/D1_referral_rate.csv`
- `tables/D2_referrer.csv`
- `tables/D3_referral_geo.csv`
- `tables/E1_member_facility.csv`
- `tables/E2_out_of_district.csv`
- `tables/F1_cohort_flow.csv`
- `tables/F1b_age_by_subgroup.csv`
- `tables/F2_cfr_by_subgroup.csv`
- `tables/F3_mortality.csv`
- `tables/F4_continuity.csv`
- `tables/G1_comorbidity.csv`
- `tables/G2_comorbid_count.csv`
- `tables/H1_cost_year.csv`
- `tables/H2_cost_setting.csv`
- `tables/H3_pareto.csv`
- `tables/H4_cbg_top.csv`
- `tables/H5_cost_per_episode.csv`
- `tables/I1_representation_index.csv`
- `tables/I2_served_rate_prov.csv`
- `tables/I3_ses_gradient_congenital.csv`
- `tables/I3_ses_gradient_correction.csv`
- `tables/I4_correction_deserts.csv`
- `tables/I5_formal_equity.csv`
- `tables/Table1_characteristics.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Congenital Anomalies in National Health Insurance, 2015-2024* (ARC Working Paper No. 44, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/44/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
