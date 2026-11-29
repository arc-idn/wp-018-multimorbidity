# Cardiometabolic Multimorbidity in Indonesia’s JKN, 2015-2024

ARC Working Paper No. 18, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/18/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-018-multimorbidity/releases/tag/v1) (ARC-WP-018-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Diabetes, hypertension, ischaemic heart disease, heart failure, stroke and chronic kidney disease often occur in the same person. Cardiovascular disease caused 18.6 million deaths worldwide in 2019 (Roth et al., 2020). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), is the largest single-payer scheme in the world (Agustina et al., 2019). Little is known from JKN claims about how many patients carry several of the six conditions, the order in which the conditions appear, how many hospital admissions follow, or what the combinations cost. The analysis described the six conditions in hospital claims from 2015 to 2024. Seven questions covered patients served, co-occurring conditions, the sequence of conditions, admissions, spending, place and membership, and comparison with the community.

<details><summary>Abstract</summary>

Background. Diabetes, hypertension, ischaemic heart disease, heart failure, stroke and chronic kidney disease often occur in the same person. Cardiovascular disease caused 18.6 million deaths worldwide in 2019 (Roth et al., 2020). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), is the largest single-payer scheme in the world (Agustina et al., 2019). Little is known from JKN claims about how many patients carry several of the six conditions, the order in which the conditions appear, how many hospital admissions follow, or what the combinations cost. The analysis described the six conditions in hospital claims from 2015 to 2024. Seven questions covered patients served, co-occurring conditions, the sequence of conditions, admissions, spending, place and membership, and comparison with the community.

Methods. The analysis used the regular sample of BPJS Kesehatan Sample Data, a one per cent sample of households. The sample included 203,355 patients with a hospital claim carrying a code for one of the six conditions, weighted to the national projection. Results from the patient file were recomputed and agree with the first calculation. The remaining results come from an earlier calculation of the same data and were not recomputed for this report. Spending was the verified amount of hospital claims. Community prevalence came from Riskesdas 2018 and the Indonesia Health Survey 2023. The analysis is descriptive and compares the findings with seven hypotheses.

Findings. The weighted number of patients served in a year rose from 2,791,120 in 2017 to 5,837,214 in 2024. Of the patients recorded over the ten years, 47.7% carry two or more conditions, and diabetes with hypertension is the most frequent pair, recorded in 18.5% of the patients. Hypertension opens the sequence for 35.2% of the patients, compared with 28.2% for diabetes. Admissions with a cardiometabolic code rise from 0.58 per patient with one condition to 3.16 per patient with four or more. Hospital claims cost IDR 40.2 trillion in 2024, and the highest 1% of patients carry 24.6% of the spending. Across provinces, the served rate ranges from 1,580 to 9,908 per 100,000 members, and measured hypertension affects 30.5% of adults in the community.

Interpretation. JKN serves a large and growing group of hospital patients who carry several cardiometabolic conditions, and patients with the most conditions account for a large share of admissions and spending. The number of patients served is a lower bound on the burden because people who never reach a hospital leave no claim. The order of conditions depends on the first claim date and the rule for ties. The count of potentially preventable admissions is an upper bound because the definition is broad. The hospital claims record no deaths, laboratory results or primary-care diagnoses. Five indicators would show whether care improves: the share of patients with two or more conditions, admissions per 100 patients on a narrow definition, mean spending per patient by number of conditions, the share of spending carried by the highest 1% of patients, and the served rate by province and membership segment.

Keywords: multimorbidity; cardiometabolic disease; national health insurance; claims data; hospital admission; health care costs; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `Multimorbidity_JKN_Analysis.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (15 scripts in R, with the style files of the render; 19 files in all). |
| `outputs/` | 14 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 26 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

**Indonesia Health Survey 2023 (SKI 2023) and Riskesdas (restricted).** The survey microdata are released by the Ministry of Health's Health Policy Agency (BKPK) on request through its data service (https://layanandata.kemkes.go.id), under the Ministry's terms of use. No row of the survey files is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `gt`, `haven`, `jsonlite`, `knitr`, `lubridate`, `patchwork`, `ragg`, `rmapshaper`, `scales`, `sf`, `svglite`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values; `ARC_DATAVERSE` points to the folder that holds the data files.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/sql_engine/engine_multimorbidity.R`.
5. The render reads intermediate files written by the analysis steps (`multimorbidity_aggregates.rds`, `multimorbidity_riskesdas.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render Multimorbidity_JKN_Analysis.qmd`. The header comment of `Multimorbidity_JKN_Analysis.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/18/ and update the suppression first.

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

<details><summary>Tables in outputs/ (14)</summary>

- `outputs/tables/cohort_flow.csv`
- `outputs/tables/cond_ever.csv`
- `outputs/tables/cost_mm.csv`
- `outputs/tables/entry_dist.csv`
- `outputs/tables/entry_outcome.csv`
- `outputs/tables/entry_outcome_table.csv`
- `outputs/tables/equity_age.csv`
- `outputs/tables/equity_segment.csv`
- `outputs/tables/equity_sex.csv`
- `outputs/tables/framework_fig1.csv`
- `outputs/tables/geo_island.csv`
- `outputs/tables/mm_dist.csv`
- `outputs/tables/pph_by_mm.csv`
- `outputs/tables/pph_year.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (26)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `exhibit_map.csv`
- `tables/cbg_top.csv`
- `tables/combo_top.csv`
- `tables/cond_prev_year.csv`
- `tables/cooccur.csv`
- `tables/cooccur_matrix.csv`
- `tables/cost_cond.csv`
- `tables/cost_year.csv`
- `tables/equity_segment_detail.csv`
- `tables/geo_mm.csv`
- `tables/mm_year.csv`
- `tables/pareto.csv`
- `tables/pph_dx.csv`
- `tables/progression_time.csv`
- `tables/readmit.csv`
- `tables/riskesdas_cond.csv`
- `tables/riskesdas_mm.csv`
- `tables/riskesdas_mm_table.csv`
- `tables/sens_entry_distribution.csv`
- `tables/sens_entry_pph.csv`
- `tables/sens_entry_ties.csv`
- `tables/served_rate_prov.csv`
- `tables/table1.csv`
- `tables/transition.csv`
- `tables/y2024_cond.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Cardiometabolic Multimorbidity in Indonesia’s JKN, 2015-2024* (ARC Working Paper No. 18, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/18/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
