# Where Work Pays — Project Outline

**Lens:** Geographic Divide — "Urban vs. Rural Wealth Engines"
**Datasets:** QCEW 2024 county wages (`bls_qcew_county.csv` + `bls_qcew_benchmarks.csv`), OEWS May 2024 metro & national wages (`bls_oews_msa.csv`, `bls_oews_national.csv`)
**Sectors:** Tech & Information (51), Finance & Insurance (52) vs. Mining & Oil/Gas (21), Manufacturing (31-33)

Legend: `[x]` done · `[ ]` to do · `[~]` partially done

---

## Progress at a Glance

| Step | Description | Status |
|---|---|---|
| 0 | Lens & research questions | Done |
| 1 | Data acquisition (`fetch_bls_data.R`) | Done |
| 2 | Load, clean & engineer features (top of `app.R`) | Done |
| 3 | Tab 1 — Overview & Data Audit | Done |
| 4 | Tab 2 — Task 3 + six charts | Done |
| 5 | Tab 3A — Hypothesis test | Done |
| 6 | Tab 3B — `lm()` model & live predictor | Done |
| 7 | Test, submit, deploy, video | Partial (team recording and course submission pending) |

---

## Setup

- [x] Install R 4.6.2 (winget) — `C:\Program Files\R\R-4.6.2\bin` (not on PATH; use RStudio or the full path)
- [x] Install packages: httr2, jsonlite, tidyverse, readxl, scales, broom, shiny, shinydashboard, ggridges, usmap
- [x] Flatten repo layout (`app.R`, `fetch_bls_data.R`, `data/` at root; removed `306/`, `__MACOSX`, `.DS_Store`)
- [x] Add `.gitignore`
- [x] Track the project and downloaded CSVs in GitHub (`aryangkabe/DataScienceFinal`)

## Step 0 — Lens & Research Questions

- [x] Choose lens: Geographic Divide, Urban vs. Rural sector bundle
- [x] Write 5 research questions (shown on Tab 1):
  1. Where are the highest-paying counties for each sector — do Tech/Finance peak in large hubs while Mining/Manufacturing peak in rural counties?
  2. How big is the "typical county" (unweighted median) vs. "typical worker" (weighted average) gap per sector, and what does it reveal about concentration?
  3. Do county weekly wages differ significantly across Census regions and county size tiers?
  4. Across metros, does occupational specialization (location quotient) go with higher pay, and how large are metro pay premiums?
  5. How well do workplace size, business count, and sector predict a county's weekly wage?

## Step 1 — Data Acquisition (`fetch_bls_data.R`)

- [x] Set `qcew_industries` to 10 (Total), 51, 52, 21, 31_33
- [x] Save official US000 + statewide benchmark rows → `data/bls_qcew_benchmarks.csv`
- [x] Fix `read_csv()` literal-data deprecation warning (`I()`)
- [x] Run script — produced:
  - `bls_qcew_county.csv` (12,197 rows)
  - `bls_qcew_benchmarks.csv` (269 rows)
  - `bls_oews_msa.csv` (150,176 rows)
  - `bls_oews_national.csv` (1,403 rows)
  - `bls_timeseries.csv` (1,584 rows — downloaded but not used by this lens)

## Step 2 — Load, Clean & Engineer Features (top of `app.R`)

**QCEW**
- [x] Read FIPS/industry codes as character (leading zeros preserved)
- [x] Drop 999/000 non-county rows (178 rows) and PR/VI territories (249 rows)
- [x] Join `state_lookup` (state abbreviation + Census region)
- [x] Guard against non-positive values (0 found)
- [x] Separate `us_bench` (US000) and `state_bench` (XX000) — never summed with counties
- [x] County names via `usmap::fips_info()` with FIPS fallback
- [x] Document county counts per sector (Mining far fewer — suppression)
- [x] Flag small areas (< 50 workers) and > 99th-percentile wage / workplace-size outliers

**OEWS**
- [x] One `o_group` per object (`detailed` national, `detailed` + `major` metro)
- [x] Drop Puerto Rico metros (1,494 rows); join region via `prim_state`
- [x] Shorten metro names ("San Jose-Sunnyvale-Santa Clara, CA" → "San Jose, CA")
- [x] Flag missing `tot_emp`/`loc_quotient` (`has_emp`), employment floor `tot_emp >= 500` (`meets_floor`), top-coded p90
- [x] Join national median → Metro Pay Premium (%)

**Engineered features**
- [x] `workers_per_estab`, `county_size` (rural / mid-size / large hub), `sector_share_pct`, `county_lq`, `wage_vs_us_pct`, `log_wkly_wage`
- [x] `spread_ratio`, `pay_gap`, `pay_skew`, `soc_family`, `metro_premium_pct`

**Audit outputs**
- [x] `audit_tbl` (13 checks, counts computed live) and `features_tbl`
- [x] `filter_choices` set to the 4 sector labels
- [x] Add `bls_timeseries.csv` 2025-10-01 gap audit; missing values remain NA and are documented rather than imputed

## Step 3 — Tab 1: Overview & Data Audit

- [x] Title, lens description, research questions
- [x] Data audit table + summary text
- [x] Engineered features table + summary text
- [x] 3 KPI cards (`kpi_overview_1..3`) — counties/sector rows, metros analyzed, and workers covered by the 4 sectors

## Step 4 — Tab 2: Interactive Data Story & Charts

**Sidebar controls**
- [x] Sector dropdown (`selected_industry`) and min county employment slider
- [x] State picker, county-size filter, occupation dropdown, metro employment floor slider, and log-scale toggle

**Task 3 — Typical County vs. Typical Worker**
- [x] Per sector: unweighted county median, weighted avg = `sum(total_annual_wages) / (52 * sum(annual_avg_emplvl))`, gap %
- [x] KPI cards (`kpi_total_emp`, `kpi_weighted_avg`, `kpi_unweighted_med`)
- [x] Summary table (`task3_table`)
- [x] US000 verification: compare county-summed weighted avg vs. `us_bench$us_wkly_wage`
- [x] Insight text for weighted vs. unweighted county wages

**Charts (6+ distinct types, each with title/subtitle/units/caption + insight)**
- [x] Chart 1 — Violin + boxplot of county weekly wages by sector, with weighted-average marker (Task 3)
- [x] Chart 2 — Choropleth county map of weekly wage for selected sector (`usmap`)
- [x] Chart 3 — Ridgeline of county wages by county size tier (`ggridges`)
- [x] Chart 4 — Bubble scatter of metro specialization and pay for a selected occupation and employment floor
- [x] Chart 5 — Dumbbell chart of the 12 widest reported p10–p90 annual pay ranges, filterable by occupation family
- [x] Chart 6 — Grouped bar chart of weighted and unweighted weekly wages by Census region for the selected sector
- [ ] (Optional) Chart 7 — Strip/jitter of median pay by SOC family sized by employment

## Step 5 — Tab 3A: Hypothesis Test (top of `app.R`, STEP 2 in template)

- [x] One-way ANOVA of log weekly Information wages across Census regions
- [x] Display H0 and H1 in plain English
- [x] Show test name, regions, and sample sizes
- [x] Display F statistic, p-value, and decision at α = 0.05
- [x] Explain the result and test assumptions in plain language

## Step 6 — Tab 3B: `lm()` Model & Live Predictor (bottom of `server`, fit once)

- [x] Fit `log(annual_avg_wkly_wage) ~ log(workers_per_estab) + log(annual_avg_estabs) + industry_clean` once per session
- [x] Rationale and fitted equation card
- [x] KPI cards for N, R², adjusted R², F statistic, and p-value
- [x] Coefficient table (`broom::tidy`) with plain-language interpretations
- [x] Linear trend plot with `geom_smooth(method = "lm")`
- [x] Residuals vs. fitted plot with zero line and limitations notes
- [x] Prediction inputs for sector, establishments, and workers per establishment
- [x] Back-transform the fitted geometric mean and its 95% confidence interval, then compare with the sector county median and US000 benchmark
- [x] Prediction plot with sector wage distribution and benchmark markers
- [x] Verify all four sectors, reactive predictions, input validation, and model outputs with `shiny::testServer()`

## Step 7 — Finish & Submit

- [x] Verify local Shiny startup and that the dashboard responds over HTTP
- [x] Replace all remaining `TODO` text in `app.R`
- [x] Exercise all six chart outputs, the test, and the live predictor with `shiny::testServer()`
- [x] Inspect all six default chart renders for label overlap, units, and BLS source captions
- [x] Run `shiny::runApp()` and confirm the dashboard loads. The R 4.6.1 verification environment emitted package-build version warnings for binaries built under R 4.6.2.
- [ ] Submit zip or GitHub link (`fetch_bls_data.R`, `app.R`, `data/`)
- [ ] (Extra credit +0.5) `renv.lock` → Posit Connect Cloud deploy (note: R 4.6.2 installed; Connect supports up to 4.6.0 — may need 4.5.x)
- [ ] Record ≤ 10-minute video; every team member explains their part (−2 pts if missing)

---

## Rubric Tracker (20 pts)

| Item | Pts | Status |
|---|---|---|
| Introduction & research questions | 2 | Done |
| Data cleaning & preparation | 3 | Done |
| 6 distinct chart types | 6 | Implemented and render-tested |
| Task 3 weighted vs. unweighted + US000 check | 1 | Done |
| Hypothesis test | 2 | Done |
| `lm()` model & live predictor | 4 | Done |
| Written insights & narrative | 2 | Done |
| Extra credit: Posit Connect deploy | +0.5 | To do |
| Video (required, −2 if missing) | — | To do |
