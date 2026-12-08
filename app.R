# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom"))
#   1. Download the BLS CSVs into `data/` (run once in Terminal):
#        Rscript fetch_bls_data.R
#   2. Do NOT rename this file - leave it named `app.R` right next to the `data/`
#      folder so RStudio's green "Run App" button and `shiny::runApp()` find it.
#   3. Launch the app using either method:
#      (a) RStudio (easiest): Open `app.R` and click the green "Run App" button
#          at the top-right of the script editor.
#      (b) R Console (the `>` prompt - NOT bash/Terminal!):
#          - In RStudio: click the "Console" tab (bottom-left pane with the `>`
#            prompt), set your working directory (Session -> Set Working
#            Directory -> To Source File Location), then type:
#              shiny::runApp()
#          - From a system Terminal (macOS / Linux / Windows): first `cd` into
#            your project folder, type `R` and press Enter to open the
#            interactive R Console (`>`), then type:
#              shiny::runApp()
#            (Type `q()` to exit the R Console when finished. Do NOT type
#            `shiny::runApp()` directly into bash/Terminal.)
#      To stop the app, click the red Stop icon in RStudio (or press Ctrl+C).
#   4. Fill in your R code at each clearly marked `# TODO (STEP 1..7)` section.
#
# All responsive CSS (side-by-side KPI cards, smooth right-pane scrolling,
# mobile/narrow sidebar overlay, and auto-resizing plots) is ALREADY built in -
# you do NOT need to write any CSS! (You are welcome to customize the styling
# or design a different dashboard layout if you like, but it is not required.)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)
library(usmap)
library(ggridges)

# Shared colorblind-safe ggplot2 theme (feel free to customize)
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#4a5568", size = base_size - 0.8, margin = margin(b = 8)),
      plot.caption     = element_text(color = "#718096", size = base_size - 2.5, hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base_size - 0.8),
      legend.position  = "top",
      plot.margin      = margin(10, 18, 10, 10)
    )
}

# Helper placeholder plot so the starter app runs cleanly before you add charts
placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 4.5, color = "#718096", fontface = "italic") +
    theme_void()
}

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
# Use with QCEW via: mutate(state_fips = str_sub(area_fips, 1, 2)) |> left_join(state_lookup, by = "state_fips")
state_lookup <- tibble(
  state_fips = c(
    "01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
    "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
    "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
    "50","51","53","54","55","56"
  ),
  state_abbr = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  region = c(
    "South","West","West","South","West","West","Northeast","South","South","South","South","West","West","Midwest","Midwest",
    "Midwest","Midwest","South","South","Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West","Midwest","West","Northeast",
    "Northeast","West","Northeast","South","Midwest","Midwest","South","West","Northeast","Northeast","South","Midwest","South","South","West",
    "Northeast","South","West","South","Midwest","West"
  )
)

# ==============================================================================
# TODO (STEP 1): LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
# ==============================================================================
# Put your data-loading, auditing, cleaning, and feature-engineering R code
# right here in the TOP section of app.R (above `ui <-` and `server <-`).
# No separate .Rmd or extra script is needed! Code up here runs ONCE when the
# app starts, and every object you create is automatically available inside
# `server()` below.
#
# Choose at least 2 BLS datasets from `data/` that match your Task 1 lens.
# IMPORTANT: Never call install.packages() or live BLS APIs inside app.R!
#
# 1a. Uncomment and load the CSVs you plan to use from `data/`:
# --- YOUR CODE HERE (STEP 1a: Load CSVs from data/) --------------------------
# Lens: Geographic Divide - "Urban vs. Rural Wealth Engines"
#   QCEW 2024 county wages (Tech 51, Finance 52, Mining/Oil & Gas 21, Manufacturing 31-33)
#   + OEWS May 2024 metro & national occupational wages.
# FIPS / area / SOC codes are forced to character so leading zeros survive ("01001").
qcew_col_types <- cols(
  area_fips = col_character(), industry_code = col_character(),
  qtr = col_character(), .default = col_guess()
)
oews_col_types <- cols(
  area = col_character(), occ_code = col_character(), naics = col_character(),
  prim_state = col_character(), .default = col_guess()
)

qcew_raw       <- read_csv("data/bls_qcew_county.csv",     col_types = qcew_col_types, show_col_types = FALSE)
qcew_bench_raw <- read_csv("data/bls_qcew_benchmarks.csv", col_types = qcew_col_types, show_col_types = FALSE)
oews_msa_raw   <- read_csv("data/bls_oews_msa.csv",        col_types = oews_col_types, show_col_types = FALSE)
oews_nat_raw   <- read_csv("data/bls_oews_national.csv",   col_types = oews_col_types, show_col_types = FALSE)
# --- END STEP 1a -------------------------------------------------------------

# 1b. TODO (Task 2): Write your data audit, cleaning, and feature-engineering code here!
#   - Audit missing values (e.g., 2025-10-01 time-series gaps, OEWS hourly/top-coded NAs)
#   - Filter non-county rows ending in 000/999 and territories (> "56") in QCEW
#   - Filter to ONE o_group level in OEWS (e.g., "detailed" or "major") because OEWS
#     stacks nested summary levels (total/major/minor/broad/detailed) in one table,
#     so summing without filtering o_group double-counts the same workers up to 5x!
#   - Guard against zero/non-positive values and apply employment floors where needed
#   - Engineer derived features for your chosen focus area (e.g., Real_Wage,
#     quits_to_layoffs, workers_per_estab, spread_ratio, pay_skew, Metro Pay Premium)
# --- YOUR CODE HERE (STEP 1b: Clean, Audit & Engineer Features) --------------

# ---- QCEW: county rows only, 50 states + DC ---------------------------------
# fetch_bls_data.R already kept county-level rows (agglvl 70/74) and dropped
# "N" (disclosure-suppressed) rows. Here we also drop:
#   - unknown/unassigned counties ending in 999 (and any statewide 000 rows)
#   - Puerto Rico (72) and Virgin Islands (78), which sit outside state_lookup
#   - non-positive employment / establishments / wages (guards ratios & logs)
industry_labels <- c(
  Information_Tech_Media    = "Tech & Information (51)",
  Finance_Insurance         = "Finance & Insurance (52)",
  Manufacturing             = "Manufacturing (31-33)",
  Mining_Oil_Gas_Extraction = "Mining & Oil/Gas (21)"
)
hub_sectors <- c("Information_Tech_Media", "Finance_Insurance")

qcew_geo <- qcew_raw |>
  filter(
    !str_detect(area_fips, "(000|999)$"),
    str_sub(area_fips, 1, 2) <= "56"
  ) |>
  mutate(state_fips = str_sub(area_fips, 1, 2)) |>
  inner_join(state_lookup, by = "state_fips")

# County names for chart labels (CT's 2022 planning-region FIPS may be absent
# from usmap, so fall back to a FIPS label)
county_names <- suppressWarnings(usmap::fips_info(unique(qcew_geo$area_fips))) |>
  transmute(area_fips = fips, county_name = paste0(str_remove(county, " County$"), ", ", abbr))

# Official BLS benchmark rows (US000 national + XX000 statewide), kept separate
# from county rows so they are never double-counted
us_bench <- qcew_bench_raw |>
  filter(area_fips == "US000") |>
  transmute(
    industry_label,
    us_estabs      = annual_avg_estabs,
    us_emp         = annual_avg_emplvl,
    us_total_wages = total_annual_wages,
    us_wkly_wage   = annual_avg_wkly_wage
  )
us_total_emp <- us_bench$us_emp[us_bench$industry_label == "Total_All_Industries"]

state_bench <- qcew_bench_raw |>
  filter(str_detect(area_fips, "000$"), area_fips != "US000") |>
  mutate(state_fips = str_sub(area_fips, 1, 2)) |>
  inner_join(state_lookup, by = "state_fips")

# All-industries county totals: used as the county-size denominator below
qcew_total_clean <- qcew_geo |>
  filter(industry_label == "Total_All_Industries", annual_avg_emplvl > 0) |>
  left_join(county_names, by = "area_fips") |>
  mutate(county_name = coalesce(county_name, paste0("FIPS ", area_fips, ", ", state_abbr)))

county_totals <- qcew_total_clean |>
  select(area_fips, county_total_emp = annual_avg_emplvl, county_total_wkly_wage = annual_avg_wkly_wage)

qcew_clean <- qcew_geo |>
  filter(
    industry_label != "Total_All_Industries",
    annual_avg_emplvl > 0, annual_avg_estabs > 0, annual_avg_wkly_wage > 0
  ) |>
  left_join(county_totals, by = "area_fips") |>
  left_join(select(us_bench, industry_label, us_emp, us_wkly_wage), by = "industry_label") |>
  left_join(county_names, by = "area_fips") |>
  mutate(
    county_name       = coalesce(county_name, paste0("FIPS ", area_fips, ", ", state_abbr)),
    industry_clean    = factor(unname(industry_labels[industry_label]), levels = industry_labels),
    sector_type       = if_else(industry_label %in% hub_sectors, "Metro-hub sector", "Rural/industrial sector"),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs,
    log_wkly_wage     = log(annual_avg_wkly_wage),
    sector_share_pct  = 100 * annual_avg_emplvl / county_total_emp,
    county_lq         = (annual_avg_emplvl / county_total_emp) / (us_emp / us_total_emp),
    wage_vs_us_pct    = 100 * (annual_avg_wkly_wage / us_wkly_wage - 1),
    county_size       = cut(
      county_total_emp,
      breaks = c(-Inf, 10000, 100000, Inf), right = FALSE,
      labels = c("Rural / small (<10k jobs)", "Mid-size (10k-100k jobs)", "Large hub (100k+ jobs)")
    ),
    small_area = annual_avg_emplvl < 50
  ) |>
  group_by(industry_clean) |>
  mutate(
    wage_outlier = annual_avg_wkly_wage > quantile(annual_avg_wkly_wage, 0.99),
    wpe_outlier  = workers_per_estab > quantile(workers_per_estab, 0.99)
  ) |>
  ungroup()

# ---- OEWS national: detailed occupations only -------------------------------
# OEWS stacks total/major/minor/broad/detailed levels in one table; each level
# sums to the same ~154M workers, so every chart uses exactly one o_group.
soc_families <- oews_nat_raw |>
  filter(o_group == "major") |>
  transmute(soc_major = str_sub(occ_code, 1, 2), soc_family = str_remove(occ_title, " Occupations$"))

add_wage_features <- function(df) {
  df |>
    mutate(
      soc_major      = str_sub(occ_code, 1, 2),
      occ_short      = str_trunc(occ_title, 40),
      top_coded_p90  = is.na(a_pct90) & !is.na(a_pct10),
      spread_ratio   = a_pct90 / a_pct10,
      pay_gap        = a_pct90 - a_pct10,
      pay_skew       = (a_mean - a_median) / a_median
    ) |>
    left_join(soc_families, by = "soc_major")
}

oews_nat_clean <- oews_nat_raw |>
  filter(o_group == "detailed") |>
  add_wage_features()

# ---- OEWS metro: 50 states + DC, detailed + major levels --------------------
# Drop Puerto Rico metros, shorten hyphenated names
# ("San Jose-Sunnyvale-Santa Clara, CA" -> "San Jose, CA"), and protect
# single-city hyphenated names like Winston-Salem.
shorten_metro <- function(x) {
  x |>
    str_replace_all("Winston-Salem", "Winston~Salem") |>
    str_replace("^([^-,]+)[^,]*,\\s*([A-Z]{2}).*$", "\\1, \\2") |>
    str_replace_all("~", "-")
}

oews_msa_geo <- oews_msa_raw |>
  filter(prim_state %in% state_lookup$state_abbr) |>
  left_join(select(state_lookup, prim_state = state_abbr, region), by = "prim_state") |>
  mutate(metro_short = shorten_metro(area_title))

# Metro Pay Premium joins each metro's detailed occupation to the U.S. median.
# ~3,000 rows lack tot_emp / loc_quotient (suppressed) and tiny metros produce
# extreme LQs (up to ~366), so has_emp and meets_floor (tot_emp >= 500) flag
# rows usable in scatter plots and models.
oews_msa_clean <- oews_msa_geo |>
  filter(o_group == "detailed") |>
  add_wage_features() |>
  left_join(
    select(oews_nat_clean, occ_code, a_median_nat = a_median, tot_emp_nat = tot_emp),
    by = "occ_code"
  ) |>
  mutate(
    metro_premium_pct = 100 * (a_median - a_median_nat) / a_median_nat,
    has_emp           = !is.na(tot_emp) & !is.na(loc_quotient),
    meets_floor       = has_emp & tot_emp >= 500
  )

oews_msa_major <- oews_msa_geo |>
  filter(o_group == "major") |>
  add_wage_features()

# ---- Data audit summary (shown on Tab 1) ------------------------------------
n_states_mining <- n_distinct(qcew_clean$state_abbr[qcew_clean$industry_label == "Mining_Oil_Gas_Extraction"])
county_counts   <- qcew_clean |> count(industry_clean)
county_count_txt <- paste0(county_counts$industry_clean, ": ", comma(county_counts$n), collapse = "; ")

audit_tbl <- tribble(
  ~Dataset, ~`Audit Check`, ~Result, ~`How It Was Handled`,
  "QCEW county", "Unknown/unassigned county rows (FIPS ending 999)",
    comma(sum(str_detect(qcew_raw$area_fips, "999$"))),
    "Dropped with end-anchored regex (000|999)$",
  "QCEW county", "Puerto Rico / Virgin Islands rows (state FIPS > 56)",
    comma(sum(str_sub(qcew_raw$area_fips, 1, 2) > "56")),
    "Dropped - analysis covers 50 states + DC",
  "QCEW county", "Statewide totals (000) & US000 in county file",
    comma(sum(str_detect(qcew_raw$area_fips, "000$"))),
    "None present; official US000/state rows kept in a separate benchmark file",
  "QCEW county", "Non-positive employment, establishments, or wages",
    comma(sum(qcew_raw$annual_avg_emplvl <= 0 | qcew_raw$annual_avg_estabs <= 0 | qcew_raw$annual_avg_wkly_wage <= 0)),
    "Guard filter (> 0) before ratios and log(wage)",
  "QCEW county", "Counties reported per sector (disclosure suppression)",
    county_count_txt,
    paste0("Mining appears in far fewer counties (", n_states_mining, " states) - many are suppressed or have none"),
  "QCEW county", "Small-area noise: sector rows with < 50 workers",
    comma(sum(qcew_clean$small_area)),
    "Flagged (small_area); sidebar employment floor filters them",
  "QCEW county", "Upper-tail outliers (> 99th pct wage or workplace size)",
    paste0(sum(qcew_clean$wage_outlier), " wage / ", sum(qcew_clean$wpe_outlier), " size"),
    "Flagged (wage_outlier, wpe_outlier) and annotated rather than deleted",
  "OEWS metro", "Puerto Rico metro rows",
    comma(sum(!oews_msa_raw$prim_state %in% state_lookup$state_abbr)),
    "Dropped to match QCEW's 50 states + DC",
  "OEWS metro & national", "SOC hierarchy levels stacked in one table",
    paste0("National: ", paste(count(oews_nat_raw, o_group)$o_group, collapse = "/"),
           " each sum to ~", comma(round(sum(oews_nat_raw$tot_emp[oews_nat_raw$o_group == "detailed"], na.rm = TRUE) / 1e6)), "M workers"),
    "Filtered to one o_group per chart (detailed jobs or major families)",
  "OEWS metro", "Missing tot_emp / loc_quotient (detailed)",
    comma(sum(!oews_msa_clean$has_emp)),
    "Excluded from bubble/scatter plots and models (has_emp flag)",
  "OEWS metro", "Tiny-metro rows below 500 workers (detailed)",
    comma(sum(oews_msa_clean$has_emp & !oews_msa_clean$meets_floor)),
    paste0("Employment floor tot_emp >= 500 (max raw LQ = ", round(max(oews_msa_clean$loc_quotient, na.rm = TRUE)), ")"),
  "OEWS metro", "Top-coded 90th pct (a_pct90 = NA, >= $239,200)",
    comma(sum(oews_msa_clean$top_coded_p90)),
    "Flagged; dropped from dumbbell/spread_ratio views",
  "OEWS national", "Missing a_median / a_pct90 / h_median (detailed)",
    paste0(sum(is.na(oews_nat_clean$a_median)), " / ", sum(is.na(oews_nat_clean$a_pct90)), " / ", sum(is.na(oews_nat_clean$h_median))),
    "Use annual columns (hourly NA for teachers, pilots); drop NA before charts"
)

features_tbl <- tribble(
  ~Feature, ~Dataset, ~Formula, ~`What It Measures`,
  "workers_per_estab", "QCEW", "annual_avg_emplvl / annual_avg_estabs", "Average workplace size in a county-sector",
  "county_size", "QCEW", "County all-industry jobs: <10k / 10k-100k / 100k+", "Urban-vs-rural proxy (rural, mid-size, large hub)",
  "sector_share_pct", "QCEW", "100 x sector jobs / county total jobs", "Local job mix - how much of the county economy the sector is",
  "county_lq", "QCEW + US000", "(sector jobs / county jobs) / (U.S. sector jobs / U.S. jobs)", "County specialization in a sector (> 1 = concentrated)",
  "wage_vs_us_pct", "QCEW + US000", "100 x (county wage / U.S. sector wage - 1)", "County pay premium vs. the official national sector wage",
  "region / state_abbr", "QCEW, OEWS", "Join state_lookup on state FIPS or prim_state", "Census region & state for geographic comparisons",
  "Metro Pay Premium (%)", "OEWS metro + national", "100 x (a_median_msa - a_median_nat) / a_median_nat", "What a metro pays for the same job vs. U.S. median",
  "spread_ratio / pay_gap", "OEWS", "a_pct90 / a_pct10 and a_pct90 - a_pct10", "Career earnings upside within an occupation",
  "pay_skew", "OEWS", "(a_mean - a_median) / a_median", "Top-heaviness of pay"
)
# --- END STEP 1b -------------------------------------------------------------

filter_choices <- levels(qcew_clean$industry_clean)

# ==============================================================================
# TODO (STEP 2): RUN YOUR STATISTICAL HYPOTHESIS TEST (Task 5A)
# ==============================================================================
# Run your Module 18 statistical hypothesis test here (t.test, aov, chisq.test,
# or cor.test). Note: Linear regression model building (lm()) goes LAST in
# STEP 7 at the bottom of server(), after your EDA charts!
#
# Pattern:
#   my_test <- aov(your_outcome ~ your_group, data = your_clean_df)  # or t.test / chisq.test / cor.test
#   my_test_summary <- broom::tidy(my_test)
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test) --------------------


# --- END STEP 2 --------------------------------------------------------------


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "Where Work Pays", titleWidth = 260),

  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),

    # --- Sidebar Filters for Tab 2 (Charts) ---
    # TODO (STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", "Category / Sector Filter", choices = filter_choices),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50),
        selectInput(
          "selected_state", "State",
          choices = c("All states" = "All", sort(unique(qcew_clean$state_abbr))),
          selected = "All"
        ),
        selectInput(
          "selected_county_size", "County Size",
          choices = c("All size tiers" = "All", levels(qcew_clean$county_size)),
          selected = "All"
        ),
        selectInput(
          "selected_occupation", "Occupation",
          choices = sort(unique(oews_nat_clean$occ_title[!is.na(oews_nat_clean$a_median)])),
          selected = sort(unique(oews_nat_clean$occ_title[!is.na(oews_nat_clean$a_median)]))[1]
        ),
        sliderInput("metro_emp_floor", "Metro Occupation Employment Floor", min = 0, max = 5000, value = 500, step = 250),
        checkboxInput("log_wages", "Use log scale for wage distributions", value = FALSE)
      )
    ),

    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("After exploring the EDA charts, inspect your hypothesis test, fit lm() in STEP 7, review diagnostics, and test live predictions on this tab.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),

    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS)."
    )
  ),

  dashboardBody(
    # --------------------------------------------------------------------------
    # PRE-BUILT RESPONSIVE CSS & JS (OPTIONAL TO EDIT)
    # You are welcome to customize or build a different dashboard layout,
    # but it is not required. Fixes: (1) Side-by-side equal-height KPI cards,
    # (2) Smooth scrolling when sidebar opens, (3) Overlay sidebar on narrow
    # screens so plots never clip, and (4) Auto-resize plots on sidebar toggle.
    # --------------------------------------------------------------------------
    tags$head(
      tags$style(HTML("
        /* Modern clean header & light pill-based sidebar navigation */
        .skin-blue .main-header .logo {
          background-color: #1e3a5f;
          font-weight: 700;
          letter-spacing: -0.01em;
          border-right: 1px solid rgba(255, 255, 255, 0.08);
        }
        .skin-blue .main-header .logo:hover { background-color: #172e4d; }
        .skin-blue .main-header .navbar {
          background-color: #1e3a5f;
          box-shadow: 0 1px 4px rgba(15, 23, 42, 0.12);
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: #172e4d; }

        .skin-blue .main-sidebar,
        .skin-blue .left-side {
          background-color: #ffffff !important;
          border-right: 1px solid #e2e8f0;
          color: #334155;
        }
        .sidebar-section-label {
          padding: 16px 18px 6px 18px;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.08em;
          text-transform: uppercase;
          color: #94a3b8;
        }
        .skin-blue .sidebar-menu { padding: 0 10px; }
        .skin-blue .sidebar-menu > li { margin-bottom: 4px; }
        .skin-blue .sidebar-menu > li > a {
          color: #334155;
          font-size: 13.5px;
          font-weight: 500;
          border-left: none !important;
          border-radius: 8px;
          padding: 10px 12px;
          transition: background-color 0.15s ease, color 0.15s ease;
        }
        .skin-blue .sidebar-menu > li > a .fa,
        .skin-blue .sidebar-menu > li > a .fas,
        .skin-blue .sidebar-menu > li > a .far {
          width: 20px;
          color: #64748b;
          margin-right: 6px;
        }
        .skin-blue .sidebar-menu > li:hover > a {
          background-color: #f1f5f9 !important;
          color: #0f172a !important;
        }
        .skin-blue .sidebar-menu > li.active > a {
          background-color: #eff6ff !important;
          color: #1d4ed8 !important;
          font-weight: 600;
          box-shadow: inset 3px 0 0 #2563eb;
        }
        .skin-blue .sidebar-menu > li.active > a .fa,
        .skin-blue .sidebar-menu > li.active > a .fas,
        .skin-blue .sidebar-menu > li.active > a .far {
          color: #2563eb;
        }
        .sidebar-filter-card {
          background-color: #f8fafc;
          border: 1px solid #e2e8f0;
          border-radius: 10px;
          margin: 14px 12px 10px 12px;
          padding: 12px 12px 6px 12px;
          color: #1e293b;
        }
        .sidebar-card-title {
          font-size: 11.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          color: #475569;
          margin-bottom: 10px;
          padding-bottom: 6px;
          border-bottom: 1px solid #e2e8f0;
        }
        .sidebar-filter-card .shiny-input-container {
          padding: 0 !important;
          margin-bottom: 12px !important;
          width: 100% !important;
        }
        .sidebar-filter-card label,
        .sidebar-filter-card .control-label {
          color: #334155 !important;
          font-size: 12.5px;
          font-weight: 600;
        }
        .sidebar-filter-card .radio label,
        .sidebar-filter-card .checkbox label {
          font-weight: 400;
          color: #334155 !important;
        }
        .sidebar-footer-note {
          margin: 14px 14px 20px 14px;
          padding-top: 12px;
          border-top: 1px solid #e2e8f0;
          font-size: 11.5px;
          line-height: 1.45;
          color: #64748b;
        }

        .kpi-row {
          display: flex;
          flex-wrap: nowrap;
          gap: 14px;
          margin: 0 0 18px 0;
          align-items: stretch;
        }
        .kpi-row > div {
          flex: 1 1 0;
          min-width: 0;
          width: auto !important;
          float: none !important;
          padding: 0 !important;
          display: flex;
        }
        .kpi-row .shiny-html-output > div {
          width: 100% !important;
          float: none !important;
          padding: 0 !important;
        }
        .kpi-row .small-box {
          width: 100%;
          margin-bottom: 0 !important;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .kpi-row .small-box .inner { padding: 12px 14px; }
        .kpi-row .small-box h3 {
          font-size: clamp(18px, 2vw, 28px);
          margin: 0 0 6px 0;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        .kpi-row .small-box p { font-size: 13px; margin: 0; line-height: 1.3; }
        @media (max-width: 680px) {
          .kpi-row { flex-wrap: wrap; }
          .kpi-row > div { flex: 1 1 46%; }
        }

        html, body {
          height: auto !important;
          min-height: 100%;
          overflow-y: auto !important;
          overflow-x: hidden;
        }
        .wrapper {
          height: auto !important;
          min-height: 100vh;
          overflow: visible !important;
        }
        .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1050; }
        .main-sidebar {
          position: fixed !important;
          top: 0; bottom: 0;
          overflow-y: auto !important;
          z-index: 1040;
        }
        .content-wrapper, .right-side {
          padding-top: 50px;
          min-height: 100vh !important;
          height: auto !important;
          overflow-x: auto !important;
          overflow-y: visible !important;
          box-sizing: border-box;
        }
        @media (min-width: 768px) {
          .content-wrapper, .right-side { margin-left: 260px; }
          .sidebar-collapse .content-wrapper,
          .sidebar-collapse .right-side { margin-left: 0 !important; }
        }
        @media (max-width: 767px) {
          body.sidebar-open { overflow-y: auto !important; }
          .sidebar-open .content-wrapper,
          .sidebar-open .right-side {
            -webkit-transform: none !important;
            transform: none !important;
            margin-left: 0 !important;
          }
          .sidebar-open .main-sidebar { box-shadow: 4px 0 18px rgba(0, 0, 0, 0.35); }
          .content-wrapper, .right-side { padding-top: 100px; }
        }

        .box-body {
          overflow-x: auto;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output {
          width: 100% !important;
          max-width: 100% !important;
          overflow-x: auto !important;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output img {
          min-width: 480px;
          width: 100%;
          height: auto !important;
          display: block;
        }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),

    tabItems(
      # =======================================================================
      # TAB 1: OVERVIEW & DATA AUDIT (Task 1 & Task 2)
      # TODO (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Where Work Pays: The Urban vs. Rural Geography of American Wages", style = "margin-top: 0; font-weight: 600;"),
            p(tags$b("Focus lens: Geographic Divide. "),
              "Do high-paying jobs cluster in a handful of big metro hubs, or are they spread across rural America? ",
              "We contrast two metro-hub sectors (Tech & Information, Finance & Insurance) with two rural/industrial sectors ",
              "(Mining & Oil/Gas, Manufacturing) using ", tags$b("QCEW 2024 county wages"), " and ",
              tags$b("OEWS May 2024 metro & national occupational wages"), ".",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("Where are the highest-paying counties for each sector - do Tech and Finance peak in large metro hubs while Mining and Manufacturing peak in rural counties?"),
              tags$li("How big is the gap between the 'typical county' (unweighted median) and the 'typical worker' (employment-weighted average) in each sector, and what does it reveal about geographic concentration?"),
              tags$li("Do county weekly wages differ significantly across U.S. Census regions and county size tiers?"),
              tags$li("Across metro areas, does specialization in an occupation (location quotient) go hand in hand with higher pay, and how large are metro pay premiums vs. the U.S. median?"),
              tags$li("How well do workplace size, business count, and sector predict a county's weekly wage?")
            )
          )
        ),

        # Side-by-side KPI cards (always use width = NULL inside .kpi-row)
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),

        fluidRow(
          box(
            title = "Data Cleaning & Audit Summary (Task 2)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("All cleaning runs once at app startup. QCEW is limited to true county rows in the 50 states + DC (999 'unknown county' rows and PR/VI dropped), ",
              "with official US000 and statewide totals kept in a separate benchmark table so they are never double-counted. ",
              "OEWS is filtered to one SOC level per view, suppressed employment/LQ rows and top-coded wages are flagged rather than silently dropped, ",
              "and small-area noise is controlled with employment floors (50 workers per county-sector, 500 per metro-occupation)."),
            tableOutput("audit_table")
          )
        ),
        fluidRow(
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 12,
            p("Derived features that turn raw counts into comparable measures of pay, workplace size, local specialization, and urban-vs-rural context."),
            tableOutput("features_table")
          )
        )
      ),

      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # TODO (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Task 3 Weighted vs. Unweighted KPIs
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),

        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1: County Wage Distribution by Selected Sector",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            uiOutput("chart1_insight")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2: County Weekly Wage Choropleth",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            uiOutput("chart2_insight")
          ),
          box(
            title = "Chart 3: Wage Distribution by County Size",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            uiOutput("chart3_insight")
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: TODO (e.g., Dumbbell Range Plot or Horizontal Bar Chart)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 4.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5: TODO (e.g., Scatter / Bubble Plot or State Density)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 5.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: TODO (e.g., Choropleth Map, Treemap, or Beeswarm Plot)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 6.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      ),

      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # TODO (STEP 5): Update labels & prediction inputs to match your lm()
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: Statistical Hypothesis Test (t.test, aov, chisq.test, or cor.test)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("TODO: State your H0 and H1 in plain English, show your test result, and explain what it means in everyday terms."),
            tableOutput("hypothesis_test_table")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("TODO: Explain why lm() is appropriate for your chosen variables and write your fitted equation here.", style = "color: #4a5568;")
          )
        ),

        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),

        # Live Prediction Inputs + Benchmark Plot
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            # TODO: Replace these controls with the exact predictors in your lm()
            selectInput("pred_industry", "Category / Sector", choices = filter_choices),
            numericInput("pred_estabs", "Number of Establishments", value = 200, min = 1, max = 50000),
            sliderInput("pred_wpe", "Workers per Establishment", min = 2, max = 250, value = 25)
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),

        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),

        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            p(tags$b("Insight: "), "TODO: Interpret the direction and strength of your linear relationship.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "TODO: Comment on linearity, spread, outliers, and omitted variables.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)

# ==============================================================================
# TODO (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {

  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(nrow(qcew_clean)), "QCEW County-Sector Rows", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(n_distinct(oews_msa_clean$metro_short)), "OEWS Metros Analyzed", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(
      comma(sum(qcew_clean$annual_avg_emplvl, na.rm = TRUE)),
      "Workers Across Four Sectors",
      color = "purple",
      width = NULL
    )
  })

  output$audit_table    <- renderTable(audit_tbl,    striped = TRUE, width = "100%")
  output$features_table <- renderTable(features_tbl, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  filtered_data <- reactive({
    df <- qcew_clean |>
      filter(
        industry_clean == input$selected_industry,
        annual_avg_emplvl >= input$min_emp
      )
    if (!is.null(input$selected_state) && input$selected_state != "All") {
      df <- df |> filter(state_abbr == input$selected_state)
    }
    if (!is.null(input$selected_county_size) && input$selected_county_size != "All") {
      df <- df |> filter(county_size == input$selected_county_size)
    }
    df |> mutate(fips = area_fips)
  })

  output$kpi_total_emp <- renderValueBox({
    valueBox(
      comma(sum(filtered_data()$annual_avg_emplvl, na.rm = TRUE)),
      "Workers in Active Selection",
      color = "light-blue",
      width = NULL
    )
  })
  output$kpi_weighted_avg <- renderValueBox({
    weighted <- filtered_data() |>
      summarise(value = sum(total_annual_wages, na.rm = TRUE) / (52 * sum(annual_avg_emplvl, na.rm = TRUE))) |>
      pull(value)
    valueBox(dollar(weighted, accuracy = 1), "Weighted Avg. Weekly Wage", color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    median_wage <- median(filtered_data()$annual_avg_wkly_wage, na.rm = TRUE)
    valueBox(dollar(median_wage, accuracy = 1), "Unweighted County Median", color = "purple", width = NULL)
  })

  output$task3_table <- renderTable({
    qcew_clean |>
      filter(annual_avg_emplvl >= input$min_emp) |>
      group_by(Sector = industry_clean) |>
      summarise(
        industry_label = first(industry_label),
        unweighted = median(annual_avg_wkly_wage, na.rm = TRUE),
        weighted =
          sum(total_annual_wages, na.rm = TRUE) / (52 * sum(annual_avg_emplvl, na.rm = TRUE)),
        .groups = "drop"
      ) |>
      left_join(select(us_bench, industry_label, us_wkly_wage), by = "industry_label") |>
      transmute(
        Sector,
        `Unweighted Median` = dollar(unweighted, accuracy = 1),
        `Weighted Average` = dollar(weighted, accuracy = 1),
        `Gap (%)` = percent(weighted / unweighted - 1, accuracy = 0.1),
        `US000 Benchmark` = dollar(us_wkly_wage, accuracy = 1),
        `County Avg vs. US000` = percent(weighted / us_wkly_wage - 1, accuracy = 0.1)
      )
  }, striped = TRUE, width = "100%")

  output$chart1_insight <- renderUI({
    df <- filtered_data()
    median_wage <- median(df$annual_avg_wkly_wage, na.rm = TRUE)
    weighted <- sum(df$total_annual_wages, na.rm = TRUE) / (52 * sum(df$annual_avg_emplvl, na.rm = TRUE))
    gap <- (weighted / median_wage - 1) * 100
    p(tags$b("Insight: "),
      paste0(input$selected_industry, " has a ", round(abs(gap), 1),
             "% ", if (gap >= 0) "higher " else "lower ",
             "worker-weighted wage than the unweighted county median, indicating ",
             if (gap >= 0) "worker pay is concentrated in higher-wage counties." else "worker pay is concentrated in lower-wage counties."),
      style = "margin-top: 8px; color: #4a5568;"
    )
  })
  output$chart_1 <- renderPlot({
    df <- filtered_data()
    weighted <- sum(df$total_annual_wages, na.rm = TRUE) / (52 * sum(df$annual_avg_emplvl, na.rm = TRUE))
    p <- ggplot(df, aes(x = industry_clean, y = annual_avg_wkly_wage)) +
      geom_violin(fill = "#dbeafe", color = "#1d4ed8", alpha = 0.75) +
      geom_boxplot(width = 0.12, fill = "white", outlier.alpha = 0.25) +
      geom_hline(yintercept = weighted, linetype = "dashed", linewidth = 0.8, color = "#dc2626") +
      annotate("text", x = 1.35, y = weighted, label = paste0("Weighted avg: ", dollar(weighted, 1)),
               hjust = 0, vjust = -0.5, size = 3.3, color = "#991b1b") +
      labs(
        title = "Distribution of county weekly wages",
        subtitle = "Violin and box show the county distribution; dashed line is employment-weighted",
        x = NULL, y = "Average weekly wage (USD)",
        caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024"
      ) +
      theme_bls()
    if (isTRUE(input$log_wages)) {
      p + scale_y_log10(labels = dollar_format())
    } else {
      p + scale_y_continuous(labels = dollar_format())
    }
  }, res = 96)

  output$chart2_insight <- renderUI({
    df <- filtered_data()
    top_county <- df |> slice_max(annual_avg_wkly_wage, n = 1, with_ties = FALSE)
    p(tags$b("Insight: "),
      if (nrow(top_county) == 1) {
        paste0(top_county$county_name, " has the highest displayed weekly wage at ",
               dollar(top_county$annual_avg_wkly_wage, 1), " for ", input$selected_industry, ".")
      } else {
        "No county rows match the active filters."
      },
      style = "margin-top: 8px; color: #4a5568;"
    )
  })
  output$chart_2 <- renderPlot({
    df <- filtered_data()
    plot_usmap(data = df, values = "annual_avg_wkly_wage", regions = "counties") +
      scale_fill_viridis_c(
        name = "Weekly wage",
        labels = dollar_format(),
        na.value = "#e2e8f0"
      ) +
      labs(
        title = paste("County weekly wages:", input$selected_industry),
        subtitle = "Gray counties have no reported county-sector row after cleaning",
        caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024"
      ) +
      theme_bls()
  }, res = 96)

  output$chart3_insight <- renderUI({
    p(tags$b("Insight: "),
      "The ridgelines compare wage distributions across rural, mid-size, and large-hub counties; separated peaks indicate stronger geographic wage differences.",
      style = "margin-top: 8px; color: #4a5568;"
    )
  })
  output$chart_3 <- renderPlot({
    df <- filtered_data()
    p <- ggplot(df, aes(x = annual_avg_wkly_wage, y = county_size, fill = county_size)) +
      ggridges::geom_density_ridges(alpha = 0.72, scale = 1.15, rel_min_height = 0.01) +
      scale_fill_brewer(palette = "Blues", guide = "none") +
      labs(
        title = "Wage distributions by county size tier",
        subtitle = paste("Selected sector:", input$selected_industry),
        x = "Average weekly wage (USD)", y = NULL,
        caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024"
      ) +
      theme_bls()
    if (isTRUE(input$log_wages)) {
      p + scale_x_log10(labels = dollar_format())
    } else {
      p + scale_x_continuous(labels = dollar_format())
    }
  }, res = 96)
  output$chart_4 <- renderPlot({ placeholder_plot("TODO: Add Chart 4 (e.g., Dumbbell Range or Horizontal Bar Chart)") }, res = 96)
  output$chart_5 <- renderPlot({ placeholder_plot("TODO: Add Chart 5 (e.g., Scatter / Bubble Plot or State Density)") }, res = 96)
  output$chart_6 <- renderPlot({ placeholder_plot("TODO: Add Chart 6 (e.g., Choropleth Map, Treemap, or Beeswarm Plot)") }, res = 96)

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    # TODO: Replace with your real t.test(), aov(), chisq.test(), or cor.test() results
    tibble(
      Test = "TODO: Your Module 18 Test",
      `H0 vs. H1` = "TODO: State H0 and H1 in plain English",
      `Statistic & p-value` = "TODO",
      `Plain-English Conclusion` = "TODO: Explain what the p-value means in everyday terms"
    )
  }, striped = TRUE, width = "100%")

  # ============================================================================
  # TODO (STEP 7 - LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
  # ============================================================================
  # Fit your linear regression model (lm()) right here OUTSIDE any reactive(),
  # so it runs once per session (after your EDA and hypothesis test) rather than
  # refitting on every slider change. Only put predict() inside a reactive().
  #
  # Pattern:
  #   my_lm        <- lm(your_y ~ your_x1 + your_x2, data = your_clean_df)
  #   my_lm_glance <- broom::glance(my_lm)
  #   my_lm_tidy   <- broom::tidy(my_lm)
  #   my_lm_aug    <- broom::augment(my_lm, data = your_clean_df)
  # --- YOUR CODE HERE (STEP 7: Fit lm() Model) --------------------------------


  # --- END STEP 7 -------------------------------------------------------------

  output$kpi_r2    <- renderValueBox({ valueBox("TODO", "Adjusted R² (from broom::glance)", color = "light-blue", width = NULL) })
  output$kpi_n     <- renderValueBox({ valueBox("TODO", "Model Sample Size (N)", color = "teal", width = NULL) })
  output$kpi_fstat <- renderValueBox({ valueBox("TODO", "F-Statistic & p-value", color = "green", width = NULL) })

  output$lm_coef_table <- renderTable({
    # TODO: Return broom::tidy(my_lm) with plain-English slope interpretations
    tibble(Term = "TODO", Estimate = "-", `p-value` = "-", `Plain-English Meaning` = "Run broom::tidy(my_lm) here")
  }, striped = TRUE, width = "100%")

  output$pred_table <- renderTable({
    # TODO: Build a 1-row newdata tibble from input$pred_* and call predict(my_lm, newdata, interval = "confidence")
    tibble(Metric = c("Predicted Wage", "95% Confidence Interval", "Benchmark Comparison"),
           Value  = c("TODO: call predict(my_lm, newdata)", "TODO", "TODO"))
  }, striped = TRUE, width = "100%")

  output$pred_plot     <- renderPlot({ placeholder_plot("TODO: Plot industry distribution with vertical line at predicted wage") }, res = 96)
  output$lm_trend_plot <- renderPlot({ placeholder_plot("TODO: Add scatter + geom_smooth(method = 'lm')") }, res = 96)
  output$lm_resid_plot <- renderPlot({ placeholder_plot("TODO: Add Residuals vs. Fitted diagnostic plot (broom::augment)") }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
