# Download BLS time-series, QCEW, and OEWS data into data/.

required_pkgs <- c("httr2", "dplyr", "readr", "readxl", "purrr", "stringr", "tibble")
missing_pkgs <- setdiff(required_pkgs, rownames(installed.packages()))
if (length(missing_pkgs) > 0) {
  stop(
    "Missing required packages: ", paste(missing_pkgs, collapse = ", "),
    "\nInstall them first with:\n  install.packages(c(",
    paste(sprintf('"%s"', missing_pkgs), collapse = ", "), "))",
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(httr2)
  library(dplyr)
  library(readr)
  library(readxl)
  library(purrr)
  library(stringr)
  library(tibble)
})

dir.create("data", showWarnings = FALSE, recursive = TRUE)

BLS_USER_AGENT <- "Mozilla/5.0 (compatible; StudentResearchProject/1.0; +https://www.bls.gov)"

# Time series from the BLS Public Data API.
series_map <- c(
  "CUSR0000SA0"            = "CPI_All_Items",
  "CUSR0000SA0L1E"         = "CPI_Core_Ex_Food_Energy",
  "CUSR0000SAF1"           = "CPI_Food",
  "CUSR0000SAH1"           = "CPI_Shelter",
  "CUSR0000SA0E"           = "CPI_Energy",
  "CES0000000001"          = "Total_Nonfarm_Payrolls_k",
  "CES0500000003"          = "Avg_Hourly_Earnings_Private",
  "LNS14000000"            = "Unemployment_Rate_Pct",
  "JTS000000000000000JOL"  = "JOLTS_Job_Openings_k",
  "JTS000000000000000HIL"  = "JOLTS_Hires_k",
  "JTS000000000000000QUL"  = "JOLTS_Quits_k",
  "JTS000000000000000LDL"  = "JOLTS_Layoffs_Discharges_k"
)

fetch_bls_timeseries <- function(series_map, start_year = 2015, end_year = 2025) {
  api_key <- Sys.getenv("BLS_API_KEY", unset = "")
  has_key <- nzchar(api_key)

  url <- if (has_key) {
    "https://api.bls.gov/publicAPI/v2/timeseries/data/"
  } else {
    "https://api.bls.gov/publicAPI/v1/timeseries/data/"
  }
  max_span   <- if (has_key) 20L else 10L
  max_series <- if (has_key) 50L else 25L

  chunk_starts   <- seq(start_year, end_year, by = max_span)
  series_ids     <- names(series_map)
  series_batches <- split(series_ids, ceiling(seq_along(series_ids) / max_series))

  map(series_batches, function(batch_ids) {
    map(chunk_starts, function(cs) {
      ce <- min(cs + max_span - 1L, end_year)

      payload <- list(
        seriesid  = as.list(batch_ids),
        startyear = as.character(cs),
        endyear   = as.character(ce)
      )
      if (has_key) payload$registrationkey <- api_key

      resp <- request(url) |>
        req_user_agent(BLS_USER_AGENT) |>
        req_body_json(payload) |>
        req_timeout(30) |>
        req_retry(max_tries = 3) |>
        req_perform()

      parsed <- resp_body_json(resp, simplifyVector = FALSE)
      if (!identical(parsed$status, "REQUEST_SUCCEEDED")) {
        stop("BLS API error: ", paste(unlist(parsed$message), collapse = "; "), call. = FALSE)
      }

      map(parsed$Results$series, function(s) {
        sid <- s$seriesID
        map(s$data, function(item) {
          if (!str_starts(item$period, "M") || item$period == "M13") return(NULL)
          fn_list <- if (is.null(item$footnotes)) list() else item$footnotes
          fn_text <- paste(
            keep(map_chr(fn_list, ~ if (is.null(.x$text)) "" else .x$text), nzchar),
            collapse = "; "
          )
          tibble(
            series_id = sid,
            metric    = unname(series_map[[sid]]),
            year      = as.integer(item$year),
            month     = as.integer(str_sub(item$period, 2, 3)),
            date      = as.Date(sprintf("%s-%s-01", item$year, str_sub(item$period, 2, 3))),
            value     = suppressWarnings(as.numeric(item$value)),
            footnotes = if (nzchar(fn_text)) fn_text else NA_character_
          )
        }) |> list_rbind()
      }) |> list_rbind()
    }) |> list_rbind()
  }) |>
    list_rbind() |>
    arrange(metric, date)
}

message("Fetching CPI, CES, Unemployment, and JOLTS time series...")
ts_df <- fetch_bls_timeseries(series_map, start_year = 2015, end_year = 2025)
write_csv(ts_df, "data/bls_timeseries.csv")
message(sprintf("Saved data/bls_timeseries.csv (%d rows)", nrow(ts_df)))


# QCEW county employment and wages.
qcew_industries <- c(
  "10"    = "Total_All_Industries",
  "51"    = "Information_Tech_Media",
  "52"    = "Finance_Insurance",
  "21"    = "Mining_Oil_Gas_Extraction",
  "31_33" = "Manufacturing"
)

# Cache raw files for both county observations and official benchmarks.
qcew_raw_cache <- list()

fetch_qcew_counties <- function(year = 2024, quarter = "a", industries = qcew_industries) {
  qtr_label <- if (tolower(as.character(quarter)) == "a") "Annual" else paste0("Q", quarter)

  map(names(industries), function(code) {
    label <- industries[[code]]
    url <- sprintf("https://data.bls.gov/cew/data/api/%d/%s/industry/%s.csv", year, quarter, code)
    message("  Downloading QCEW ", year, " ", qtr_label, " - ", label)

    resp <- request(url) |>
      req_user_agent(BLS_USER_AGENT) |>
      req_timeout(60) |>
      req_retry(max_tries = 3) |>
      req_perform()

    df <- read_csv(
      I(resp_body_string(resp)),
      col_types = cols(
        area_fips       = col_character(),
        industry_code   = col_character(),
        disclosure_code = col_character(),
        .default        = col_guess()
      ),
      show_col_types = FALSE
    )
    qcew_raw_cache[[paste(year, quarter, code)]] <<- mutate(df, industry_label = label)

    if (code == "10") {
      df <- df |> filter(agglvl_code == 70, own_code == 0)
    } else {
      df <- df |> filter(agglvl_code == 74, own_code == 5)
    }

    df |>
      filter(is.na(disclosure_code) | disclosure_code != "N") |>
      mutate(industry_label = label) |>
      select(any_of(c(
        "area_fips", "own_code", "industry_code", "industry_label",
        "agglvl_code", "year", "qtr",
        "annual_avg_estabs", "annual_avg_emplvl",
        "total_annual_wages", "annual_avg_wkly_wage", "avg_annual_pay",
        "qtrly_estabs", "month1_emplvl", "month2_emplvl", "month3_emplvl",
        "total_qtrly_wages", "avg_wkly_wage"
      )))
  }) |> list_rbind()
}

message("Fetching QCEW county-level wages...")
qcew_df <- fetch_qcew_counties(year = 2024, quarter = "a")
write_csv(qcew_df, "data/bls_qcew_county.csv")
message(sprintf("Saved data/bls_qcew_county.csv (%d rows)", nrow(qcew_df)))

# Keep national and statewide benchmark rows separate from county rows.
qcew_bench <- list_rbind(qcew_raw_cache) |>
  filter(
    (industry_code == "10" & own_code == 0 & agglvl_code %in% c(10, 50)) |
    (industry_code != "10" & own_code == 5 & agglvl_code %in% c(14, 54))
  ) |>
  select(any_of(c(
    "area_fips", "own_code", "industry_code", "industry_label", "agglvl_code",
    "year", "qtr", "disclosure_code", "annual_avg_estabs", "annual_avg_emplvl",
    "total_annual_wages", "annual_avg_wkly_wage", "avg_annual_pay"
  )))
write_csv(qcew_bench, "data/bls_qcew_benchmarks.csv")
message(sprintf("Saved data/bls_qcew_benchmarks.csv (%d rows)", nrow(qcew_bench)))


# OEWS national and metro occupational wages.
fetch_oews_zip <- function(two_digit_year = "24", geo_suffix = "ma", file_keyword = NULL) {
  url <- sprintf("https://www.bls.gov/oes/special-requests/oesm%s%s.zip", two_digit_year, geo_suffix)
  message("  Downloading ", url)

  tmp_zip <- tempfile(fileext = ".zip")
  tmp_dir <- tempfile()
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(c(tmp_zip, tmp_dir), recursive = TRUE, force = TRUE), add = TRUE)

  request(url) |>
    req_user_agent(BLS_USER_AGENT) |>
    req_timeout(120) |>
    req_retry(max_tries = 3) |>
    req_perform(path = tmp_zip)

  unzip(tmp_zip, exdir = tmp_dir)
  xlsx_files <- list.files(tmp_dir, pattern = "\\.xlsx$", recursive = TRUE, full.names = TRUE)
  if (length(xlsx_files) == 0) stop("No .xlsx file found inside ", url, call. = FALSE)

  keyword <- if (!is.null(file_keyword)) file_keyword else if (geo_suffix == "ma") "msa" else NULL
  xlsx_path <- xlsx_files[1]
  if (!is.null(keyword) && length(xlsx_files) > 1) {
    matches <- xlsx_files[str_detect(tolower(basename(xlsx_files)), fixed(tolower(keyword)))]
    if (length(matches) > 0) xlsx_path <- matches[1]
  }

  # Read as text so BLS suppression markers convert cleanly to NA.
  df <- read_excel(xlsx_path, col_types = "text") |>
    rename_with(tolower)

  numeric_cols <- c(
    "tot_emp", "emp_prse", "jobs_1000", "loc_quotient",
    "h_mean", "a_mean", "mean_prse",
    "h_pct10", "h_pct25", "h_median", "h_pct75", "h_pct90",
    "a_pct10", "a_pct25", "a_median", "a_pct75", "a_pct90"
  )

  df |>
    mutate(across(any_of(numeric_cols), ~ suppressWarnings(as.numeric(.x))))
}

message("Fetching OEWS May 2024 Metro & National occupational wage data...")
oews_msa <- fetch_oews_zip("24", "ma")
write_csv(oews_msa, "data/bls_oews_msa.csv")
message(sprintf("Saved data/bls_oews_msa.csv (%d rows)", nrow(oews_msa)))

oews_nat <- fetch_oews_zip("24", "nat")
write_csv(oews_nat, "data/bls_oews_national.csv")
message(sprintf("Saved data/bls_oews_national.csv (%d rows)", nrow(oews_nat)))

# Optional: OEWS statewide wages.
# oews_state <- fetch_oews_zip("24", "st")
# write_csv(oews_state, "data/bls_oews_state.csv")

# Optional: OEWS nonmetropolitan wages.
# oews_nonmetro <- fetch_oews_zip("24", "ma", file_keyword = "bos")
# write_csv(oews_nonmetro, "data/bls_oews_nonmetro.csv")

# Optional: prior-year or quarterly QCEW data.
# qcew_2023 <- fetch_qcew_counties(year = 2023, quarter = "a")
# write_csv(qcew_2023, "data/bls_qcew_county_2023.csv")
# qcew_q1 <- fetch_qcew_counties(year = 2024, quarter = "1")
# write_csv(qcew_q1, "data/bls_qcew_county_2024q1.csv")
