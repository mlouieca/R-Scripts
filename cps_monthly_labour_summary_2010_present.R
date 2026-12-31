# ===================================================
# U.S. CPS Basic Monthly Labour Summary Pipeline
# ===================================================
#
# Purpose:
#   Pull U.S. Census CPS Basic Monthly microdata,
#   identify co-resident parents using CPS parent pointers,
#   and create six labour-market summary rows per month:
#
#   Women / Men ×
#     - All core-aged adults
#     - Co-resident child aged 0–5
#     - No co-resident child under 18
#
# Output:
#   A monthly summary dataset suitable for Power BI
#   and a monthly load log for validation/audit purposes.
#
# ===================================================


# ===================================================
# 1. Packages
# ===================================================

# Run this once only if any package is missing:
#
# install.packages(c(
#   "httr2",
#   "jsonlite",
#   "dplyr",
#   "tidyr",
#   "lubridate",
#   "tibble"
# ))

# Keep standalone downloads usable without sourcing another file.
if (getRversion() < "4.2.0") stop("Use R 4.2 or newer.")
required_packages <- c("httr2", "jsonlite", "dplyr", "tidyr", "lubridate", "tibble")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop("Missing or unloadable packages: ", paste(missing_packages, collapse = ", "),
       "\nRun R Package Setup - Quants Mini.R, then restart R and retry.",
       "\nLibraries: ", paste(.libPaths(), collapse = ", "), call. = FALSE)
}

library(httr2)
library(jsonlite)
library(dplyr)
library(tidyr)
library(lubridate)
library(tibble)


# ===================================================
# 2. Configuration
# ===================================================

# ZIP uses public Census files with no credentials. Only "api" needs CENSUS_API_KEY.
download_source <- "zip" # zip, api

# Edit these settings, then Source the entire script in RStudio.
# Resolve the saved script before considering the launching Rscript process.
cps_script_dir <- function() {
  for (frame in rev(sys.frames())) {
    path <- frame[['ofile']]
    if (is.character(path) && length(path) == 1L && nzchar(path)) {
      if (!is.null(frame[['owd']])) return(getwd()) # source(..., chdir = TRUE)
      return(dirname(normalizePath(path, winslash = "/", mustWork = TRUE)))
    }
  }
  args <- grep("^--file=", commandArgs(), value = TRUE)
  if (length(args)) {
    path <- sub("^--file=", "", args[1])
    # Rscript on Unix encodes spaces in commandArgs().
    if (!file.exists(path)) path <- gsub("~+~", " ", path, fixed = TRUE)
    return(dirname(normalizePath(path, winslash = "/", mustWork = TRUE)))
  }
  stop("Save and Source the whole CPS script or set CPS_OUTPUT_DIR.")
}

output_folder <- Sys.getenv("CPS_OUTPUT_DIR")
if (!nzchar(output_folder)) output_folder <- file.path(cps_script_dir(), "CPS_Output")
output_folder <- path.expand(output_folder)
message("CPS output folder: ", output_folder)
refresh_mode <- "rolling" # rolling, missing, custom, full, local
refresh_months <- 3L
custom_start <- "2026-01-01"
custom_end <- "2026-12-01"
start_month <- as.Date("2010-01-01")
# NULL detects the latest published ZIP on each run. A Date pins an exact endpoint.
end_month <- NULL
# Install arrow for Parquet. Base R compressed RDS also works without arrow.
cache_format <- "auto" # auto, parquet, rds
known_gaps <- as.Date("2025-10-01") # No CPS collection during shutdown.

# 3. Download one CPS Basic Monthly file
# ===================================================

# Both sources share the same retry policy for temporary server errors.
with_cps_retries <- function(req) {
  transient <- function(resp) resp_status(resp) %in% c(408, 429, 500, 502, 503, 504)
  if ("retry_on_failure" %in% names(formals(req_retry))) {
    req_retry(req, max_tries = 4, is_transient = transient, retry_on_failure = TRUE)
  } else {
    req_retry(req, max_tries = 4, is_transient = transient)
  }
}

# The public ZIP contains one fixed-width text record per survey row.
# Positions are 1-based. Preserve household IDs as strings, including leading zeros.
# Layouts: https://www.census.gov/data/datasets/time-series/demo/cps/cps-basic.html
cps_zip_name <- function(d) {
  paste0(tolower(month.abb[as.integer(format(d, "%m"))]), format(d, "%y"), "pub.zip")
}

parse_cps_records <- function(lines, d) {
  if (!length(lines) || !isTRUE(all(nchar(lines, type = "bytes") >= 889L))) {
    stop("Empty or truncated CPS records. Check the monthly Census layout.")
  }
  number <- function(start, end = start + 1L) {
    as.numeric(substr(lines, start, end))
  }
  # Before 2020 the two parent columns were PELNDAD and PELNMOM.
  # The same positions now hold PEPAR1 and PEPAR2. Both identify person lines.
  x <- data.frame(
    ReferenceMonth = d,
    SourceFile = cps_zip_name(d),
    hrhhid = substr(lines, 1, 15),
    hrhhid2 = substr(lines, 71, 75),
    hryear4 = number(18, 21),
    hrmonth = number(16),
    pulineno = number(147),
    prtage = number(122),
    pesex = number(129),
    pemlr = number(180),
    # Census stores these two weights with four implied decimal places.
    pwsswgt = number(613, 622) / 10000,
    pwcmpwgt = number(846, 855) / 10000,
    pepar1 = number(886),
    pepar2 = number(888),
    stringsAsFactors = FALSE
  )
  if (!isTRUE(all(x$hryear4 == as.integer(format(d, "%Y")) &
                  x$hrmonth == as.integer(format(d, "%m")))) || anyNA(x$pwcmpwgt)) {
    stop("Unexpected survey date or invalid composite weights in Census ZIP.")
  }
  x
}

read_cps_zip <- function(path, d) {
  entries <- utils::unzip(path, list = TRUE)
  # Reject HTML responses, tiny files and ambiguous archives. Read in place.
  index <- which(entries$Length >= 50000 * 889)
  if (length(index) != 1L) stop("Expected one full monthly survey in the Census ZIP.")
  conn <- unz(path, entries$Name[index], open = "rb")
  on.exit(close(conn))
  # R 4.4 on Windows may seek while reading CRLF lines. An unz connection
  # cannot seek. Stream to a private temporary file with a generated name.
  tmp <- tempfile("cps-", fileext = ".dat")
  on.exit(unlink(tmp), add = TRUE)
  dest <- file(tmp, "wb")
  tryCatch({
    repeat {
      chunk <- readBin(conn, "raw", n = 1048576L)
      if (!length(chunk)) break
      writeBin(chunk, dest)
    }
  }, finally = close(dest))
  if (file.size(tmp) != entries$Length[index]) stop("Incomplete Census ZIP.")
  lines <- readLines(tmp, warn = FALSE)
  bytes <- sum(nchar(lines, type = "bytes"))
  separators <- entries$Length[index] - bytes
  if (length(lines) < 50000L || separators < length(lines) - 1L ||
      separators > 2 * length(lines)) stop("Incomplete Census ZIP. Retry this month.")
  parse_cps_records(lines, d)
}

# Find the most recent published month without downloading the survey itself.
cps_directory <- function(year_text) {
  paste0("https://www2.census.gov/programs-surveys/cps/datasets/", year_text, "/basic/")
}

list_cps_zips <- function(year_text) {
  response <- request(cps_directory(year_text)) |>
    req_timeout(30) |>
    req_error(is_error = function(resp) resp_status(resp) >= 400 && resp_status(resp) != 404) |>
    with_cps_retries() |>
    req_perform()
  # A new year's directory may not exist yet. Other HTTP failures must stop the run.
  if (resp_status(response) == 404L) return(character())
  parse_cps_index(resp_body_string(response))
}

parse_cps_index <- function(html) {
  pattern <- "(?i)\\bhref\\s*=\\s*['\"](?:[^'\"?#]*/)?[a-z]{3}[0-9]{2}pub\\.zip(?:[?#][^'\"]*)?['\"]"
  links <- regmatches(html, gregexpr(pattern, html, perl = TRUE))[[1]]
  if (!length(links)) {
    if (grepl("Index of /programs-surveys/cps/datasets/[0-9]{4}/basic", html,
              ignore.case = TRUE)) return(character())
    stop("Unrecognized Census directory response. No data were refreshed.")
  }
  unique(tolower(basename(sub("[?#'\"].*$", "", sub("^[^'\"]*['\"]", "", links)))))
}

latest_cps_zip <- function(first, ceiling_month, list_year = list_cps_zips) {
  if (first > ceiling_month) stop("No completed month in the requested period.")
  dates <- seq(first, ceiling_month, by = "month")
  dates <- dates[!dates %in% known_gaps]
  # Check the previous year too when the new year has no published ZIP.
  for (yr in head(rev(unique(format(dates, "%Y"))), 2L)) {
    candidates <- dates[format(dates, "%Y") == yr]
    available <- candidates[cps_zip_name(candidates) %in% list_year(yr)]
    if (length(available)) return(max(available))
  }
  stop("No recent CPS monthly ZIP found. Check the Census directory. Outputs preserved.")
}

latest_cached_month <- function(root) {
  files <- list.files(file.path(root, "Raw"),
                      pattern = "^[0-9]{4}-(0[1-9]|1[0-2])\\.(rds|parquet)$")
  if (!length(files)) stop("No local CPS months found. Run an online refresh first.")
  as.Date(paste0(max(substr(files, 1, 7)), "-01"))
}

get_cps_zip <- function(reference_month) {
  d <- as.Date(reference_month)
  url <- paste0(cps_directory(format(d, "%Y")), cps_zip_name(d))
  archive <- tempfile(fileext = ".zip")
  on.exit(unlink(archive))
  request(url) |>
    req_timeout(180) |>
    with_cps_retries() |>
    req_perform(path = archive)
  read_cps_zip(archive, d)
}

get_cps_api <- function(
    reference_month,
    api_key = Sys.getenv("CENSUS_API_KEY")
) {

  reference_month <- as.Date(reference_month)

  year_text <- format(reference_month, "%Y")
  month_text <- tolower(month.abb[month(reference_month)])

  base_url <- paste0(
    "https://api.census.gov/data/",
    year_text,
    "/cps/basic/",
    month_text
  )

  # CPS parent-pointer variables changed after 2019.
  #
  # Before 2020:
  #   PELNDAD = father person-line pointer
  #   PELNMOM = mother person-line pointer
  #
  # 2020 onward:
  #   PEPAR1 / PEPAR2 = parent person-line pointers
  #
  is_legacy_schema <- year(reference_month) < 2020

  core_variables <- c(
    "HRHHID",
    "HRHHID2",
    "HRYEAR4",
    "HRMONTH",
    "PULINENO",
    "PRTAGE",
    "PESEX",
    "PEMLR",
    "PWSSWGT",
    "PWCMPWGT"
  )

  parent_variables <- if (is_legacy_schema) {
    c("PELNDAD", "PELNMOM")
  } else {
    c("PEPAR1", "PEPAR2")
  }

  requested_variables <- c(
    core_variables,
    parent_variables
  )

  req <- request(base_url) |>
    req_url_query(
      get = paste(requested_variables, collapse = ","),
      key = api_key
    ) |>
    req_timeout(120)

  response <- req_perform(with_cps_retries(req))

  raw_json <- resp_body_string(response)

  if (grepl("^[[:space:]]*<", raw_json)) {
    stop("Census API returned HTML. Check the API key or set download_source to zip.")
  }
  raw_data <- fromJSON(raw_json)

  if (!is.matrix(raw_data) || nrow(raw_data) < 2L ||
      !all(requested_variables %in% toupper(raw_data[1, ]))) {
    stop("Census returned no records or unexpected columns.")
  }

  cps_data <- as.data.frame(
    raw_data[-1, , drop = FALSE],
    stringsAsFactors = FALSE
  )

  names(cps_data) <- tolower(raw_data[1, ])

  # Standardize pre-2020 parent pointer names to the
  # modern names used by the rest of the script.
  if (is_legacy_schema) {
    cps_data <- cps_data |>
      rename(
        pepar1 = pelndad,
        pepar2 = pelnmom
      )
  }

  cps_data <- cps_data |>
    mutate(
      ReferenceMonth = reference_month,

      SourceFile = paste0(
        month_text,
        substr(year_text, 3, 4),
        " CPS API"
      ),

      across(
        c(
          hryear4,
          hrmonth,
          pulineno,
          prtage,
          pesex,
          pemlr,
          pwsswgt,
          pwcmpwgt,
          pepar1,
          pepar2
        ),
        ~ suppressWarnings(as.numeric(.x))
      ),

      across(
        c(
          hrhhid,
          hrhhid2
        ),
        as.character
      )
    ) |>
    select(
      ReferenceMonth,
      SourceFile,
      hrhhid,
      hrhhid2,
      hryear4,
      hrmonth,
      pulineno,
      prtage,
      pesex,
      pemlr,
      pwsswgt,
      pwcmpwgt,
      pepar1,
      pepar2
    )

  return(cps_data)
}


# ===================================================
# 4. Convert one CPS month into six dashboard rows
# ===================================================

summarise_cps_month <- function(cps_data, max_age = 54L) {

  # -------------------------------------------------
  # A. Valid person records and household identifiers
  # -------------------------------------------------

  persons <- cps_data |>
    filter(
      !is.na(hrhhid),
      !is.na(hrhhid2),
      !is.na(pulineno),
      pulineno > 0,
      !is.na(prtage)
    ) |>
    mutate(
      HouseholdID = paste(
        hrhhid,
        hrhhid2,
        sep = "_"
      ),

      PersonLine = as.numeric(pulineno)
    )


  # -------------------------------------------------
  # B. Parent flags based on children aged 0–17
  # -------------------------------------------------
  #
  # Each child may have one or two parent pointers.
  # We pivot those pointer fields into a long format,
  # then identify adults linked to at least one
  # co-resident own child.
  #
  parent_flags <- persons |>
    filter(
      prtage >= 0,
      prtage <= 17
    ) |>
    select(
      ReferenceMonth,
      HouseholdID,
      ChildLine = PersonLine,
      ChildAge = prtage,
      pepar1,
      pepar2
    ) |>
    pivot_longer(
      cols = c(pepar1, pepar2),
      names_to = "ParentPointerField",
      values_to = "ParentLine"
    ) |>
    filter(
      !is.na(ParentLine),
      ParentLine > 0
    ) |>
    distinct(
      ReferenceMonth,
      HouseholdID,
      ChildLine,
      ChildAge,
      ParentLine
    ) |>
    group_by(
      ReferenceMonth,
      HouseholdID,
      ParentLine
    ) |>
    summarise(
      HasCoResidentChildUnder18 = TRUE,

      HasCoResidentChildAge0to5 = any(
        ChildAge >= 0 &
          ChildAge <= 5
      ),

      LinkedChildrenUnder18 = n_distinct(ChildLine),

      .groups = "drop"
    )


  # -------------------------------------------------
  # C. Core-aged adults with usable labour data
  # -------------------------------------------------
  #
  # Age:
  #   25–54 or 25–44
  #
  # Sex:
  #   1 = Men
  #   2 = Women
  #
  # Labour force status:
  #   1–7
  #
  # Weight:
  #   PWCMPWGT
  #
  core_adults <- persons |>
    filter(
      prtage >= 25,
      prtage <= max_age,

      pesex %in% c(1, 2),

      pemlr %in% 1:7,

      !is.na(pwcmpwgt),
      pwcmpwgt > 0
    ) |>
    left_join(
      parent_flags,
      by = c(
        "ReferenceMonth",
        "HouseholdID",
        "PersonLine" = "ParentLine"
      )
    ) |>
    mutate(
      HasCoResidentChildUnder18 =
        coalesce(
          HasCoResidentChildUnder18,
          FALSE
        ),

      HasCoResidentChildAge0to5 =
        coalesce(
          HasCoResidentChildAge0to5,
          FALSE
        ),

      LinkedChildrenUnder18 =
        coalesce(
          LinkedChildrenUnder18,
          0
        ),

      Sex = case_when(
        pesex == 1 ~ "Men",
        pesex == 2 ~ "Women",
        TRUE ~ NA_character_
      ),

      ChildStatus = case_when(
        HasCoResidentChildAge0to5 ~
          "Co-resident child aged 0–5",

        !HasCoResidentChildUnder18 ~
          "No co-resident child under 18",

        TRUE ~
          "Co-resident child aged 6–17 only"
      ),

      # API PWCMPWGT is already in person-weight units.
      LabourForceWeight = pwcmpwgt
    )


  # -------------------------------------------------
  # D. Create dashboard populations
  # -------------------------------------------------

  # Overall benchmark.
  all_core_aged_adults <- core_adults |>
    mutate(
      ChildStatus = "All core-aged adults"
    )

  # Two core comparison groups.
  comparison_groups <- core_adults |>
    filter(
      ChildStatus %in% c(
        "Co-resident child aged 0–5",
        "No co-resident child under 18"
      )
    )

  dashboard_population <- bind_rows(
    all_core_aged_adults,
    comparison_groups
  ) |>
    mutate(
      EmploymentWeight = if_else(
        pemlr %in% c(1, 2),
        LabourForceWeight,
        0
      ),

      UnemploymentWeight = if_else(
        pemlr %in% c(3, 4),
        LabourForceWeight,
        0
      ),

      NILFWeight = if_else(
        pemlr %in% c(5, 6, 7),
        LabourForceWeight,
        0
      ),

      SexSort = case_when(
        Sex == "Women" ~ 1,
        Sex == "Men" ~ 2,
        TRUE ~ 99
      ),

      ChildStatusSort = case_when(
        ChildStatus == "All core-aged adults" ~ 1,

        ChildStatus == "Co-resident child aged 0–5" ~ 2,

        ChildStatus == "No co-resident child under 18" ~ 3,

        TRUE ~ 99
      )
    )


  # -------------------------------------------------
  # E. Aggregate to final monthly summary
  # -------------------------------------------------

  monthly_summary <- dashboard_population |>
    group_by(
      ReferenceMonth,
      Sex,
      ChildStatus,
      SexSort,
      ChildStatusSort
    ) |>
    summarise(
      UnweightedN = n(),

      Population = sum(
        LabourForceWeight,
        na.rm = TRUE
      ),

      Employment = sum(
        EmploymentWeight,
        na.rm = TRUE
      ),

      Unemployment = sum(
        UnemploymentWeight,
        na.rm = TRUE
      ),

      NotInLabourForce = sum(
        NILFWeight,
        na.rm = TRUE
      ),

      .groups = "drop"
    ) |>
    mutate(
      LabourForce =
        Employment +
        Unemployment,

      EmploymentRate = if_else(
        Population == 0,
        NA_real_,
        Employment / Population
      ),

      ParticipationRate = if_else(
        Population == 0,
        NA_real_,
        LabourForce / Population
      ),

      UnemploymentRate = if_else(
        LabourForce == 0,
        NA_real_,
        Unemployment / LabourForce
      ),

      GroupLabel = paste(
        Sex,
        ChildStatus,
        sep = " — "
      ),

      CheckDifference =
        Population -
        Employment -
        Unemployment -
        NotInLabourForce
    ) |>
    select(
      ReferenceMonth,
      Sex,
      ChildStatus,
      GroupLabel,
      SexSort,
      ChildStatusSort,
      UnweightedN,
      Population,
      Employment,
      Unemployment,
      NotInLabourForce,
      LabourForce,
      EmploymentRate,
      ParticipationRate,
      UnemploymentRate,
      CheckDifference
    ) |>
    arrange(
      ReferenceMonth,
      SexSort,
      ChildStatusSort
    )

  return(monthly_summary)
}


# ===================================================
# 5. Cache and validation
# ===================================================

read_month <- function(path) {
  if (endsWith(path, ".parquet")) {
    if (!requireNamespace("arrow", quietly = TRUE)) stop("Install arrow to read this cache.")
    as.data.frame(arrow::read_parquet(path))
  } else readRDS(path)
}

check_month <- function(x, date) {
  if (!is.data.frame(x) || !nrow(x) || !all(c("ReferenceMonth", "hryear4", "hrmonth", "pwcmpwgt",
                         "hrhhid", "hrhhid2", "pulineno", "prtage", "pesex",
                         "pemlr", "pepar1", "pepar2") %in% names(x)) ||
      !isTRUE(all(x$ReferenceMonth == date & x$hryear4 == year(date) &
                  x$hrmonth == month(date)))) stop("Missing fields or incorrect survey month.")

  lapply(c(54L, 44L), function(age) {
    y <- summarise_cps_month(x, age)
    rates <- as.matrix(y[c("ParticipationRate", "EmploymentRate", "UnemploymentRate")])
    if (nrow(y) != 6L || !all(table(y$Sex, y$ChildStatus) == 1L) ||
        !all(is.finite(rates) & rates >= 0 & rates <= 1) ||
        !all(is.finite(y$Population) & y$Population > 0 &
             abs(y$CheckDifference) <= 1e-9 * y$Population)) {
      stop("Failed six-group, rate or population checks.")
    }
    y
  })
}

# Stage on the same drive. Keep a backup even after a successful replacement.
replace_checked <- function(tmp, dest, archive) {
  if (file.exists(dest)) {
    dir.create(archive, recursive = TRUE, showWarnings = FALSE)
    backup <- file.path(archive, basename(dest))
    if (!file.copy(dest, backup)) stop("Could not back up ", dest)
    if (!file.rename(tmp, dest)) {
      # Windows may refuse to rename over an existing file.
      if (!file.remove(dest)) stop("Close any application locking ", dest)
      if (!file.rename(tmp, dest)) {
        file.copy(backup, dest)
        stop("Replacement failed. Backup: ", backup)
      }
    }
  } else if (!file.rename(tmp, dest)) stop("Could not write ", dest)
}

save_month <- function(x, path, archive) {
  tmp <- tempfile(tmpdir = dirname(path), fileext = paste0(".", tools::file_ext(path)))
  on.exit(unlink(tmp))
  if (endsWith(path, ".parquet")) {
    arrow::write_parquet(x, tmp, compression = "snappy")
  } else saveRDS(x, tmp, compress = "gzip")
  if (!isTRUE(all.equal(x, read_month(tmp), check.attributes = FALSE))) {
    stop("Cache read-back failed.")
  }
  replace_checked(tmp, path, archive)
}

# Compare against the last published CSV, even after an interrupted refresh.
changes <- function(current, path, band) {
  if (!file.exists(path)) return(tibble())
  old <- read.csv(path, fileEncoding = "UTF-8", stringsAsFactors = FALSE)
  old$ReferenceMonth <- as.Date(old$ReferenceMonth)
  keys <- c("ReferenceMonth", "Sex", "ChildStatus")
  if (anyDuplicated(old[keys]) || nrow(anti_join(old, current, by = keys))) {
    stop("Refusing to drop previously published groups or months. Check date settings.")
  }
  metrics <- c("UnweightedN", "Population", "LabourForce", "Employment",
               "Unemployment", "NotInLabourForce", "ParticipationRate",
               "EmploymentRate", "UnemploymentRate")
  long <- function(x) {
    x |> select(all_of(c(keys, metrics))) |>
      pivot_longer(all_of(metrics), names_to = "Indicator", values_to = "Value")
  }
  inner_join(long(old), long(current), by = c(keys, "Indicator"),
             suffix = c("Before", "After")) |>
    filter(!near(ValueBefore, ValueAfter, tol = 1e-12 * pmax(1, abs(ValueBefore)))) |>
    mutate(AgeBand = band, Delta = ValueAfter - ValueBefore,
           ChangePP = if_else(endsWith(Indicator, "Rate"), 100 * Delta, NA_real_))
}

# 6. Refresh selected inputs. Always recompute all summaries one month at a time.
run_cps <- function(root = output_folder, mode = refresh_mode,
                    first = start_month, last = end_month, window = refresh_months,
                    from = custom_start, to = custom_end, storage = cache_format,
                    fetch = NULL, source_type = download_source,
                    list_year = list_cps_zips, today = Sys.Date()) {
  source_type <- match.arg(source_type, c("zip", "api"))
  if (is.null(fetch)) fetch <- switch(source_type, zip = get_cps_zip, api = get_cps_api)
  census_api_key <- if (identical(fetch, get_cps_api)) Sys.getenv("CENSUS_API_KEY") else ""
  mode <- match.arg(mode, c("rolling", "missing", "custom", "full", "local"))
  storage <- match.arg(storage, c("auto", "parquet", "rds"))
  first <- as.Date(first)
  if (!dir.exists(root) && !dir.create(root, recursive = TRUE, showWarnings = FALSE))
    stop("Cannot create CPS output folder: ", root)
  if (file.access(root, 2) != 0) stop("Cannot write to CPS output folder: ", root)
  if (is.null(last)) {
    limit <- floor_date(as.Date(today), "month") %m-% months(1)
    if (mode == "local") {
      last <- latest_cached_month(root)
    } else if (source_type == "zip") {
      last <- latest_cps_zip(first, limit, list_year)
      message("Latest published CPS ZIP: ", format(last, "%Y-%m"),
              if (last < limit) " (newer month not listed yet)" else "")
    } else {
      last <- limit
    }
  }
  last <- as.Date(last)
  stopifnot(first <= last, day(first) == 1, day(last) == 1,
            window >= 1, window == as.integer(window))
  if (mode == "custom") {
    from <- floor_date(as.Date(from), "month")
    to <- floor_date(as.Date(to), "month")
    if (to > last) stop("Custom range ends after the last available month (",
                        format(last, "%Y-%m"), "). No partial custom refresh performed.")
    stopifnot(first <= from, from <= to)
  }

  if (mode != "local" && identical(fetch, get_cps_api) && !nzchar(census_api_key)) {
    stop("Set CENSUS_API_KEY or use the default ZIP source.")
  }
  if (storage == "parquet" && !requireNamespace("arrow", quietly = TRUE)) {
    stop("Install arrow or select auto storage.")
  }
  for (folder in c("Raw", "Processed", "Archive", "Logs", "Revisions")) {
    path <- file.path(root, folder)
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(path) || file.access(path, 2) != 0) stop("Cannot write to ", path)
  }
  lock <- file.path(root, ".refresh-lock")
  if (!dir.create(lock, showWarnings = FALSE)) stop("Refresh locked. Check for another run.")
  # Release the name first so delayed Windows cleanup cannot block the next run.
  on.exit({
    released <- tempfile(".released-", tmpdir = root)
    if (file.rename(lock, released)) {
      unlink(released, recursive = TRUE, force = TRUE)
    } else if (unlink(lock, recursive = TRUE, force = TRUE) != 0L) {
      warning("Could not release refresh lock at ", lock)
    }
  }, add = TRUE)
  id <- paste(format(Sys.time(), "%Y%m%d-%H%M%OS6"), Sys.getpid(), sep = "-")
  archive <- file.path(root, "Archive", id)
  log_path <- file.path(root, "Logs", paste0(id, ".csv"))
  dates <- seq(first, last, by = "month")
  recent <- tail(dates, window)
  results <- vector("list", length(dates))
  for (i in seq_along(dates)) {
    date <- dates[i]
    key <- format(date, "%Y-%m")
    message(key, " (", i, "/", length(dates), ")")
    status <- "Not collected"
    detail <- ""
    if (!(date %in% known_gaps)) {
      results[i] <- list(tryCatch({
        base <- file.path(root, "Raw", key)
        paths <- paste0(base, c(".parquet", ".rds"))
        existing <- paths[file.exists(paths)]
        if (length(existing) > 1) stop("Two cache formats found for one month.")
        download <- mode == "full" || (mode == "rolling" && date %in% recent) ||
          (mode == "custom" && date >= from && date <= to) || !length(existing)
        if (mode == "local" && !length(existing)) stop("Month missing from local cache.")
        if (length(existing)) {
          path <- existing
        } else {
          parquet <- storage == "parquet" ||
            (storage == "auto" && requireNamespace("arrow", quietly = TRUE))
          path <- paths[if (parquet) 1 else 2]
        }
        if (download) {
          x <- fetch(date)
          rows <- check_month(x, date)
          unchanged <- length(existing) && tryCatch(identical(x, read_month(path)),
                                                     error = function(e) FALSE)
          if (!unchanged) save_month(x, path, archive)
          status <- if (unchanged) "Unchanged" else if (length(existing)) "Revised" else "New"
        } else {
          rows <- check_month(read_month(path), date)
          status <- "Cached"
        }
        rows
      }, error = function(e) {
        status <<- "Failed"
        msg <- conditionMessage(e)
        if (nzchar(census_api_key)) msg <- gsub(census_api_key, "[hidden]", msg, fixed = TRUE)
        detail <<- gsub("https?://[^[:space:]]+", "[URL hidden]", msg)
        NULL
      }))
    }
    write.table(data.frame(ReferenceMonth = date, Mode = mode, Status = status,
                           Source = if (status %in% c("Cached", "Not collected")) status else source_type,
                           ErrorMessage = detail), log_path, sep = ",", row.names = FALSE,
                col.names = i == 1, append = i > 1, fileEncoding = "UTF-8")
  }
  required <- !dates %in% known_gaps
  if (!any(required) || any(vapply(results[required], is.null, logical(1)))) {
    stop("Incomplete refresh. Dashboard files preserved. See ", log_path)
  }

  bands <- c("25-54", "25-44")
  paths <- file.path(root, "Processed", c("CPS_Monthly_Labour_Summary.csv",
                                         "CPS_Monthly_Labour_Summary_25_44.csv"))
  data <- lapply(1:2, function(j) bind_rows(lapply(results[required], function(x) x[[j]])))
  report <- bind_rows(Map(changes, data, paths, bands))
  if (nrow(report)) {
    write.csv(report, file.path(root, "Revisions", paste0(id, ".csv")),
              row.names = FALSE, fileEncoding = "UTF-8")
  }
  staged <- paste0(paths, ".", id, ".tmp")
  on.exit(unlink(staged), add = TRUE)
  for (j in 1:2) {
    write.csv(data[[j]], staged[j], row.names = FALSE, fileEncoding = "UTF-8")
    check <- read.csv(staged[j], fileEncoding = "UTF-8")
    stopifnot(nrow(check) == 6 * sum(required), identical(names(check), names(data[[j]])))
  }
  # Publish the primary dashboard last.
  for (j in 2:1) replace_checked(staged[j], paths[j], archive)
  message("Published ", sum(required), " months through ", format(last, "%Y-%m"),
          ". Changed values: ", nrow(report),
          "\nDashboard: ", paths[1], "\nLog: ", log_path)
  invisible(list(summary = data[[1]], younger = data[[2]], revisions = report, log = log_path))
}

# Source in RStudio or run using Rscript. Tests disable this block.
if (isTRUE(getOption("cps.autorun", TRUE))) all_history_result <- run_cps()
