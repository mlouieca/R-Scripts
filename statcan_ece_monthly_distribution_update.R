# Keep standalone downloads usable without sourcing another file.
if (getRversion() < "4.2.0") stop("Use R 4.2 or newer.")
required_packages <- c("readxl", "readr", "dplyr", "purrr", "stringr", "lubridate", "tibble")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop("Missing or unloadable packages: ", paste(missing_packages, collapse = ", "),
       "\nRun R Package Setup - Quants Mini.R, then restart R and retry.",
       "\nLibraries: ", paste(.libPaths(), collapse = ", "), call. = FALSE)
}

library(readxl)
library(readr)
library(dplyr)
library(purrr)
library(stringr)
library(lubridate)
library(tibble)

# ---------------------------------------------------
# Configuration
# ---------------------------------------------------

env_value <- function(name, default) {
  value <- Sys.getenv(name, unset = NA_character_)

  if (is.na(value) || value == "") {
    return(default)
  }

  value
}

env_flag <- function(name, default = FALSE) {
  value <- Sys.getenv(name, unset = NA_character_)

  if (is.na(value) || value == "") {
    return(default)
  }

  tolower(value) %in% c("1", "true", "yes", "y")
}

current_script_path <- function() {
  for (frame in rev(sys.frames())) {
    path <- frame[["ofile"]]
    if (is.character(path) && length(path) == 1L && nzchar(path)) {
      if (!is.null(frame[["owd"]])) return(file.path(getwd(), basename(path)))
      return(normalizePath(path, mustWork = TRUE))
    }
  }
  command_args <- commandArgs(trailingOnly = FALSE)
  file_arg <- "--file="
  file_match <- command_args[str_starts(command_args, file_arg)]

  if (length(file_match) > 0) {
    path <- str_remove(file_match[1], file_arg)
    if (!file.exists(path)) path <- gsub("~+~", " ", path, fixed = TRUE)
    return(normalizePath(path, mustWork = TRUE))
  }

  if (requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    active_document <- rstudioapi::getActiveDocumentContext()$path

    if (!is.null(active_document) && active_document != "") {
      return(normalizePath(active_document, mustWork = FALSE))
    }
  }

  NA_character_
}

script_path <- current_script_path()
script_dir <- if (!is.na(script_path)) dirname(script_path) else getwd()
pipeline_root <- normalizePath(file.path(script_dir, ".."), mustWork = FALSE)

distribution_folder <- env_value(
  "ECE_DISTRIBUTION_FOLDER",
  file.path(pipeline_root, "02_Input_Monthly_Distributions")
)
distribution_file_pattern <- env_value(
  "ECE_DISTRIBUTION_FILE_PATTERN",
  "^(ChildCareOcc_ESDC_LFS_Tables_\\d{6}|Monthly Distribution.*)\\.(xlsx|xls)$"
)

powerbi_csv_folder <- env_value(
  "ECE_POWERBI_CSV_FOLDER",
  file.path(pipeline_root, "03_Output_PowerBI")
)
powerbi_combined_csv_path <- env_value(
  "ECE_POWERBI_COMBINED_CSV",
  file.path(powerbi_csv_folder, "historical_ece_data_powerbi.csv")
)
powerbi_readme_path <- env_value(
  "ECE_POWERBI_README",
  file.path(powerbi_csv_folder, "historical_ece_data_powerbi_README.md")
)
backup_folder <- env_value(
  "ECE_BACKUP_FOLDER",
  file.path(pipeline_root, "04_Backups")
)

backup_existing_file <- env_flag("ECE_BACKUP_EXISTING_FILE", TRUE)


combined_noc_occupation <- "Combined NOCs: 42202 Early childhood educators and assistants; 44100 Home child care providers"

# ---------------------------------------------------
# Helpers
# ---------------------------------------------------

extract_reference_period_from_filename <- function(path) {
  as.integer(str_extract(basename(path), "\\d{6}"))
}

find_distribution_files <- function(folder, pattern) {
  files <- list.files(
    path = folder,
    pattern = pattern,
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(files) == 0) {
    stop(
      "No monthly distribution workbooks found in: ",
      folder,
      "\nPattern: ",
      pattern,
      call. = FALSE
    )
  }

  tibble(
    path = files,
    filename_reference_period = extract_reference_period_from_filename(files),
    modified_time = file.info(files)$mtime
  ) |>
    arrange(filename_reference_period, modified_time, path) |>
    pull(path)
}

drop_empty_columns <- function(data) {
  data |>
    select(where(function(column) {
      values <- as.character(column)
      !all(is.na(values) | str_trim(values) == "")
    }))
}

canonicalize_header <- function(header) {
  header |>
    str_replace_all("[\r\n]+", " ") |>
    str_squish() |>
    str_replace("^Estimate \\(rounded\\)\\d*$", "Estimate (rounded)") |>
    str_replace(
      "^Coefficient of variation \\(%\\) of estimate\\d*$",
      "Coefficient of variation (%) of estimate"
    ) |>
    str_replace(
      "^Lower bound \\(95% CI\\) of estimate\\d*$",
      "Lower bound (95% CI) of estimate"
    ) |>
    str_replace(
      "^Upper bound \\(95% CI\\) of estimate\\d*$",
      "Upper bound (95% CI) of estimate"
    )
}

rename_first_match <- function(data, new_name, aliases) {
  if (new_name %in% names(data)) {
    return(data)
  }

  match_index <- which(names(data) %in% aliases)

  if (length(match_index) == 0) {
    return(data)
  }

  names(data)[match_index[1]] <- new_name
  data
}

rename_to_internal_names <- function(data) {
  names(data) <- canonicalize_header(names(data))

  aliases <- list(
    reference_period = c("reference_period", "Reference Period"),
    reference_month = c("reference_month", "reference_date", "Reference Month"),
    province = c("province", "Province"),
    occupation_5_digit_noc = c(
      "occupation_5_digit_noc",
      "occupation_5digit_noc",
      "Occupation (5-digit NOC)"
    ),
    variable = c("variable", "Variable"),
    estimate_rounded = c("estimate_rounded", "estimate", "Estimate (rounded)"),
    coefficient_of_variation_pct = c(
      "coefficient_of_variation_pct",
      "coefficient_of_variation_percent",
      "Coefficient of variation (%) of estimate"
    ),
    standard_error = c("standard_error", "Standard error of estimate"),
    lower_bound_95_ci = c(
      "lower_bound_95_ci",
      "Lower bound (95% CI) of estimate"
    ),
    upper_bound_95_ci = c(
      "upper_bound_95_ci",
      "Upper bound (95% CI) of estimate"
    ),
    source_table = c("source_table", "Source Table"),
    series_type = c("series_type", "Series Type"),
    moving_average_months = c(
      "moving_average_months",
      "Moving Average Months"
    ),
    source_file = c("source_file", "Source File"),
    loaded_at = c("loaded_at", "Loaded At")
  )

  reduce2(
    .x = names(aliases),
    .y = aliases,
    .init = data,
    .f = rename_first_match
  )
}

parse_number_safely <- function(value) {
  suppressWarnings(parse_number(as.character(value)))
}

parse_reference_period <- function(value) {
  as.integer(str_extract(as.character(value), "\\d{6}"))
}

reference_period_to_month <- function(reference_period) {
  year_value <- reference_period %/% 100
  month_value <- reference_period %% 100

  ymd(sprintf("%04d-%02d-01", year_value, month_value))
}

standardize_numeric_columns <- function(data) {
  numeric_columns <- c(
    "estimate_rounded",
    "coefficient_of_variation_pct",
    "standard_error",
    "lower_bound_95_ci",
    "upper_bound_95_ci",
    "moving_average_months"
  )

  for (column in intersect(numeric_columns, names(data))) {
    data[[column]] <- parse_number_safely(data[[column]])
  }

  data
}

add_missing_column <- function(data, column_name, value = NA) {
  if (!column_name %in% names(data)) {
    data[[column_name]] <- value
  }

  data
}

select_output_columns <- function(data) {
  output_columns <- c(
    "reference_period",
    "reference_month",
    "province",
    "occupation_5_digit_noc",
    "variable",
    "estimate_rounded",
    "coefficient_of_variation_pct",
    "standard_error",
    "lower_bound_95_ci",
    "upper_bound_95_ci",
    "source_table",
    "series_type",
    "moving_average_months",
    "source_file",
    "loaded_at"
  )

  for (column in output_columns) {
    data <- add_missing_column(data, column)
  }

  data |>
    select(all_of(output_columns))
}

# ---------------------------------------------------
# Read the StatCan distribution workbook
# ---------------------------------------------------

table_definitions <- tribble(
  ~sheet_pattern, ~source_table, ~series_type, ~moving_average_months, ~default_occupation,
  "^Table 1", "Table 1", "monthly_combined_nocs", 1L, combined_noc_occupation,
  "^Table 2", "Table 2", "three_month_moving_average_separate_nocs", 3L, NA_character_,
  "^Table 3", "Table 3", "monthly_separate_nocs", 1L, NA_character_
)

match_sheet_name <- function(available_sheets, sheet_pattern) {
  matches <- available_sheets[str_detect(available_sheets, regex(sheet_pattern, ignore_case = TRUE))]

  if (length(matches) == 0) {
    stop(
      "Could not find a sheet matching pattern: ",
      sheet_pattern,
      "\nAvailable sheets: ",
      paste(available_sheets, collapse = ", "),
      call. = FALSE
    )
  }

  matches[1]
}

read_distribution_sheet <- function(workbook_path, table_definition) {
  available_sheets <- excel_sheets(workbook_path)
  sheet_name <- match_sheet_name(available_sheets, table_definition$sheet_pattern)

  raw_data <- read_excel(
    path = workbook_path,
    sheet = sheet_name,
    skip = 2,
    col_types = "text",
    .name_repair = "minimal"
  )

  raw_data |>
    drop_empty_columns() |>
    rename_to_internal_names() |>
    mutate(
      source_table = table_definition$source_table,
      series_type = table_definition$series_type,
      moving_average_months = table_definition$moving_average_months,
      source_file = basename(workbook_path),
      loaded_at = as.character(Sys.time())
    ) |>
    add_missing_column("occupation_5_digit_noc", table_definition$default_occupation) |>
    mutate(
      occupation_5_digit_noc = if_else(
        is.na(occupation_5_digit_noc) | str_trim(occupation_5_digit_noc) == "",
        table_definition$default_occupation,
        occupation_5_digit_noc
      ),
      reference_period = parse_reference_period(reference_period),
      reference_month = reference_period_to_month(reference_period)
    ) |>
    standardize_numeric_columns() |>
    filter(!is.na(reference_period)) |>
    select_output_columns()
}

read_monthly_distribution <- function(workbook_path) {
  pmap_dfr(
    table_definitions,
    function(sheet_pattern, source_table, series_type, moving_average_months, default_occupation) {
      read_distribution_sheet(
        workbook_path = workbook_path,
        table_definition = tibble(
          sheet_pattern = sheet_pattern,
          source_table = source_table,
          series_type = series_type,
          moving_average_months = moving_average_months,
          default_occupation = default_occupation
        )
      )
    }
  )
}

# ---------------------------------------------------
# Read and standardize the existing historical file
# ---------------------------------------------------

read_existing_history <- function(csv_path) {
  if (!file.exists(csv_path)) {
    if (!env_flag("ECE_INITIALIZE_HISTORY", FALSE))
      stop("Missing ECE history: ", csv_path,
           ". Restore the baseline or set ECE_INITIALIZE_HISTORY=true for a deliberate rebuild.")
    return(tibble())
  }

  read_csv(
    file = csv_path,
    col_types = cols(.default = col_character()),
    show_col_types = FALSE
  ) |>
    drop_empty_columns() |>
    rename_to_internal_names() |>
    add_missing_column("reference_month") |>
    add_missing_column("source_table") |>
    add_missing_column("series_type") |>
    add_missing_column("moving_average_months") |>
    add_missing_column("source_file") |>
    add_missing_column("loaded_at") |>
    mutate(
      source_table = source_table_id(coalesce(source_table, "Table 2")),
      moving_average_months = coalesce(
        moving_average_months,
        if_else(source_table == "Table 2", "3", "1")
      ),
      source_file = coalesce(source_file, basename(csv_path)),
      loaded_at = coalesce(loaded_at, NA_character_),
      reference_period = parse_reference_period(reference_period)
    ) |>
    mutate(
      series_type = coalesce(series_type, normalized_series_type(source_table))
    ) |>
    mutate(
      occupation_5_digit_noc = if_else(
        source_table == "Table 1" &
          (is.na(occupation_5_digit_noc) |
             str_detect(occupation_5_digit_noc, regex("^Combined NOCs", ignore_case = TRUE))),
        combined_noc_occupation,
        occupation_5_digit_noc
      )
    ) |>
    mutate(
      reference_month = if_else(
        is.na(reference_month) | str_trim(as.character(reference_month)) == "",
        as.character(reference_period_to_month(reference_period)),
        as.character(reference_month)
      )
    ) |>
    standardize_numeric_columns() |>
    mutate(reference_month = ymd(reference_month)) |>
    filter(!is.na(reference_period)) |>
    select_output_columns()
}

# ---------------------------------------------------
# Merge and write history
# ---------------------------------------------------

deduplicate_history <- function(data) {
  key_columns <- c(
    "source_table",
    "reference_period",
    "province",
    "occupation_5_digit_noc",
    "variable"
  )

  data |>
    group_by(across(all_of(key_columns))) |>
    slice_tail(n = 1) |>
    ungroup()
}

format_for_power_bi_csv <- function(data) {
  output <- data |>
    arrange(
      reference_period,
      source_table,
      province,
      occupation_5_digit_noc,
      variable
    ) |>
    select_output_columns()

  names(output) <- c(
    "Reference Period",
    "Reference Month",
    "Province",
    "Occupation (5-digit NOC)",
    "Variable",
    "Estimate (rounded)",
    "Coefficient of variation (%) of estimate",
    "Standard error of estimate",
    "Lower bound (95% CI) of estimate",
    "Upper bound (95% CI) of estimate",
    "Source Table",
    "Series Type",
    "Moving Average Months",
    "Source File",
    "Loaded At"
  )

  output
}

source_table_id <- function(source_table) {
  case_when(
    str_detect(source_table, regex("^Table 1", ignore_case = TRUE)) ~ "Table 1",
    str_detect(source_table, regex("^Table 2", ignore_case = TRUE)) ~ "Table 2",
    str_detect(source_table, regex("^Table 3", ignore_case = TRUE)) ~ "Table 3",
    TRUE ~ source_table
  )
}

source_sheet_name <- function(table_id) {
  case_when(
    table_id == "Table 1" ~ "Table 1 - monthly combined N",
    table_id == "Table 2" ~ "Table 2 - 3MMA separate NOCs",
    table_id == "Table 3" ~ "Table 3 - monthly separate N",
    TRUE ~ table_id
  )
}

normalized_series_type <- function(table_id) {
  case_when(
    table_id == "Table 1" ~ "monthly_combined_nocs",
    table_id == "Table 2" ~ "three_month_moving_average_separate_nocs",
    table_id == "Table 3" ~ "monthly_separate_nocs",
    TRUE ~ str_to_lower(str_replace_all(table_id, "[^A-Za-z0-9]+", "_"))
  )
}

normalized_frequency <- function(table_id, moving_average_months) {
  case_when(
    table_id == "Table 2" ~ "3MMA",
    moving_average_months == 3 ~ "3MMA",
    TRUE ~ "Monthly"
  )
}

normalized_noc_detail <- function(table_id) {
  case_when(
    table_id == "Table 1" ~ "Combined NOCs",
    TRUE ~ "Separate NOCs"
  )
}

normalized_table_title <- function(table_id) {
  case_when(
    table_id == "Table 1" ~ "Table 1: Monthly combined NOCs",
    table_id == "Table 2" ~ "Table 2: 3MMA separate NOCs",
    table_id == "Table 3" ~ "Table 3: Monthly separate NOCs",
    TRUE ~ table_id
  )
}

parse_noc_code <- function(occupation) {
  case_when(
    str_detect(occupation, "^\\d{5}\\s+") ~ str_extract(occupation, "^\\d{5}"),
    str_detect(occupation, regex("^Combined NOCs", ignore_case = TRUE)) ~ "42202+44100",
    TRUE ~ NA_character_
  )
}

parse_noc_title <- function(occupation) {
  case_when(
    str_detect(occupation, "^\\d{5}\\s+") ~ str_squish(str_remove(occupation, "^\\d{5}\\s+")),
    str_detect(occupation, regex("^Combined NOCs", ignore_case = TRUE)) ~
      "Early childhood educators and assistants + Home child care providers",
    TRUE ~ occupation
  )
}

format_for_normalized_power_bi_csv <- function(data) {
  data |>
    select_output_columns() |>
    mutate(
      source_table = source_table_id(source_table),
      source_sheet = source_sheet_name(source_table),
      table_title = normalized_table_title(source_table),
      series_type = normalized_series_type(source_table),
      frequency = normalized_frequency(source_table, moving_average_months),
      noc_detail = normalized_noc_detail(source_table),
      reference_date = as.character(reference_month),
      year = reference_period %/% 100,
      month = reference_period %% 100,
      occupation_5digit_noc = occupation_5_digit_noc,
      noc_code = parse_noc_code(occupation_5digit_noc),
      noc_title = parse_noc_title(occupation_5digit_noc),
      estimate = estimate_rounded,
      coefficient_of_variation_percent = coefficient_of_variation_pct,
      is_suppressed = if_all(
        c(
          estimate_rounded,
          coefficient_of_variation_pct,
          standard_error,
          lower_bound_95_ci,
          upper_bound_95_ci
        ),
        is.na
      )
    ) |>
    arrange(
      reference_period,
      source_table,
      province,
      occupation_5digit_noc,
      variable
    ) |>
    select(
      source_sheet,
      source_table,
      table_title,
      series_type,
      frequency,
      noc_detail,
      reference_period,
      reference_date,
      year,
      month,
      province,
      occupation_5digit_noc,
      noc_code,
      noc_title,
      variable,
      estimate,
      coefficient_of_variation_percent,
      standard_error,
      lower_bound_95_ci,
      upper_bound_95_ci,
      is_suppressed
    )
}

write_normalized_power_bi_csvs <- function(data, combined_path, readme_path) {
  normalized <- format_for_normalized_power_bi_csv(data)
  output_directory <- dirname(combined_path)

  dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)

  table_outputs <- tribble(
    ~source_table, ~filename,
    "Table 1", "historical_ece_table_1_monthly_combined_nocs.csv",
    "Table 2", "historical_ece_table_2_3mma_separate_nocs.csv",
    "Table 3", "historical_ece_table_3_monthly_separate_nocs.csv"
  ) |>
    mutate(path = file.path(output_directory, filename))

  targets <- c(table_outputs$path, readme_path, combined_path)
  staged <- vapply(targets, function(x) tempfile(".ece-", dirname(x)), character(1))
  on.exit(unlink(staged), add = TRUE)
  write_excel_csv(normalized, staged[5], na = "")
  verify <- function(path, expected) {
    actual <- read_csv(path, col_types = cols(.default = col_character()), show_col_types = FALSE)
    if (!identical(names(actual), names(expected)) || nrow(actual) != nrow(expected) ||
        !identical(actual$source_table, expected$source_table))
      stop("CSV schema, row count or table membership mismatch.")
  }
  verify(staged[5], normalized)

  pwalk(
    mutate(table_outputs, path = unname(staged[1:3])),
    function(source_table, filename, path) {
      normalized |>
        filter(.data$source_table == .env$source_table) |>
        write_excel_csv(path, na = "")
    }
  )

  readme_lines <- c(
    "# Historical ECE Data CSV Export",
    "",
    "Generated files:",
    "- historical_ece_data_powerbi.csv: all three workbook tabs in one normalized table.",
    "- historical_ece_table_1_monthly_combined_nocs.csv: Table 1 only.",
    "- historical_ece_table_2_3mma_separate_nocs.csv: Table 2 only.",
    "- historical_ece_table_3_monthly_separate_nocs.csv: Table 3 only.",
    "",
    "Power BI notes:",
    "- Use source_table, series_type, frequency, and noc_detail to keep the tabs logically separate.",
    "- reference_date is the first day of the source YYYYMM reference period and is ready for date relationships.",
    "- Numeric measure columns are blank when the source workbook used '.' for suppressed/unavailable values.",
    "- is_suppressed is TRUE when all numeric measure columns were suppressed/unavailable on the source row.",
    "",
    "Columns:",
    paste0("- ", names(normalized))
  )

  for (i in 1:3) {
    verify(staged[i], normalized[normalized$source_table == table_outputs$source_table[i], ])
  }
  write_lines(readme_lines, staged[4])
  publish_checked(staged, targets)

  list(
    combined_path = combined_path,
    readme_path = readme_path,
    table_paths = table_outputs$path,
    combined_rows = nrow(normalized),
    table_rows = normalized |>
      count(source_table, series_type, frequency, noc_detail, name = "rows")
  )
}

# Stage beside each destination so renames stay on one filesystem.
publish_checked <- function(staged, targets) {
  stopifnot(length(staged) == length(targets), all(file.exists(staged)),
            all(file.size(staged) > 0), !anyDuplicated(targets), !any(dir.exists(targets)))
  previous <- vapply(targets, function(x) tempfile(".previous-", dirname(x)), character(1))
  installed <- saved <- rep(FALSE, length(targets))
  done <- FALSE
  on.exit({
    if (done) {
      unlink(previous[saved])
    } else {
      for (i in rev(seq_along(targets))) {
        if (installed[i]) unlink(targets[i])
        if (saved[i] && !file.rename(previous[i], targets[i]))
          warning("Restore original manually from ", previous[i])
      }
    }
  })
  for (i in seq_along(targets)) {
    if (file.exists(targets[i])) {
      if (!file.rename(targets[i], previous[i])) stop("Cannot move existing file: ", targets[i])
      saved[i] <- TRUE
    }
    if (!file.rename(staged[i], targets[i])) stop("Cannot publish ", targets[i])
    installed[i] <- TRUE
  }
  done <- TRUE
}

validate_ece <- function(data) {
  if (!nrow(data) || !setequal(unique(data$source_table), paste("Table", 1:3)))
    stop("Expected nonempty ECE Tables 1, 2 and 3.")
  p <- data$reference_period
  if (anyNA(p) || any(p %% 100 < 1 | p %% 100 > 12 | p < 190001 | p > 999912))
    stop("Invalid ECE reference period.")
  for (key in c("province", "occupation_5_digit_noc", "variable")) {
    if (anyNA(data[[key]]) || any(!nzchar(trimws(data[[key]])))) stop("Missing ECE key: ", key)
  }
  invisible(TRUE)
}

check_history <- function(history, incoming, updated) {
  validate_ece(incoming)
  validate_ece(updated)
  if (nrow(updated) < nrow(history)) stop("Unexpected loss of historical rows.")
  for (id in unique(updated$source_table)) {
    periods <- sort(unique(updated$reference_period[updated$source_table == id]))
    if (any(diff(periods %/% 100 * 12 + periods %% 100) > 1))
      warning("Check gaps in ", id, " reference periods.")
  }
}

backup_file <- function(file_path, backup_directory = dirname(file_path)) {
  if (!file.exists(file_path)) {
    return(invisible(NULL))
  }

  dir.create(backup_directory, recursive = TRUE, showWarnings = FALSE)

  timestamp <- paste(format(Sys.time(), "%Y%m%d_%H%M%OS6"), Sys.getpid(), sep = "-")
  backup_path <- file.path(
    backup_directory,
    paste0(tools::file_path_sans_ext(basename(file_path)), " backup ", timestamp, ".csv")
  )

  if (!file.copy(file_path, backup_path, overwrite = FALSE) ||
      !isTRUE(tools::md5sum(file_path) == tools::md5sum(backup_path)))
    stop("Backup failed verification. History unchanged. Check ", backup_path)
  message("Backup created: ", backup_path)
}

update_monthly_history <- function(
  distribution_paths,
  baseline_combined_path,
  baseline_readme_path,
  backup_directory,
  backup_existing = TRUE
) {
  existing_history <- read_existing_history(baseline_combined_path)
  monthly_distribution <- map_dfr(distribution_paths, function(path) {
    rows <- read_monthly_distribution(path)
    validate_ece(rows)
    rows
  })

  # Re-running the script will not duplicate existing data. Rows are unique at the
  # table, month, province, occupation, and variable grain; if a repeated row is
  # found, the last version read from the distribution workbooks is kept.
  updated_history <- bind_rows(existing_history, monthly_distribution) |>
    deduplicate_history()

  check_history(existing_history, monthly_distribution, updated_history)

  if (backup_existing && file.exists(baseline_combined_path)) {
    backup_file(baseline_combined_path, backup_directory)
  }

  normalized_outputs <- write_normalized_power_bi_csvs(
    updated_history,
    combined_path = baseline_combined_path,
    readme_path = baseline_readme_path
  )

  list(
    distribution_paths = distribution_paths,
    baseline_combined_path = normalized_outputs$combined_path,
    baseline_readme_path = normalized_outputs$readme_path,
    baseline_table_paths = normalized_outputs$table_paths,
    baseline_rows = normalized_outputs$combined_rows,
    baseline_table_rows = normalized_outputs$table_rows,
    normalized_combined_path = normalized_outputs$combined_path,
    normalized_readme_path = normalized_outputs$readme_path,
    normalized_table_paths = normalized_outputs$table_paths,
    normalized_rows = normalized_outputs$combined_rows,
    normalized_table_rows = normalized_outputs$table_rows,
    existing_rows = nrow(existing_history),
    monthly_rows = nrow(monthly_distribution),
    output_rows = nrow(updated_history),
    reference_periods_added = sort(unique(monthly_distribution$reference_period))
  )
}

# ---------------------------------------------------
# Run
# ---------------------------------------------------

if (isTRUE(getOption("ece.autorun", TRUE))) {
monthly_distribution_paths <- find_distribution_files(
  folder = distribution_folder,
  pattern = distribution_file_pattern
)

result <- update_monthly_history(
  distribution_paths = monthly_distribution_paths,
  baseline_combined_path = powerbi_combined_csv_path,
  baseline_readme_path = powerbi_readme_path,
  backup_directory = backup_folder,
  backup_existing = backup_existing_file
)

message("Distribution folder: ", distribution_folder)
message("Distribution workbooks read: ", length(result$distribution_paths))
message("Distribution workbook names:")
for (path in result$distribution_paths) {
  message("  - ", basename(path))
}
message("Baseline combined CSV overwritten: ", result$baseline_combined_path)
message("Baseline table CSVs overwritten:")
for (path in result$baseline_table_paths) {
  message("  - ", path)
}
message("Baseline README written: ", result$baseline_readme_path)
message("Backup folder: ", backup_folder)
message("Existing rows read: ", result$existing_rows)
message("Monthly rows read: ", result$monthly_rows)
message("Output rows after dedupe: ", result$output_rows)
message("Baseline output rows: ", result$baseline_rows)
message("Baseline output rows by source table:")
for (row_index in seq_len(nrow(result$baseline_table_rows))) {
  row <- result$baseline_table_rows[row_index, ]
  message(
    "  - ",
    row$source_table,
    " / ",
    row$series_type,
    " / ",
    row$frequency,
    " / ",
    row$noc_detail,
    ": ",
    row$rows
  )
}
message(
  "Reference periods loaded from workbook: ",
  paste(result$reference_periods_added, collapse = ", ")
)
}
