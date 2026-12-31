# Run from the checkout, or pass its path and optionally a Power-BI checkout.
# No downloads, installations, refreshes or writes.
local({
  args <- commandArgs(trailingOnly = TRUE)
  repo <- if (length(args)) args[1] else "."
  if (!file.exists(file.path(repo, "statcan_ece_monthly_distribution_update.R")))
    stop("Run from R-Scripts or pass its directory as argument 1.")
  report <- function(ok, label, detail = "") {
    cat(if (ok) "PASS " else "CHECK", " ", label, " ", detail, "\n", sep = "")
  }
  report(getRversion() >= "4.2.0", "R >= 4.2", R.version.string)
  cat("Libraries ", paste(.libPaths(), collapse = ", "), "\n")
  locks <- unlist(lapply(.libPaths(), list.files, pattern = "^00LOCK", full.names = TRUE))
  report(!length(locks), "No installation locks", paste(locks, collapse = ", "))
  for (path in list.files(repo, pattern = "^(cps_|statcan_).*[.]R$", full.names = TRUE)) {
    expr <- parse(path, encoding = "UTF-8")
    packages <- Filter(function(x) is.call(x) && identical(x[[1]], quote(library)), as.list(expr))
    needed <- vapply(packages, function(x) as.character(x[[2]]), character(1))
    bad <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
    report(!length(bad), paste("Package check for", basename(path)), paste(bad, collapse = ", "))
  }
  cat("Optional CPS cache format ", if (requireNamespace("arrow", quietly = TRUE)) "Parquet" else "RDS only", "\n")
  report(nzchar(Sys.getenv("CENSUS_API_KEY")), "API mode only (ZIP needs no key)")
  root <- dirname(normalizePath(repo))
  setting <- function(key, fallback) {
    value <- Sys.getenv(key)
    if (nzchar(value)) path.expand(value) else fallback
  }
  inputs <- setting("ECE_DISTRIBUTION_FOLDER", file.path(root, "02_Input_Monthly_Distributions"))
  pattern <- setting("ECE_DISTRIBUTION_FILE_PATTERN", "^(ChildCareOcc_ESDC_LFS_Tables_\\d{6}|Monthly Distribution.*)\\.(xlsx|xls)$")
  report(length(list.files(inputs, pattern, ignore.case = TRUE)) > 0, "Monthly inputs (shared layout)", inputs)
  csv <- setting("ECE_POWERBI_COMBINED_CSV", file.path(setting("ECE_POWERBI_CSV_FOLDER",
    file.path(root, "03_Output_PowerBI")), "historical_ece_data_powerbi.csv"))
  excel <- setting("ECE_EXCEL_WORKBOOK", setting("ECE_POWERBI_WORKBOOK",
    file.path(setting("ECE_EXCEL_WORKBOOK_FOLDER", setting("ECE_POWERBI_WORKBOOK_FOLDER",
      file.path(root, "03_Output_Excel"))), "Historical ECE data.xlsx")))
  for (f in c(csv, excel)) {
    report(file.exists(f) && file.access(f, 6) == 0, "Readable/writable baseline", f)
  }
  report(!file.exists(file.path(dirname(excel), paste0("~$", basename(excel)))), "No Excel owner file detected")
  for (folder in c(dirname(csv), dirname(excel), setting("ECE_BACKUP_FOLDER", file.path(root, "04_Backups")),
                   setting("CPS_OUTPUT_DIR", file.path(repo, "CPS_Output")))) {
    ancestor <- folder
    while (!dir.exists(ancestor) && dirname(ancestor) != ancestor) ancestor <- dirname(ancestor)
    report(file.access(ancestor, 2) == 0, "Writable folder or parent", folder)
  }
  for (base in unique(c(repo, args[-1]))) {
    if (!dir.exists(base)) stop("Cannot scan ", base)
    paths <- list.files(base, pattern = "[.](R|pq|tmdl|ps1)$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    for (f in paths) {
      lines <- chartr("\\", "/", readLines(f, warn = FALSE, encoding = "UTF-8"))
      hits <- grep("([a-z]:/+users/+|/[u]sers/|/[h]ome/)[^/[:space:]]+/", lines, ignore.case = TRUE)
      if (length(hits)) cat("PERSONAL PATH ", f, " lines ", paste(hits, collapse = ", "), "\n", sep = "")
    }
  }
})
