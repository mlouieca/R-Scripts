# Synthetic inputs only. Never point a refresh at the analyst's files.
options(ece.autorun = FALSE)
root <- tempfile("analyst space ")
dir.create(root)
fails <- function(x) inherits(try(force(x), silent = TRUE), "try-error")
scripts <- list.files(pattern = "^statcan.*[.]R$")
for (script in scripts) {
  env <- new.env()
  copy <- file.path(root, script)
  stopifnot(file.copy(script, copy))
  source(copy, local = env, encoding = "UTF-8")
  stopifnot(normalizePath(env$script_dir) == normalizePath(root))
  with(env, {
    x <- tibble(source_table = paste("Table", 1:3), reference_period = 202601L,
        province = "Total", occupation_5_digit_noc = c(combined_noc_occupation, "42202 ECE", "42202 ECE"),
        variable = "Employment", estimate_rounded = 101:103, coefficient_of_variation_pct = 2,
        standard_error = 1, lower_bound_95_ci = 90, upper_bound_95_ci = 110,
        reference_month = as.Date("2026-01-01"), moving_average_months = c(1L,3L,1L))
    validate_ece(x)
    stopifnot(fails(validate_ece(x[-1, ])), fails(validate_ece(transform(x, reference_period = 202613L))),
              nrow(deduplicate_history(bind_rows(x, x))) == 3)
    if (grepl("distribution", script)) {
      Sys.unsetenv("ECE_INITIALIZE_HISTORY")
      file <- file.path(root, "combined.csv")
      stopifnot(fails(read_existing_history(file)))
      out <- write_normalized_power_bi_csvs(x, file, file.path(root, "notes.md"))
      stopifnot(nrow(read_existing_history(file)) == 3)
      for (i in 1:3) stopifnot(identical(read_csv(out$table_paths[i], show_col_types = FALSE)$source_table,
                                          paste("Table", i)))
    } else {
      file <- file.path(root, "output.xlsx")
      meta <- setNames(rep(list(list(title = "Test", footnotes = character())), 3), x$source_table)
      write_history_workbook(x, file, meta)
      stopifnot(nrow(read_existing_history(file)) == 3, format_period_label(202602L) == "February 2026")
    }
    backup_file(file, file.path(root, "backups"))
    stopifnot(fails(suppressWarnings(backup_file(file, file))))
    targets <- file.path(root, c("one", "two"))
    for (path in targets) writeLines("original", path)
    stage <- tempfile(tmpdir = root)
    writeLines("replacement", stage)
    # Reuse one staged file to force the second move to fail.
    stopifnot(fails(suppressWarnings(publish_checked(c(stage, stage), targets))),
              all(vapply(targets, readLines, character(1)) == "original"))
  })
}
unlink(root, recursive = TRUE)
message("ECE portability checks passed")
