options(cps.autorun = FALSE)
source("cps_monthly_labour_summary_2010_present.R", encoding = "UTF-8")
root <- tempfile()
calls <- character()
revision <- 0
fixture <- function(d) {
  calls <<- c(calls, as.character(d))
  data.frame(ReferenceMonth = d, hryear4 = year(d), hrmonth = month(d),
             hrhhid = "01", hrhhid2 = "02", pulineno = 1:6,
             prtage = c(32, 30, 3, 36, 38, 50), pesex = c(1,2,1,1,2,2),
             pemlr = c(1,3,-1,1,2,1), pwcmpwgt = c(1+revision,rep(1,5)),
             pepar1 = c(-1,-1,1,-1,-1,-1), pepar2 = c(-1,-1,2,-1,-1,-1))
}
run <- function(mode, fetch = fixture, last = "2026-01-01") {
  calls <<- character()
  run_cps(root, mode, "2025-09-01", last, 3, "2025-09-01", "2025-09-30",
          "rds", fetch)
}
a <- run("missing")
stopifnot(length(calls) == 4, nrow(a$summary) == 24, ncol(a$summary) == 16,
          a$summary$Population[1] == 3, a$younger$Population[1] == 2,
          a$summary$ParticipationRate[2] == 1, a$summary$UnemploymentRate[2] == 1,
          read.csv(a$log)$Status[2] == "Not collected")
b <- run("local")
stopifnot(!length(calls), identical(a$summary, b$summary))
run("rolling")
stopifnot(identical(calls, c("2025-11-01","2025-12-01","2026-01-01")))
revision <- 1
z <- run("custom")
stopifnot(identical(calls, "2025-09-01"), nrow(z$revisions) > 0,
          all(z$revisions$ReferenceMonth == as.Date("2025-09-01")),
          0 < length(list.files(file.path(root, "Archive"), recursive = TRUE, pattern = "rds$")))
run("full")
stopifnot(length(calls) == 4)
run("missing")
stopifnot(!length(calls))
files <- list.files(file.path(root, "Processed"), full.names = TRUE)
before <- tools::md5sum(files)
fails <- function(x) inherits(try(x, silent = TRUE), "try-error")
stopifnot(fails(run("full", function(d) fixture(d + 1))),
          fails(run("local", last = "2026-02-01")),
          fails(run("local", last = "2025-12-01")),
          identical(before, tools::md5sum(files)))
run("missing", last = "2026-02-01")
stopifnot(identical(calls, "2026-02-01"))
if (requireNamespace("arrow", quietly = TRUE)) {
  path <- file.path(root, "sample.parquet")
  x <- fixture(as.Date("2026-01-01"))
  save_month(x, path, root)
  check_month(read_month(path), as.Date("2026-01-01"))
}
unlink(root, recursive = TRUE)
message("CPS offline checks passed")
