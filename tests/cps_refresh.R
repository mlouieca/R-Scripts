options(cps.autorun = FALSE)
source("cps_monthly_labour_summary_2010_present.R", encoding = "UTF-8")
local({
  folder <- tempfile("CPS portable ")
  dir.create(folder)
  script <- file.path(folder, "monthly CPS.R")
  stopifnot(file.copy("cps_monthly_labour_summary_2010_present.R", script))
  old <- Sys.getenv("CPS_OUTPUT_DIR", unset = NA_character_)
  on.exit(if (is.na(old)) Sys.unsetenv("CPS_OUTPUT_DIR") else Sys.setenv(CPS_OUTPUT_DIR = old))
  Sys.unsetenv("CPS_OUTPUT_DIR")
  env <- new.env()
  source(script, local = env, encoding = "UTF-8")
  stopifnot(identical(env$output_folder, file.path(normalizePath(folder, winslash = "/"), "CPS_Output")))
  Sys.setenv(CPS_OUTPUT_DIR = folder)
  source(script, local = env, encoding = "UTF-8")
  stopifnot(identical(env$output_folder, path.expand(folder)))
})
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
# Publication dates are determined from actual file links, never listing order.
listing <- paste('<a href="nov26pub.zip">Nov</a>', "<a href='jan26pub.zip'>Jan</a>",
                 '<a href="dec26pub.zip.bak">backup</a>', '<a href="nov26pub.csv">CSV</a>',
                 '<a href="/dir/oct26pub.zip?download=1">Oct</a>')
available <- parse_cps_index(listing)
old <- as.Date("2010-01-01")
early <- as.Date("2026-12-01")
stopifnot(setequal(available, c("jan26pub.zip", "oct26pub.zip", "nov26pub.zip")),
          latest_cps_zip(old, early, function(y) available) == as.Date("2026-11-01"),
          latest_cps_zip(old, early, function(y) c(available, "dec26pub.zip")) == early,
          latest_cps_zip(old, as.Date("2027-01-01"), function(y) {
            if (y == "2027") character() else "dec26pub.zip"
          }) == early,
          latest_cps_zip(old, as.Date("2025-10-01"), function(y) {
            c("oct25pub.zip", "sep25pub.zip", "nov25pub.zip")
          }) == as.Date("2025-09-01"),
          fails(parse_cps_index("<html>Service unavailable</html>")),
          fails(latest_cps_zip(old, early, function(y) character())),
          fails(latest_cps_zip(old, early, function(y) stop("timeout"))))
# Simulate February before the January archive appears, then after it appears.
sandbox <- tempfile()
auto <- function(index, mode = "rolling") {
  calls <<- character()
  run_cps(sandbox, mode, first = "2025-09-01", last = NULL, storage = "rds",
          fetch = fixture, list_year = index, today = "2026-02-04")
}
idx <- function(y) if (y == "2026") character() else "dec25pub.zip"
early_run <- auto(idx)
stopifnot(identical(calls, c("2025-09-01", "2025-11-01", "2025-12-01")))
new_run <- auto(function(y) "jan26pub.zip")
stopifnot(identical(calls, c("2025-11-01", "2025-12-01", "2026-01-01")))
offline <- auto(function(y) stop("network forbidden"), "local")
stopifnot(!length(calls), identical(offline$summary, new_run$summary))
saved <- list.files(file.path(sandbox, "Processed"), full.names = TRUE)
hashes <- tools::md5sum(saved)
stopifnot(fails(auto(function(y) stop("offline"))), !length(calls),
          fails(auto(idx, "missing")), identical(hashes, tools::md5sum(saved)))
unlink(sandbox, recursive = TRUE)

# Test both parent layouts without the network or an API key.
stopifnot(download_source == "zip")
line <- strrep(" ", 889)
substr(line, 1, 21) <- "000000000000123012010"
substr(line, 71, 75) <- "00123"
substr(line, 122, 123) <- "35"
substr(line, 129, 130) <- "02"
substr(line, 147, 148) <- "03"
substr(line, 180, 181) <- "01"
substr(line, 613, 622) <- "0000012345"
substr(line, 846, 855) <- "0012345678"
substr(line, 886, 889) <- "0102"
jan <- as.Date("2010-01-01")
x <- parse_cps_records(line, jan)
stopifnot(x$SourceFile == "jan10pub.zip", x$hrhhid == "000000000000123",
          x$hrhhid2 == "00123", x$prtage == 35, x$pesex == 2, x$pemlr == 1,
          x$pulineno == 3, x$pwsswgt == 1.2345, x$pwcmpwgt == 1234.5678,
          x$pepar1 == 1, x$pepar2 == 2,
          fails(parse_cps_records(substr(line, 1, 888), jan)),
          fails(parse_cps_records(line, as.Date("2010-02-01"))))
substr(line, 16, 21) <- "112026"
nov <- as.Date("2026-11-01")
stopifnot(parse_cps_records(line, nov)$SourceFile == "nov26pub.zip")
if (nzchar(Sys.which("zip"))) {
  txt <- file.path(root, "nov26pub.dat")
  archive <- file.path(root, "nov26pub.zip")
  writeLines(rep(line, 50000L), txt)
  stopifnot(utils::zip(archive, txt, flags = "-jq") == 0L)
  decoded <- read_cps_zip(archive, nov)
  stopifnot(nrow(decoded) == 50000L, all(decoded$pepar2 == 2))
}
unlink(root, recursive = TRUE)
message("CPS offline checks passed")
