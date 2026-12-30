# Monthly US CPS refresh

Open `cps_monthly_labour_summary_2010_present.R` in RStudio with UTF-8 encoding. Install the packages listed near the top once. Use a current version of httr2. No API key is needed for the default ZIP downloads. Install arrow for compressed Parquet or use the built-in compressed RDS fallback.

Save the script in a writable folder and click **Source** in RStudio, or run it with Rscript. The script creates `CPS_Output` beside itself even when launched from another working directory. The console prints the destination. Git ignores this folder.

To keep an existing cache and Power BI connection, set `Sys.setenv(CPS_OUTPUT_DIR = "~/CPS_Output")` in R before sourcing, or add `CPS_OUTPUT_DIR=~/CPS_Output` to your personal .Renviron and restart R. To switch locations without downloading history again, copy the complete existing CPS_Output folder beside the script before the first run and update Power BI.

## Source and cache

Leave `download_source <- "zip"` to download the [Census Basic Monthly public files](https://www.census.gov/data/datasets/time-series/demo/cps/cps-basic.html). Each temporary ZIP contains the full survey. R reads the needed fields by character position, converts the weights to decimal values, and deletes the ZIP. The cache holds the selected columns, with the archive name in SourceFile. If Census changes its layout, check the new dictionary before changing the reader.

The optional `download_source <- "api"` requests selected fields instead and requires CENSUS_API_KEY outside Git. Both sources use the same cache, calculations and output paths. Switching sources does not force a new historical download. Use full only to deliberately replace the entire history.

## January 2027

1. Source the whole script at any time. If December has not been posted, the run ends in November and reports the detected month. The default rolling mode builds all missing months back to January 2010. Once December is posted, rolling fetches October through December. Use custom with the supplied dates to refresh all of 2026.
2. Check the latest CSV under Logs. October 2025 is marked Not collected. Expect 203 available months through December 2026, with 1,218 rows per age band and 72 rows for 2026. If a download fails, valid months remain cached. Correct the problem and rerun the same mode. An explicit custom range ending in December waits for December availability by stopping before downloads if it is too early.
3. In Power BI, edit the Source step of CPS Monthly Labour Summary once to point to the absolute location of `CPS_Output/Processed/CPS_Monthly_Labour_Summary.csv`. Keep UTF-8 and the 16 columns. Refresh and verify the last month. The separate _25_44 file uses the same columns for a narrower age group. Do not append it to the primary table.

## Subsequent runs

Edit refresh_mode and Source again. Leave `end_month <- NULL` for automatic selection. Each online ZIP run checks the Census directory for the latest completed month with a matching public ZIP. If needed it checks the preceding year. Rolling windows end at the detected month. An unpublished trailing month is excluded. Missing interior months still block publication, except October 2025.

A network failure or unexpected listing stops the refresh. An empty or missing new-year directory permits a previous-year lookup. Existing published months cannot be dropped. A listed ZIP must still pass all download and validation checks. Set an explicit date such as `end_month <- as.Date("2026-12-01")` to bypass listing detection and require that endpoint. API mode retains the calendar cutoff.

| Mode | What is downloaded |
| --- | --- |
| rolling | Latest three calendar months (refresh_months) plus missing months |
| missing | Missing months only |
| custom | Inclusive custom_start to custom_end plus missing months |
| full | All available months in the configured history |
| local | Nothing. Automatically uses the latest cached month. No key required. |

All modes recalculate both age bands. A smaller date range cannot overwrite a longer published series. For a separate historical experiment use another output_folder. Raw contains the selected survey fields by month. Existing files retain their format. Install arrow to reuse Parquet. If a cache file is unreadable, refresh that month with custom. After a crash, remove .refresh-lock only after confirming no refresh is running.

## Corrections

Check [Census reissues](https://www.census.gov/programs-surveys/cps/data/datasets/cps-basic-footnotes.html). Refresh affected months with custom and restore rolling afterward. This retrieves the latest weights in the selected source. It cannot apply new controls to periods Census has not reweighted. Use the ZIP source for reissued public files.

Archive holds replaced files by run. Revisions reports changed values for previously published groups, including any changes caused by new calculation logic. Rates are fractions and ChangePP is in percentage points. New months and the initial build have no prior values to compare. A failed download or validation blocks both CSV exports. If a file is locked during publication, close the application and rerun. The two CSVs are replaced individually with the primary last.

Run `Rscript tests/cps_refresh.R` from the repository root for synthetic tests. They do not contact Census or change your real data.
