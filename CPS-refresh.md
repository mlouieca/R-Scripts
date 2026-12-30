# Monthly US CPS refresh

Open `cps_monthly_labour_summary_2010_present.R` in RStudio with UTF-8 encoding. Install the packages listed near the top once. Use a current version of httr2. Set CENSUS_API_KEY in your environment outside Git. Install arrow for compressed Parquet or use the built-in compressed RDS fallback. Keep CPS_Output outside the repository.

## January 2027

1. Wait until December 2026 Basic Monthly records are available through Census. Source the whole script. The default rolling mode builds all missing months back to January 2010. On an existing cache use full for an annual reconciliation or custom with the supplied 2026 dates for just that year.
2. Check the latest CSV under Logs. October 2025 is marked Not collected. Expect 203 available months through December 2026, with 1,218 rows per age band and 72 rows for 2026. If a download fails, valid months remain cached. Correct the problem and rerun the same mode. A missing December prevents publication.
3. In Power BI, edit the Source step of CPS Monthly Labour Summary once to point to the absolute location of `~/CPS_Output/Processed/CPS_Monthly_Labour_Summary.csv`. Keep UTF-8 and the 16 columns. Refresh and verify the last month. The separate _25_44 file uses the same columns for a narrower age group. Do not append it to the primary table.

## Subsequent runs

Edit refresh_mode and Source again. The end date defaults to the last completed calendar month.

| Mode | What is downloaded |
| --- | --- |
| rolling | Latest three calendar months (refresh_months) plus missing months |
| missing | Missing months only |
| custom | Inclusive custom_start to custom_end plus missing months |
| full | All available months in the configured history |
| local | Nothing. Set end_month to the latest cached month. No key required. |

All modes recalculate both age bands. A smaller date range cannot overwrite a longer published series. For a separate historical experiment use another output_folder. Raw contains the selected survey fields by month. Existing files retain their format. Install arrow to reuse Parquet. If a cache file is unreadable, refresh that month with custom. After a crash, remove .refresh-lock only after confirming no refresh is running.

## Corrections

Check [Census reissues](https://www.census.gov/programs-surveys/cps/data/datasets/cps-basic-footnotes.html). Refresh affected months with custom and restore rolling afterward. This retrieves the weights currently served by the API. It cannot apply new controls to periods Census has not reweighted. Verify the API against the corrected file when a reissue matters.

Archive holds replaced files by run. Revisions reports changed values for previously published groups, including any changes caused by new calculation logic. Rates are fractions and ChangePP is in percentage points. New months and the initial build have no prior values to compare. A failed download or validation blocks both CSV exports. If a file is locked during publication, close the application and rerun. The two CSVs are replaced individually with the primary last.

Run `Rscript tests/cps_refresh.R` from the repository root for synthetic tests. They do not contact Census or change your real data.
