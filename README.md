# R-Scripts

Utility R and Power Query scripts for data work used across labour market, Census/CPS, and Power BI analysis projects.

## Contents

- R setup scripts for installing common analysis packages.
- CPS monthly summary scripts for U.S. labour-market data.
- Power Query unzip parsers for working with StatCan and other ZIP-based data sources, including ZIP64-compatible variants.

## Notes

These scripts are maintained as practical analysis helpers. Review script parameters and source URLs before running them in a new environment.
## Running on a new computer

Use R 4.2 or newer. Run `Rscript --vanilla check_readiness.R` from this directory before a refresh. Supply the R-Scripts path and optionally a Power-BI checkout as arguments to scan both for personal paths. The check reads files only and flags possible matches, including inactive fallbacks. It reports the shared ECE layout, permissions and Excel owner files as hints. It cannot guarantee access to a synced file.

1. Run **R Package Setup - Quants Mini.R** for the operational scripts. Restart R and check readiness again. Full Quants also installs modelling and reporting tools. Both verify that packages load. If installation locks appear, check for an active installation with IT before attempting cleanup.
2. For US labour data, use [the 2010–present refresh](CPS-refresh.md). It uses public ZIPs by default. Keep the original API-only script for older 2019-based exports. It requires CENSUS_API_KEY and skips October 2025. Set CPS_OUTPUT_DIR to override the respective default output locations. Shared Parquet caches require arrow.
3. For ECE, source the complete saved script or use Rscript. Keep the script directory beside 02_Input_Monthly_Distributions, 03_Output_PowerBI, 03_Output_Excel and 04_Backups. Alternatively set ECE_DISTRIBUTION_FOLDER, ECE_POWERBI_CSV_FOLDER, ECE_EXCEL_WORKBOOK and ECE_BACKUP_FOLDER. Close Excel and avoid concurrent updates. The Excel updater retains personal OneDrive fallbacks for inputs and templates. Set ECE_BASELINE_WORKBOOK_TEMPLATE explicitly when creating a workbook on another PC.
4. Keep historical_ece_data_powerbi.csv in the Power BI output directory. If missing, restore it. Only for an intentional initial build from a complete input archive, set ECE_INITIALIZE_HISTORY=true for that run and unset it afterwards. A missing month generates a warning. Confirm coverage before using the results.
5. By default each updater verifies a backup of its previous primary file. It checks staged outputs before publishing and attempts rollback on a failed move. A machine crash, sync conflict or interrupted process may require manual recovery from backups.

## Release checks

Run `Rscript --vanilla tests/cps_refresh.R` and `Rscript --vanilla tests/portability.R` with Mini dependencies installed. Both use synthetic data. GitHub Actions tests Windows R 4.4.3 and current Linux R. Before deployment, also check the target SharePoint permissions, run on copies of the workbooks and reconcile the newest reference period and table counts in the consuming dashboard.
