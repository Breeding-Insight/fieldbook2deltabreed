# Contributing to fieldbook2deltabreed

This R package and Shiny app convert Field Book observation exports into files for appending traits to DeltaBreed experiments. Maintain these repository instructions in `AGENTS.md`. `CLAUDE.md` and `GEMINI.md` each contain one line that imports this file. They are plain files, not symlinks, so they also work where Git does not create symlinks, such as Windows. `README.md` documents user-visible behavior and the file layout. Update it when behavior changes.

## When either format changes

1. Identify the Field Book and DeltaBreed versions involved. Inspect a representative Field Book export for exact headers, value encodings and parent links. When Field Book adds a column, add it to `fb_standard_cols` in `R/convert.R`. Otherwise, if that column is blank in a single-level export, the converter takes its name as the level name. Check the destination separately against that DeltaBreed version’s import template or a file that appended without manual edits. A DeltaBreed export can establish column layout. The optional alfalfa Plot and Plant exports in `data/` illustrate v1.3 layouts and come from different environments, so use them only for schema comparisons.
2. Summarize the proposed mapping before editing. Specify which input supplies each changed output field, its position, and what happens when it is absent. Extend the shared converter and add a small regression fixture that works in a fresh clone. Cover the changed format and a previously supported one.

## Before reporting any change

1. Run `Rscript -e 'testthat::test_local()'` from the repo root. Compare exact headers and their order, output row count against distinct observed units, parent IDs, trait values and timestamps. For package changes, run `R CMD build` and `R CMD check --no-manual` from a scratch directory. Regenerate `NAMESPACE` and `man/` with `roxygen2::roxygenise()` when changing roxygen declarations.
2. `data/` is gitignored and absent from a fresh clone. Without it, six reference checks skip. They include every comparison of template columns with real DeltaBreed exports, so passing tests then do not show DeltaBreed compatibility. Ask the maintainer for the sample files, or list the skipped checks in your report.
3. For export changes, start the app with `Rscript run.R` and inspect actual CSV and Excel downloads for single and combined uploads. Confirm hidden template columns, first-row headers and row counts. The browser builds these files: the table is rendered with `server = FALSE` and DataTables Buttons. `shiny::testServer()` therefore sees only the button settings, never a downloaded file. Use a browser you can control, or ask the maintainer to download the files. Report the step as not done until someone has inspected them.
4. To verify compatibility, append representative top-level and sub-entity downloads to a DeltaBreed test experiment without manual edits. This needs a test experiment and an access token from the maintainer, so an agent cannot do it alone. Draft a record of the versions, converter commit, files and outcome for GitHub issue #5, and post it only with maintainer approval.
5. Report static inspection, local execution and live imports separately. Import support for mixed depths or more than two levels remains unverified.

## Current conversion contract

- **Field Book input.** Read long-form `_database` exports (CSV, TXT, XLS or XLSX). Each observation needs `ObservationUnitDbId`, `trait` and `value`. Keep optional timestamps as `TS:<trait>`, with three-digit milliseconds removed and the space before the time replaced with `T`. Reject missing unit IDs and repeated unit–trait pairs within a file with an actionable error.
- **Hierarchy.** Ancestor columns carry the level name in the header and `<uuid> [<key>]` in each populated cell. Infer order from nesting, flag ambiguous order and reject conflicting parents. Use a level name from the file when available, otherwise resolve the deepest level through BrAPI or user input. A single-level export takes its level name from its one blank column outside `fb_standard_cols`, such as `Tank`.
- **DeltaBreed v1.3 output.** Write one row per observed unit. Start with the ordered `top_template_cols` or `sub_template_cols` from `R/convert.R`, including `RTK` even when empty. Follow with one `<Level> ObsUnitID` per level from parent to child, then one column per trait, named exactly as in Field Book’s `trait` column, then available `TS:<trait>` columns. For a plant observation, `Plot ObsUnitID` holds its parent and `Plant ObsUnitID` holds its own ID. Keep the header in the first row.
- **Metadata.** Template cells default to blank. With a successful BrAPI lookup, fill them from DeltaBreed, including `Row` and `Column`. Leave `Lat`, `Long`, `Elevation` and `RTK` blank. Warn and leave template cells blank for missing units or parent mismatches.

## Where to work

- `R/convert.R` owns file parsing, validation, hierarchy detection, reshaping and output headers. Scripts and Shiny share `process_single_file()` and `name_id_cols()`. Keep conversion changes usable from plain R.
- `R/deltabreed.R` owns optional BrAPI lookups and template backfill. Keep tokens session-local, send them in the authorization header and redact them from errors.
- Shiny loads `R/*.R` when the app starts, so the app and scripts run the same functions. `.Rbuildignore` leaves `ui.r`, `server.r`, `global.R`, `run.R` and `www/` out of the package. Put logic that scripts need in `R/`, with roxygen documentation, and keep `server.r` to reactive wiring.
- Read `server.r` and `ui.r` before proposing changes. The server combines uploads with matching level names and configures the browser’s Copy, CSV and Excel exports. A column hidden in the preview can still be required in the download.
- `DESCRIPTION` is the dependency list. `global.R` installs missing `Imports` and `Suggests` (except `testthat`) before the app starts. Add packages used in `R/` to `Imports`, then call them as `pkg::fn()` or declare them with `@importFrom` and run roxygen. Add packages used only by the app to `Suggests`.
- `tests/testthat/helper-fixtures.R` provides portable examples and BrAPI mocks. `test-convert.R`, `test-deltabreed.R` and `test-app.R` exercise the corresponding layers. `test-reference-files.R` compares real files when available. Treat gitignored `data/` as read-only and write generated files to a temporary directory.
- `rsconnect/` records a shinyapps.io deployment. `manifest.json` dates from June 2024. It lists only `ui.r` and `server.r` and omits `httr2`, `shinyjs` and `shinycssloaders`, so do not treat it as the app’s file or dependency list. Confirm with the maintainer which deployment is live before changing either.

Keep changes focused and show the relevant diff. Pushing, deploying or updating external issues requires explicit approval from the maintainer named in `DESCRIPTION`.
