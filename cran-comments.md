## Submission

This is a new submission.

`plot2` is a wrapper around 'ggplot2' that creates complete plots with a single function call, including the choice of plot type, data transformations, axis handling and theming. It returns standard `ggplot` objects.

The version number starts at 2.0.0, since versions 1.x were released on GitHub only; this version follows a review and overhaul of the whole package.

## Test environments

* GitHub Actions: macOS (R release), Windows (R release), Ubuntu (R devel, release, oldrel-1, oldrel-2, oldrel-3), Ubuntu (R 4.2.x, the minimum R version, with hard dependencies only), and Ubuntu (R release, with hard dependencies only)
* Local: Ubuntu 24.04, R 4.6.2 (`R CMD check --as-cran`)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Notes for the reviewer

* Internet access: only when a user explicitly asks for a Google Font in `plot2(font = )`, the font is downloaded with the 'showtextdb' package to `tools::R_user_dir("plot2", "cache")`. Fonts that have not been used for 90 days are removed from that cache. Examples and vignettes do not download fonts. Tests that may download fonts are skipped on CRAN, and the tests set `R_USER_CACHE_DIR` to a temporary folder.
* The Shiny app `create_interactively()` runs only interactively; its examples are wrapped in `if (interactive())`.
* On CRAN, only a core of the unit tests runs (well within one minute); the full test suite runs on GitHub Actions.
