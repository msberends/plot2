# Release checklist

The steps of a CRAN release of the `plot2` package. Replace `X.Y.Z` with
the new version number. Copy this list into an issue or a note per
release, or tick the boxes in a local copy. This file is in
`.Rbuildignore`.

## 1. Preparation (on the development version)

All intended issues and pull requests for this release are merged into
`main`, and the GitHub milestone of this version has no open issues

All GitHub Actions on `main` succeed: `check` (all OS/R versions, the
job with hard dependencies only, and the job “source tree tests and PDF
manual”) and `check_dev_versions` (it runs daily and can also be started
manually from the Actions tab)

Reverse dependencies are checked against this version; if a package
breaks, its maintainer is informed in advance through an issue in its
repository. For a first release there are none

The two vignettes that go to CRAN, `vignettes/plot2.Rmd` and
`vignettes/supported_types.Rmd`, are reviewed: text, links, current
argument names, every suggested package guarded with `eval = has_<pkg>`,
no network access, and options reset (see *Vignettes and Articles* in
`CLAUDE.md`). The articles in `vignettes/articles/` are website-only,
but check that they still run

`README.Rmd` is up to date with the new version, and `README.md` is
rebuilt with
[`devtools::build_readme()`](https://devtools.r-lib.org/reference/build_readme.html)

The overview of plot types is current: re-run
`data-raw/plot_types_overview.R` if a type was added or changed, so that
`man/figures/plot_types.png` matches

The CRAN core of the tests still runs within one minute: time it with
`NOT_CRAN=false`, then restore `tests/testthat/_snaps` from git, since
such a run deletes the vdiffr snapshots as unused (see *Testing* in
`CLAUDE.md`)

The [`?plot2`](https://msberends.github.io/plot2/reference/plot2.md)
examples run well under 5 seconds in `R CMD check --as-cran`

## 2. Version and documentation

All changes for the release, from this section on, go on a branch
`release-X.Y.Z` with a pull request to `main` (e.g. #164 for v2.0.0).
The pull request is merged only after CRAN has accepted the package, so
that `main` never shows a version that CRAN has not accepted.

`git switch -c release-X.Y.Z`, and after the changes below
`git push -u origin release-X.Y.Z` and `gh pr create --base main`

`DESCRIPTION`: `Version: X.Y.Z` and `Date:` set to the submission date

`NEWS.md`: line 1 is `# plot2 X.Y.Z`, and the section describes every
user-visible change of this version

`NEWS.md`: every change that can alter plots or break code is mentioned
explicitly, with how to get the old behaviour

`cran-comments.md` rewritten for this release: type of release (new
submission or update), main changes, test environments, `R CMD check`
results, reverse dependency results (with links to the issues of
affected packages), and the notes for the reviewer (internet access for
Google Fonts, the font cache in
[`tools::R_user_dir()`](https://rdrr.io/r/tools/userdir.html), the
interactive Shiny app, the CRAN core of the tests)

[`devtools::document()`](https://devtools.r-lib.org/reference/document.html)
is run, so that `man/` and `NAMESPACE` are current

## 3. Checks

`R CMD build` and `R CMD check --as-cran` on the tarball: no errors,
warnings or notes other than the known ones listed in `cran-comments.md`

The PDF manual builds (`R CMD Rd2pdf .`), since the check jobs skip it
with `--no-manual` but CRAN builds it

[`devtools::check_win_devel()`](https://devtools.r-lib.org/reference/check_win.html)
(win-builder, R-devel); wait for the e-mail

Optionally R-hub (`rhub::rhub_check()`) for other platforms

[`urlchecker::url_check()`](https://urlchecker.r-lib.org/reference/url_check.html)
reports no broken or redirected URLs

`spelling::spell_check_package()` reports no unintended words in the
documentation

## 4. Submission

On the branch `release-X.Y.Z`:
[`devtools::submit_cran()`](https://devtools.r-lib.org/reference/submit_cran.html);
this also creates or updates `CRAN-SUBMISSION` (version, date and SHA),
which is committed to the branch

Confirm the submission through the link in the e-mail from CRAN

Wait for acceptance; answer any questions from the CRAN team and
resubmit if needed (keep the version number unless CRAN asks otherwise)

## 5. After acceptance by CRAN

`git status`: only the intended files are changed, with no build
leftovers (e.g., `plot2_X.Y.Z.tar.gz`, `plot2.Rcheck/`, `Rplots.pdf`)

Commit any last changes to the branch `release-X.Y.Z` and push it

Merge the pull request into `main` with a merge commit titled `vX.Y.Z`:
`gh pr merge <number> --merge --subject "vX.Y.Z"` (this also rebuilds
the website), then `git switch main && git pull`

Create the tag through a GitHub release, with the `NEWS.md` section of
this version without its `# plot2 X.Y.Z` heading as release notes:

``` bash
awk 'NR==1 {next} /^# plot2 /{exit} 1' NEWS.md > notes.md
gh release create vX.Y.Z --target main --title "plot2 vX.Y.Z" --notes-file notes.md --latest
rm notes.md
```

`git fetch --tags` and check that `vX.Y.Z` points at the merge commit

Close the GitHub milestone of this version

`DESCRIPTION`: set `Version: X.Y.Z.9000`

`NEWS.md`: put a new line 1 `# plot2 X.Y.Z.9000`, followed by an empty
line, above `# plot2 X.Y.Z`

After the first CRAN release only: change the installation section of
`README.Rmd` (it says that `plot2` is not on CRAN yet) and rebuild
`README.md` with
[`devtools::build_readme()`](https://devtools.r-lib.org/reference/build_readme.html)

After the first CRAN release only: update *API Decisions* in
`CLAUDE.md`, since breaking changes then need deprecation instead of
being made directly

Commit and push to `main`, and delete the branch `release-X.Y.Z`

Check that the GitHub Actions succeed and the website
(<https://msberends.github.io/plot2>) shows the new version

Check the CRAN page (<https://cran.r-project.org/package=plot2>) and the
CRAN check results some days later
