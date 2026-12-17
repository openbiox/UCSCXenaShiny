## Test environments

* Local macOS 27.2.1, R 4.5.2, aarch64.
* GitHub Actions `R-CMD-check` and `pkgdown` workflows.

## R CMD check results

The package was checked with `R CMD check --no-manual --no-build-vignettes`.
There were 0 errors, 2 warnings, and 1 note in the local worktree check.

* The 2 warnings concern the existing `api.Rmd` vignette because vignette
  outputs were not built in this local check. CI builds the vignettes before
  checking the package.
* The 1 note concerns the `.git` directory included by checking inside a Git
  worktree; it does not apply to the source package submitted to CRAN.

## Submission notes

This release adds PCAWG/CCLE cross-omics analysis and improves application
stability, including MSigDB collection handling, Daily Gene rendering, and
genomic signature queries. Full details are in `NEWS.md`.
