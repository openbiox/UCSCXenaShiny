## Test environments

* Local macOS 27.2.1, R 4.5.2, aarch64.
* GitHub Actions `R-CMD-check` and `pkgdown` workflows.

## R CMD check results

The package source was built with vignettes and checked with
`R CMD check --no-manual --as-cran` on macOS 27.2.1, R 4.5.2, aarch64.
There were 0 errors and 0 warnings.

* The incoming URL check reported HTTP 403 responses from `orcid.org` for
  author ORCID URLs. These identifiers are included as author metadata.
* CI on Linux and macOS runs `R CMD check` with the vignettes built.

The Windows incoming pre-test tested an earlier source package and still
contained the network-dependent test. That test now uses local identifier
fixtures. The vignette image that caused an incoming URL note is bundled
locally, and `.git` is explicitly excluded from the source package.

## Submission notes

This release adds PCAWG/CCLE cross-omics analysis and improves application
stability, including MSigDB collection handling, Daily Gene rendering, and
genomic signature queries. Full details are in `NEWS.md`.
