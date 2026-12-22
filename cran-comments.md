# Version 0.6.4

* Fix LaTeX row-label escaping in `summary_table()` (#113).
* Support knitr's numbered `.rds` caches while retaining `.rdx`/`.rdb`
  support (#119).
* Replace deprecated `structure()` argument names in a test, addressing the
  R-devel NOTE on the CRAN check page (#120).

## Testing Environments

* Local macOS, R 4.6.2: `R CMD check` on the source tarball: Status OK.
* Local macOS, R 4.6.2: `R CMD check --as-cran` with the CRAN incoming check
  disabled because repository indexes were unreachable. The remaining checks
  completed with three local-environment NOTEs: clock verification, an older
  HTML Tidy, and macOS `xcrun_db` in the temporary directory.

# Version 0.6.3

* Resubmission - additional patches to fix the errors reported on https://cran.r-project.org/web/checks/check_results_qwraps2.html

* Fixes error on CRAN resulting for a suggested package being removed from CRAN.
* bug fixes
* minor spelling and grammar fixes

## Testing Environments

* Local MacOS R 4.6.0
  * Status OK

* GitHub Actions
  * macOS R-latest
  * windows R-latest
  * ubuntu R-latest
  * ubuntu R-devel
  * ubuntu R-oldrel-1

  * Status OK

* win-builder.r-project.org

  * Status OK

# Version 0.6.2

* bug fixes
* minor spelling and grammar fixes

## Testing Environments

* Local MacOS R 4.5.2
  * Status OK

* GitHub Actions
  * macOS R-latest
  * windows R-latest
  * ubuntu R-latest
  * ubuntu R-devel
  * ubuntu R-oldrel-1

  * Status OK

* win-builder.r-project.org

  * Status OK


# Version 0.6.1
- Initial submission 15 Oct 2024

## Testing Environments

* Github Actions:
  * macOS R-4.4.1
  * windows R-4.4.1
  * ubuntu R-4.4.1
  * ubuntu R-devel
  * ubuntu R-4.3.3

* win-builder.r-project.org

* Local (macOS Sonoma 14.6)
  * R 4.4.1

## R CMD Check results

* Github actions:

    Status OK

* win-builder.r-project.org

  * R Under development (unstable) (2023-11-08 r85496 ucrt):  Status OK
  * R version 4.2.3 (2023-03-15 ucrt): Status OK

* Local

    Status OK

## Reverse dependencies

    None

### Reverse suggests:

* cpr

    No issues

* ensr

    No issues

* pedalfast.data

    No issues

* phoenix

    No issues

* REDCapExporter

    No issues
