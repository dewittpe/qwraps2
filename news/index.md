# Changelog

## qwraps2 0.6.4

### Bug Fixes

- Preserve LaTeX escapes such as `\\%` in
  [`summary_table()`](http://www.peteredewitt.com/qwraps2/reference/summary_table.md)
  row labels by avoiding reparsing of the summary definitions
  ([\#113](https://github.com/dewittpe/qwraps2/issues/113)).
- Load newer knitr numbered `.rds` chunk caches with
  [`lazyload_cache_dir()`](http://www.peteredewitt.com/qwraps2/reference/lazyload_cache.md)
  and
  [`lazyload_cache_labels()`](http://www.peteredewitt.com/qwraps2/reference/lazyload_cache.md),
  while retaining `.rdx`/`.rdb` support
  ([\#119](https://github.com/dewittpe/qwraps2/issues/119)).
- Changed the from deprecated special names: `.Dim` to `dim` in
  `test-frmtp.R`
  ([\#120](https://github.com/dewittpe/qwraps2/issues/120))

## qwraps2 0.6.3

CRAN release: 2026-06-18

### Bug Fixes

- Correct
  [`confusion_matrix()`](http://www.peteredewitt.com/qwraps2/reference/confusion_matrix.md)
  edge-case handling for sensitivity, positive predictive value, and F1
  when `TP == 0` and exactly one of `FP` or `FN` is positive. These
  metrics now follow the documented GERBIL convention.
- Improve
  [`confusion_matrix()`](http://www.peteredewitt.com/qwraps2/reference/confusion_matrix.md)
  confidence intervals for boundary proportions of zero or one.
- Allow
  [`qrmst()`](http://www.peteredewitt.com/qwraps2/reference/qkmplot.md)
  to work with unstratified `survfit` objects.
- Correct
  [`qsummary()`](http://www.peteredewitt.com/qwraps2/reference/summary_table.md)
  formula generation for character and factor levels that contain
  quotes.
- Add clearer error handling for empty
  [`file_check()`](http://www.peteredewitt.com/qwraps2/reference/file_check.md)
  paths and invalid
  [`qable()`](http://www.peteredewitt.com/qwraps2/reference/qable.md)
  row groups.
- Correct and clarify vignette text for geometric means, geometric
  variance, and ROC terminology.
- Add
  [`qkmplot_build_data_frame()`](http://www.peteredewitt.com/qwraps2/reference/qkmplot.md)
  as the correctly spelled helper and retain
  [`qkmplot_bulid_data_frame()`](http://www.peteredewitt.com/qwraps2/reference/qkmplot_bulid_data_frame.md)
  as a deprecated wrapper for backward compatibility.
- Add
  [`GitHubpkg()`](http://www.peteredewitt.com/qwraps2/reference/Rpkg.md)
  as an alias for
  [`Githubpkg()`](http://www.peteredewitt.com/qwraps2/reference/Rpkg.md)

### Documentation

- Improve the package-level overview, vignette navigation, and
  [`summary_table()`](http://www.peteredewitt.com/qwraps2/reference/summary_table.md)
  help for new users.
- Add a pkgdown reference index and copy edit source documentation,
  including vignette spinners and utility help pages.
- Remove stale symlink setup instructions from contributor documentation
  and update the vignette-spinner `Makefile` template to generate real
  `.Rmd` files.
- Update and extend URLs and build instructions in `README.md`

### Improvements

- `print.qwraps2_set_diff` gains `verbose` to control when long sets of
  unique values are printed.

### Deprecations

- Functions `logit` and `invlogit` have been deprecated in favor of base
  R `qlogis` and `plogis` respectively. When `logit` and `invlogit` were
  originally written they were faster than `qlogis` and `plogis`, that
  is no longer true.
- [`qkmplot_bulid_data_frame()`](http://www.peteredewitt.com/qwraps2/reference/qkmplot_bulid_data_frame.md)
  has been deprecated in favor of the correctly spelled
  [`qkmplot_build_data_frame()`](http://www.peteredewitt.com/qwraps2/reference/qkmplot.md).

## qwraps2 0.6.2

CRAN release: 2026-02-28

### Bug Fixes

- Replace `Rf_error()` with `Rcpp::stop()`
  ([\#115](https://github.com/dewittpe/qwraps2/issues/115))

## qwraps2 0.6.1

CRAN release: 2024-10-15

- bug fix in qroc - use `geom_path` instead of `geom_line`
- extend return section of `confusion_matrix` to fix CRAN NOTE

## qwraps2 0.6.0

CRAN release: 2023-11-09

### General Improvements

- Unit testing is done in base R, moved away from testthat.
- Updating roxygen dependencies to correctly document the package.
- Extend documentation and testing of `set_diff`
- The default value for `conf_int` in `qacf` has been modified from
  `0.05` to `1 - getOption("qwraps2_alpha", 0.05)`
- `ggplot2_extract_legend` is now an S3 method
- `qable` is now an S3 method and has gained a new argument `kable_args`
  to make it clear what values are used by `qable` and which are passed
  to [`knitr::kable`](https://rdrr.io/pkg/knitr/man/kable.html)
  ([\#84](https://github.com/dewittpe/qwraps2/issues/84))
- `summary_table` has gained two arguments, `qable_args` and
  `kable_args` to help with passing through arguments and being able to
  use the features of knitr::kable
  ([\#84](https://github.com/dewittpe/qwraps2/issues/84))
- vignettes have been renamed to have a consistent “qwraps2-” structure.
- `summary_table` has its own vignette.

### New Features

- `mean_se` to provide the mean and standard error of the mean in the
  same format as the `mean_sd` function.

- Add Precision-Recall curve, `qprc`, to complement ROC, `qroc`.

- Add quick “restricted mean survival time,” `qrmst` method.

- Binary Operators:

  - `%s%` for “adding” strings together, e.g., `"A" %s% "B" %s% "C"` is
    equivalent to `paste0("A", "B", "C")`

- add `append` argument to `frmt`

### User Visible Changes

- `qable` has been modified to return a character matrix with the S3
  class `qwraps2_qable`. A `print` method has been added as a wrapper to
  [`knitr::kable`](https://rdrr.io/pkg/knitr/man/kable.html) to generate
  the table with the wanted markup. This change will allow end users to
  modify the matrix generated by `qable` and print the markup results
  with ease. This will be particularly useful when using `summary_table`
  and added bespoke p-values to the rows in a “table 1.”

- `spin_comments` returns `TRUE` or `FALSE` with the notes on the
  matching/mismatched comments as an attribute of the return object.

- Extend the S3 methods provided for `qroc_build_data_frame`

- **Potentially breaking Change** `confusion_matrix` has undergone a
  major refactor. If nothing else, the return object is now a data.frame
  with more output than before. The inputs are hopefully easier for end
  users as well. This change includes the addition of the function `auc`
  and major refactor of `qroc` and `qprc`.

### Deprecated / Removed

- `summary_table_042` and `tab_summary`, the tidyverse versions of
  summary table that had been deprecated have been removed from the
  package. ([\#96](https://github.com/dewittpe/qwraps2/issues/96))

- `qroc_build_data_frame` has been deprecated in favor of `auc`

## qwraps2 0.5.2

CRAN release: 2021-03-07

### Bug Fixes

- Correct error in summary table cbind
  ([\#104](https://github.com/dewittpe/qwraps2/issues/104))

## qwraps2 0.5.1

CRAN release: 2021-03-01

### Bug Fixes

- Correct error in output of bootstrapped results for confusion matrices
  ([\#102](https://github.com/dewittpe/qwraps2/issues/102))

## qwraps2 0.5.0

CRAN release: 2020-09-01

### New Features

- `set_diff`

- `spin_comments` - a tool to identify opening and closing pairs of
  comments in a .R file expected to go through knitr::spin. Built to
  help resolve the “comments must be put in pair of start and end
  delimiters” error that can be thrown by knitr::spin.

- `mtcars2` is a fully documented data set provided as part of the
  qwraps2 package.

- `summary_table` has a `by` argument and supports summaries by more
  than one variable.

- The example data set `mtcars2` is now exported as part of the package.
  The construction of this data set is documented in a new vignette,
  [`vignette("qwraps2-data-sets")`](http://www.peteredewitt.com/qwraps2/articles/qwraps2-data-sets.md)

- A data set `pefr` for peak expiratory flow rate data from Martin and
  Altman

  1986. has been added to the package. Documentation of the data set is
        found in the
        [`vignette("qwraps2-data-sets")`](http://www.peteredewitt.com/qwraps2/articles/qwraps2-data-sets.md)

- Examples, and extended details, for graphics have been added to new
  vignette
  [`vignette("qwraps2-graphics")`](http://www.peteredewitt.com/qwraps2/articles/qwraps2-graphics.md)

### Bug Fixes

- Scoping issue ([\#85](https://github.com/dewittpe/qwraps2/issues/85))
  in the confusion matrix call
- Long object names passed to `summary_table` no longer generate an
  error ([\#90](https://github.com/dewittpe/qwraps2/issues/90))

### Improvements

- confusion matrix returns additional statistics
  ([\#87](https://github.com/dewittpe/qwraps2/issues/87))

  - F1
  - MCC

- `...` passes values arguments to
  [`stats::predict`](https://rdrr.io/r/stats/predict.html) via `qroc`
  and `qroc_build_data_frame`

- reduced the use of non-base R, specifically tidyverse and magrittr,
  within the base code of qwraps2. Focus on base R methods instead. This
  will, hopefully, improve long term stability of the package and reduce
  warnings and error generated by an ever changing tidyverse api. This
  includes a `by` argument
  ([\#100](https://github.com/dewittpe/qwraps2/issues/100)), and other
  notes related to
  [\#96](https://github.com/dewittpe/qwraps2/issues/96),
  [\#98](https://github.com/dewittpe/qwraps2/issues/98), and
  [\#71](https://github.com/dewittpe/qwraps2/issues/71).

- deprecated the transform argument in `mean_ci` – to easy to have bad
  results come out of that option. Think about the delta method.

## qwraps2 0.4.2

CRAN release: 2019-12-02

### New Features

- If the a variable in a data.frame has an attributed called “label”
  then that label will be used in the rgroup for `qsummary` and
  `summary_table`,
  ([\#74](https://github.com/dewittpe/qwraps2/issues/74))

- `backtick` is provided as a work around for a
  [`knitr::spin`](https://rdrr.io/pkg/knitr/man/spin.html) issue. The
  function wraps text in backticks so that backticks do not need to be
  explicitly used in a .R file expected to be spun to .Rmd.

## qwraps2 0.4.1

CRAN release: 2019-03-15

Comment out a test due to the change in random number generating for
`sample`. ([\#72](https://github.com/dewittpe/qwraps2/issues/72))

## qwraps2 0.4.0

CRAN release: 2019-01-14

### New Features

- `rbind.qwraps2_summary_table`
  ([\#55](https://github.com/dewittpe/qwraps2/issues/55),
  [\#56](https://github.com/dewittpe/qwraps2/issues/56))
- formatting options for package names and urls to CRAN, gitlab, and
  github. ([\#68](https://github.com/dewittpe/qwraps2/issues/68))

### Improvements:

- `cbind.qwrap2_summary_table` check attributes of objects to be
  combined together.
  ([\#56](https://github.com/dewittpe/qwraps2/issues/56))
- Added example to vignette to address the use `tab_summary` with more
  than one variable, e.g., in a `sapply` call.
  ([\#53](https://github.com/dewittpe/qwraps2/issues/53))
- `qsummary` will return the first (min) and last (max) for variables
  where `inherit(var, "Date")` is `TRUE`.

### Deprecation

- `tab_summary` has been deprecated, use `qsummary` instead. A warning
  message will be given to the user at this time. `tab_summary` will be
  removed completely in a later version.

- `create_pkg` has been deprecated and removed from the package. The
  function was going to need a massive rewrite to deal with changes to
  [devtools](https://cran.r-project.org/package=devtools) and
  [usethis](https://cran.r-project.org/package=usethis). Effectively,
  the function would no longer work and this deprecation is just being
  pragmatic.

## qwraps2 0.3.0

CRAN release: 2018-04-17

### New Features

- Added `lazyload_cache_dir` and `lazyload_cache_labels` for
  (lazy)loading of cached chunks. Very useful for loading cached `knitr`
  code chunks into an interactive R session.

- Added `traprule` for a quick way to integrate a numeric vector

- Added `create_pkg`: a wrapper about `devtools::create` with more
  defaults that I prefer.

- Added a `file_check`
  ([\#50](https://github.com/dewittpe/qwraps2/issues/50)) to check for
  read access and optionally md5sum of files.

- Added a `pkg_check`
  ([\#51](https://github.com/dewittpe/qwraps2/issues/51)) to check if a
  list of packages are available.

- Added functions for geometric mean, variance, and standard deviation.
  ([\#52](https://github.com/dewittpe/qwraps2/issues/52)) See the
  summary-statistics vignette for details.

### Improvements:

- Extended the documentation for `logit` and `invlogit` to reference
  bases R methods.

- Added to the examples for `summary_table` showing how to add a caption
  to a LaTeX table
  ([\#39](https://github.com/dewittpe/qwraps2/issues/39))

- step ribbon used in `qkmplot`
  ([\#45](https://github.com/dewittpe/qwraps2/issues/45))

### Bug Fixes

- Factor levels as characters in `summary_table`
  ([\#48](https://github.com/dewittpe/qwraps2/issues/48))

- `qkmplot` works for intercept only models
  ([\#38](https://github.com/dewittpe/qwraps2/issues/38))

## qwraps2 0.2.4

CRAN release: 2016-12-19

### New Features

- `frmtci.data.frame` method added.
- for the `tab_summary` methods to new arguments: `n_perc_args` and
  `envir`. The former gives the end user control over the formatting
  options passed to `n_perc` and the latter controls the `environment`
  associated with the generated formulae.

### Bug Fixes:

- `frmtci.matrix` using the `est` arg correctly

### Improvements

- extended documentation and examples for `summary_table`

## qwraps2 0.2.3

CRAN release: 2016-11-16

### New features

- `qacf` plot ([\#11](https://github.com/dewittpe/qwraps2/issues/11))
- `ll` an improved version of [`ls()`](https://rdrr.io/r/base/ls.html)
- `rtitle` option added to `qable`
  ([\#35](https://github.com/dewittpe/qwraps2/issues/35))

### Bug Fixes:

- `perc_n` reports the strings in the correct order.

### Improvements:

- Extended documentation for `qable`
- Minor edits and extensions to the summary-statistics vignette.

## qwraps2 0.2.2

CRAN release: 2016-09-27

### New Features:

- `summary_table` and `tab_summary` added
  ([\#33](https://github.com/dewittpe/qwraps2/issues/33))
- New vignette `vignette("summary-statistics, package = "qwraps2")`

### Bug Fixes:

- boot strapped statistics in confusion matrices

## qwraps2 0.1

CRAN release: 2015-04-09

Initial release.
