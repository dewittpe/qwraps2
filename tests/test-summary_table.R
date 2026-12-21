library(qwraps2)
qs <- qsummary(mtcars2[c("cyl", "cyl_factor", "cyl_character")])

stopifnot(identical(qs[["cyl"]],
                    list("minimum"      = ~ qwraps2::frmt(min(cyl)),
                         "median (IQR)" = ~ qwraps2::median_iqr(cyl),
                         "mean (sd)"    = ~ qwraps2::mean_sd(cyl),
                         "maximum"      = ~ qwraps2::frmt(max(cyl)))))

stopifnot(identical(qs[["cyl_factor"]],
                  list("6 cylinders" = ~ qwraps2::n_perc(cyl_factor == "6 cylinders", digits = 0, show_symbol = FALSE),
                       "4 cylinders" = ~ qwraps2::n_perc(cyl_factor == "4 cylinders", digits = 0, show_symbol = FALSE),
                       "8 cylinders" = ~ qwraps2::n_perc(cyl_factor == "8 cylinders", digits = 0, show_symbol = FALSE))))

stopifnot(identical(qs[["cyl_character"]],
                  list("4 cylinders" = ~ qwraps2::n_perc(cyl_character == "4 cylinders", digits = 0, show_symbol = FALSE),
                       "6 cylinders" = ~ qwraps2::n_perc(cyl_character == "6 cylinders", digits = 0, show_symbol = FALSE),
                       "8 cylinders" = ~ qwraps2::n_perc(cyl_character == "8 cylinders", digits = 0, show_symbol = FALSE))))

qs_quoted <- qsummary(data.frame(x = c("A's", 'B "quoted"', "plain")))
stopifnot(identical(names(qs_quoted$x), c("A's", 'B "quoted"', "plain")))

st_quoted <- summary_table(data.frame(x = c("A's", 'B "quoted"', "plain")))
stopifnot(inherits(st_quoted, "qwraps2_summary_table"))

# A LaTeX escape in a row label must not be reparsed as R code (#113).
escaped_label <- "Pos. (\\%)"
escaped_summaries <- list(Groups = setNames(
  list(~ n_perc(pos == "pos.")), escaped_label
))
escaped_table <- summary_table(
  data.frame(pos = c("pos.", "neg.")),
  summaries = escaped_summaries,
  qable_args = list(markup = "latex")
)
stopifnot(inherits(escaped_table, "qwraps2_summary_table"),
          identical(unname(escaped_table[2, 1]), paste("~~", escaped_label)),
          any(grepl(escaped_label, capture.output(print(escaped_table)),
                    fixed = TRUE)))

# Detect the deprecated syntax before evaluating the formula. No .data binding
# is needed because this test checks the warning, not formula evaluation.
pronoun_summaries <- list(Groups = list(Mean = ~ mean(.data$x)))
pronoun_warning <- tryCatch(
  summary_table(data.frame(x = 1:2), summaries = pronoun_summaries),
  warning = function(w) w
)
stopifnot(inherits(pronoun_warning, "warning"),
          grepl("data pronoun", conditionMessage(pronoun_warning), fixed = TRUE))

if ( requireNamespace("dplyr", quietly = TRUE) ) {
  # expect warnings
  temp <- dplyr::group_by(mtcars, am, vs)

  test <- tryCatch(summary_table(temp), warning = function(w) w)
  stopifnot(identical(inherits(test, "warning"), TRUE) &
            identical(grepl("grouped_df detected", test$message), TRUE))

  test <- tryCatch(summary_table(temp, by = "am"), warning = function(w) w)
  stopifnot(identical(inherits(test, "warning"), TRUE) &
            identical(grepl("You've passed", test$message), TRUE))

# dplyr::group_by equivalent output
  out1 <- capture.output(suppressWarnings(summary_table(temp)))
  out2 <- capture.output(summary_table(mtcars, by = c("am", "vs")))
  stopifnot(identical(out1, out2))
}

################################################################################
# check the number of columns is as expected for summary tables
stab <- summary_table(mtcars, by = c("am", "vs"))
stopifnot(identical(ncol(stab), 5L))

stab_am <- summary_table(mtcars, by = "am")
stab_vs <- summary_table(mtcars, by = "vs")
stab_cbind <- cbind(stab_am, stab_vs)
stopifnot(identical(ncol(stab_am) + ncol(stab_vs) - 1L, ncol(stab_cbind)))

################################################################################
# check that the print method will update the attributes
stab <- summary_table(mtcars[, c("mpg", "cyl", "am")], by = c("am"), qable_args = list(rtitle = "RTITLE"))
attributes(stab)

################################################################################
##                                End of File                                 ##
################################################################################
