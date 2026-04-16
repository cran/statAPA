# R/apa_t_test.R

#' APA t-Test (one-sample, two-sample, or paired)
#'
#' Runs a t-test and returns an APA-styled result object suitable for
#' printing in the console or conversion to a flextable via
#' \code{apa_to_flextable()}.
#'
#' @param x Numeric vector of data (group 1 for two-sample; or the single
#'   sample).
#' @param y Optional numeric vector of data (group 2 for two-sample; or paired
#'   partner for \code{paired = TRUE}).
#' @param mu Null hypothesis mean for one-sample/paired tests. Default = 0.
#' @param paired Logical. If \code{TRUE}, performs a paired t-test (requires
#'   \code{x} and \code{y}).
#' @param var.equal Logical. If \code{TRUE}, assumes equal variances for
#'   two-sample test (pooled t).
#' @param conf.level Confidence level for interval(s). Default = 0.95.
#' @param output If \code{"console"}, prints a formatted APA table to the
#'   console via \code{message()}. \code{"silent"} returns invisibly without
#'   any console output.
#'
#' @return Invisibly returns a list with two elements:
#'   \describe{
#'     \item{\code{table}}{A \code{data.frame} with one row and columns
#'       \code{Test} (label identifying the test type), \code{Estimate}
#'       (sample mean, mean difference, or mean of differences),
#'       \code{95\% CI} (confidence interval string for the estimate),
#'       \code{t} (t-statistic), \code{df} (degrees of freedom; Welch df for
#'       unequal-variance tests), \code{p} (formatted p-value), and \code{g}
#'       (Hedges' g effect size).}
#'     \item{\code{note}}{A character string with the APA-style table note.}
#'   }
#'   This list is compatible with \code{apa_to_flextable()} for export to Word
#'   or PowerPoint.
#' @export
#' @importFrom utils capture.output
#' @examples
#' # One-sample
#' apa_t_test(mtcars$mpg, mu = 20, output = "console")
#'
#' # Two-sample (Welch)
#' apa_t_test(mtcars$mpg[mtcars$am == 0], mtcars$mpg[mtcars$am == 1],
#'            output = "console")
#'
#' # Paired
#' apa_t_test(sleep$extra[sleep$group == 1],
#'            sleep$extra[sleep$group == 2],
#'            paired = TRUE, output = "console")
apa_t_test <- function(
    x, y = NULL, mu = 0, paired = FALSE, var.equal = FALSE,
    conf.level = 0.95, output = c("silent", "console")
) {
  output <- match.arg(output)

  # ---- Run the appropriate t-test ----
  tt <- stats::t.test(
    x = x,
    y = y,
    mu = mu,
    paired = paired,
    var.equal = var.equal,
    conf.level = conf.level
  )

  # ---- Hedges' g (small-sample corrected Cohen's d) ----
  j_correction <- function(df) {
    if (is.na(df) || df <= 0) 1 else 1 - (3 / (4 * df - 1))
  }

  # Compute effect size d depending on design
  if (is.null(y)) {
    # one-sample: d = (mean(x) - mu)/sd(x)
    m  <- mean(x, na.rm = TRUE)
    sx <- stats::sd(x, na.rm = TRUE)
    d  <- (m - mu) / sx
    df_es <- length(stats::na.omit(x)) - 1
  } else if (paired) {
    # paired: d = mean(diff)/sd(diff)
    dvec <- x - y
    d     <- mean(dvec, na.rm = TRUE) / stats::sd(dvec, na.rm = TRUE)
    df_es <- length(stats::na.omit(dvec)) - 1
  } else if (isTRUE(var.equal)) {
    # two-sample pooled SD
    x1 <- stats::na.omit(x); x2 <- stats::na.omit(y)
    n1 <- length(x1); n2 <- length(x2)
    s1 <- stats::var(x1); s2 <- stats::var(x2)
    sp <- sqrt(((n1 - 1) * s1 + (n2 - 1) * s2) / (n1 + n2 - 2))
    d  <- (mean(x1) - mean(x2)) / sp
    df_es <- n1 + n2 - 2
  } else {
    # Welch: use average within-group SD (Glass-type fallback)
    x1 <- stats::na.omit(x); x2 <- stats::na.omit(y)
    sbar <- sqrt((stats::var(x1) + stats::var(x2)) / 2)
    d    <- (mean(x1) - mean(x2)) / sbar
    df_es <- as.numeric(tt$parameter) # Welch df
  }

  g <- j_correction(df_es) * d

  # ---- Effect-size CI (approx; scale mean CI by SD used above) ----
  ci_low  <- as.numeric(tt$conf.int[1])
  ci_high <- as.numeric(tt$conf.int[2])

  if (is.null(y)) {
    sx <- stats::sd(x, na.rm = TRUE)
    g_low  <- j_correction(df_es) * (ci_low  / sx)
    g_high <- j_correction(df_es) * (ci_high / sx)
  } else if (paired) {
    sd_d   <- stats::sd(x - y, na.rm = TRUE)
    g_low  <- j_correction(df_es) * (ci_low  / sd_d)
    g_high <- j_correction(df_es) * (ci_high / sd_d)
  } else if (isTRUE(var.equal)) {
    x1 <- stats::na.omit(x); x2 <- stats::na.omit(y)
    n1 <- length(x1); n2 <- length(x2)
    s1 <- stats::var(x1); s2 <- stats::var(x2)
    sp <- sqrt(((n1 - 1) * s1 + (n2 - 1) * s2) / (n1 + n2 - 2))
    g_low  <- j_correction(df_es) * (ci_low  / sp)
    g_high <- j_correction(df_es) * (ci_high / sp)
  } else {
    x1 <- stats::na.omit(x); x2 <- stats::na.omit(y)
    sbar <- sqrt((stats::var(x1) + stats::var(x2)) / 2)
    g_low  <- j_correction(df_es) * (ci_low  / sbar)
    g_high <- j_correction(df_es) * (ci_high / sbar)
  }

  # ---- Label & estimate display ----
  test_label <- if (is.null(y)) {
    "One-sample t-test"
  } else if (paired) {
    "Paired t-test"
  } else if (isTRUE(var.equal)) {
    "Two-sample t-test (pooled)"
  } else {
    "Two-sample t-test (Welch)"
  }

  # Estimate to display:
  # - One/paired: tt$estimate is scalar (mean or mean of differences)
  # - Two-sample: display mean(x) - mean(y)
  if (is.null(y) || paired) {
    estimate_val <- as.numeric(tt$estimate)
  } else {
    est_vec <- tt$estimate
    if (all(c("mean of x", "mean of y") %in% names(est_vec))) {
      estimate_val <- unname(est_vec["mean of x"] - est_vec["mean of y"])
    } else {
      estimate_val <- unname(est_vec[1] - est_vec[2])
    }
  }

  ci_str <- sprintf("[%.3f, %.3f]", ci_low, ci_high)

  # p-value printer (APA)
  pretty_p <- function(p) {
    if (is.na(p)) "" else if (p < .001) "< .001" else sprintf("%.3f", p)
  }

  # ---- Assemble APA-style table ----
  tbl <- data.frame(
    Test     = test_label,
    Estimate = round(estimate_val, 3),
    `95% CI` = ci_str,
    t        = round(as.numeric(tt$statistic), 2),
    df       = round(as.numeric(tt$parameter), 2),
    p        = pretty_p(as.numeric(tt$p.value)),
    g        = round(as.numeric(g), 3),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  note <- "Note. g = Hedges' g. Welch df used unless `var.equal = TRUE`."

  res <- list(table = tbl, note = note)

  if (identical(output, "console")) {
    message("t Test\n")
    message(paste(capture.output(print(tbl, row.names = FALSE)), collapse = "\n"))
    message("\n", note)
  }

  invisible(res)
}
