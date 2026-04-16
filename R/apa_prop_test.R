# R/apa_prop_test.R

#' APA proportion test (one- or two-sample) with optional risk difference,
#' risk ratio, and odds ratio
#'
#' @param x Successes (length 1 for one-sample; length 2 for two-sample).
#' @param n Trials (length 1 for one-sample; length 2 for two-sample).
#' @param y Deprecated: if supplied together with \code{m}, will be bound into
#'   \code{x}.
#' @param m Deprecated: if supplied together with \code{y}, will be bound into
#'   \code{n}.
#' @param p0 Null proportion for one-sample; MUST be \code{NULL} for
#'   two-sample.
#' @param correct Logical, continuity correction (passed to
#'   \code{stats::prop.test}).
#' @param conf.level Confidence level for intervals (default \code{0.95}).
#' @param output \code{"console"} to print an APA-formatted summary to the
#'   console; \code{"silent"} returns invisibly without printing.
#'
#' @return Invisibly returns a list with two elements:
#'   \describe{
#'     \item{\code{table}}{A \code{data.frame} with one row containing columns
#'       \code{Test} (description of the test), \code{Estimate} (sample
#'       proportion or difference), \code{95\% CI} (confidence interval
#'       string), \code{Stat} (chi-square statistic), \code{df}, \code{p}
#'       (formatted p-value), \code{RD} (risk difference with CI, two-sample
#'       only), \code{RR} (risk ratio with CI, two-sample only), and \code{OR}
#'       (odds ratio with CI, two-sample only). One-sample rows have empty
#'       strings for \code{RD}, \code{RR}, and \code{OR}.}
#'     \item{\code{note}}{A character string with the APA-style table note
#'       describing abbreviations and methods used.}
#'   }
#' @export
#' @examples
#' # One-sample: test whether proportion equals 0.5
#' apa_prop_test(x = 35, n = 50, p0 = 0.5, output = "console")
#'
#' # Two-sample: compare two groups
#' apa_prop_test(x = c(30, 20), n = c(50, 50), output = "console")
apa_prop_test <- function(
    x, n, y = NULL, m = NULL,
    p0 = NULL, correct = TRUE, conf.level = 0.95,
    output = c("silent", "console")
) {
  output <- match.arg(output)

  # allow legacy two-arg style
  if (!is.null(y) && !is.null(m)) {
    x <- c(x, y)
    n <- c(n, m)
  }

  # basic checks
  if (length(x) != length(n)) stop("x and n must have the same length.")
  if (any(n <= 0) || any(x < 0) || any(x > n)) stop("Invalid x/n: need 0<=x<=n and n>0.")

  one_sample <- length(x) == 1
  two_sample <- length(x) == 2
  if (!one_sample && !two_sample) stop("Only one- or two-sample tests are supported.")
  if (two_sample && !is.null(p0)) stop("For a two-sample test, set p0 = NULL.")
  if (one_sample && is.null(p0)) p0 <- 0.5

  # run prop.test
  pt <- stats::prop.test(
    x = x,
    n = n,
    p = if (one_sample) p0 else NULL,
    correct = correct,
    conf.level = conf.level
  )

  pretty_p <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "< .001", sprintf("%.3f", p)))
  ci_str   <- function(lo, hi) sprintf("[%.3f, %.3f]", lo, hi)

  stat <- as.numeric(pt$statistic)
  df   <- as.numeric(pt$parameter)
  pval <- as.numeric(pt$p.value)

  if (one_sample) {
    p_hat <- x / n
    ci    <- pt$conf.int

    tbl <- data.frame(
      Test     = "One-sample proportion (chi-square approx.)",
      Estimate = round(as.numeric(p_hat), 3),
      `95% CI` = ci_str(ci[1], ci[2]),
      Stat     = round(stat, 2),
      df       = df,
      p        = pretty_p(pval),
      RD       = "",
      RR       = "",
      OR       = "",
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    note <- "Note. Wald-type CI for a single proportion."

  } else {
    # two-sample: compute risk difference (RD), risk ratio (RR), odds ratio
    # (OR) with standard CIs
    x1 <- x[1]; n1 <- n[1]; x2 <- x[2]; n2 <- n[2]
    p1 <- x1 / n1; p2 <- x2 / n2
    zcrit <- stats::qnorm((1 + conf.level) / 2)

    # Risk difference (RD)
    RD_est <- p1 - p2
    se_RD  <- sqrt(p1*(1-p1)/n1 + p2*(1-p2)/n2)
    RD_lo  <- RD_est - zcrit * se_RD
    RD_hi  <- RD_est + zcrit * se_RD

    # Haldane-Anscombe correction for zero cells
    a <- x1; b <- n1 - x1; c <- x2; d <- n2 - x2
    use_ha <- any(c(a, b, c, d) == 0)
    if (use_ha) { a <- a + 0.5; b <- b + 0.5; c <- c + 0.5; d <- d + 0.5 }

    # Risk ratio (RR)
    if (use_ha) {
      n1a <- a + b; n2a <- c + d
      p1a <- a / n1a; p2a <- c / n2a
      RR_est <- p1a / p2a
      se_logRR <- sqrt(1 / a - 1 / n1a + 1 / c - 1 / n2a)
    } else {
      RR_est <- p1 / p2
      se_logRR <- sqrt(1 / x1 - 1 / n1 + 1 / x2 - 1 / n2)
    }
    logRR <- log(RR_est)
    RR_lo <- exp(logRR - zcrit * se_logRR)
    RR_hi <- exp(logRR + zcrit * se_logRR)

    # Odds ratio (OR)
    OR_est <- (a * d) / (b * c)
    se_logOR <- sqrt(1 / a + 1 / b + 1 / c + 1 / d)
    logOR <- log(OR_est)
    OR_lo <- exp(logOR - zcrit * se_logOR)
    OR_hi <- exp(logOR + zcrit * se_logOR)

    tbl <- data.frame(
      Test     = "Two-sample proportion (chi-square approx.)",
      Estimate = round(p1, 3),
      `95% CI` = ci_str(pt$conf.int[1], pt$conf.int[2]),
      Stat     = round(stat, 2),
      df       = df,
      p        = pretty_p(pval),
      RD       = sprintf("%.3f %s", RD_est, ci_str(RD_lo, RD_hi)),
      RR       = sprintf("%.3f %s", RR_est, ci_str(RR_lo, RR_hi)),
      OR       = sprintf("%.3f %s", OR_est, ci_str(OR_lo, OR_hi)),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    note <- paste0("Note. RD = risk difference (p1 - p2); RR = risk ratio; ",
                   "OR = odds ratio (log-scale CIs; Haldane-Anscombe correction ",
                   "applied when needed).")
  }

  res <- list(table = tbl, note = note)

  if (identical(output, "console")) {
    message("Proportion Test\n")
    message(paste(capture.output(print(tbl, row.names = FALSE)), collapse = "\n"))
    message("\n", note)
  }

  invisible(res)
}
