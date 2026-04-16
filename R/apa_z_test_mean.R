#' APA z-test for mean(s) with known population standard deviation(s)
#'
#' @param x Numeric vector (or sample 1 for a two-sample test).
#' @param y Optional numeric vector for a two-sample z-test (independent
#'   samples).
#' @param sigma_x Known population standard deviation for \code{x}.
#' @param sigma_y Known population standard deviation for \code{y} (two-sample
#'   only).
#' @param mu Null mean (one-sample) or null mean difference (two-sample);
#'   default 0.
#' @param alternative \code{"two.sided"}, \code{"less"}, or \code{"greater"}.
#' @param conf.level Confidence level (default .95).
#' @param output \code{"console"} prints an APA-formatted summary to the
#'   console via \code{message()}; \code{"list"} returns the result invisibly
#'   without printing.
#'
#' @return A list with two elements:
#'   \describe{
#'     \item{\code{table}}{A \code{data.frame} with one row containing columns
#'       \code{Test} (description of the test), \code{Estimate} (sample mean
#'       or mean difference), \code{95\% CI} (confidence interval string for
#'       the mean or mean difference), \code{stat} (z-statistic), \code{df}
#'       (\code{NA} for z-tests, which have no finite degrees of freedom),
#'       \code{p} (formatted p-value), and \code{d} (Cohen's d with 95\%
#'       confidence interval, computed using the known population standard
#'       deviation(s) as a reporting convenience).}
#'     \item{\code{note}}{A character string with the APA-style table note.}
#'   }
#' @export
#' @importFrom utils capture.output
#' @examples
#' # One-sample z-test
#' apa_z_test_mean(mtcars$mpg, sigma_x = 6, mu = 20, output = "console")
#'
#' # Two-sample z-test
#' x1 <- mtcars$mpg[mtcars$am == 0]
#' x2 <- mtcars$mpg[mtcars$am == 1]
#' apa_z_test_mean(x1, y = x2, sigma_x = 6, sigma_y = 6, output = "console")
apa_z_test_mean <- function(x, y = NULL,
                            sigma_x,
                            sigma_y = NULL,
                            mu = 0,
                            alternative = c("two.sided","less","greater"),
                            conf.level = 0.95,
                            output = c("console","list")) {
  alternative <- match.arg(alternative)
  output      <- match.arg(output)

  z_p_two_sided <- function(z) 2*stats::pnorm(-abs(z))
  z_p_one_sided <- function(z, alt) {
    if (alt == "less") stats::pnorm(z) else stats::pnorm(z, lower.tail = FALSE)
  }

  if (is.null(y)) {
    n  <- sum(!is.na(x))
    mx <- mean(x, na.rm = TRUE)
    se <- sigma_x / sqrt(n)
    z  <- (mx - mu) / se

    p <- if (alternative == "two.sided") z_p_two_sided(z) else z_p_one_sided(z, alternative)
    zcrit <- stats::qnorm(1 - (1 - conf.level)/2)
    ci <- c(mx - zcrit*se, mx + zcrit*se)

    # Cohen's d using known sigma (reported as a convenience)
    d  <- (mx - mu) / sigma_x
    dci <- c(d - zcrit*sqrt(1/n), d + zcrit*sqrt(1/n)) # rough large-n approx

    ap <- data.frame(
      Test = "One-sample z-test (known sigma)",
      Estimate = round(mx, 3),
      `95% CI` = sprintf("[%.3f, %.3f]", ci[1], ci[2]),
      stat = round(z, 2),
      df   = NA_real_,
      p    = if (isTRUE(p < .001)) "< .001" else sprintf("%.3f", p),
      d    = sprintf("%.3f [%0.3f, %0.3f]", d, dci[1], dci[2]),
      check.names = FALSE
    )
  } else {
    n1 <- sum(!is.na(x)); n2 <- sum(!is.na(y))
    mx <- mean(x, na.rm = TRUE); my <- mean(y, na.rm = TRUE)
    stopifnot(!is.null(sigma_y))
    se <- sqrt((sigma_x^2)/n1 + (sigma_y^2)/n2)
    z  <- ((mx - my) - mu) / se

    p <- if (alternative == "two.sided") z_p_two_sided(z) else z_p_one_sided(z, alternative)
    zcrit <- stats::qnorm(1 - (1 - conf.level)/2)
    ci <- c((mx - my) - zcrit*se, (mx - my) + zcrit*se)

    # Cohen's d using known sigmas (reported as a convenience)
    s_pool <- sqrt((sigma_x^2 + sigma_y^2)/2)
    d  <- ((mx - my) - mu) / s_pool
    dci <- c(d - zcrit*sqrt(1/n1 + 1/n2), d + zcrit*sqrt(1/n1 + 1/n2)) # rough

    ap <- data.frame(
      Test = "Two-sample z-test (known sigmas)",
      Estimate = round(mx - my, 3),
      `95% CI` = sprintf("[%.3f, %.3f]", ci[1], ci[2]),
      stat = round(z, 2),
      df   = NA_real_,
      p    = if (isTRUE(p < .001)) "< .001" else sprintf("%.3f", p),
      d    = sprintf("%.3f [%0.3f, %0.3f]", d, dci[1], dci[2]),
      check.names = FALSE
    )
  }

  note <- "Note. z-statistics use known population standard deviation(s); d is reported as a convenience."

  if (output == "console") {
    message("z Test (means)\n")
    message(paste(capture.output(print(ap, row.names = FALSE)), collapse = "\n"))
    message("\n", note)
    invisible(list(table = ap, note = note))
  } else {
    list(table = ap, note = note)
  }
}
