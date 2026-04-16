#' APA chi-square test (goodness-of-fit or independence) with Cramer's V / phi
#'
#' @param x Either a contingency table/matrix (independence test), or a vector
#'   of observed counts (goodness-of-fit test).
#' @param p A vector of expected probabilities for goodness-of-fit (ignored for
#'   independence).
#' @param correct Logical, Yates continuity correction for 2x2 tables (default
#'   FALSE).
#' @param simulate.p.value Logical, use Monte Carlo simulation (passed to
#'   [stats::chisq.test]).
#' @param B Number of replicates for simulation (passed to [stats::chisq.test]).
#' @param output One of \code{"console"} or \code{"list"}. \code{"console"}
#'   prints an APA-formatted summary to the console; \code{"list"} returns the
#'   result invisibly without printing.
#'
#' @return A list with two elements:
#'   \describe{
#'     \item{\code{table}}{A \code{data.frame} with one row containing columns
#'       \code{Test} (test name), \code{Stat} (chi-square statistic),
#'       \code{df} (degrees of freedom), \code{p} (formatted p-value),
#'       \code{Effect} (name of effect size: \code{"V"} for Cramer's V or
#'       \code{"phi"} for the phi coefficient), and \code{Value} (the numeric
#'       effect-size estimate).}
#'     \item{\code{note}}{A character string with the APA-style table note.}
#'   }
#' @export
#' @examples
#' # Independence test
#' m <- matrix(c(30, 10, 20, 40), nrow = 2)
#' apa_chisq(m)
#'
#' # Goodness-of-fit test
#' apa_chisq(c(50, 30, 20), p = c(0.5, 0.3, 0.2))
apa_chisq <- function(x,
                      p = NULL,
                      correct = FALSE,
                      simulate.p.value = FALSE,
                      B = 2000,
                      output = c("console","list")) {
  output <- match.arg(output)
  is_gof <- is.numeric(x) && is.null(dim(x))

  # Run chisq
  if (is_gof) {
    stopifnot(!is.null(p), length(p) == length(x))
    tst <- stats::chisq.test(x = x, p = p, rescale.p = TRUE,
                             simulate.p.value = simulate.p.value, B = B)
    df <- unname(tst$parameter)
    # phi for goodness-of-fit (1-dof special case is phi = sqrt(chi2 / n))
    n  <- sum(x)
    phi <- if (df == 1) sqrt(unname(tst$statistic) / n) else NA_real_
    eff_label <- if (is.na(phi)) "" else "phi"
    eff_val   <- if (is.na(phi)) "" else round(phi, 3)
  } else {
    tst <- stats::chisq.test(x = x, correct = correct,
                             simulate.p.value = simulate.p.value, B = B)
    df <- unname(tst$parameter)
    # Cramer's V for r x c
    n  <- sum(x)
    dims <- dim(x)
    V <- sqrt(unname(tst$statistic) / (n * (min(dims) - 1)))
    eff_label <- "V"
    eff_val   <- round(V, 3)
  }

  # Build APA table
  ap <- data.frame(
    Test = "Chi-square",
    Stat = round(unname(tst$statistic), 2),
    df   = df,
    p    = if (isTRUE(tst$p.value < .001)) "< .001" else sprintf("%.3f", tst$p.value),
    Effect = eff_label,
    Value  = if (nzchar(eff_label)) eff_val else "",
    check.names = FALSE
  )
  note <- "Note. Chi-square test; Effect = Cramer's V for r x c or phi for 1-df goodness-of-fit."

  if (output == "console") {
    message("Chi-square Test\n")
    message(paste(capture.output(print(ap, row.names = FALSE)), collapse = "\n"))
    message("\n", note)
    invisible(list(table = ap, note = note))
  } else {
    list(table = ap, note = note)
  }
}
