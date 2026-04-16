#' APA-Style Heteroscedasticity Diagnostics
#'
#' Runs a studentized Breusch-Pagan test (\code{lmtest::bptest}) and, if
#' available, the Non-Constant Variance (NCV) test (\code{car::ncvTest}),
#' and prints results in APA format.
#'
#' @param model Fitted \code{lm} or \code{glm} object.
#' @param output Output target: one of \code{"console"}, \code{"word"}, or
#'   \code{"latex"}.
#' @param file Path for Word output if \code{output = "word"}.
#'
#' @return Invisibly returns a \code{data.frame} of test results with columns:
#'   \describe{
#'     \item{\code{Test}}{Name of the test run (e.g., \code{"Breusch-Pagan"},
#'       \code{"Non-Constant Variance (NCV)"}).}
#'     \item{\code{Stat}}{The test statistic (formatted to 2 decimal places).}
#'     \item{\code{df}}{Degrees of freedom for the test statistic.}
#'     \item{\code{p}}{Formatted p-value string (e.g., \code{"< .001"}).}
#'   }
#'   Returns \code{NULL} invisibly if no tests could be computed. The function
#'   is called primarily for its side effect of printing or writing the table.
#'
#' @details The Breusch-Pagan test examines whether the variance of residuals
#'   depends on fitted values. The Non-Constant Variance (NCV) test (if
#'   available via the \pkg{car} package) performs a similar check using a
#'   score test. Both are useful for detecting heteroscedasticity in regression
#'   models.
#'
#' @examples
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' result <- apa_hetero(fit)
#' str(result)
#'
#' @export
#' @importFrom lmtest bptest
apa_hetero <- function(model,
                       output = c("console", "word", "latex"),
                       file = NULL) {
  output <- match.arg(output)

  # --- Breusch-Pagan test (always available) ---
  bp <- try(lmtest::bptest(model), silent = TRUE)

  # --- Non-Constant Variance (NCV) test (optional; requires car) ---
  has_car <- requireNamespace("car", quietly = TRUE)
  ncv <- if (has_car) try(car::ncvTest(model), silent = TRUE) else NULL

  rows <- list()

  if (!inherits(bp, "try-error")) {
    rows[[length(rows) + 1]] <- data.frame(
      Test = "Breusch-Pagan",
      Stat = unname(bp$statistic),
      df   = unname(bp$parameter),
      p    = unname(bp$p.value),
      stringsAsFactors = FALSE
    )
  }

  if (!is.null(ncv) && !inherits(ncv, "try-error")) {
    rows[[length(rows) + 1]] <- data.frame(
      Test = "Non-Constant Variance (NCV)",
      Stat = unname(ncv$ChiSquare),
      df   = unname(ncv$Df),
      p    = unname(ncv$p),
      stringsAsFactors = FALSE
    )
  }

  if (!length(rows)) {
    message("No heteroscedasticity tests produced results.")
    return(invisible(NULL))
  }

  df <- do.call(rbind, rows)

  body <- data.frame(
    Test = df$Test,
    Stat = sprintf("%.2f", df$Stat),
    df   = ifelse(is.na(df$df), "", as.character(df$df)),
    p    = .format_p(df$p),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  note <- .pad_note(
    "Breusch-Pagan uses studentized residuals.",
    if (!has_car) "Non-Constant Variance (NCV) test not run (package 'car' not installed)." else NULL
  )

  title <- "Heteroscedasticity Diagnostics"

  if (output == "console") {
    .print_console_table(title, body, footer_lines = c(note))
  } else if (output == "word") {
    if (is.null(file)) stop("Provide `file` when output = 'word'.")
    .write_word_table(title, body, note, file)
  } else {
    tex <- .to_latex_table(title, body, note)
    message(tex)
  }

  invisible(df)
}
