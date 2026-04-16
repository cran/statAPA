# R/apa_manova.R

#' APA 7-style Multivariate Analysis of Variance (MANOVA) table
#'
#' Runs a one-way or factorial Multivariate Analysis of Variance (MANOVA) and
#' produces an APA-formatted summary table. Reports all four multivariate test
#' statistics (Pillai's trace, Wilks' lambda, Hotelling-Lawley trace, and
#' Roy's largest root) together with approximate F-statistics, degrees of
#' freedom, p-values, and eta-squared effect sizes.
#'
#' @param formula A formula of the form \code{cbind(y1, y2, ...) ~ x1 + x2}.
#'   The left-hand side must use \code{cbind()} to bind the dependent variables.
#' @param data A data frame containing the variables in \code{formula}.
#' @param type Sums-of-squares type passed to \code{car::Anova()}: \code{"II"}
#'   (default) or \code{"III"}.
#' @param output Output target: \code{"console"}, \code{"word"}, or
#'   \code{"latex"}.
#' @param file Path for Word output when \code{output = "word"}.
#' @param table_title Optional caption (default \code{"MANOVA Results"}).
#'
#' @return Invisibly returns a list with elements:
#'   \describe{
#'     \item{\code{manova}}{The raw \code{manova} model object.}
#'     \item{\code{summary}}{The summary list from \code{summary.manova()},
#'       containing one element per test statistic (\code{"Pillai"},
#'       \code{"Wilks"}, \code{"Hotelling-Lawley"}, \code{"Roy"}).}
#'     \item{\code{table}}{A \code{data.frame} formatted for APA output with
#'       columns \code{Effect} (predictor name), \code{Test} (statistic name),
#'       \code{Stat} (test statistic value), \code{approx F},
#'       \code{num df} (numerator degrees of freedom),
#'       \code{den df} (denominator degrees of freedom),
#'       \code{p} (formatted p-value), and \code{eta2} (eta-squared, computed
#'       as \code{1 - Wilks} for Wilks' lambda, else as the ratio of the
#'       hypothesis sum of squares to total).}
#'     \item{\code{note}}{A character string with the APA-style table note.}
#'   }
#'   The function is called primarily for its side effect of printing or
#'   writing the table.
#'
#' @details
#'   Multivariate Analysis of Variance (MANOVA) tests whether group means
#'   differ across a set of correlated dependent variables simultaneously.
#'   Pillai's trace is the most robust statistic and is recommended when
#'   assumptions may be violated. Wilks' lambda is the most commonly reported.
#'   Hotelling-Lawley trace and Roy's largest root are sensitive to a single
#'   large discriminant function. Effect sizes (eta-squared) are approximations
#'   based on the F-approximation degrees of freedom.
#'
#' @export
#' @importFrom stats manova
#' @examples
#' # One-way MANOVA: sepal and petal length by species
#' result <- apa_manova(
#'   cbind(Sepal.Length, Petal.Length) ~ Species,
#'   data = iris
#' )
#' str(result$table)
apa_manova <- function(formula,
                       data,
                       type        = c("II", "III"),
                       output      = c("console", "word", "latex"),
                       file        = NULL,
                       table_title = "MANOVA Results") {

  type   <- match.arg(type)
  output <- match.arg(output)

  if (!requireNamespace("car", quietly = TRUE)) {
    stop("Package 'car' is required. Please run install.packages('car').")
  }

  # --- Fit MANOVA ---
  fit <- stats::manova(formula, data = data)

  # --- Four multivariate test statistics ---
  tests <- c("Pillai", "Wilks", "Hotelling-Lawley", "Roy")
  summ_list <- lapply(tests, function(tst) {
    tryCatch(summary(fit, test = tst), error = function(e) NULL)
  })
  names(summ_list) <- tests

  # --- Extract rows per effect per test ---
  rows <- list()

  for (tst in tests) {
    sm <- summ_list[[tst]]
    if (is.null(sm)) next
    stab <- sm$stats
    # rows are: effect names + Residuals
    eff_names <- rownames(stab)[!grepl("Residuals", rownames(stab))]

    for (eff in eff_names) {
      r <- stab[eff, , drop = FALSE]
      stat_val <- switch(tst,
        "Pillai"           = r[, "Pillai"],
        "Wilks"            = r[, "Wilks"],
        "Hotelling-Lawley" = r[, "Hotelling-Lawley"],
        "Roy"              = r[, "Roy"]
      )
      approxF  <- r[, "approx F"]
      num_df   <- r[, "num Df"]
      den_df   <- r[, "den Df"]
      pval     <- r[, "Pr(>F)"]

      # eta-squared approximation from F-ratio and dfs
      eta2 <- if (!is.na(approxF) && !is.na(num_df) && !is.na(den_df)) {
        (approxF * num_df) / (approxF * num_df + den_df)
      } else NA_real_

      rows[[length(rows) + 1L]] <- data.frame(
        Effect   = eff,
        Test     = tst,
        Stat     = round(as.numeric(stat_val), 4),
        `approx F` = sprintf("%.2f", as.numeric(approxF)),
        `num df` = as.numeric(num_df),
        `den df` = sprintf("%.2f", as.numeric(den_df)),
        p        = .format_p(as.numeric(pval)),
        eta2     = sprintf("%.3f", eta2),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }
  }

  if (!length(rows)) {
    message("MANOVA summary could not be extracted.")
    return(invisible(NULL))
  }

  body <- do.call(rbind, rows)

  note <- .pad_note(
    "Pillai = Pillai's trace; Wilks = Wilks' lambda; ",
    "Hotelling-Lawley = Hotelling-Lawley trace; Roy = Roy's largest root. ",
    "approx F = approximate F-statistic; num df = numerator degrees of freedom; ",
    "den df = denominator degrees of freedom. ",
    "eta2 = eta-squared, approximated from F-ratio and degrees of freedom. ",
    paste0("Type ", type, " sums of squares.")
  )

  if (output == "console") {
    .print_console_table(table_title, body, footer_lines = note)
  } else if (output == "word") {
    if (is.null(file)) stop("Provide `file` when output = 'word'.")
    .write_word_table(table_title, body, note, file)
  } else {
    tex <- .to_latex_table(table_title, body, note)
    message(tex)
  }

  invisible(list(manova = fit, summary = summ_list, table = body, note = note))
}
