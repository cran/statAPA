#' Homoskedasticity check (APA-style summary)
#'
#' Reports whether common tests fail to detect heteroskedasticity, i.e.,
#' results are consistent with homoskedastic errors. Internally runs
#' Breusch-Pagan and White tests via \pkg{lmtest}. Optionally runs
#' Levene/Brown-Forsythe via \pkg{car} if a grouping factor is supplied.
#'
#' @param model Fitted \code{lm} or \code{glm} object.
#' @param group Optional grouping factor (for Levene/Brown-Forsythe). If
#'   provided, \code{car::leveneTest} will be attempted.
#' @param center Character for Levene center, one of \code{"mean"} or
#'   \code{"median"}. \code{"median"} yields Brown-Forsythe.
#' @param alpha Significance level for the textual conclusion (default 0.05).
#' @param output "console", "word", or "latex".
#' @param file Path for Word output when \code{output = "word"}.
#'
#' @return Invisibly returns a \code{data.frame} of test results with columns:
#'   \describe{
#'     \item{\code{Test}}{Name of the test run (e.g.,
#'       \code{"Breusch-Pagan"}, \code{"White (BP with fitted + fitted^2)"},
#'       \code{"Levene (mean)"}, or \code{"Brown-Forsythe (Levene, median)"}).}
#'     \item{\code{Stat}}{The numeric test statistic.}
#'     \item{\code{df}}{Degrees of freedom (may be \code{NA} for some tests).}
#'     \item{\code{p}}{The raw p-value.}
#'   }
#'   Returns \code{NULL} invisibly if no tests could be computed. The function
#'   is called primarily for its side effect of printing or writing the table.
#' @export
#' @importFrom lmtest bptest
#' @examples
#' fit <- lm(mpg ~ wt + cyl, data = mtcars)
#' result <- apa_homoskedasticity(fit, output = "console")
#' str(result)
apa_homoskedasticity <- function(model,
                                 group = NULL,
                                 center = c("mean", "median"),
                                 alpha = 0.05,
                                 output = c("console", "word", "latex"),
                                 file = NULL) {
  output <- match.arg(output)
  center <- match.arg(center)

  # --- Breusch-Pagan (standard) ---
  bp_std <- try(lmtest::bptest(model), silent = TRUE)

  # --- White test (BP with fitted and fitted^2) ---
  # If prediction fails, fall back to standard BP only.
  white <- try({
    stats::predict(model) # ensure fitted exist
    lmtest::bptest(model, ~ stats::fitted(model) + I(stats::fitted(model)^2))
  }, silent = TRUE)

  # --- Levene / Brown-Forsythe (optional) ---
  has_car <- requireNamespace("car", quietly = TRUE)
  levene <- NULL
  if (!is.null(group) && isTRUE(has_car)) {
    df <- try(stats::model.frame(model), silent = TRUE)
    if (!inherits(df, "try-error")) {
      # response name
      yname <- names(df)[1L]
      # construct formula y ~ group
      g <- as.factor(group)
      # create local data.frame to avoid NSE surprises
      tmp <- data.frame(.y = df[[yname]], .g = g)
      levene <- try(car::leveneTest(.y ~ .g, data = tmp, center = center), silent = TRUE)
    }
  }

  rows <- list()

  if (!inherits(bp_std, "try-error")) {
    rows[[length(rows) + 1L]] <- data.frame(
      Test = "Breusch-Pagan",
      Stat = unname(bp_std$statistic),
      df   = unname(bp_std$parameter),
      p    = unname(bp_std$p.value),
      stringsAsFactors = FALSE
    )
  }

  if (!inherits(white, "try-error")) {
    rows[[length(rows) + 1L]] <- data.frame(
      Test = "White (BP with fitted + fitted^2)",
      Stat = unname(white$statistic),
      df   = unname(white$parameter),
      p    = unname(white$p.value),
      stringsAsFactors = FALSE
    )
  }

  if (!is.null(levene) && !inherits(levene, "try-error")) {
    # car::leveneTest returns an anova-like table
    lt <- as.data.frame(levene)
    # Typically first row has the test
    lt1 <- lt[1L, , drop = FALSE]
    rows[[length(rows) + 1L]] <- data.frame(
      Test = if (center == "median") "Brown-Forsythe (Levene, median)" else "Levene (mean)",
      Stat = suppressWarnings(as.numeric(lt1[["F value"]] %||% lt1[["`F value`"]] %||% lt1[["F.value"]])),
      df   = suppressWarnings(as.numeric(lt1[["Df"]][1L])),
      p    = suppressWarnings(as.numeric(lt1[["Pr(>F)"]])),
      stringsAsFactors = FALSE
    )
  }

  if (!length(rows)) {
    message("No homoskedasticity tests could be computed.")
    return(invisible(NULL))
  }

  df_out <- do.call(rbind, rows)

  # Table body (APA-ish)
  body <- data.frame(
    Test = df_out$Test,
    Stat = sprintf("%.2f", df_out$Stat),
    df   = ifelse(is.na(df_out$df), "", as.character(df_out$df)),
    p    = .format_p(df_out$p),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  # Conclusion text at alpha
  any_hetero <- any(df_out$p < alpha, na.rm = TRUE)
  concl <- if (isTRUE(any_hetero)) {
    paste0("At alpha = ", format(alpha), ", at least one test detected heteroskedasticity.")
  } else {
    paste0("At alpha = ", format(alpha), ", no test detected heteroskedasticity (results are consistent with homoskedastic errors).")
  }

  note <- .pad_note(
    "Breusch-Pagan and White tests are sensitive to functional form.",
    if (is.null(group)) "Levene/Brown-Forsythe not run (no 'group' provided)." else NULL,
    if (!has_car && !is.null(group)) "Levene/Brown-Forsythe not run (package 'car' not installed)." else NULL,
    concl
  )

  title <- "Homoskedasticity Check"

  if (output == "console") {
    .print_console_table(title, body, footer_lines = note)
  } else if (output == "word") {
    if (is.null(file)) stop("Provide `file` when output = 'word'.")
    .write_word_table(title, body, note, file)
  } else {
    tex <- .to_latex_table(title, body, note)
    message(tex)
  }

  invisible(df_out)
}

# Minimal helper for R < 4.1 style "%||%"
`%||%` <- function(x, y) if (!is.null(x)) x else y

#' Quick residual plots (helper)
#'
#' Prints Residuals vs Fitted and Normal Q-Q plots using APA theme helpers.
#'
#' @param model Fitted \code{lm}/\code{glm}/\code{lmerMod}.
#'
#' @return No return value; called for its side effect of printing two
#'   diagnostic plots (Residuals vs Fitted and Normal Q-Q) to the active
#'   graphics device.
#' @export
apa_resid_plots <- function(model) {
  print(apa_plot_residuals(model, type = "rvf"))
  print(apa_plot_residuals(model, type = "qq"))
  invisible(NULL)
}
