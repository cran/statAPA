#' APA 7-style post-hoc pairwise comparisons (emmeans)
#'
#' Produces APA-formatted pairwise comparisons of estimated marginal means.
#' Works with \code{lm}/\code{glm}/\code{lmer}/\code{glmer}/\code{aov} models.
#' Requires the factor \code{by} to be in the model and have at least 2 levels.
#' Supports multiple contrast \code{method}s (e.g., \code{"pairwise"},
#' \code{"revpairwise"}, \code{"trt.vs.ctrl"}) and p-value \code{adjust}
#' options (\code{"tukey"}, \code{"bonferroni"}, \code{"holm"},
#' \code{"sidak"}, etc.).
#'
#' @param model Fitted model (\code{aov}/\code{lm}/\code{glm}/\code{lmer}/
#'   \code{glmer}).
#' @param by Character scalar: factor name to compare (must be in the model).
#' @param method Character: contrast type for \code{emmeans::contrast()}
#'   (default \code{"pairwise"}).
#' @param adjust Character: multiplicity correction method (default
#'   \code{"tukey"}).
#' @param conf_level Numeric in (0,1): confidence level for confidence
#'   intervals (default .95).
#' @param output "console", "word", or "latex".
#' @param file Path for Word output (used when \code{output = "word"}).
#' @param table_title Optional caption for the table (default "Post-hoc
#'   Pairwise Comparisons").
#'
#' @return Invisibly returns a list with two elements:
#'   \describe{
#'     \item{\code{pairs}}{A \code{data.frame} of all pairwise contrasts as
#'       returned by \code{summary(emmeans::contrast(...))}, with columns
#'       including \code{contrast} (pair label), \code{estimate} (mean
#'       difference), \code{SE} (standard error), the test statistic
#'       (\code{t.ratio} or \code{z.ratio} depending on the model), \code{df},
#'       \code{p.value} (adjusted), and \code{lower.CL}/\code{upper.CL}
#'       (confidence interval bounds).}
#'     \item{\code{note}}{A character string with the APA-style table note
#'       describing the contrast method, adjustment, and confidence level.}
#'   }
#'   When \code{output = "latex"}, the list also contains a \code{latex}
#'   element with the LaTeX table string. Returns \code{NULL} invisibly if the
#'   factor has fewer than 2 levels. The function is called primarily for its
#'   side effect of printing or writing the table.
#' @export
#' @importFrom emmeans emmeans contrast
#' @importFrom stats qnorm
#' @examples
#' fit <- aov(mpg ~ factor(cyl), data = mtcars)
#' result <- apa_posthoc(fit, by = "cyl")
#' str(result$pairs)
apa_posthoc <- function(model, by,
                        method = "pairwise",
                        adjust = "tukey",
                        conf_level = 0.95,
                        output = c("console","word","latex"),
                        file = NULL,
                        table_title = "Post-hoc Pairwise Comparisons") {

  output <- match.arg(output)

  if (!is.character(by) || length(by) != 1L) {
    stop("`by` must be a single character string naming a factor in the model.")
  }

  # ---- Compute estimated marginal means ----
  emm <- tryCatch(emmeans::emmeans(model, specs = by),
                  error = function(e) {
                    stop("Failed to compute estimated marginal means for factor '", by,
                         "'. Is it in the model and a factor?")
                  })

  # ---- Build contrasts (allow any emmeans contrast method) ----
  cmp <- tryCatch(
    emmeans::contrast(emm, method = method),
    error = function(e) {
      stop("Contrast method '", method, "' not supported or failed: ", e$message)
    }
  )

  # ---- Summarize contrasts with p adjustment and CI ----
  df <- as.data.frame(
    summary(cmp, infer = c(TRUE, TRUE), adjust = adjust, level = conf_level)
  )

  if (nrow(df) == 0) {
    message("No post-hoc contrasts available (factor '", by, "' may have < 2 levels). Skipping.")
    return(invisible(NULL))
  }

  # Identify statistic column
  stat_col <- if ("t.ratio" %in% names(df)) "t.ratio" else
    if ("z.ratio" %in% names(df)) "z.ratio" else
      if ("stat"    %in% names(df)) "stat" else NA_character_
  stat_label <- if (identical(stat_col, "z.ratio")) "z" else "t"

  if (is.na(stat_col)) {
    df$._wald_ <- df$estimate / df$SE
    stat_col <- "._wald_"
    stat_label <- "z"
  }

  # Defensive fallback for CIs
  if (!all(c("lower.CL","upper.CL") %in% names(df))) {
    z <- qnorm(1 - (1 - conf_level)/2)
    df$lower.CL <- df$estimate - z * df$SE
    df$upper.CL <- df$estimate + z * df$SE
  }

  # ---- Format table ----
  body <- data.frame(
    Contrast = df$contrast,
    Estimate = sprintf("%.2f", df$estimate),
    SE       = sprintf("%.2f", df$SE),
    stat     = sprintf("%.2f", df[[stat_col]]),
    p        = .format_p(df$p.value),
    `95% CI` = .ci_string(df$lower.CL, df$upper.CL, digits = 2),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  names(body)[names(body) == "stat"] <- stat_label

  note <- .pad_note(
    "Estimates are pairwise differences of marginal means.",
    sprintf("Contrast method = %s; adjusted using %s; confidence level = %.2f.",
            method, adjust, conf_level)
  )

  # ---- Output formats ----
  if (output == "console") {
    .print_console_table(table_title, body, footer_lines = c(note))
    return(invisible(list(pairs = df, note = note)))
  }

  if (output == "word") {
    if (is.null(file)) stop("Provide `file` when output = 'word'.")
    .write_word_table(table_title, body, note, file)
    return(invisible(list(pairs = df, note = note)))
  }

  if (output == "latex") {
    tex <- .to_latex_table(table_title, body, note)
    message(tex)
    return(invisible(list(pairs = df, note = note, latex = tex)))
  }
}
