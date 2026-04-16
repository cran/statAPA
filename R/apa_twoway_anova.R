# R/apa_twoway_anova.R

#' APA 7-style two-way ANOVA table with interaction and simple effects
#'
#' Fits a two-way factorial Analysis of Variance (ANOVA) and produces an
#' APA-formatted omnibus table (main effects + interaction) with effect sizes.
#' Optionally computes simple effects of \code{factorA} at each level of
#' \code{factorB} (or vice versa) via \pkg{emmeans}.
#'
#' @param formula A model formula of the form \code{y ~ A * B} or
#'   \code{y ~ A + B + A:B}. Both main effects and the interaction must be
#'   present.
#' @param data A data frame containing the variables.
#' @param factorA Character: name of the first factor in \code{data}.
#' @param factorB Character: name of the second factor in \code{data}.
#' @param type Sums-of-squares type: \code{"II"} (default) or \code{"III"}.
#' @param es Effect size to report: \code{"partial_eta2"} (default),
#'   \code{"eta2"}, or \code{"omega2"}.
#' @param simple_effects Logical. If \code{TRUE} (default), compute and print
#'   simple effects of \code{factorA} at each level of \code{factorB}.
#' @param conf_level Confidence level for estimated marginal means (default
#'   \code{0.95}).
#' @param output Output target: \code{"console"}, \code{"word"}, or
#'   \code{"latex"}.
#' @param file Path for Word output when \code{output = "word"}.
#' @param table_title Optional caption for the omnibus table (default
#'   \code{"Two-Way ANOVA Results"}).
#'
#' @return Invisibly returns a list with elements:
#'   \describe{
#'     \item{\code{model}}{The fitted \code{lm} object.}
#'     \item{\code{anova_table}}{A \code{data.frame} of the omnibus two-way
#'       Analysis of Variance (ANOVA) results with columns \code{Source}
#'       (effect name), \code{SS} (Sum of Squares), \code{df}, \code{MS}
#'       (Mean Square), \code{F}, \code{p} (formatted p-value), and the chosen
#'       effect-size column (\code{eta2}, \code{partial_eta2}, or
#'       \code{omega2}).}
#'     \item{\code{simple_effects}}{A \code{data.frame} of simple-effects
#'       tests of \code{factorA} within each level of \code{factorB}, or
#'       \code{NULL} if \code{simple_effects = FALSE} or computation failed.
#'       Columns match \code{anova_table}.}
#'     \item{\code{marginal_means}}{A \code{data.frame} of estimated marginal
#'       means for all combinations of \code{factorA} and \code{factorB}, from
#'       \code{emmeans::emmeans()}.}
#'     \item{\code{note}}{A character string with the APA-style table note.}
#'   }
#'   The function is called primarily for its side effect of printing or
#'   writing the tables.
#'
#' @details
#'   A two-way factorial Analysis of Variance (ANOVA) tests main effects of
#'   two factors and their interaction on a continuous outcome. When the
#'   interaction is significant it is typically more informative to inspect
#'   simple effects (the effect of one factor at each level of the other)
#'   rather than main effects alone. Simple effects are computed as one-way
#'   Analysis of Variance (ANOVA) F-tests using \code{emmeans::joint_tests()}
#'   applied within each level of \code{factorB}.
#'
#' @export
#' @importFrom stats lm anova formula residuals df.residual
#' @importFrom emmeans emmeans joint_tests
#' @examples
#' mtcars2 <- mtcars
#' mtcars2$cyl  <- factor(mtcars2$cyl)
#' mtcars2$gear <- factor(mtcars2$gear)
#' result <- apa_twoway_anova(
#'   mpg ~ cyl * gear,
#'   data    = mtcars2,
#'   factorA = "cyl",
#'   factorB = "gear"
#' )
#' str(result$anova_table)
apa_twoway_anova <- function(formula,
                             data,
                             factorA,
                             factorB,
                             type           = c("II", "III"),
                             es             = c("partial_eta2", "eta2", "omega2"),
                             simple_effects = TRUE,
                             conf_level     = 0.95,
                             output         = c("console", "word", "latex"),
                             file           = NULL,
                             table_title    = "Two-Way ANOVA Results") {

  type   <- match.arg(type)
  es     <- match.arg(es)
  output <- match.arg(output)

  if (!requireNamespace("car",    quietly = TRUE)) stop("Package 'car' is required.")
  if (!requireNamespace("emmeans", quietly = TRUE)) stop("Package 'emmeans' is required.")

  stopifnot(is.character(factorA), length(factorA) == 1L)
  stopifnot(is.character(factorB), length(factorB) == 1L)

  # Ensure factors are factors
  data[[factorA]] <- factor(data[[factorA]])
  data[[factorB]] <- factor(data[[factorB]])

  # --- Fit model ---
  model <- stats::lm(formula, data = data)

  # --- Omnibus table ---
  aobj   <- car::Anova(model, type = switch(type, II = 2, III = 3))
  A      <- as.data.frame(aobj)
  A$Term <- rownames(A)
  a_lm   <- tryCatch(as.data.frame(stats::anova(model)), error = function(e) NULL)

  eff_rows <- subset(A, !grepl("Residuals", Term, ignore.case = TRUE))
  names(eff_rows)[names(eff_rows) %in% c("Sum Sq", "Df", "F value", "Pr(>F)")] <-
    c("SS", "df", "F", "p")

  if (!is.null(a_lm) && "Residuals" %in% rownames(a_lm)) {
    ss_res <- a_lm["Residuals", "Sum Sq"]
    df_res <- a_lm["Residuals", "Df"]
  } else {
    ss_res <- sum(stats::residuals(model)^2)
    df_res <- stats::df.residual(model)
  }
  eff_rows$MS <- eff_rows$SS / eff_rows$df
  ss_total    <- ss_res + sum(eff_rows$SS, na.rm = TRUE)
  ms_res      <- ss_res / df_res

  eta2         <- eff_rows$SS / ss_total
  partial_eta2 <- eff_rows$SS / (eff_rows$SS + ss_res)
  omega2       <- pmax(0, (eff_rows$SS - eff_rows$df * ms_res) / (ss_total + ms_res))

  es_vec  <- switch(es, eta2 = eta2, partial_eta2 = partial_eta2, omega2 = omega2)
  es_name <- switch(es,
    eta2         = "eta2",
    partial_eta2 = "partial_eta2",
    omega2       = "omega2"
  )

  body <- data.frame(
    Source = eff_rows$Term,
    SS     = sprintf("%.2f", eff_rows$SS),
    df     = eff_rows$df,
    MS     = sprintf("%.2f", eff_rows$MS),
    F      = sprintf("%.2f", eff_rows$F),
    p      = .format_p(eff_rows$p),
    check.names      = FALSE,
    stringsAsFactors = FALSE
  )
  body[[es_name]] <- sprintf("%.3f", es_vec)

  res_row <- data.frame(
    Source = "Residuals",
    SS     = sprintf("%.2f", ss_res),
    df     = df_res,
    MS     = sprintf("%.2f", ms_res),
    F      = NA_character_,
    p      = NA_character_,
    check.names      = FALSE,
    stringsAsFactors = FALSE
  )
  res_row[[es_name]] <- NA_character_
  body <- rbind(body, res_row)[c("Source", "SS", "df", "MS", "F", "p", es_name)]

  # --- Estimated marginal means (cell means) ---
  emm <- tryCatch(
    emmeans::emmeans(model, specs = c(factorA, factorB)),
    error = function(e) NULL
  )
  mm_df <- if (!is.null(emm)) as.data.frame(summary(emm, infer = TRUE, level = conf_level)) else NULL

  # --- Simple effects: factorA within each level of factorB ---
  se_df <- NULL
  if (isTRUE(simple_effects) && !is.null(emm)) {
    se_df <- tryCatch({
      jt <- emmeans::joint_tests(emm, by = factorB)
      jt_df <- as.data.frame(jt)
      # joint_tests gives: model term, df1, df2, F.ratio, p.value
      data.frame(
        Source = paste0(factorA, " | ", factorB, "=", jt_df[[factorB]]),
        df1    = jt_df[["df1"]],
        df2    = jt_df[["df2"]],
        F      = sprintf("%.2f", jt_df[["F.ratio"]]),
        p      = .format_p(jt_df[["p.value"]]),
        check.names      = FALSE,
        stringsAsFactors = FALSE
      )
    }, error = function(e) {
      warning("Simple effects could not be computed: ", e$message, call. = FALSE)
      NULL
    })
  }

  es_label <- switch(es,
    eta2         = "eta squared",
    partial_eta2 = "partial eta squared",
    omega2       = "omega squared"
  )
  note <- .pad_note(
    "Two-Way Analysis of Variance (ANOVA). ",
    "SS = Sum of Squares; MS = Mean Square; ",
    es_name, " = ", es_label, ". ",
    "Type ", type, " sums of squares.",
    if (isTRUE(simple_effects)) paste0(
      " Simple effects of ", factorA, " within levels of ", factorB,
      " computed via emmeans::joint_tests()."
    ) else NULL
  )

  if (output == "console") {
    .print_console_table(table_title, body, footer_lines = note)
    if (!is.null(se_df)) {
      .print_console_table(
        paste0("Simple Effects of ", factorA, " Within ", factorB),
        se_df
      )
    }
  } else if (output == "word") {
    if (is.null(file)) stop("Provide `file` when output = 'word'.")
    .write_word_table(table_title, body, note, file)
    if (!is.null(se_df)) {
      .write_word_table(
        paste0("Simple Effects of ", factorA, " Within ", factorB),
        se_df, note, file
      )
    }
  } else {
    message(.to_latex_table(table_title, body, note))
    if (!is.null(se_df)) {
      message(.to_latex_table(
        paste0("Simple Effects of ", factorA, " Within ", factorB),
        se_df, note
      ))
    }
  }

  invisible(list(
    model          = model,
    anova_table    = body,
    simple_effects = se_df,
    marginal_means = mm_df,
    note           = note
  ))
}
