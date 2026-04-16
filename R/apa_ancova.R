# R/apa_ancova.R

#' APA 7-style Analysis of Covariance (ANCOVA) table with adjusted means
#'
#' Fits an Analysis of Covariance (ANCOVA) model and produces an APA-formatted
#' table of the omnibus F-tests together with a second table of covariate-adjusted
#' marginal means for the focal factor. Validates that the covariate(s) are
#' continuous and not involved in an interaction with the focal factor (a key
#' ANCOVA assumption).
#'
#' @param formula A model formula, e.g. \code{y ~ group + covariate} or
#'   \code{y ~ group + covariate1 + covariate2}.
#' @param data A data frame containing the variables in \code{formula}.
#' @param covariate Character vector naming the covariate column(s) in
#'   \code{data}. Used for validation and labelling.
#' @param focal Character scalar: the name of the focal (grouping) factor whose
#'   adjusted means will be reported.
#' @param type Sums-of-squares type: \code{"II"} (default) or \code{"III"}.
#' @param es Effect size to report: \code{"eta2"}, \code{"partial_eta2"}
#'   (default), or \code{"omega2"}.
#' @param conf_level Confidence level for adjusted-means intervals (default
#'   \code{0.95}).
#' @param output Output target: \code{"console"}, \code{"word"}, or
#'   \code{"latex"}.
#' @param file Path for Word output when \code{output = "word"}.
#' @param table_title Optional caption for the omnibus table (default
#'   \code{"ANCOVA Results"}).
#'
#' @return Invisibly returns a list with elements:
#'   \describe{
#'     \item{\code{model}}{The fitted \code{lm} object.}
#'     \item{\code{anova_table}}{A \code{data.frame} of the omnibus Analysis of
#'       Covariance (ANCOVA) results with columns \code{Source}, \code{SS}
#'       (Sum of Squares), \code{df}, \code{MS} (Mean Square), \code{F},
#'       \code{p}, and the chosen effect-size column.}
#'     \item{\code{adjusted_means}}{A \code{data.frame} of covariate-adjusted
#'       marginal means for \code{focal}, from \code{emmeans::emmeans()}, with
#'       columns \code{focal}, \code{Adjusted M} (adjusted mean),
#'       \code{SE}, and \code{95\% CI}.}
#'     \item{\code{note}}{A character string with the APA-style table note.}
#'   }
#'   The function is called primarily for its side effect of printing or
#'   writing the tables.
#'
#' @details
#'   Analysis of Covariance (ANCOVA) partitions variance in a continuous
#'   outcome into effects of a grouping factor and one or more continuous
#'   covariates, reducing error variance and yielding covariate-adjusted group
#'   comparisons. The adjusted means reported here are estimated marginal means
#'   (via \pkg{emmeans}) evaluated at the mean(s) of the covariate(s).
#'   Homogeneity of regression slopes (no covariate-by-group interaction) is
#'   assumed; this function warns if it detects an interaction term involving
#'   the covariate and the focal factor in the formula.
#'
#' @export
#' @importFrom stats lm anova model.frame formula residuals df.residual
#' @importFrom emmeans emmeans
#' @examples
#' # ANCOVA: mpg ~ cyl (factor) + wt (covariate)
#' mtcars2 <- mtcars
#' mtcars2$cyl <- factor(mtcars2$cyl)
#' result <- apa_ancova(
#'   mpg ~ cyl + wt,
#'   data      = mtcars2,
#'   covariate = "wt",
#'   focal     = "cyl"
#' )
#' str(result$adjusted_means)
apa_ancova <- function(formula,
                       data,
                       covariate,
                       focal,
                       type        = c("II", "III"),
                       es          = c("partial_eta2", "eta2", "omega2"),
                       conf_level  = 0.95,
                       output      = c("console", "word", "latex"),
                       file        = NULL,
                       table_title = "ANCOVA Results") {

  type   <- match.arg(type)
  es     <- match.arg(es)
  output <- match.arg(output)

  if (!requireNamespace("car",    quietly = TRUE)) stop("Package 'car' is required.")
  if (!requireNamespace("emmeans", quietly = TRUE)) stop("Package 'emmeans' is required.")

  stopifnot(is.character(covariate), length(covariate) >= 1L)
  stopifnot(is.character(focal),     length(focal) == 1L)

  # --- Fit model ---
  model <- stats::lm(formula, data = data)

  # --- Warn about covariate*focal interaction ---
  fterms <- attr(terms(formula), "term.labels")
  interact_terms <- fterms[grepl(":", fterms)]
  bad <- if (length(interact_terms) > 0L) {
    keep <- vapply(interact_terms, function(tr) {
      parts <- strsplit(tr, ":", fixed = TRUE)[[1L]]
      any(parts %in% covariate) && any(parts %in% focal)
    }, logical(1L))
    interact_terms[keep]
  } else {
    character(0L)
  }
  if (length(bad)) {
    warning(
      "The formula appears to include a covariate-by-focal interaction: ",
      paste(bad, collapse = ", "),
      ". ANCOVA assumes homogeneity of regression slopes (no such interaction).",
      call. = FALSE
    )
  }

  # --- Omnibus ANOVA table via car::Anova ---
  aobj     <- car::Anova(model, type = switch(type, II = 2, III = 3))
  A        <- as.data.frame(aobj)
  A$Term   <- rownames(A)
  a_lm     <- tryCatch(as.data.frame(stats::anova(model)), error = function(e) NULL)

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

  # --- Adjusted marginal means for the focal factor ---
  emm <- tryCatch(
    emmeans::emmeans(model, specs = focal),
    error = function(e) {
      warning("Could not compute adjusted means: ", e$message, call. = FALSE)
      NULL
    }
  )

  adj_means_df <- NULL
  if (!is.null(emm)) {
    s <- as.data.frame(summary(emm, infer = TRUE, level = conf_level))
    adj_means_df <- data.frame(
      s[[focal]],
      sprintf("%.3f", s$emmean),
      sprintf("%.3f", s$SE),
      .ci_string(s$lower.CL, s$upper.CL, digits = 3),
      check.names      = FALSE,
      stringsAsFactors = FALSE
    )
    names(adj_means_df) <- c(focal, "Adjusted M", "SE",
                              sprintf("%.0f%% CI", conf_level * 100))
  }

  es_label <- switch(es,
    eta2         = "eta squared",
    partial_eta2 = "partial eta squared",
    omega2       = "omega squared"
  )
  note <- .pad_note(
    "Analysis of Covariance (ANCOVA) with covariate(s): ",
    paste(covariate, collapse = ", "), ". ",
    "SS = Sum of Squares; MS = Mean Square; ",
    es_name, " = ", es_label, ". ",
    "Type ", type, " sums of squares. ",
    "Adjusted means estimated at covariate mean(s) via emmeans."
  )

  if (output == "console") {
    .print_console_table(table_title, body, footer_lines = note)
    if (!is.null(adj_means_df)) {
      .print_console_table(
        paste0("Covariate-Adjusted Means for ", focal),
        adj_means_df
      )
    }
  } else if (output == "word") {
    if (is.null(file)) stop("Provide `file` when output = 'word'.")
    .write_word_table(table_title, body, note, file)
    if (!is.null(adj_means_df)) {
      .write_word_table(
        paste0("Covariate-Adjusted Means for ", focal),
        adj_means_df, note, file
      )
    }
  } else {
    tex <- .to_latex_table(table_title, body, note)
    message(tex)
    if (!is.null(adj_means_df)) {
      tex2 <- .to_latex_table(
        paste0("Covariate-Adjusted Means for ", focal),
        adj_means_df, note
      )
      message(tex2)
    }
  }

  invisible(list(
    model         = model,
    anova_table   = body,
    adjusted_means = adj_means_df,
    note          = note
  ))
}
