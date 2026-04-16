# R/apa_multilevel.R

#' APA 7-style multilevel model (mixed-effects) reporting table
#'
#' Produces APA-formatted tables for one or more multilevel models fitted with
#' \pkg{lme4}. Reports fixed effects with confidence intervals, random effects
#' (variances and standard deviations), the intraclass correlation coefficient
#' (ICC), marginal and conditional R-squared (via \pkg{MuMIn} if available,
#' else a manual approximation), and an optional likelihood ratio model
#' comparison table. Supports random intercept, random slope, and cross-level
#' interaction models.
#'
#' @param ... One or more fitted \code{lmerMod} or \code{glmerMod} objects
#'   (from \pkg{lme4}). If more than one is supplied, a likelihood ratio
#'   model-comparison table is also printed.
#' @param model_names Optional character vector of labels for the models (same
#'   length as \code{...}). Defaults to \code{"Model 1"}, \code{"Model 2"},
#'   etc.
#' @param conf_level Confidence level for fixed-effect confidence intervals
#'   (default \code{0.95}).
#' @param digits Decimal places for numeric output (default \code{2}).
#' @param output Output target: \code{"console"}, \code{"word"}, or
#'   \code{"latex"}.
#' @param file Path for Word output when \code{output = "word"}.
#' @param table_title Optional caption for the fixed-effects table (default
#'   \code{"Multilevel Model Results"}).
#'
#' @return Invisibly returns a list with elements:
#'   \describe{
#'     \item{\code{fixed_effects}}{A list (one entry per model) of
#'       \code{data.frame}s containing fixed-effect estimates, standard errors,
#'       t-values, p-values (Satterthwaite via \pkg{lmerTest} if installed,
#'       else normal approximation), and confidence intervals.}
#'     \item{\code{random_effects}}{A list (one entry per model) of
#'       \code{data.frame}s with random-effect group names, variance components,
#'       and standard deviations.}
#'     \item{\code{icc}}{A named numeric vector of intraclass correlation
#'       coefficients (ICC), one per model, computed as
#'       \eqn{\sigma^2_u / (\sigma^2_u + \sigma^2_e)}.}
#'     \item{\code{r2}}{A \code{data.frame} with marginal R-squared
#'       (variance explained by fixed effects only) and conditional R-squared
#'       (variance explained by fixed + random effects) for each model.
#'       Computed via \pkg{MuMIn} if available, else a Nakagawa-Schielzeth
#'       approximation.}
#'     \item{\code{model_comparison}}{A \code{data.frame} of likelihood ratio
#'       test results if more than one model is supplied, else \code{NULL}.
#'       Columns: \code{Model}, \code{df} (number of parameters),
#'       \code{AIC}, \code{BIC}, \code{logLik}, \code{Chi-sq},
#'       \code{Chi-sq df}, \code{p}.}
#'     \item{\code{note}}{A character string with the APA-style table note.}
#'   }
#'   The function is called primarily for its side effect of printing or
#'   writing the tables.
#'
#' @details
#'   The intraclass correlation coefficient (ICC) quantifies the proportion of
#'   total variance that lies between clusters (Level 2 units). An ICC near 0
#'   suggests little clustering; an ICC near 1 suggests observations within
#'   clusters are nearly identical. Marginal R-squared reflects variance
#'   explained by fixed effects alone; conditional R-squared reflects variance
#'   explained by the full model (fixed + random). When \pkg{MuMIn} is not
#'   available, R-squared is approximated following Nakagawa and Schielzeth
#'   (2013). P-values for fixed effects use Satterthwaite degrees of freedom
#'   when \pkg{lmerTest} is installed, and a normal approximation otherwise.
#'
#' @export
#' @importFrom stats AIC BIC logLik anova pchisq pnorm
#' @importFrom lme4 VarCorr fixef
#' @examples
#' \donttest{
#'   if (requireNamespace("lme4", quietly = TRUE)) {
#'     library(lme4)
#'     data(ECLS_demo, package = "statAPA")
#'
#'     # Null model (random intercept only)
#'     m0 <- lmer(math ~ 1 + (1 | schid), data = ECLS_demo, REML = FALSE)
#'
#'     # Add Level-1 predictor
#'     m1 <- lmer(math ~ SES + (1 | schid), data = ECLS_demo, REML = FALSE)
#'
#'     # Random slope + cross-level interaction
#'     m2 <- lmer(math ~ SES * gender + (SES | schid),
#'                data = ECLS_demo, REML = FALSE)
#'
#'     result <- apa_multilevel(m0, m1, m2,
#'                              model_names = c("Null", "SES", "SES x Gender"))
#'     str(result$icc)
#'     str(result$r2)
#'   }
#' }
apa_multilevel <- function(...,
                           model_names = NULL,
                           conf_level  = 0.95,
                           digits      = 2,
                           output      = c("console", "word", "latex"),
                           file        = NULL,
                           table_title = "Multilevel Model Results") {

  output <- match.arg(output)
  models <- list(...)
  n_mod  <- length(models)

  if (n_mod == 0L) stop("Supply at least one lmer/glmer model.")

  # Validate all are lme4 models
  ok <- vapply(models, function(m) inherits(m, c("lmerMod", "glmerMod")), logical(1))
  if (!all(ok)) stop("All models must be lmerMod or glmerMod objects (from lme4).")

  if (is.null(model_names)) model_names <- paste0("Model ", seq_len(n_mod))
  if (length(model_names) != n_mod)
    stop("`model_names` must have the same length as the number of models supplied.")

  has_lmerTest <- requireNamespace("lmerTest", quietly = TRUE)
  has_MuMIn    <- requireNamespace("MuMIn",    quietly = TRUE)

  # -----------------------------------------------------------------------
  # 1. Fixed effects table (one per model, side by side in console output)
  # -----------------------------------------------------------------------
  fe_list <- lapply(seq_len(n_mod), function(i) {
    m  <- models[[i]]
    sm <- summary(m)
    co <- sm$coefficients
    term_names <- rownames(co)

    # t/z statistic column
    stat_col <- if ("t value" %in% colnames(co)) "t value" else "z value"
    stat_vals <- co[, stat_col]

    # p-values
    if (has_lmerTest && inherits(m, "lmerMod")) {
      # refit with lmerTest to get Satterthwaite p-values
      m2 <- tryCatch(
        lmerTest::as_lmerModLmerTest(m),
        error = function(e) NULL
      )
      if (!is.null(m2)) {
        sm2 <- summary(m2)
        pvals <- sm2$coefficients[term_names, "Pr(>|t|)"]
      } else {
        pvals <- 2 * (1 - stats::pnorm(abs(stat_vals)))
      }
    } else {
      pvals <- 2 * (1 - stats::pnorm(abs(stat_vals)))
    }

    # confidence intervals
    ci <- tryCatch(
      suppressMessages(stats::confint(m, level = conf_level, method = "Wald")),
      error = function(e) NULL
    )

    df_out <- data.frame(
      Term     = term_names,
      b        = sprintf(paste0("%.", digits, "f"), co[, "Estimate"]),
      SE       = sprintf(paste0("%.", digits, "f"), co[, "Std. Error"]),
      t        = sprintf(paste0("%.", digits, "f"), stat_vals),
      p        = .format_p(pvals),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    if (!is.null(ci)) {
      # confint for lmer includes random-effect rows; keep only fixed-effect rows
      ci_fe <- ci[rownames(ci) %in% term_names, , drop = FALSE]
      if (nrow(ci_fe) == nrow(df_out)) {
        df_out[["95% CI"]] <- .ci_string(ci_fe[, 1], ci_fe[, 2], digits = digits)
      }
    }
    df_out
  })
  names(fe_list) <- model_names

  # -----------------------------------------------------------------------
  # 2. Random effects
  # -----------------------------------------------------------------------
  re_list <- lapply(seq_len(n_mod), function(i) {
    m  <- models[[i]]
    vc <- as.data.frame(lme4::VarCorr(m))
    data.frame(
      Group   = vc$grp,
      Var     = vc$var1,
      Variance = sprintf(paste0("%.", digits, "f"), vc$vcov),
      SD       = sprintf(paste0("%.", digits, "f"), vc$sdcor),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  })
  names(re_list) <- model_names

  # -----------------------------------------------------------------------
  # 3. ICC
  # -----------------------------------------------------------------------
  icc_vec <- vapply(models, function(m) {
    vc <- as.data.frame(lme4::VarCorr(m))
    vb <- vc$vcov[vc$grp != "Residual"][1]
    vw <- vc$vcov[vc$grp == "Residual"]
    vw <- if (length(vw)) vw[1] else NA_real_
    if (is.na(vb) || is.na(vw)) return(NA_real_)
    vb / (vb + vw)
  }, numeric(1))
  names(icc_vec) <- model_names

  # -----------------------------------------------------------------------
  # 4. R-squared (marginal + conditional)
  # -----------------------------------------------------------------------
  r2_df <- if (has_MuMIn) {
    rows <- lapply(seq_len(n_mod), function(i) {
      r2 <- tryCatch(MuMIn::r.squaredGLMM(models[[i]]), error = function(e) NULL)
      if (is.null(r2)) return(data.frame(Model = model_names[i], R2m = NA, R2c = NA))
      data.frame(Model = model_names[i],
                 R2m   = sprintf("%.3f", r2[1, "R2m"]),
                 R2c   = sprintf("%.3f", r2[1, "R2c"]))
    })
    do.call(rbind, rows)
  } else {
    # Nakagawa-Schielzeth approximation for linear mixed models
    rows <- lapply(seq_len(n_mod), function(i) {
      m  <- models[[i]]
      vc <- as.data.frame(lme4::VarCorr(m))
      sigma2_e <- vc$vcov[vc$grp == "Residual"]
      sigma2_e <- if (length(sigma2_e)) sigma2_e[1] else NA_real_
      sigma2_u <- sum(vc$vcov[vc$grp != "Residual"], na.rm = TRUE)
      fe_vals  <- lme4::fixef(m)
      X        <- tryCatch(model.matrix(m), error = function(e) NULL)
      sigma2_f <- if (!is.null(X)) var(as.numeric(X %*% fe_vals)) else NA_real_
      sigma2_total <- sigma2_f + sigma2_u + sigma2_e
      r2m <- sigma2_f / sigma2_total
      r2c <- (sigma2_f + sigma2_u) / sigma2_total
      data.frame(Model = model_names[i],
                 R2m   = sprintf("%.3f", r2m),
                 R2c   = sprintf("%.3f", r2c))
    })
    do.call(rbind, rows)
  }

  # -----------------------------------------------------------------------
  # 5. Model comparison (if > 1 model)
  # -----------------------------------------------------------------------
  mc_df <- NULL
  if (n_mod > 1L) {
    lrt <- tryCatch(do.call(stats::anova, models), error = function(e) NULL)
    if (!is.null(lrt)) {
      lrt_df <- as.data.frame(lrt)
      mc_df <- data.frame(
        Model      = model_names,
        df         = lrt_df$Df,
        AIC        = sprintf("%.1f", lrt_df$AIC),
        BIC        = sprintf("%.1f", lrt_df$BIC),
        logLik     = sprintf("%.2f", lrt_df$logLik),
        `Chi-sq`   = c(NA, sprintf("%.2f", lrt_df$Chisq[-1])),
        `Chi-sq df`= c(NA, lrt_df$`Chi Df`[-1]),
        p          = c(NA, .format_p(lrt_df$`Pr(>Chisq)`[-1])),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }
  }

  # -----------------------------------------------------------------------
  # 6. Build summary table (fixed effects of LAST / focal model, with ICC/R2 appended)
  # -----------------------------------------------------------------------
  # For console output: show each model's fixed effects + random + ICC + R2
  p_note <- if (has_lmerTest) {
    "p-values use Satterthwaite degrees of freedom (lmerTest)."
  } else {
    "p-values use large-sample normal approximation (lmerTest not installed)."
  }
  r2_note <- if (has_MuMIn) "R2m/R2c via MuMIn::r.squaredGLMM()."
  else "R2m/R2c approximated via Nakagawa-Schielzeth (2013)."

  note <- .pad_note(
    "Multilevel model (lme4). ",
    "b = unstandardized fixed-effect coefficient; SE = Standard Error; ",
    "CI = Confidence Interval (Wald). ",
    p_note, " ",
    "ICC = intraclass correlation coefficient. ",
    r2_note, " ",
    "R2m = marginal R-squared (fixed effects only); ",
    "R2c = conditional R-squared (fixed + random effects)."
  )

  if (output == "console") {
    for (i in seq_len(n_mod)) {
      .print_console_table(
        paste0(table_title, ": ", model_names[i], " - Fixed Effects"),
        fe_list[[i]],
        footer_lines = NULL
      )
      .print_console_table(
        paste0(model_names[i], " - Random Effects"),
        re_list[[i]],
        footer_lines = NULL
      )
      message(sprintf("  ICC = %.3f | R2m = %s | R2c = %s",
                      icc_vec[i],
                      r2_df$R2m[i],
                      r2_df$R2c[i]))
    }
    if (!is.null(mc_df)) {
      .print_console_table("Model Comparison (Likelihood Ratio Tests)", mc_df,
                            footer_lines = note)
    } else {
      message("\n", note)
    }

  } else if (output == "word") {
    if (is.null(file)) stop("Provide `file` when output = 'word'.")
    for (i in seq_len(n_mod)) {
      .write_word_table(
        paste0(table_title, ": ", model_names[i], " - Fixed Effects"),
        fe_list[[i]], note, file
      )
      .write_word_table(
        paste0(model_names[i], " - Random Effects"),
        re_list[[i]], note, file
      )
    }
    .write_word_table("ICC and R-Squared Summary", r2_df, note, file)
    if (!is.null(mc_df)) .write_word_table("Model Comparison", mc_df, note, file)

  } else {
    for (i in seq_len(n_mod)) {
      message(.to_latex_table(
        paste0(table_title, ": ", model_names[i]),
        fe_list[[i]], note
      ))
    }
    message(.to_latex_table("ICC and R-Squared", r2_df, note))
    if (!is.null(mc_df)) message(.to_latex_table("Model Comparison", mc_df, note))
  }

  invisible(list(
    fixed_effects    = fe_list,
    random_effects   = re_list,
    icc              = icc_vec,
    r2               = r2_df,
    model_comparison = mc_df,
    note             = note
  ))
}
