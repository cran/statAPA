#' @importFrom stats residuals df.residual
#' @importFrom stats confint formula model.frame model.matrix pnorm setNames qnorm terms var
#' @importFrom lme4 VarCorr
#' @importFrom car Anova
#' @importFrom emmeans emmeans contrast
#' @importFrom officer read_docx body_add_par
#' @importFrom flextable flextable autofit body_add_flextable
NULL

# ---------- EXTRACTORS ----------

#' @keywords internal
.extract_fixed_effects <- function(model, conf_level = 0.95) {
  sm <- summary(model)

  if (inherits(model, "lm") || inherits(model, "glm")) {
    coefs <- sm$coefficients
    ci    <- tryCatch(stats::confint(model, level = conf_level), error = function(e) NULL)
    df <- data.frame(
      term     = rownames(coefs),
      estimate = coefs[, 1],
      se       = coefs[, 2],
      stat     = coefs[, 3],
      p        = coefs[, 4],
      stringsAsFactors = FALSE
    )
    if (!is.null(ci)) {
      df$ci_low  <- ci[df$term, 1]
      df$ci_high <- ci[df$term, 2]
    } else {
      df$ci_low <- df$ci_high <- NA_real_
    }
    return(df)
  }

  if (inherits(model, "lmerMod") || inherits(model, "glmerMod")) {
    coefs <- sm$coefficients
    # choose t or z column name if available
    stat_col <- if (!is.null(coefs[, "t value"])) "t value" else "z value"
    # p-values: use column if present, else Wald approx
    pval <- tryCatch(coefs[, "Pr(>|t|)"],
                     error = function(e) {
                       2 * (1 - stats::pnorm(abs(coefs[, stat_col])))
                     })
    ci <- tryCatch(suppressMessages(confint(model, level = conf_level)),
                   error = function(e) NULL)

    rn <- rownames(coefs)
    df <- data.frame(
      term     = rn,
      estimate = coefs[, "Estimate"],
      se       = coefs[, "Std. Error"],
      stat     = coefs[, stat_col],
      p        = pval,
      stringsAsFactors = FALSE
    )
    if (!is.null(ci)) {
      df$ci_low  <- ci[rn, 1]
      df$ci_high <- ci[rn, 2]
    } else {
      df$ci_low <- df$ci_high <- NA_real_
    }
    return(df)
  }

  stop("Unsupported model class.")
}

#' @keywords internal
.extract_random_effects <- function(model) {
  if (!(inherits(model, "lmerMod") || inherits(model, "glmerMod"))) return(NULL)
  vc <- as.data.frame(lme4::VarCorr(model))
  var_between <- vc$vcov[vc$grp != "Residual"][1]
  var_within  <- vc$vcov[vc$grp == "Residual"][1]
  ICC <- var_between / (var_between + var_within)
  list(var_between = var_between, var_within = var_within, ICC = ICC)
}

#' @keywords internal
.summarize_sample_sizes <- function(model, cluster_id = NULL) {
  mf <- stats::model.frame(model)
  n1 <- nrow(mf)
  if (is.null(cluster_id)) return(list(N_level1 = n1, N_level2 = NA_integer_))
  list(N_level1 = n1, N_level2 = length(unique(cluster_id)))
}

