# R/apa_plots.R

#' APA-style ggplot2 theme
#'
#' A clean, minimal theme suitable for American Psychological Association
#' (APA) style figures: no panel gridlines, bold axis titles, and a centered
#' bold plot title.
#'
#' @param base_size Base font size in points (default 12).
#'
#' @return A \code{theme} object from \pkg{ggplot2} that can be added to any
#'   ggplot with \code{+ theme_apa()}. Applies no panel gridlines, bold axis
#'   titles, black axis text, and a centered bold plot title consistent with
#'   American Psychological Association (APA) figure guidelines.
#'
#' @export
#' @importFrom ggplot2 theme_minimal theme element_text element_blank
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) +
#'   geom_point() +
#'   theme_apa()
theme_apa <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid     = ggplot2::element_blank(),
      axis.title     = ggplot2::element_text(face = "bold"),
      axis.text      = ggplot2::element_text(color = "black"),
      plot.title     = ggplot2::element_text(face = "bold", hjust = 0.5),
      legend.position = "right"
    )
}

# ---- Internal helper ----

#' @keywords internal
#' @importFrom stats sd qnorm na.omit
.mean_cl_normal <- function(y, level = 0.95) {
  y  <- stats::na.omit(y)
  n  <- length(y)
  m  <- mean(y)
  se <- stats::sd(y) / max(1, sqrt(n))
  z  <- stats::qnorm(1 - (1 - level) / 2)
  data.frame(y = m, ymin = m - z * se, ymax = m + z * se)
}

# ---- save_apa ----

#' Save a ggplot figure with APA-friendly defaults
#'
#' A thin wrapper around \code{ggplot2::ggsave()} that applies dimensions and
#' resolution appropriate for American Psychological Association (APA) journal
#' submissions (6.5 in wide, 4.5 in tall, 300 dpi, white background).
#'
#' @param filename Path to the output file. The file extension determines the
#'   format (e.g., \code{".png"}, \code{".pdf"}, \code{".tiff"}).
#' @param plot A \code{ggplot} object to save.
#' @param width Width in inches (default 6.5).
#' @param height Height in inches (default 4.5).
#' @param dpi Resolution in dots per inch (default 300).
#'
#' @return No return value; called for its side effect of writing the plot to
#'   disk via \code{ggplot2::ggsave()}.
#' @param data A data frame (\code{apa_plot_descriptives} only).
#' @param y Character: name of the numeric outcome variable (\code{apa_plot_descriptives} only).
#' @param group Character: name of the grouping factor (\code{apa_plot_descriptives} only).
#' @param show_points Logical; overlay jittered points, default \code{FALSE} (\code{apa_plot_descriptives} only).
#' @export
#' @importFrom ggplot2 ggsave
#' @examples
#' library(ggplot2)
#' p   <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
#' tmp <- tempfile(fileext = ".png")
#' save_apa(tmp, p)
#' file.remove(tmp)
save_apa <- function(filename, plot, width = 6.5, height = 4.5, dpi = 300) {
  ggplot2::ggsave(filename, plot,
                  width = width, height = height, dpi = dpi, bg = "white")
}

# ---- apa_plot_descriptives ----

#' @rdname save_apa
#' @export
#' @importFrom ggplot2 ggplot aes geom_point stat_summary labs position_jitter
#' @importFrom rlang .data
apa_plot_descriptives <- function(data, y, group, show_points = FALSE) {
  stopifnot(is.character(y),     length(y)     == 1L,
            is.character(group), length(group) == 1L)
  
  df <- data
  if (!is.factor(df[[group]])) df[[group]] <- factor(df[[group]])
  
  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data[[group]], y = .data[[y]]))
  
  if (isTRUE(show_points)) {
    p <- p + ggplot2::geom_point(
      position = ggplot2::position_jitter(width = 0.15, height = 0),
      alpha = 0.25, size = 1
    )
  }
  
  p +
    ggplot2::stat_summary(
      fun.data = function(x) .mean_cl_normal(x, level = 0.95),
      geom = "errorbar", width = 0.15
    ) +
    ggplot2::stat_summary(fun = mean, geom = "point", size = 3) +
    ggplot2::labs(x = NULL, y = y,
                  title = paste("Mean", y, "by", group)) +
    theme_apa()
}

# ---- apa_plot_regression ----

#' APA-style regression plot with confidence interval ribbon
#'
#' For \code{lm} or \code{glm} models: draws a fitted line with a shaded
#' 95\% confidence interval ribbon along a focal continuous predictor. If
#' \pkg{ggeffects} is available and \code{by} is supplied, plots separate
#' interaction lines with ribbons by group.
#'
#' @param model Fitted \code{lm} or \code{glm} object.
#' @param focal Character scalar: the focal continuous predictor to place on
#'   the x-axis (must appear in \code{model.frame(model)}).
#' @param by Optional character scalar: name of a factor for separate lines
#'   (requires \pkg{ggeffects}).
#' @param conf_level Confidence level for the interval ribbon (default 0.95).
#'
#' @return A \code{ggplot} object showing the fitted line and confidence
#'   interval ribbon for the focal predictor, with \code{theme_apa()} applied.
#' @export
#' @importFrom ggplot2 ggplot aes geom_ribbon geom_line labs
#' @importFrom stats qnorm predict model.frame
#' @importFrom rlang .data
#' @examples
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' apa_plot_regression(fit, focal = "wt")
apa_plot_regression <- function(model, focal, by = NULL, conf_level = 0.95) {
  if (!inherits(model, c("lm", "glm")))
    stop("Provide an 'lm' or 'glm' object.")
  stopifnot(is.character(focal), length(focal) == 1L)
  
  has_gge <- requireNamespace("ggeffects", quietly = TRUE)
  
  if (!is.null(by) && isTRUE(has_gge)) {
    eff <- ggeffects::ggeffect(model,
                               terms    = paste(focal, by, sep = "*"),
                               ci.lvl   = conf_level)
    df <- as.data.frame(eff)
    return(
      ggplot2::ggplot(df, ggplot2::aes(x      = .data$x,
                                       y      = .data$predicted,
                                       color  = .data$group,
                                       fill   = .data$group)) +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$conf.low,
                                          ymax = .data$conf.high),
                             alpha = 0.15, color = NA) +
        ggplot2::geom_line(linewidth = 1) +
        ggplot2::labs(x = focal, y = "Predicted",
                      color = by, fill = by,
                      title = paste("Predicted outcome by", focal, "and", by)) +
        theme_apa()
    )
  }
  
  mf   <- stats::model.frame(model)
  if (!focal %in% names(mf))
    stop("The focal predictor '", focal, "' was not found in model.frame(model).")
  
  xcol <- mf[[focal]]
  if (is.matrix(xcol)) {
    if (ncol(xcol) != 1L)
      stop("apa_plot_regression() supports only 1-column matrix predictors.")
    xnum <- as.numeric(xcol)
    xseq <- seq(min(xnum, na.rm = TRUE), max(xnum, na.rm = TRUE), length.out = 100)
    newd <- mf[rep(1L, 100), , drop = FALSE]
    newmat <- matrix(xseq, ncol = 1)
    colnames(newmat) <- colnames(xcol)
    newd[[focal]] <- newmat
  } else {
    xseq <- seq(min(xcol, na.rm = TRUE), max(xcol, na.rm = TRUE), length.out = 100)
    newd <- mf[rep(1L, 100), , drop = FALSE]
    newd[[focal]] <- xseq
  }
  
  pr <- stats::predict(model, newdata = newd, se.fit = TRUE)
  z  <- stats::qnorm(1 - (1 - conf_level) / 2)
  df <- data.frame(
    x   = xseq,
    fit = as.numeric(pr$fit),
    lo  = as.numeric(pr$fit - z * pr$se.fit),
    hi  = as.numeric(pr$fit + z * pr$se.fit)
  )
  
  ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$fit)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$lo, ymax = .data$hi),
                         alpha = 0.15) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::labs(x = focal, y = "Predicted",
                  title = paste("Predicted outcome by", focal)) +
    theme_apa()
}

# ---- apa_plot_anova ----

#' APA-style estimated marginal means plot (ANOVA / ANCOVA)
#'
#' Plots estimated marginal means with 95\% confidence intervals for a
#' specified factor in an Analysis of Variance (ANOVA) or Analysis of
#' Covariance (ANCOVA) model, using \pkg{emmeans}.
#'
#' @param model Fitted \code{lm}, \code{aov}, or mixed model object that
#'   includes the factor \code{by}.
#' @param by Character scalar: factor name for which to estimate and plot
#'   marginal means.
#' @param conf_level Confidence level for the intervals (default 0.95).
#'
#' @return A \code{ggplot} object showing point estimates and error bars
#'   (95\% confidence intervals) for each level of \code{by}, with
#'   \code{theme_apa()} applied.
#' @export
#' @importFrom ggplot2 ggplot aes geom_point geom_errorbar labs
#' @importFrom emmeans emmeans
#' @importFrom rlang .data
#' @examples
#' fit <- aov(mpg ~ factor(cyl), data = mtcars)
#' apa_plot_anova(fit, by = "cyl")
apa_plot_anova <- function(model, by, conf_level = 0.95) {
  if (!requireNamespace("emmeans", quietly = TRUE))
    stop("Package 'emmeans' is required. Please install it.")
  stopifnot(is.character(by), length(by) == 1L)
  
  emm <- emmeans::emmeans(model, specs = by)
  s   <- as.data.frame(summary(emm, infer = TRUE, level = conf_level))
  if (!is.factor(s[[by]])) s[[by]] <- factor(s[[by]])
  
  ggplot2::ggplot(s, ggplot2::aes(x = .data[[by]], y = .data$emmean)) +
    ggplot2::geom_point(size = 3) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = .data$lower.CL, ymax = .data$upper.CL),
      width = 0.15
    ) +
    ggplot2::labs(x = NULL, y = "Estimated marginal mean",
                  title = paste("Estimated marginal means by", by)) +
    theme_apa()
}

# ---- apa_plot_residuals ----

#' APA-style residual diagnostic plots
#'
#' Produces either a Residuals vs Fitted plot or a Normal Q-Q plot for a
#' fitted model, styled with \code{theme_apa()}.
#'
#' @param model Fitted \code{lm}, \code{glm}, or \code{lmerMod} object.
#' @param type One of \code{"rvf"} (Residuals vs Fitted; default) or
#'   \code{"qq"} (Normal Q-Q plot).
#'
#' @return A \code{ggplot} object. For \code{type = "rvf"}: residuals on the
#'   y-axis versus fitted values on the x-axis. For \code{type = "qq"}:
#'   standardized residuals plotted against theoretical normal quantiles with
#'   a 45-degree reference line.
#' @export
#' @importFrom ggplot2 ggplot aes geom_point geom_abline labs
#' @importFrom stats resid fitted rstandard qnorm qqnorm
#' @importFrom rlang .data
#' @examples
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' apa_plot_residuals(fit, type = "rvf")
#' apa_plot_residuals(fit, type = "qq")
apa_plot_residuals <- function(model, type = c("rvf", "qq")) {
  type <- match.arg(type)
  r    <- stats::resid(model)
  f    <- tryCatch(stats::fitted(model), error = function(...) NULL)
  
  if (type == "rvf") {
    if (is.null(f)) stop("Fitted values not available for this model.")
    df <- data.frame(fitted = f, resid = r)
    return(
      ggplot2::ggplot(df, ggplot2::aes(x = .data$fitted, y = .data$resid)) +
        ggplot2::geom_point(alpha = 0.5, size = 1) +
        ggplot2::labs(x = "Fitted values", y = "Residuals",
                      title = "Residuals vs Fitted") +
        theme_apa()
    )
  }
  
  rs <- tryCatch(stats::rstandard(model), error = function(...) r)
  o  <- stats::qqnorm(rs, plot.it = FALSE)
  qq <- data.frame(theoretical = o$x, sample = o$y)
  
  ggplot2::ggplot(qq, ggplot2::aes(x = .data$theoretical, y = .data$sample)) +
    ggplot2::geom_point(alpha = 0.6, size = 1) +
    ggplot2::geom_abline(slope = 1, intercept = 0) +
    ggplot2::labs(x = "Theoretical Quantiles", y = "Sample Quantiles",
                  title = "Normal Q-Q") +
    theme_apa()
}
