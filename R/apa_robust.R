#' APA-Style Regression Table with Robust or Clustered Standard Errors
#'
#' Generates an APA-formatted regression table using
#' Heteroscedasticity-Consistent (HC) or cluster-robust standard errors via
#' \pkg{sandwich} and \pkg{lmtest}.
#'
#' @param model Fitted \code{lm} or \code{glm} object.
#' @param type Heteroscedasticity-Consistent (HC) estimator type, one of
#'   \code{"HC0"}, \code{"HC1"}, \code{"HC2"}, \code{"HC3"} (default),
#'   \code{"HC4"}, \code{"HC4m"}, \code{"HC5"}. Ignored if \code{cluster} is
#'   provided.
#' @param cluster Optional vector/factor (length = observations in the model)
#'   for one-way cluster-robust standard errors.
#' @param output Output target: \code{"console"}, \code{"word"}, or
#'   \code{"latex"}.
#' @param file Path for Word output if \code{output = "word"}.
#'
#' @return Invisibly returns a list with two elements:
#'   \describe{
#'     \item{\code{table}}{A \code{data.frame} of formatted fixed-effects
#'       results with columns \code{Predictor}, \code{b} (unstandardized
#'       coefficient), \code{SE} (standard error), \code{t} (t- or
#'       z-statistic), \code{p} (formatted p-value), and \code{95\% CI}
#'       (confidence interval string based on normal approximation).}
#'     \item{\code{vcov}}{The variance-covariance matrix used (either the
#'       Heteroscedasticity-Consistent (HC) or cluster-robust matrix from
#'       \pkg{sandwich}).}
#'   }
#'   The function is called primarily for its side effect of printing or
#'   writing the table.
#'
#' @examples
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' result <- apa_robust(fit)           # HC3 standard errors (default)
#' str(result$table)
#'
#' result_cl <- apa_robust(fit, cluster = mtcars$cyl)  # cluster-robust
#' str(result_cl$table)
#'
#' @export
#' @importFrom sandwich vcovHC vcovCL
#' @importFrom lmtest coeftest
apa_robust <- function(model,
                       type = c("HC3", "HC1", "HC0", "HC2", "HC4", "HC4m", "HC5"),
                       cluster = NULL,
                       output = c("console", "word", "latex"),
                       file = NULL) {
  type <- match.arg(type)
  output <- match.arg(output)

  mf <- try(stats::model.frame(model), silent = TRUE)
  if (inherits(mf, "try-error"))
    stop("Could not extract model frame from `model`.")

  # --- Choose robust variance-covariance estimator ---
  if (!is.null(cluster)) {
    if (length(cluster) != nrow(mf))
      stop("`cluster` length must match number of observations in the model frame.")
    V <- sandwich::vcovCL(model, cluster = cluster)
    vcov_label <- "cluster-robust"
  } else {
    V <- sandwich::vcovHC(model, type = type)
    vcov_label <- paste0(type, " robust")
  }

  ct <- lmtest::coeftest(model, vcov. = V)
  est <- as.numeric(ct[, 1])
  se  <- as.numeric(ct[, 2])
  stat<- as.numeric(ct[, 3])
  p   <- as.numeric(ct[, 4])
  labs <- rownames(ct)

  # --- Compute 95% CI ---
  z <- stats::qnorm(0.975)
  lo <- est - z * se
  hi <- est + z * se

  body <- data.frame(
    Predictor = labs,
    b   = sprintf("%.2f", est),
    SE  = sprintf("%.2f", se),
    t   = sprintf("%.2f", stat),   # for GLM, this is z
    p   = .format_p(p),
    `95% CI` = .ci_string(lo, hi, digits = 2),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  title <- sprintf("Linear Model (%s SEs)", vcov_label)
  note  <- .pad_note(
    "Unstandardized coefficients reported.",
    sprintf("Standard errors are %s via sandwich/lmtest; 95%% CIs use normal approximation.", vcov_label)
  )

  if (output == "console") {
    .print_console_table(title, body, footer_lines = c(note))
  } else if (output == "word") {
    if (is.null(file)) stop("Provide `file` when output='word'.")
    .write_word_table(title, body, note, file)
  } else {
    tex <- .to_latex_table(title, body, note)
    message(tex)
  }

  invisible(list(table = body, vcov = V))
}
