# R/apa_anova.R

#' APA 7-style ANOVA / ANCOVA table (Type II/III) with effect sizes
#'
#' @param model An \code{lm}/\code{aov} object or a formula with \code{data}.
#' @param data Optional data if you pass a formula.
#' @param type "II" or "III" (default "II").
#' @param es Effect size to report: "eta2", "partial_eta2", or "omega2".
#' @param output "console", "word", or "latex".
#' @param file Path for Word output (when \code{output = "word"}).
#' @param table_title Optional caption title (default "ANOVA Results").
#'
#' @return Invisibly returns a list with two components:
#'   \describe{
#'     \item{\code{anova}}{The full ANOVA table as returned by
#'       \code{car::Anova()}, including all rows.}
#'     \item{\code{table}}{A \code{data.frame} formatted for APA output, with
#'       columns \code{Source}, \code{SS} (Sum of Squares), \code{df} (degrees
#'       of freedom), \code{MS} (Mean Square), \code{F} (F-statistic),
#'       \code{p} (formatted p-value), and the chosen effect-size column
#'       (\code{eta2}, \code{partial_eta2}, or \code{omega2}).}
#'   }
#'   When \code{output = "latex"}, the list also contains a \code{latex}
#'   element with the LaTeX table string. The function is called primarily for
#'   its side effect of printing or writing the table.
#' @export
#'
#' @importFrom stats aov lm pf
#' @importFrom utils capture.output
#' @examples
#' fit <- lm(mpg ~ factor(cyl) + wt, data = mtcars)
#' result <- apa_anova(fit)
#' str(result$table)
apa_anova <- function(model, data = NULL,
                      type = c("II", "III"),
                      es   = c("eta2", "partial_eta2", "omega2"),
                      output = c("console","word","latex"),
                      file = NULL,
                      table_title = "ANOVA Results") {
  type   <- match.arg(type)
  es     <- match.arg(es)
  output <- match.arg(output)

  # Allow a formula + data
  if (inherits(model, "formula")) {
    model <- stats::lm(model, data = data)
  }

  # Type II / III using car::Anova
  if (!requireNamespace("car", quietly = TRUE)) {
    stop("Package 'car' is required for Type II/III ANOVA. Please install.packages('car').")
  }
  aobj <- car::Anova(model, type = switch(type, II = 2, III = 3))

  # Extract ANOVA table into a data.frame
  A <- as.data.frame(aobj)
  A$Term <- rownames(A)

  # Get residual SS/df from the base anova if available; otherwise compute
  a_lm <- tryCatch(as.data.frame(stats::anova(model)), error = function(e) NULL)

  # Keep only effect rows (exclude residuals)
  eff_rows <- subset(A, !grepl("Residuals", Term, ignore.case = TRUE))
  # Normalize column names (car versions differ slightly)
  names(eff_rows)[names(eff_rows) %in% c("Sum Sq","Df","F value","Pr(>F)")] <-
    c("SS","df","F","p")

  # Residuals
  if (!is.null(a_lm) && "Residuals" %in% rownames(a_lm)) {
    ss_res <- a_lm["Residuals","Sum Sq"]
    df_res <- a_lm["Residuals","Df"]
  } else {
    ss_res <- sum(residuals(model)^2)
    df_res <- df.residual(model)
  }
  eff_rows$MS <- eff_rows$SS / eff_rows$df

  # Effect sizes
  # eta^2         = SS_effect / SS_total
  # partial eta^2 = SS_effect / (SS_effect + SS_residual)
  # omega^2       ~ (SS_effect - df_effect * MS_residual) / (SS_total + MS_residual)
  ss_total <- ss_res + sum(eff_rows$SS, na.rm = TRUE)
  ms_res   <- ss_res / df_res

  eta2         <- eff_rows$SS / ss_total
  partial_eta2 <- eff_rows$SS / (eff_rows$SS + ss_res)
  omega2       <- pmax(0, (eff_rows$SS - eff_rows$df * ms_res) / (ss_total + ms_res))

  es_vec  <- switch(es, eta2 = eta2, partial_eta2 = partial_eta2, omega2 = omega2)
  es_name <- switch(es, eta2 = "eta2", partial_eta2 = "partial_eta2", omega2 = "omega2")

  # Build the table body (create ES column afterward to avoid tidy-eval deps)
  body <- data.frame(
    Source = eff_rows$Term,
    SS     = sprintf("%.2f", eff_rows$SS),
    df     = eff_rows$df,
    MS     = sprintf("%.2f", eff_rows$MS),
    F      = sprintf("%.2f", eff_rows$F),
    p      = .format_p(eff_rows$p),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  body[[es_name]] <- sprintf("%.3f", es_vec)

  # Add residuals row
  res_row <- data.frame(
    Source = "Residuals",
    SS     = sprintf("%.2f", ss_res),
    df     = df_res,
    MS     = sprintf("%.2f", ms_res),
    F      = NA, p = NA,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  # ensure ES column exists in residuals row
  res_row[[es_name]] <- NA
  # column order consistent
  body <- rbind(body, res_row)[c("Source","SS","df","MS","F","p", es_name)]

  # Note
  note <- paste0(
    "SS = Sum of Squares; MS = Mean Square; ",
    es_name, " = ",
    switch(es,
           eta2 = "eta squared",
           partial_eta2 = "partial eta squared",
           omega2 = "omega squared"
    ),
    ". Type ", type, " sums of squares."
  )

  # Output
  if (output == "console") {
    .print_console_table(table_title, body, footer_lines = note)
    return(invisible(list(anova = A, table = body)))
  }

  if (output == "word") {
    if (is.null(file)) stop("Provide `file` when output = 'word'.")
    .write_word_table(table_title, body, note, file)
    return(invisible(list(anova = A, table = body)))
  }

  # latex
  tex <- .to_latex_table(table_title, body, note)
  message(tex)
  invisible(list(anova = A, table = body, latex = tex))
}
