# R/helpers_flextable.R

#' Convert an statAPA result into a flextable
#'
#' Converts the list/data-frame objects returned by functions such as
#' `apa_table()`, `apa_descriptives()`, `apa_anova()`, and `apa_posthoc()`
#' into an APA-styled flextable ready for inclusion in Word/PowerPoint.
#'
#' @param x Output from an `statAPA` function (list or data.frame).
#' @param note Optional character string printed as the table note.
#' @param digits Numeric digits for rounding numeric columns (default 2).
#' @return A \code{flextable} object styled according to APA 7e.
#' @examples
#' \donttest{
#'   res <- apa_table(lm(mpg ~ wt + cyl, data = mtcars))
#'   ft  <- apa_to_flextable(res)
#'   doc <- officer::read_docx()
#'   doc <- flextable::body_add_flextable(doc, ft)
#'   print(doc, target = tempfile(fileext = ".docx"))
#' }
#' @export
apa_to_flextable <- function(x, note = NULL, digits = 2) {

  # ---- 1) Pick the primary data.frame ---------------------------------
  pick_df <- function(obj) {
    if (is.data.frame(obj)) return(obj)
    if (is.list(obj)) {
      for (nm in c("table", "descriptives_df", "fixed_effects", "pairs", "anova")) {
        if (!is.null(obj[[nm]]) && is.data.frame(obj[[nm]])) return(obj[[nm]])
      }
    }
    stop("apa_to_flextable(): no recognizable data.frame found in object.")
  }

  # ---- 2) Formatters ---------------------------------------------------
  fmt_p <- function(p) {
    suppressWarnings({
      pnum <- as.numeric(p)
      out <- ifelse(is.na(pnum), "", ifelse(pnum < .001, "< .001", sprintf("%.3f", pnum)))
    })
    out
  }
  fmt_num <- function(v, d = digits) {
    if (!is.numeric(v)) return(v)
    # Print integers cleanly; others rounded to d decimals
    if (all(is.na(v) | v == round(v))) return(format(round(v)))
    format(round(v, d), nsmall = d, trim = TRUE)
  }

  df <- pick_df(x)

  # ---- 3) Harmonize common column names --------------------------------
  # regression / lmm
  if (all(c("estimate","se") %in% names(df))) {
    if (all(c("ci_low","ci_high") %in% names(df))) {
      df[["95% CI"]] <- sprintf("[%s, %s]",
                                fmt_num(df$ci_low, 2),
                                fmt_num(df$ci_high, 2))
    }
    nm_map <- c(term = "Predictor",
                estimate = "b",
                se = "SE",
                stat = "t",
                p = "p",
                `95% CI` = "95% CI")
    for (n in names(nm_map)) if (n %in% names(df)) names(df)[names(df) == n] <- nm_map[[n]]
    if (!("t" %in% names(df)) && "stat" %in% names(df)) names(df)[names(df) == "stat"] <- "t"
    if (!("p" %in% names(df))) {
      for (alt in c("p.value", "Pr(>F)")) if (alt %in% names(df)) names(df)[names(df) == alt] <- "p"
    }
  }
  # anova / posthoc
  if ("F value" %in% names(df)) names(df)[names(df) == "F value"] <- "F"
  if ("t.ratio" %in% names(df)) names(df)[names(df) == "t.ratio"] <- "t"
  if ("Pr(>F)" %in% names(df))   names(df)[names(df) == "Pr(>F)"] <- "p"

  # ---- 4) Format p and numeric columns --------------------------------
  if ("p" %in% names(df)) df[["p"]] <- fmt_p(df[["p"]])
  num_cols <- vapply(df, is.numeric, logical(1))
  if (any(num_cols)) df[num_cols] <- lapply(df[num_cols], fmt_num, d = digits)

  # ---- 5) Build flextable & apply APA borders (NO theme_apa() call) ---
  ft <- flextable::flextable(df)

  bd_thin  <- officer::fp_border(width = 0.7, color = "black")
  bd_thick <- officer::fp_border(width = 1.5, color = "black")

  # Clear borders then set APA lines
  ft <- flextable::border_remove(ft)
  ft <- flextable::hline_top(ft, part = "header", border = bd_thick)
  # a thin rule under the last header row
  ft <- flextable::hline(ft, i = 1, part = "header", border = bd_thin)
  # thick rule at bottom of the body
  ft <- flextable::hline_bottom(ft, part = "body", border = bd_thick)

  # Header centered; numeric columns right-aligned
  ft <- flextable::align(ft, part = "header", align = "center")
  if (any(num_cols)) {
    jnum <- which(num_cols)
    ft <- flextable::align(ft, j = jnum, align = "right", part = "body")
  }

  # Optional note in footer
  if (!is.null(note) && nzchar(note)) {
    ft <- flextable::add_footer_lines(ft, values = note)
    ft <- flextable::hline_top(ft, part = "footer", border = bd_thin)
    ft <- flextable::align(ft, part = "footer", align = "left")
  }

  ft
}
