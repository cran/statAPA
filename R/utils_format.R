# ---------- FORMAT HELPERS ----------

#' @keywords internal
.format_p <- function(p) {
  out <- ifelse(
    is.na(p), NA_character_,
    ifelse(p < .001, "< .001",
           ifelse(p >= .999, ">.999",
                  sprintf(".%03d", as.integer(round(p, 3) * 1000))))
  )
  out
}

#' @keywords internal
.round_n <- function(x, digits = 2) {
  if (is.numeric(x)) round(x, digits) else x
}

#' @keywords internal
.ci_string <- function(ll, ul, digits = 2) {
  sprintf("[%.2f, %.2f]", round(ll, digits), round(ul, digits))
}

#' @keywords internal
.default_title <- function(model, multilevel = FALSE) {
  y <- tryCatch(all.vars(stats::formula(model))[1], error = function(e) "Outcome")
  if (isTRUE(multilevel)) paste0("Multilevel Model Predicting ", y)
  else paste0("Linear Model Predicting ", y)
}

#' @keywords internal
.pad_note <- function(...) paste0("Note. ", paste(..., collapse = " "))
