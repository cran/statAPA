# ---------- EXPORTERS ----------

#' @keywords internal
.print_console_table <- function(title, body_df, footer_lines = NULL) {
  cat(title, "\n\n", sep = "")
  print(body_df, row.names = FALSE)
  if (!is.null(footer_lines)) {
    cat("\n")
    for (ln in footer_lines) cat(ln, "\n")
  }
  invisible(TRUE)
}

#' @keywords internal
.write_word_table <- function(title, body_df, note, file) {
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, title, style = "heading 2")
  ft  <- flextable::flextable(body_df)
  ft  <- flextable::autofit(ft)
  doc <- flextable::body_add_flextable(doc, ft)
  doc <- officer::body_add_par(doc, value = "")
  doc <- officer::body_add_par(doc, value = note, style = "Normal")
  print(doc, target = file)
  invisible(TRUE)
}

#' @keywords internal
.to_latex_table <- function(title, body_df, note) {
  hdr <- paste0(
    "\\begin{table}\n\\caption{", title, "}\n\\begin{tabular}{",
    paste(rep("l", ncol(body_df)), collapse = ""), "}\n\\hline\n",
    paste(names(body_df), collapse = " & "), " \\\\\n\\hline\n"
  )
  rows <- apply(body_df, 1, function(r) paste(r, collapse = " & "))
  bdy  <- paste0(paste0(rows, " \\\\"), collapse = "\n")
  ftr  <- paste0(
    "\n\\hline\n\\end{tabular}\n\\begin{flushleft}\\textit{", note,
    "}\\end{flushleft}\n\\end{table}\n"
  )
  paste0(hdr, bdy, ftr)
}

