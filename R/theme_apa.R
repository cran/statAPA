# R/theme_apa.R

#' Internal: apply APA 7e look to a flextable
#' @noRd
.apa_theme_7e <- function(ft,
                          header_thin = 0.7,
                          outer_thick = 1.5,
                          body_fontsize = 10,
                          header_fontsize = 10,
                          note = NULL) {
  stopifnot(inherits(ft, "flextable"))

  # build borders with officer (exported)
  bd_thin  <- officer::fp_border(width = header_thin,  color = "black")
  bd_thick <- officer::fp_border(width = outer_thick,  color = "black")
  bd_none  <- officer::fp_border(width = 0,            color = "transparent")

  # clear all borders first using exported API
  ft <- flextable::border_remove(ft)

  # top heavy rule on header
  ft <- flextable::hline_top(ft, border = bd_thick, part = "header")

  # thin rule under the last header row
  last_header_row <- flextable::nrow_part(ft, part = "header")
  if (!is.na(last_header_row) && last_header_row > 0) {
    ft <- flextable::hline(ft, i = last_header_row, border = bd_thin, part = "header")
  }

  # bottom heavy rule under body
  ft <- flextable::hline_bottom(ft, border = bd_thick, part = "body")

  # fonts & alignment
  ft <- flextable::fontsize(ft, part = "body",   size = body_fontsize)
  ft <- flextable::fontsize(ft, part = "header", size = header_fontsize)
  ft <- flextable::align(ft,   part = "header",  align = "center")
  ft <- flextable::align(ft,   part = "body",    align = "left")

  # italicize common stat symbols in header if present (ASCII-only names)
  stat_hdr <- intersect(c("M","SD","SE","t","F","p","b","beta","eta","eta2","CI","df"),
                        colnames(ft$body$dataset))
  if (length(stat_hdr)) {
    ft <- flextable::italic(ft, j = stat_hdr, italic = TRUE, part = "header")
  }

  # right-align numeric body columns
  num_cols <- vapply(ft$body$dataset, is.numeric, logical(1))
  if (any(num_cols)) {
    ft <- flextable::align(ft, j = which(num_cols), align = "right", part = "body")
  }

  # optional note
  if (!is.null(note) && nzchar(note)) {
    ft <- flextable::add_footer_lines(ft, values = note)
    ft <- flextable::hline_top(ft, part = "footer", border = bd_thin)
    ft <- flextable::align(ft,   part = "footer", align = "left")
    ft <- flextable::fontsize(ft, part = "footer", size = body_fontsize)
  }

  ft
}

#' Internal: add decked (spanner) header row
#' @noRd
.apa_add_decked_header <- function(ft, spanners) {
  stopifnot(inherits(ft, "flextable"))
  ft <- flextable::add_header_row(
    ft,
    values    = names(spanners),
    colwidths = unname(spanners),
    top       = TRUE
  )
  ft <- flextable::align(ft, part = "header", align = "center")
  ft
}

