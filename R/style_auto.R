# R/style_auto.R

#' Internal: try to infer decked groups from column names like Female_M, Male_SD
#' Returns named vector of colwidths (for .apa_add_decked_header) or NULL
#' @noRd
.guess_decked_spanners <- function(df, first_col = "Variable") {
  cn <- colnames(df)
  if (!(first_col %in% cn)) return(NULL)
  rest <- setdiff(cn, first_col)

  # pattern: <group>_<stat>
  m <- regexec("^(.+?)_([A-Za-z]+)$", rest)
  hit <- regmatches(rest, m)
  hit <- hit[lengths(hit) == 3]
  if (!length(hit)) return(NULL)

  groups <- vapply(hit, function(x) x[2], character(1))
  tab <- table(groups)
  if (length(tab) < 2 || any(tab < 2)) return(NULL)

  group_order <- vapply(rest, function(nm) sub("^(.+?)_.*$", "\\1", nm), "")
  w <- rle(group_order)

  cols <- integer()
  labs <- character()
  i <- 1L
  while (i <= length(rest)) {
    g <- group_order[i]
    run <- w$lengths[which(cumsum(w$lengths) >= i)[1]]
    take <- run
    if (!(g %in% names(tab))) {
      take <- 1L
      labs <- c(labs, rest[i])
      cols <- c(cols, 1L)
    } else {
      labs <- c(labs, g)
      cols <- c(cols, take)
    }
    i <- i + take
  }

  names(cols) <- c(first_col, labs)
  cols <- c(1L, cols)  # ensure first col included
  cols
}

#' Internal: one-stop "APA style" with optional auto decked heads
#' @noRd
.apa_style_auto <- function(ft, note = NULL, prefer_decked = TRUE, first_col = NULL) {
  stopifnot(inherits(ft, "flextable"))
  ds <- ft$body$dataset
  if (is.null(first_col)) first_col <- colnames(ds)[1]

  style <- .get_apa_style()  # "auto","decked","plain","none"

  spanners <- NULL
  if (prefer_decked && style %in% c("auto", "decked")) {
    spanners <- .guess_decked_spanners(ds, first_col = first_col)
  }
  if (!is.null(spanners)) {
    ft <- .apa_add_decked_header(ft, spanners)
  }

  if (is.null(note) && .get_apa_note_default()) {
    note <- "Note. APA 7e formatted table."
  }

  ft <- .apa_theme_7e(ft, note = note)

  if (style == "none") {
    ft <- flextable::border_remove(ft)  # exported, safe
    # optional: explicitly set zero-width border to be thorough
    ft <- flextable::hline_top(ft, border = officer::fp_border(width = 0, color = "transparent"), part = "header")
    ft <- flextable::hline_bottom(ft, border = officer::fp_border(width = 0, color = "transparent"), part = "body")
  }

  ft
}

