# R/options.R

#' Set global defaults for statAPA table styling
#'
#' Controls the default visual style applied to flextable output produced by
#' \code{apa_to_flextable()} and related functions throughout the session.
#'
#' @param style Character, one of \code{"auto"}, \code{"decked"},
#'   \code{"plain"}, or \code{"none"}.  \code{"auto"} (default) detects
#'   whether column names follow a \code{<group>_<stat>} pattern and adds a
#'   spanner header automatically.  \code{"decked"} forces spanner headers.
#'   \code{"plain"} suppresses spanners.  \code{"none"} removes all borders.
#' @param note_default Logical; if \code{TRUE} (default) a generic APA note
#'   is appended when the calling function has not supplied one.
#'
#' @return Invisibly returns the previous option values (a named list), making
#'   the function suitable for use with \code{on.exit()} to restore settings.
#'   Called primarily for its side effect of setting \code{options()}.
#' @export
#' @examples
#' old <- set_apa_style(style = "plain", note_default = FALSE)
#' # restore when done
#' options(old)
set_apa_style <- function(style = c("auto", "decked", "plain", "none"),
                          note_default = TRUE) {
  style <- match.arg(style)
  old <- options(
    statAPA.style        = style,
    statAPA.note_default = isTRUE(note_default)
  )
  invisible(old)
}

#' @keywords internal
.get_apa_style <- function() {
  getOption("statAPA.style", "auto")
}

#' @keywords internal
.get_apa_note_default <- function() {
  isTRUE(getOption("statAPA.note_default", TRUE))
}
