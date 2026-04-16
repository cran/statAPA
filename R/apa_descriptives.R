#' APA 7-style descriptive statistics table
#'
#' @param data Data frame.
#' @param vars Character vector of variable names to summarize.
#' @param group Optional single grouping variable name in \code{data}.
#' @param digits Decimals for means/SDs.
#' @param output "console", "word", or "latex".
#' @param file Path for Word output (when output = "word").
#' @param table_title Optional caption; defaults to "Descriptive Statistics"
#'   or "Descriptive Statistics by group".
#'
#' @return Invisibly returns a list with two elements:
#'   \describe{
#'     \item{\code{descriptives_df}}{A \code{data.frame} with one row per
#'       variable. Without grouping, columns are \code{Variable}, \code{M}
#'       (mean), \code{SD} (standard deviation), and \code{N} (number of
#'       non-missing observations). With grouping, there is one \code{M (SD)}
#'       column per group level plus a \code{Total: M (SD)} column and
#'       \code{N}.}
#'     \item{\code{note}}{A character string with the APA-style table note.}
#'   }
#'   When \code{output = "latex"}, the list additionally contains a
#'   \code{latex} element with the LaTeX table string. The function is called
#'   primarily for its side effect of printing or writing the table.
#' @export
#' @examples
#' result <- apa_descriptives(mtcars, vars = c("mpg", "wt", "hp"))
#' str(result$descriptives_df)
#'
#' result_grp <- apa_descriptives(mtcars, vars = c("mpg", "wt"),
#'                                group = "cyl")
#' str(result_grp$descriptives_df)
apa_descriptives <- function(data, vars, group = NULL,
                             digits = 2,
                             output = c("console","word","latex"),
                             file = NULL,
                             table_title = NULL) {
  output <- match.arg(output)
  stopifnot(all(vars %in% names(data)))
  if (!is.null(group)) stopifnot(group %in% names(data))

  df <- data[, c(vars, group), drop = FALSE]

  if (is.null(group)) {
    out <- lapply(vars, function(v) {
      x <- df[[v]]
      x <- x[!is.na(x)]
      c(Variable = v,
        M = sprintf(paste0("%.", digits, "f"), mean(x)),
        SD = sprintf(paste0("%.", digits, "f"), stats::sd(x)),
        N = length(x))
    })
    tab <- as.data.frame(do.call(rbind, out), stringsAsFactors = FALSE)
  } else {
    g <- df[[group]]
    lvls <- unique(as.character(g[!is.na(g)]))
    pieces <- lapply(vars, function(v) {
      x <- df[[v]]
      bym <- tapply(x, g, mean, na.rm = TRUE)
      bys <- tapply(x, g, stats::sd, na.rm = TRUE)
      total <- c(M = mean(x, na.rm = TRUE), SD = stats::sd(x, na.rm = TRUE))
      row <- c(Variable = v,
               stats::setNames(
                 paste0(sprintf(paste0("%.", digits, "f"), bym), " (",
                        sprintf(paste0("%.", digits, "f"), bys), ")"),
                 paste0(lvls, ": M (SD)")
               ),
               `Total: M (SD)` = paste0(sprintf(paste0("%.", digits, "f"), total["M"]),
                                        " (", sprintf(paste0("%.", digits, "f"), total["SD"]), ")"),
               N = sum(!is.na(x)))
      row[c("Variable", paste0(lvls, ": M (SD)"), "Total: M (SD)", "N")]
    })
    tab <- as.data.frame(do.call(rbind, pieces), stringsAsFactors = FALSE)
  }

  if (is.null(table_title)) {
    table_title <- if (is.null(group)) "Descriptive Statistics"
    else paste0("Descriptive Statistics by ", group)
  }

  note <- .pad_note("M = Mean; SD = Standard Deviation; N = number of observations.")

  if (output == "console") {
    .print_console_table(table_title, tab, footer_lines = c(note))
    return(invisible(list(descriptives_df = tab, note = note)))
  }
  if (output == "word") {
    if (is.null(file)) stop("Provide `file` when output = 'word'.")
    .write_word_table(table_title, tab, note, file)
    return(invisible(list(descriptives_df = tab, note = note)))
  }
  if (output == "latex") {
    tex <- .to_latex_table(table_title, tab, note)
    message(tex)
    return(invisible(list(descriptives_df = tab, note = note, latex = tex)))
  }
}
