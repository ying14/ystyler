#' RStudio addins
#'
#' Restyle the code selected in the RStudio source editor, in place.
#' * `addin_oneline()` puts the selection on as few lines as possible with [oneline_text()]. Comments
#'   are kept, and each one ends its line.
#' * `addin_oneline_drop_comments()` does the same but drops the comments.
#' * `addin_wrap()` wraps the selection to the console width with [wrap_text()].
#' * `addin_ystyle()` restyles the selection in Ying's style with [ystyle_text()].
#'
#' A selection can start part-way along a line: widths and alignment are measured from the column
#' where it starts. If the selection ends with a line break, the line break is kept.
#'
#' @return `NULL`, invisibly. Called to replace the selection.
#' @name addins
NULL

#' @rdname addins
#' @export
addin_oneline <- function() {
  replace_selection(oneline_text, keep_comments = TRUE)
}

#' @rdname addins
#' @export
addin_oneline_drop_comments <- function() {
  replace_selection(oneline_text, keep_comments = FALSE)
}

#' @rdname addins
#' @export
addin_wrap <- function() {
  replace_selection(wrap_text, width = cli::console_width())
}

#' @rdname addins
#' @export
addin_ystyle <- function() {
  replace_selection(ystyle_text)
}

# Replace the source editor's selection with `fun(selection, ...)`.
replace_selection <- function(fun, ...) {
  context <- rstudioapi::getSourceEditorContext()
  sel <- context$selection[[1L]]
  if (!any(nzchar(sel$text))) {
    cli::cli_abort("Select some code first.")
  }
  out <- restyle_selection(sel$text, sel$range$start[[2L]], fun, ...)
  rstudioapi::modifyRange(sel$range, out, id = context$id)
  invisible(NULL)
}

# Restyle selected text that starts at column `start_col`, and return it as one string.
restyle_selection <- function(text, start_col, fun, ...) {
  lines <- str_split(paste(text, collapse = "\n"), "\n")[[1L]]
  # a selection of whole lines ends with a line break: drop it here and put it back at the end
  trailing <- length(lines) > 1L && lines[length(lines)] == ""
  if (trailing) {
    lines <- lines[-length(lines)]
  }
  # pad the first line out to its real column, so widths and alignment come out right
  pad <- strrep(" ", start_col - 1L)
  lines[1L] <- paste0(pad, lines[1L])
  out <- fun(lines, ...)
  if (start_col > 1L && str_starts(out[1L], fixed(pad))) {
    out[1L] <- str_sub(out[1L], start_col)
  }
  paste(c(out, if (trailing) ""), collapse = "\n")
}
