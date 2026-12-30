# wrap_text(): flexible wrap to a width ---------------------------------------

#' Default wrap sites
#'
#' The gaps where [wrap_text()] may add or remove a line break:
#' * after a comma inside `(`, `[` or `[[` (not before a closer, a comma or a comment);
#' * after a pipe (`%>%`, `|>`) or `+`.
#'
#' A gap right after a comment, or holding a blank line, is never a site.
#'
#' @param tt Token table from [tokens_of()].
#' @return A list with `site` (logical, one per token: may break *before* this token) and `space` (the
#'   spaces to use there when the line is joined: `NA` for comma sites, which use `comma_space`).
#' @keywords internal
wrap_sites <- function(tt) {
  n <- nrow(tt)
  prev <- c("", tt$token[-n])
  prev_text <- c("", tt$text[-n])
  enclosing <- c("", tt$token)[tt$open + 1]
  ok_here <- !tt$token %in% c("')'", "']'", "','", "COMMENT") & tt$nl <= 1
  comma <- prev == "','" & enclosing %in% c("'('", "'['", "LBB") & ok_here
  pipe <- ((prev == "SPECIAL" & prev_text == "%>%") | prev == "PIPE" | prev == "'+'") & ok_here
  site <- comma | pipe
  site[1] <- FALSE
  list(site = site, space = ifelse(pipe, 1L, NA_integer_))
}

#' Wrap R code to a width
#'
#' Re-breaks code at its wrap sites (see [wrap_sites()]) so lines fit within `width` where possible.
#' Every existing break at a site is removed first and decided again, so the result depends only on
#' the code and the settings, not on how it was wrapped before: `wrap_text(wrap_text(x, 30), 50)` is
#' the same as `wrap_text(x, 50)`, and wrapping twice changes nothing.
#'
#' Breaks are decided left to right (greedy fill): a break goes before a site when the text up to the
#' next site at the same or a shallower level would run past `width`. Other line breaks (after `{`,
#' between statements, after comments, blank lines) are kept. Lines are re-indented with
#' RStudio/tidyverse rules: arguments align under the opening paren, `{` bodies and continued pipes are
#' indented by `indent_by`.
#'
#' @param text Character vector of R code (lines are joined with `"\n"`).
#' @param width Maximum line width.
#' @param comma_space Spaces after a comma when the line continues after it. Every comma site gets
#'   this, so spacing is consistent.
#' @param indent_by Spaces per indent level.
#' @param sites Function taking a token table and returning wrap sites, as [wrap_sites()] does.
#' @return Character vector of lines. An error is thrown if the result would not parse to the same
#'   program (this is a bug check, and should not happen).
#' @examples
#' code <- "x <- foo(alpha, beta, gamma(delta, epsilon), zeta) %>% bar(eta, theta)"
#' wrap_text(code, 30)
#' wrap_text(code, 50)
#' @export
wrap_text <- function(text, width = 80L, comma_space = 0L, indent_by = 2L, sites = wrap_sites) {
  tt <- tokens_of(text)
  s <- sites(tt)
  out <- serialize_tokens(wrap_tokens(tt, width, s, comma_space, indent_by), indent_by)
  out <- keep_blank_edges(text, out)
  if (!same_program(text, out)) {
    cli::cli_abort("Internal error: wrapping changed the code. Please report this example.")
  }
  out
}

# Greedy wrap of a token table. Decides every site left to right in one pass, keeping the layout
# (columns and line indents) of everything to the left up to date.
wrap_tokens <- function(tt, width, sites, comma_space = 0L, indent_by = 2L) {
  n <- nrow(tt)
  site <- sites$site
  space <- ifelse(is.na(sites$space), comma_space, sites$space)
  # all sites start joined; the pass below re-inserts the breaks it needs
  tt$nl[site] <- 0L
  tt$sp[site] <- space[site]
  base <- attr(tt, "base_indent") %||% 0L
  nchars <- nchar(tt$text)
  col <- integer(n)
  line_ind <- integer(n)
  cur_ind <- base
  pos <- base
  for (i in seq_len(n)) {
    if (site[i]) {
      joined_at <- pos + tt$sp[i]
      chunk_end <- chunk_end_col(tt, i, joined_at, site, nchars)
      if (chunk_end > width) {
        tt$nl[i] <- 1L
        broken_at <- line_indent(tt, i, col, line_ind, base, indent_by)
        # only break if it actually moves the chunk left
        if (broken_at >= joined_at) {
          tt$nl[i] <- 0L
        } else {
          tt$sp[i] <- 0L
        }
      }
    }
    if (i > 1 && tt$nl[i] > 0) {
      cur_ind <- line_indent(tt, i, col, line_ind, base, indent_by)
      pos <- cur_ind
    } else if (i > 1) {
      pos <- pos + tt$sp[i]
    }
    col[i] <- pos
    line_ind[i] <- cur_ind
    pos <- token_end(tt$text[i], pos)
  }
  tt
}

# Column where the chunk starting at site i ends if it stays on the current line: up to the next
# site at the same or shallower depth, or the next existing line break.
chunk_end_col <- function(tt, i, start, site, nchars) {
  n <- nrow(tt)
  pos <- start
  j <- i
  repeat {
    pos <- if (str_detect(tt$text[j], "\n")) Inf else pos + nchars[j]
    j <- j + 1L
    if (j > n || tt$nl[j] > 0 || (site[j] && tt$depth[j] <= tt$depth[i])) {
      break
    }
    pos <- pos + tt$sp[j]
  }
  pos
}
