# oneline_text(): compact code onto as few lines as possible ------------------

# Characters that would merge into one token if two tokens touched: two "word" ends (`1 else`,
# `in x`) or two operator ends (`x < -1`, `- -x`).
word_end <- function(ch) str_detect(ch, "^[A-Za-z0-9._]$")
op_end <- function(ch) str_detect(ch, "^[-+*/^<>=!&|~:@$?]$")

# Tokens after which a newline continues the same statement.
open_ended_tokens <- function() c(continuation_tokens, "'{'", "'('", "'['", "LBB", "','", "';'", "ELSE",
                       "REPEAT", "FUNCTION", "IF", "FOR", "WHILE", "'!'", "'$'", "'@'", "'?'",
                       "'\\\\'", "EQ_SUB", "EQ_FORMALS", "IN")

#' Statement boundaries in a token table
#'
#' A gap is a statement boundary when it holds a newline between two statements at top level or
#' directly inside `{ }`, i.e. where `oneline_text()` needs a `;` to join the lines.
#'
#' @param tt Token table from [tokens_of()].
#' @return Logical, one per token: `TRUE` if a new statement starts at this token.
#' @keywords internal
statement_starts <- function(tt) {
  n <- nrow(tt)
  out <- logical(n)
  for (i in seq_len(n)[-1]) {
    if (tt$nl[i] == 0) {
      next
    }
    o <- tt$open[i]
    at_block <- o == 0 || tt$token[o] == "'{'"
    prev <- tt$token[i - 1]
    out[i] <- at_block &&
      !prev %in% c(open_ended_tokens(), "COMMENT") &&
      !is_body_break(tt, i) &&
      !tt$token[i] %in% c("'}'", "')'", "']'", "ELSE", "COMMENT")
  }
  out
}

#' Compact R code onto one line
#'
#' Joins code onto as few lines as possible without changing what it does: statements are joined
#' with `;`, line breaks and indentation are removed, and spaces are kept only where two tokens would
#' otherwise merge (`x < -1`, `1 else`).
#'
#' A comment ends its line, so code after a comment starts a new line. With `keep_comments = FALSE`
#' comments are dropped and the whole selection becomes one line (up to `max_chars`).
#'
#' Long results are split into lines of at most `max_chars` characters, because RStudio's Ctrl+Enter
#' runs only the first 4096 characters of a line. Lines are filled as far as possible: a split goes
#' at the last statement boundary that fits (as a newline instead of `;`), or failing that at the last
#' place inside a call where a newline is harmless.
#'
#' @param text Character vector of R code.
#' @param keep_comments Keep comments? If `FALSE`, they are removed.
#' @param max_chars Maximum characters per line, or `Inf` for no limit.
#' @return Character vector of lines.
#' @examples
#' oneline_text("x <- 1\ny <- x < -1\nif (y) {\n  print('yes') # say it\n} else 2")
#' oneline_text(c("f <- function(a, b) {", "  a + b # add", "}", "f(1, 2)"), keep_comments = FALSE)
#' @export
oneline_text <- function(text, keep_comments = TRUE, max_chars = 4096L) {
  tt <- tokens_of(text)
  base <- attr(tt, "base_indent")
  if (!keep_comments) {
    # drop comments; the line break before or after one carries over to the next code token
    drop <- tt$token == "COMMENT"
    acc <- 0L
    for (i in seq_len(nrow(tt))) {
      if (drop[i]) {
        acc <- max(acc, tt$nl[i], 1L)
      } else {
        tt$nl[i] <- max(tt$nl[i], acc)
        acc <- 0L
      }
    }
    tt <- add_structure(tt[!drop, ])
    attr(tt, "base_indent") <- base
  }
  # statements joined with `;` are marked on the token that starts them
  tt$semi <- statement_starts(tt) & c("", tt$token[-nrow(tt)]) != "';'"
  n <- nrow(tt)
  prev <- c("", tt$token[-n])
  prev_text <- c("", tt$text[-n])
  last_ch <- str_sub(prev_text, -1, -1)
  first_ch <- str_sub(tt$text, 1, 1)
  need_space <- (word_end(last_ch) & word_end(first_ch)) |
    (op_end(last_ch) & op_end(first_ch))
  tt$sp <- as.integer(need_space & !tt$semi)
  tt$nl <- 0L
  # a comment keeps a space before it and ends its line
  tt$sp[tt$token == "COMMENT"] <- 1L
  tt$nl[prev == "COMMENT"] <- 1L
  tt$sp[prev == "COMMENT"] <- 0L
  tt$semi[prev == "COMMENT"] <- FALSE
  # a comment straight after a statement needs no `;`
  tt$semi[tt$token == "COMMENT"] <- FALSE
  out <- keep_blank_edges(text, pack_lines(tt, max_chars, base))
  if (!same_program(text, out, comments = keep_comments)) {
    cli::cli_abort("Internal error: oneline changed the code. Please report this example.")
  }
  out
}

# Gaps where a newline is harmless: statement boundaries (the `;` is dropped there), inside
# brackets, and after a token that leaves the statement open.
safe_breaks <- function(tt) {
  n <- nrow(tt)
  prev <- c("", tt$token[-n])
  enclosing <- c("", tt$token)[tt$open + 1]
  ok <- tt$semi | enclosing %in% c("'('", "'['", "LBB") | prev %in% open_ended_tokens()
  # break after a comma rather than before it, and never right before a closer
  ok & !tt$token %in% c("COMMENT", "ELSE", "','", "')'", "']'", "'}'") & tt$nl == 0 &
    seq_len(n) > 1
}

# Serialize the compacted tokens, splitting lines that would pass max_chars. Greedy: each line takes
# as much as fits. It breaks at the last statement boundary if the line is at least half full,
# and otherwise at the last safe gap, so a long statement doesn't leave a short line behind.
pack_lines <- function(tt, max_chars, base) {
  n <- nrow(tt)
  safe <- safe_breaks(tt)
  piece <- paste0(ifelse(tt$semi, ";", ""), strrep(" ", tt$sp), tt$text)
  lines <- character(0)
  semi_col <- 0L
  cur_len <- base
  last_semi <- 0L
  last_safe <- 0L
  start <- 1L
  i <- 1L
  emit <- function(from, to) {
    p <- piece[from:to]
    # a line never starts with `;` or spaces
    p[1] <- tt$text[from]
    paste0(strrep(" ", base), paste(p, collapse = ""))
  }
  while (i <= n) {
    if (i > start && tt$nl[i] > 0) {
      lines <- c(lines, emit(start, i - 1L))
      start <- i
      last_semi <- 0L
      last_safe <- 0L
      cur_len <- base + nchar(tt$text[i])
      i <- i + 1L
      next
    }
    p <- if (i == start) tt$text[i] else piece[i]
    before <- cur_len
    # a multi-line string counts up to its first newline on this line
    cur_len <- before + nchar(str_extract(p, "^[^\n]*"))
    if (cur_len > max_chars && i > start) {
      use_semi <- last_semi > 0 && (semi_col >= 0.5 * max_chars || last_safe == 0)
      cut <- if (use_semi) last_semi else last_safe
      if (cut > 0) {
        lines <- c(lines, emit(start, cut - 1L))
        start <- cut
        last_semi <- 0L
        last_safe <- 0L
        i <- cut
        cur_len <- base
        next
      }
    }
    if (i > start && safe[i]) {
      last_safe <- i
      if (tt$semi[i]) {
        last_semi <- i
        # line length if it ended just before this statement
        semi_col <- before
      }
    }
    if (str_detect(p, "\n")) {
      # the line now ends inside a multi-line string: earlier break points are on another line
      cur_len <- nchar(str_extract(p, "[^\n]*$"))
      last_safe <- 0L
      last_semi <- 0L
    }
    i <- i + 1L
  }
  # one element per physical line (multi-line strings span several)
  str_split(paste(c(lines, emit(start, n)), collapse = "\n"), "\n")[[1]]
}
