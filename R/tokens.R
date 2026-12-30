# Token layer ---------------------------------------------------------------
# Code is held as a flat table of terminal tokens, one row per token, with the gap *before* each token
# stored as `nl` (newlines) and `sp` (spaces, when nl == 0). Layout functions only change nl/sp, and
# indentation is always recomputed from structure, so the token text itself never changes.

#' Parse R code into a token table
#'
#' Reads the terminal tokens of `text` (from [utils::getParseData()]) and records the gap before each
#' token, plus its bracket structure.
#'
#' @param text Character vector of R code. Lines are joined with `"\n"`.
#' @return A data frame with one row per token: `token`, `text`, `nl` (newlines before), `sp` (spaces
#'   before, when on the same line), `open` (row of the innermost enclosing opener, 0 at top level),
#'   `match` (for a closer, the row of its opener) and `depth` (number of enclosing brackets).
#'   Attribute `base_indent` holds the indent of the first line.
#' @keywords internal
tokens_of <- function(text) {
  text <- paste(text, collapse = "\n")
  parsed <- tryCatch(parse(text = text, keep.source = TRUE), error = function(e) {
    msg <- conditionMessage(e)
    cli::cli_abort(c("Can't parse the code.", x = "{msg}"))
  })
  pd <- utils::getParseData(parsed, includeText = TRUE)
  if (is.null(pd) || !any(pd$terminal)) {
    cli::cli_abort("No code found.")
  }
  tt <- pd[pd$terminal, ]
  tt <- tt[order(tt$line1, tt$col1), ]
  # getParseData() abbreviates long strings; take the real text for those
  long <- tt$token == "STR_CONST" & str_detect(tt$text, "^\\[\\d+ chars quoted")
  if (any(long)) {
    tt$text[long] <- utils::getParseText(pd, tt$id[long])
  }
  n <- nrow(tt)
  nl <- c(0L, tt$line1[-1] - tt$line2[-n])
  sp <- c(0L, tt$col1[-1] - tt$col2[-n] - 1L)
  sp[nl > 0] <- 0L
  sp <- pmax(sp, 0L)
  first_line <- str_split(text, "\n")[[1]][tt$line1[1]]
  out <- data.frame(token = tt$token, text = tt$text, nl = as.integer(nl), sp = as.integer(sp),
                    id = tt$id, parent = tt$parent, stringsAsFactors = FALSE)
  out <- add_structure(out)
  attr(out, "base_indent") <- nchar(str_extract(first_line, "^ *"))
  attr(out, "nodes") <- node_spans(pd, tt)
  out
}

# Every parse-tree node with the rows of its first and last terminal token in the token table.
node_spans <- function(pd, tt) {
  key <- function(line, col) line * 1e6 + col
  nodes <- pd[, c("id", "parent", "token", "terminal")]
  nodes$first <- match(key(pd$line1, pd$col1), key(tt$line1, tt$col1))
  nodes$last <- match(key(pd$line2, pd$col2), key(tt$line2, tt$col2))
  rownames(nodes) <- NULL
  nodes
}

# Bracket structure: innermost opener, matching opener of closers, and depth.
add_structure <- function(tt) {
  n <- nrow(tt)
  open_of <- integer(n)
  match_of <- integer(n)
  depth <- integer(n)
  stack <- integer(0)
  for (i in seq_len(n)) {
    tk <- tt$token[i]
    if (tk %in% c("')'", "']'", "'}'")) {
      match_of[i] <- stack[length(stack)]
      stack <- stack[-length(stack)]
    }
    # a closer sits at its opener's level
    open_of[i] <- if (length(stack)) stack[length(stack)] else 0L
    depth[i] <- length(unique(stack))
    if (tk %in% c("'('", "'['", "'{'")) {
      stack <- c(stack, i)
    } else if (tk == "LBB") {
      # `[[` is closed by two `]` tokens
      stack <- c(stack, i, i)
    }
  }
  tt$open <- open_of
  tt$match <- match_of
  tt$depth <- depth
  tt
}

# Tokens after which a line may continue with extra indent (binary operators).
continuation_tokens <- c("SPECIAL", "PIPE", "'+'", "'-'", "'*'", "'/'", "'^'", "LEFT_ASSIGN",
                         "RIGHT_ASSIGN", "EQ_ASSIGN", "AND2", "OR2", "AND", "OR", "'~'", "GT", "GE",
                         "LT", "LE", "EQ", "NE", "':'")

# TRUE where a newline before token i is a "body" break: after the `)` of an if/for/while/function
# head, or after else/repeat, so the body is indented one level.
is_body_break <- function(tt, i) {
  if (i == 1) {
    return(FALSE)
  }
  prev <- tt$token[i - 1]
  if (prev %in% c("ELSE", "REPEAT")) {
    return(TRUE)
  }
  if (prev == "')'") {
    o <- tt$match[i - 1]
    return(o > 1 && tt$token[o - 1] %in% c("IF", "FOR", "WHILE", "FUNCTION"))
  }
  FALSE
}

#' Lay out a token table
#'
#' Computes the column of every token and the indent of every line, left to right, using
#' RStudio/tidyverse rules:
#' * inside `{` (and at top level): the opener line's indent plus `indent_by`;
#' * a closer: the indent of its opener's line;
#' * inside `(`/`[`: aligned to the first argument if it is on the opener's line, otherwise a hanging
#'   indent of `indent_by`;
#' * a line continuing after a binary operator, or a brace-less body: `indent_by` more, once.
#'
#' @param tt Token table from [tokens_of()].
#' @param indent_by Spaces per indent level.
#' @return A list with `col` (0-based start column of each token), `indent` (indent of each token
#'   that starts a line) and `end` (column after each token).
#' @keywords internal
layout_tokens <- function(tt, indent_by = 2L) {
  n <- nrow(tt)
  base <- attr(tt, "base_indent") %||% 0L
  col <- integer(n)
  ends <- integer(n)
  indent <- integer(n)
  line_ind <- integer(n)
  cur_ind <- base
  pos <- base
  for (i in seq_len(n)) {
    if (i > 1 && tt$nl[i] > 0) {
      cur_ind <- line_indent(tt, i, col, line_ind, base, indent_by)
      indent[i] <- cur_ind
      pos <- cur_ind
    } else if (i == 1) {
      indent[i] <- base
    } else {
      pos <- pos + tt$sp[i]
    }
    col[i] <- pos
    line_ind[i] <- cur_ind
    pos <- token_end(tt$text[i], pos)
    ends[i] <- pos
  }
  list(col = col, indent = indent, end = ends)
}

# Column after a token that starts at `pos` (a multi-line string ends on its last line).
token_end <- function(text, pos) {
  if (str_detect(text, "\n")) {
    nchar(str_extract(text, "[^\n]*$"))
  } else {
    pos + nchar(text)
  }
}

# Indent of the line where a head ends at token k starts. For the `)` of an if/for/while/function head
# that is the line of its `(`, so a wrapped signature doesn't push the body in.
head_ref <- function(tt, k, line_ind) {
  if (tt$token[k] == "')'" && is_body_break(tt, k + 1)) {
    return(line_ind[tt$match[k]])
  }
  line_ind[k]
}

# Reference indent for a `{` at row o: its body is one level in from this, and its `}` sits here.
brace_ref <- function(tt, o, line_ind) {
  if (o > 1) head_ref(tt, o - 1, line_ind) else line_ind[o]
}

# Logical operators, loosest first.
logical_ops <- c("OR2", "OR", "AND2", "AND")

# Indent of a line that starts with token i.
line_indent <- function(tt, i, col, line_ind, base, indent_by) {
  if (tt$match[i] > 0) {
    m <- tt$match[i]
    return(if (tt$token[m] == "'{'") brace_ref(tt, m, line_ind) else line_ind[m])
  }
  o <- tt$open[i]
  # the code before this line, past any comments: `a %>% # note` still continues on the next line
  p <- i - 1L
  while (p > 1 && tt$token[p] == "COMMENT") {
    p <- p - 1L
  }
  if (o == 0 || tt$token[o] == "'{'") {
    block <- if (o == 0) base else brace_ref(tt, o, line_ind) + indent_by
    if (is_body_break(tt, i)) {
      # brace-less body: one level in from the line where its head starts
      return(head_ref(tt, i - 1, line_ind) + indent_by)
    }
    if (tt$token[p] %in% continuation_tokens) {
      # a continued statement: one level in from the block, however many lines it has
      return(block + indent_by)
    }
    return(block)
  }
  arg_col <- if (o + 1 < i && tt$nl[o + 1] == 0 && tt$token[o + 1] != "COMMENT") {
    # align with the first argument on the opener's line
    col[o + 1]
  } else {
    line_ind[o] + indent_by
  }
  # a value continued after `name =` is indented one more level
  if (tt$token[p] %in% c("EQ_SUB", "EQ_FORMALS")) {
    return(arg_col + indent_by)
  }
  # so is a condition continued after `&` or `|`, unless it is all there is inside the brackets: level
  # with the arguments, it would look like one of them
  if (tt$token[p] %in% logical_ops && any(tt$token[tt$open == o] %in% c("','", "EQ_SUB"))) {
    return(arg_col + indent_by)
  }
  arg_col
}

#' Turn a token table back into lines of code
#'
#' @param tt Token table.
#' @param indent_by Spaces per indent level.
#' @return Character vector of lines.
#' @keywords internal
serialize_tokens <- function(tt, indent_by = 2L) {
  lay <- layout_tokens(tt, indent_by)
  base <- attr(tt, "base_indent") %||% 0L
  pieces <- character(nrow(tt))
  for (i in seq_len(nrow(tt))) {
    gap <- if (i == 1) {
      strrep(" ", base)
    } else if (tt$nl[i] > 0) {
      paste0(strrep("\n", tt$nl[i]), strrep(" ", lay$indent[i]))
    } else {
      strrep(" ", tt$sp[i])
    }
    pieces[i] <- paste0(gap, tt$text[i])
  }
  # gaps never leave spaces on blank lines; whitespace-only lines inside strings are kept as they are
  str_split(paste(pieces, collapse = ""), "\n")[[1]]
}

# Put back the blank lines that `text` starts and ends with (the token table has no room for them).
keep_blank_edges <- function(text, out) {
  lines <- str_split(paste(text, collapse = "\n"), "\n")[[1]]
  blank <- str_detect(lines, "^\\s*$")
  if (all(blank)) {
    return(out)
  }
  lead <- which(!blank)[1] - 1L
  trail <- length(lines) - max(which(!blank))
  c(rep("", lead), out, rep("", trail))
}

#' Check that two pieces of code are the same program
#'
#' Compares the parsed expressions (ignoring layout) and the sequence of comments.
#'
#' @param before,after Character vectors of code.
#' @param comments Also require the same comments?
#' @return `TRUE` or `FALSE`.
#' @keywords internal
same_program <- function(before, after, comments = TRUE) {
  p1 <- parse(text = paste(before, collapse = "\n"), keep.source = FALSE)
  p2 <- tryCatch(parse(text = paste(after, collapse = "\n"), keep.source = FALSE),
                 error = function(e) NULL)
  if (is.null(p2) || !identical(p1, p2)) {
    return(FALSE)
  }
  if (!comments) {
    return(TRUE)
  }
  comment_text <- function(x) {
    pd <- utils::getParseData(parse(text = paste(x, collapse = "\n"), keep.source = TRUE))
    str_trim(pd$text[pd$token == "COMMENT"])
  }
  identical(comment_text(before), comment_text(after))
}
