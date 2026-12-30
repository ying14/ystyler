# ystyle_text(): Ying's style --------------------------------------------------

#' Style R code in Ying's style
#'
#' Restyles code in the house style worked out from Ying's own code. The layout comes from the rules
#' below alone, not from the line breaks and spaces in the code as written, so `ystyle_text()` gives
#' the same result before and after [oneline_text()]. Only comments, and blank lines between
#' statements, are kept as written.
#'
#' # Rules
#'
#' `width` defaults to the console width, as RStudio reports it, so the code fits the pane you are
#' working in; `hard_width` defaults to 1.2 times `width`. The numbers below are for `width` 100,
#' which gives `hard_width` 120, with the other defaults: `short_arg` 15, `short_verb` 30,
#' `widow` 0.25, `indent_by` 2.
#'
#' ## Statements
#' * One statement per line: `a <- 1; b <- 2` becomes two lines.
#' * At most one blank line between statements. Blank lines anywhere else are removed.
#' * Comments stay where they are, and a comment always ends its line.
#'
#' ## Braces
#' * An `if`/`else` that is a statement always gets braces (see [add_braces()]). Two kinds of `if`
#'   are left alone: an `if` used as a value (`x <- if (a) b else c`), and the guard
#'   `if (done) return(y)`.
#' * Every `{ }` block puts each statement on a line of its own, with `}` on its own line and
#'   `} else {` on one line. This covers function bodies, loops, `if` bodies and `~{` lambdas.
#' * Exception: a block with one statement that is itself an argument stays on one line if it fits
#'   within 100 characters: `tryCatch({read_csv(f)},error=function(e) NULL)`, `f({{x}})`.
#'
#' ## Spacing
#' * No spaces:
#'   - after commas, and around `=` in arguments and signatures: `f(x=1,y=c(a,b))`;
#'   - around comparisons and arithmetic: `x==1`, `a-b*2/c^2>0`;
#'   - around `$`, `@`, `::`, `:`, inside brackets, and after `!` or a unary `-` or `~`;
#'   - `~{` and `{x}`.
#' * One space around `<-`, `->`, `=` as assignment, `&`, `|`, `&&`, `||`, `%>%`, `|>`, every other
#'   `%op%`, and `in`; after `if`, `for` and `while`; before `{`; around `else`.
#' * `~` is spaced when it has two sides (`y ~ a`), and tight when it has one (`~a`, `~.x+1`).
#' * `+` is spaced between ggplot layers (`ggplot(d,aes(x,y)) + geom_point()`) and in two-sided
#'   formulas (`lm(y ~ a + b,data=d)`). Everywhere else it is tight.
#' * `=` is spaced in two places:
#'   - rename tables: `select()`/`rename()` with two or more `new = old` arguments and no other
#'     named arguments, as in `select(d,new_a = a,new_b = b)`;
#'   - R6 classes: the arguments of `R6Class()`, and the members of its `public`, `private` and
#'     `active` lists. Arguments inside the member functions stay tight.
#' * A comment keeps its written distance from the code, at least one space.
#'
#' ## Wrapping
#' Every call's arguments, every pipe chain (`%>%` or `|>`) and every ggplot `+` chain gets one
#' layout. Calls are decided from the outside in, so an inner call always knows where it starts.
#' An argument is *short* if it has at most 15 characters, not counting spaces; a chain step is
#' short at 30 or fewer.
#' * **Item calls**, which go one argument per line once they wrap: `mutate()`, `summarize()`,
#'   `summarise()`, `case_when()`, `exprs()`, R6 `$new()` and rename tables. They stay on one line
#'   only if every argument is short and the line fits within 120. Otherwise they go one per line,
#'   even if the line would fit.
#' * **Chains** stay on one line if every step is short and the line fits within 120, or if there is
#'   only one pipe and the line fits within 100. Otherwise they break after every pipe or `+`, and
#'   each step after the first is indented 2.
#' * **Function signatures** stay on one line if they fit within 100, or within 120 when every
#'   parameter is short. Otherwise they are filled if every parameter is short, and go one per line
#'   if not.
#' * **Every other call** stays on one line if it fits within 100, or within 120 when every argument
#'   is short. Otherwise it is filled: as many arguments per line as fit within 100. If the last line
#'   would be 25 characters or less, and joining it to the line above stays within 120, it is joined.
#' * **Conditions** joined with `&`, `|`, `&&` or `||` are filled the same way, with the operator at the
#'   end of the line. In `a & b | c`, the line breaks at `|` first, and at `&` only if it has to. A term
#'   that takes more than one line ends its line, and a short last line is not joined to the one above.
#' * **`tribble()`** goes one row per line: the `~` header row first, then each data row.
#' * These override the rules above:
#'   - A comment inside a call puts its arguments one per line.
#'   - A line break inside any argument but the last puts the arguments one per line. When the line
#'     break is in the last argument (usually a function body), the arguments before it stay on the
#'     first line: `map(values,function(v) {`.
#'   - A `list()` with a line break in any argument goes one per line. This is how R6 member lists
#'     come out.
#' * Where the lines go:
#'   - Wrapped arguments line up under the first argument, and the `)` follows the last argument.
#'   - `list()`, `case_when()`, `exprs()` and `tribble()` break after `(` once they are one per line.
#'     Their arguments are indented 2, and `)` gets a line of its own.
#'   - A call whose arguments would start past column 60 (60% of `width`), and which doesn't fit on
#'     the line, breaks after `(` and indents its arguments 2, instead of making a narrow column.
#'   - A condition inside brackets lines up with its first term. In a call with other or named
#'     arguments it is indented 2 more, so that it doesn't look like the next argument.
#'   - A break is made only if it moves the text left.
#' * Lines with no place to break, such as a long string or a long comparison, are left long.
#'
#' ## Indentation
#' * 2 spaces per level, as in [wrap_text()]. A statement continued after an operator (`<-`, `+`,
#'   `%>%`, ...) is indented one level, also when a comment follows the operator.
#'
#' @param text Character vector of R code (lines are joined with `"\n"`).
#' @param width Target line width. Defaults to the console width ([cli::console_width()]).
#' @param hard_width Hard limit: short-item lists may run past `width` up to this. Defaults to 1.2
#'   times `width`.
#' @param short_arg An argument is short if it has at most this many characters, without spaces.
#' @param short_verb A chain step is short if it has at most this many characters.
#' @param widow A filled list's last line is a widow if it is at most this fraction of `width`.
#' @param indent_by Spaces per indent level.
#' @return Character vector of lines.
#' @examples
#' ystyle_text("f <- function(x, y = 2) if (x > y) x else y")
#' ystyle_text(c("dat <- raw %>% filter(keep) %>%",
#'               "  mutate(table = paste0(tolower(creator), '.', name), access = as.logical(access))"))
#' @export
ystyle_text <- function(text, width = cli::console_width(), hard_width = round(1.2 * width),
                        short_arg = 15L, short_verb = 30L, widow = 0.25, indent_by = 2L) {
  braced <- add_braces(split_statements(text, indent_by), indent_by)
  tt <- ystyle_breaks(tokens_of(braced))
  cons <- ystyle_constructs(tt)
  tt <- ystyle_spaces(tt, cons)
  tt <- ystyle_wrap(tt, cons, width = width, hard_width = hard_width, short_arg = short_arg,
                    short_verb = short_verb, widow = widow, indent_by = indent_by)
  out <- keep_blank_edges(text, serialize_tokens(tt, indent_by))
  if (!same_program(braced, out)) {
    cli::cli_abort("Internal error: styling changed the code. Please report this example.")
  }
  out
}

# Statements and line breaks ------------------------------------------------------

# Put statements joined with `;` on lines of their own (the `;` goes).
split_statements <- function(text, indent_by = 2L) {
  tt <- tokens_of(text)
  semi <- which(tt$token == "';'")
  if (!length(semi)) {
    return(text)
  }
  n <- nrow(tt)
  for (i in semi) {
    j <- i + 1L
    # a comment after `;` stays on its statement's line
    if (j <= n && !(tt$token[j] == "COMMENT" && tt$nl[j] == 0)) {
      tt$nl[j] <- max(tt$nl[j], tt$nl[i], 1L)
      tt$sp[j] <- 0L
    }
  }
  out <- add_structure(tt[-semi, c("token", "text", "nl", "sp")])
  attr(out, "base_indent") <- attr(tt, "base_indent")
  serialize_tokens(out, indent_by)
}

# Line breaks are decided by rule, not taken from the code as written: only the breaks between
# statements and around comments stay (with at most one blank line). The layout pass adds the rest.
ystyle_breaks <- function(tt) {
  n <- nrow(tt)
  prev <- c("", tt$token[-n])
  keep <- statement_starts(tt) | prev == "COMMENT" | tt$token == "COMMENT"
  drop <- tt$nl > 0 & !keep
  tt$nl[drop] <- 0L
  tt$sp[drop] <- 1L
  tt$nl <- pmin(tt$nl, 2L)
  tt
}

# Braces ----------------------------------------------------------------------

#' Add braces to `if`/`else` bodies
#'
#' Puts `{ }` around every `if` and `else` body that doesn't have them, when the `if` is a statement
#' (at top level, inside `{ }`, or an `else if`). Left alone:
#' * `if` used as a value, as in `x <- if (a) b else c` or `f(if (a) b)`;
#' * the guard `if (cond) return(x)` (no `else`).
#'
#' A body on the same line as its head stays there (`if (a) {b}`); a body on its own line gets the
#' braces on the lines around it. Lines are re-indented. ([ystyle_text()] then lays every block out
#' by its own rules.)
#'
#' @param text Character vector of R code.
#' @param indent_by Spaces per indent level.
#' @return Character vector of lines.
#' @examples
#' add_braces(c("if (x > 1) y <- 2 else y <- 3", "if (done) return(y)"))
#' @export
add_braces <- function(text, indent_by = 2L) {
  # each pass braces the `if`s that are statements; braced bodies can expose nested ones
  for (pass in 1:20) {
    tt <- tokens_of(text)
    tt2 <- insert_braces(tt)
    if (is.null(tt2)) {
      break
    }
    text <- serialize_tokens(tt2, indent_by)
  }
  text
}

# Non-comment children of parse node `id`, in order.
node_children <- function(nodes, id) {
  kids <- nodes[nodes$parent == id & nodes$token != "COMMENT", ]
  kids[order(kids$first, -kids$last), ]
}

# TRUE if the `if` expression `id` is a statement: at top level, directly inside `{ }`, or the
# `else if` of an `if` that is a statement.
if_is_statement <- function(nodes, tt, id) {
  q <- nodes$parent[nodes$id == id]
  if (q <= 0) {
    return(TRUE)
  }
  qk <- node_children(nodes, q)
  if (qk$token[1] == "'{'") {
    return(TRUE)
  }
  if (qk$token[1] == "IF") {
    else_at <- which(qk$token == "ELSE")
    return(length(else_at) == 1 && qk$id[else_at + 1] == id && if_is_statement(nodes, tt, q))
  }
  FALSE
}

# Token table with braces added around the bodies of statement `if`s, or NULL if none need them.
insert_braces <- function(tt) {
  nodes <- attr(tt, "nodes")
  n <- nrow(tt)
  ins <- data.frame(before = numeric(0), token = character(0), text = character(0),
                    nl = integer(0), sp = integer(0))
  add <- function(before, token, nl, sp) {
    ins[nrow(ins) + 1, ] <<- list(before, token, if (token == "'{'") "{" else "}", nl, sp)
  }
  wrap_body <- function(b) {
    b1 <- nodes$first[b]
    b2 <- nodes$last[b]
    trailing_comment <- b2 < n && tt$token[b2 + 1] == "COMMENT" && tt$nl[b2 + 1] == 0
    if (tt$nl[b1] > 0) {
      # body on its own line: `{` ends the head's line, `}` gets a line of its own
      add(b1 - 0.6, "'{'", 0L, 1L)
      after <- if (trailing_comment) b2 + 1 else b2
      add(after + 0.4, "'}'", 1L, 0L)
      next_tok <- after + 1
    } else {
      add(b1 - 0.6, "'{'", 0L, 1L)
      tt$sp[b1] <<- 0L
      add(b2 + 0.4, "'}'", 0L, 0L)
      next_tok <- if (trailing_comment) n + 1 else b2 + 1
    }
    if (next_tok <= n && tt$token[next_tok] == "ELSE") {
      tt$nl[next_tok] <<- 0L
      tt$sp[next_tok] <<- 1L
    }
  }
  for (k in which(tt$token == "IF")) {
    id <- tt$parent[k]
    if (!if_is_statement(nodes, tt, id)) {
      next
    }
    kids <- node_children(nodes, id)
    body <- match(kids$id[5], nodes$id)
    has_else <- nrow(kids) >= 7
    is_guard <- !has_else && is_return_call(tt, nodes$first[body], nodes$last[body])
    if (tt$token[nodes$first[body]] != "'{'" && !is_guard) {
      wrap_body(body)
    }
    if (has_else) {
      eb <- match(kids$id[7], nodes$id)
      if (!tt$token[nodes$first[eb]] %in% c("'{'", "IF")) {
        wrap_body(eb)
      }
    }
  }
  if (nrow(ins) == 0) {
    return(NULL)
  }
  keep <- tt[, c("token", "text", "nl", "sp")]
  keep$key <- seq_len(n)
  ins$key <- ins$before
  out <- rbind(keep, ins[, c("token", "text", "nl", "sp", "key")])
  out <- out[order(out$key), c("token", "text", "nl", "sp")]
  rownames(out) <- NULL
  out <- add_structure(out)
  attr(out, "base_indent") <- attr(tt, "base_indent")
  out
}

# TRUE if tokens first..last are exactly a call to return().
is_return_call <- function(tt, first, last) {
  tt$token[first] == "SYMBOL_FUNCTION_CALL" && tt$text[first] == "return" &&
    tt$token[first + 1] == "'('" && tt$match[last] == first + 1
}

# Argument lists and chains -----------------------------------------------------

# Calls whose arguments go one per line when wrapped.
item_calls <- c("mutate", "summarize", "summarise", "case_when", "exprs", "$new")
# Calls that, one per line, start on a new line with a hanging indent and put the closer on its own line.
hang_calls <- c("list", "case_when", "exprs", "tribble")
# Calls that make a `+` expression a ggplot chain.
ggplot_calls <- "^(ggplot|geom_|stat_|scale_|theme|labs$|facet_|coord_|guides$|annotate$|xlab$|ylab$|ggtitle$|xlim$|ylim$|expand_limits$)"

# Find every argument list, `%>%` or ggplot `+` chain, `&`/`|` condition and `{ }` block: the units
# that ystyle lays out.
# Returns a list: `con` (one row per construct), `items` (list of item widths per construct),
# `site_of`/`role`/`arg_no` (per token: the construct whose site it is, the kind of site, and for a
# comma site its comma's number), `spaced_eq` and `spaced_plus`.
ystyle_constructs <- function(tt) {
  n <- nrow(tt)
  closer <- integer(n)
  has_match <- tt$match > 0
  closer[tt$match[has_match]] <- which(has_match)
  commas <- which(tt$token == "','")
  commas_in <- split(commas, tt$open[commas])
  width_of <- function(a, b) {
    if (b < a) {
      return(0)
    }
    txt <- tt$text[a:b][tt$token[a:b] != "COMMENT"]
    if (any(str_detect(txt, "\n"))) Inf else sum(nchar(txt))
  }
  con <- list()
  items <- list()
  site_of <- integer(n)
  role <- character(n)
  arg_no <- integer(n)
  spaced_eq <- logical(n)
  spaced_plus <- logical(n)
  add_con <- function(kind, style, first, last, hang = FALSE, forced = FALSE, ncol = 0L, last_comma = 0L) {
    con[[length(con) + 1]] <<- list(kind = kind, style = style, hang = hang, first = first, last = last,
                                     decide_at = first, forced = forced, ncol = ncol,
                                     last_comma = last_comma)
    length(con)
  }
  add_site <- function(j, k, r) {
    # a gap next to a comment is never a site; nor is one holding a blank line, except between statements
    if (j <= n && j > 1 && tt$token[j] != "COMMENT" && tt$token[j - 1] != "COMMENT" &&
        (tt$nl[j] <= 1 || r == "stmt")) {
      site_of[j] <<- k
      role[j] <<- r
    }
  }
  # argument lists
  for (o in which(tt$token == "'('")) {
    if (o == 1) {
      next
    }
    p <- tt$token[o - 1]
    is_sig <- p %in% c("FUNCTION", "'\\\\'")
    is_call <- p == "SYMBOL_FUNCTION_CALL" || (p %in% c("')'", "']'") && !is_body_break(tt, o))
    if (!is_sig && !is_call) {
      next
    }
    c <- closer[o]
    name <- if (p == "SYMBOL_FUNCTION_CALL") tt$text[o - 1] else ""
    if (name == "new" && o > 2 && tt$token[o - 2] == "'$'") {
      name <- "$new"
    }
    cm <- commas_in[[as.character(o)]] %||% integer(0)
    bounds <- c(o, cm, c)
    starts <- bounds[-length(bounds)] + 1
    w <- map2_dbl(starts, bounds[-1] - 1, width_of)
    if (c == o + 1) {
      w <- numeric(0)
    }
    # a rename table: select()/rename() with 2+ arguments, where every named one is `new = OLD`
    arg_kind <- map2_chr(starts, bounds[-1] - 1, function(a, b) {
      tk <- tt$token[a:b][tt$token[a:b] != "COMMENT"]
      if (!"EQ_SUB" %in% tk) {
        "unnamed"
      } else if (length(tk) == 3 && tk[1] %in% c("SYMBOL_SUB", "STR_CONST") && tk[3] == "SYMBOL") {
        "rename"
      } else {
        "other"
      }
    })
    rename <- name %in% c("select", "rename") && sum(arg_kind == "rename") >= 2 &&
      !any(arg_kind == "other")
    # tribble(): its columns are the leading `~name` arguments
    ncol <- if (name == "tribble") sum(cumprod(tt$token[starts] == "'~'")) else 0L
    style <- if (is_sig) {
      "sig"
    } else if (ncol > 0) {
      "rows"
    } else if (name %in% item_calls || rename) {
      "item"
    } else {
      "fill"
    }
    k <- add_con("list", style, o, c, hang = name %in% hang_calls, ncol = as.integer(ncol),
                 last_comma = if (length(cm)) max(cm) else 0L)
    items[[k]] <- w
    if (rename) {
      spaced_eq[o:c] <- tt$token[o:c] == "EQ_SUB" & tt$open[o:c] == o
    }
    # R6 classes keep `=` spaced, in R6Class() and in its public/private/active member lists
    if (name == "R6Class") {
      in_call <- o:c
      eqs <- in_call[tt$token[in_call] == "EQ_SUB" & tt$open[in_call] == o]
      spaced_eq[eqs] <- TRUE
      for (j in eqs) {
        if (tt$text[j - 1] %in% c("public", "private", "active") && tt$text[j + 1] == "list" &&
            tt$token[j + 2] == "'('") {
          member_eq <- tt$token[in_call] == "EQ_SUB" & tt$open[in_call] == j + 2
          spaced_eq[in_call] <- spaced_eq[in_call] | member_eq
        }
      }
    }
    if (c > o + 1) {
      add_site(o + 1, k, "open")
      add_site(c, k, "close")
    }
    for (m in seq_along(cm)) {
      if (tt$token[cm[m] + 1] != "')'") {
        add_site(cm[m] + 1, k, "comma")
        arg_no[cm[m] + 1] <- m
      }
    }
  }
  # chains, from the parse tree: a chain is an operator expression that isn't the left-hand side of
  # another one with the same operator
  nodes <- attr(tt, "nodes")
  node_row <- function(id) match(id, nodes$id)
  left_child <- function(id) {
    r <- node_row(id)
    kids <- nodes[nodes$parent == id & !nodes$terminal & nodes$first == nodes$first[r], ]
    if (nrow(kids)) kids$id[1] else NA
  }
  add_chains <- function(ops, keep_chain, kind = "chain", style = "chain", site_role = "pipe") {
    op_expr <- tt$parent[ops]
    for (e in op_expr) {
      q <- nodes$parent[node_row(e)]
      if (q %in% op_expr && identical(left_child(q), e)) {
        next
      }
      ps <- integer(0)
      node <- e
      repeat {
        ps <- c(ops[match(node, op_expr)], ps)
        lc <- left_child(node)
        if (is.na(lc) || !lc %in% op_expr) {
          break
        }
        node <- lc
      }
      r <- node_row(e)
      first <- nodes$first[r]
      last <- nodes$last[r]
      bounds <- c(first - 1, ps, last + 1)
      if (!keep_chain(bounds[-length(bounds)] + 1)) {
        next
      }
      k <- add_con(kind, style, first, last)
      items[[k]] <<- map2_dbl(bounds[-length(bounds)] + 1, bounds[-1] - 1, width_of)
      for (p in ps) {
        add_site(p + 1, k, site_role)
      }
      spaced_plus[ps] <<- tt$token[ps] == "'+'"
    }
  }
  pipes <- which((tt$token == "SPECIAL" & tt$text == "%>%") | tt$token == "PIPE")
  if (length(pipes)) {
    add_chains(pipes, function(starts) TRUE)
  }
  # a `+` expression is a ggplot chain if one of its terms calls ggplot(), geom_*(), theme(), ...
  pluses <- which(tt$token == "'+'" & tt$parent %in% nodes$id[!nodes$terminal])
  pluses <- pluses[map_lgl(pluses, function(p) {
    sib <- nodes[nodes$parent == tt$parent[p], ]
    nrow(sib) == 3
  })]
  if (length(pluses)) {
    add_chains(pluses, function(starts) {
      any(tt$token[starts] == "SYMBOL_FUNCTION_CALL" & str_detect(tt$text[starts], ggplot_calls))
    })
    # `+` is also spaced in a two-sided formula, `y ~ a + b`, but not in a purrr lambda `~.x+1`
    in_formula <- function(id) {
      while (!is.na(id) && id > 0) {
        kid_rows <- nodes[nodes$parent == id, ]
        kids <- kid_rows$token[order(kid_rows$first)]
        if (length(kids) == 3 && kids[2] == "'~'") {
          return(TRUE)
        }
        if ("'{'" %in% kids) {
          return(FALSE)
        }
        id <- nodes$parent[node_row(id)]
      }
      FALSE
    }
    formula_plus <- pluses[!spaced_plus[pluses]]
    spaced_plus[formula_plus] <- map_lgl(tt$parent[formula_plus], in_formula)
  }
  # conditions: a run of the same logical operator. Loosest operators first, so that in `a & b | c` the
  # `|` is decided before the `&` (both start at the same token)
  for (op in logical_ops) {
    ops <- which(tt$token == op)
    if (length(ops)) {
      add_chains(ops, function(starts) TRUE, kind = "logic", style = "fill", site_role = "op")
    }
  }
  # { } blocks
  stmt <- statement_starts(tt)
  for (o in which(tt$token == "'{'")) {
    c <- closer[o]
    if (c == o + 1) {
      next
    }
    inner <- (o + 1):(c - 1)
    s <- inner[stmt[inner] & tt$open[inner] == o]
    # statements go on lines of their own, except in a block with one statement that is itself an
    # argument (`tryCatch({x})`, `{{var}}`), which stays on one line if it fits
    is_arg <- (o > 1 && tt$token[o - 1] %in% c("'('", "','", "EQ_SUB", "'{'")) ||
      tt$token[o + 1] == "'{'"
    forced <- length(s) > 0 || !is_arg || any(tt$token[inner] == "COMMENT")
    k <- add_con("brace", "brace", o, c, forced = forced)
    items[[k]] <- numeric(0)
    add_site(o + 1, k, "bopen")
    for (j in s) {
      add_site(j, k, "stmt")
    }
    add_site(c, k, "bclose")
  }
  con <- if (length(con)) {
    data.frame(kind = map_chr(con, "kind"), style = map_chr(con, "style"), hang = map_lgl(con, "hang"),
               first = map_int(con, "first"), last = map_int(con, "last"),
               decide_at = map_int(con, "decide_at"), forced = map_lgl(con, "forced"),
               ncol = map_int(con, "ncol"), last_comma = map_int(con, "last_comma"),
               stringsAsFactors = FALSE)
  } else {
    data.frame(kind = character(0), style = character(0), hang = logical(0), first = integer(0),
               last = integer(0), decide_at = integer(0), forced = logical(0), ncol = integer(0),
               last_comma = integer(0))
  }
  # a comment inside a list or chain, at its own level, puts it one per line
  prev <- c("", tt$token[-n])
  cbreak <- which(tt$nl > 0 & site_of == 0 & (tt$token == "COMMENT" | prev == "COMMENT"))
  con$hard <- map_lgl(seq_len(nrow(con)), function(k) {
    at <- cbreak[cbreak > con$first[k] & cbreak <= con$last[k]]
    level <- if (con$kind[k] == "list") con$first[k] else tt$open[con$first[k]]
    con$kind[k] != "brace" && any(tt$open[at] == level)
  })
  list(con = con, items = items, site_of = site_of, role = role, arg_no = arg_no,
       spaced_eq = spaced_eq, spaced_plus = spaced_plus)
}

# Spacing ---------------------------------------------------------------------

# Two characters that would read as one operator if their tokens touched.
merging_pairs <- c("<-", "->", "<=", ">=", "==", "!=", "&&", "||", "::", "<<", "**", "|>", "=>", ">>")

# Set the spaces between tokens on the same line.
ystyle_spaces <- function(tt, cons) {
  n <- nrow(tt)
  tk <- tt$token
  tx <- tt$text
  prev <- c("", tk[-n])
  # every gap is decided here, never taken from the code as written (except before a comment)
  sp <- integer(n)
  after <- function(mask) {
    i <- which(mask) + 1L
    i[i <= n]
  }
  operand_end <- c("SYMBOL", "NUM_CONST", "STR_CONST", "NULL_CONST", "')'", "']'", "'}'", "SLOT",
                   "NEXT", "BREAK")
  unary <- (tk %in% c("'-'", "'+'", "'~'") & !prev %in% operand_end) | tk == "'!'"
  # spaced: assignment, logical operators, pipes and other %op%s, binary `~`, and `+` in ggplot chains;
  # everything else (comparisons, arithmetic, `!`) is tight
  spaced <- (tk %in% c("LEFT_ASSIGN", "RIGHT_ASSIGN", "EQ_ASSIGN", "AND", "OR", "AND2", "OR2", "PIPE",
                       "SPECIAL", "IN", "'~'") | cons$spaced_plus) & !unary
  tight <- tk %in% c("'$'", "'@'", "NS_GET", "NS_GET_INT", "'^'", "':'")
  eq <- tk %in% c("EQ_SUB", "EQ_FORMALS")
  sp[spaced] <- 1L
  sp[after(spaced)] <- 1L
  sp[after(unary)] <- 0L
  sp[tight] <- 0L
  sp[after(tight)] <- 0L
  eq_sp <- as.integer(cons$spaced_eq[eq])
  sp[eq] <- eq_sp
  sp[which(eq) + 1L] <- eq_sp
  sp[tk == "','"] <- 0L
  sp[tk == "';'"] <- 0L
  sp[after(tk == "';'")] <- 1L
  sp[after(tk == "','")] <- 0L
  sp[tk == "ELSE"] <- 1L
  sp[after(tk == "ELSE")] <- 1L
  sp[after(tk == "REPEAT")] <- 1L
  # braces: `) {`, `{x}` with no inner spaces
  sp[tk == "'{'"] <- 1L
  sp[after(tk == "'{'")] <- 0L
  sp[tk == "'}'"] <- 0L
  # a brace-less body on its head's line: `if (a) b`, `function(x) x`
  heads <- which(prev == "')'")
  body <- heads[map_lgl(heads, function(i) is_body_break(tt, i))]
  sp[body] <- 1L
  # brackets
  sp[after(tk %in% c("'('", "'['", "LBB"))] <- 0L
  sp[tk %in% c("')'", "']'", "'['", "LBB")] <- 0L
  call_paren <- tk == "'('" & (prev %in% c("SYMBOL_FUNCTION_CALL", "FUNCTION", "'\\\\'", "']'") |
                                 (prev == "')'" & !seq_len(n) %in% body))
  sp[call_paren] <- 0L
  sp[tk == "'('" & prev %in% c("IF", "FOR", "WHILE")] <- 1L
  # `({`, and purrr lambdas `~{`
  sp[tk == "'{'" & prev %in% c("'('", "'['", "LBB", "'~'")] <- 0L
  # comments keep their distance from code, at least one space
  sp[tk == "COMMENT"] <- pmax(tt$sp[tk == "COMMENT"], 1L)
  # never let two tokens merge into one
  last_ch <- str_sub(c("", tx[-n]), -1)
  first_ch <- str_sub(tx, 1, 1)
  merge <- (word_end(last_ch) & word_end(first_ch)) | paste0(last_ch, first_ch) %in% merging_pairs
  sp[merge & sp == 0L] <- 1L
  sp[1] <- 0L
  tt$sp <- ifelse(tt$nl > 0, 0L, sp)
  # `}` and `else` go on one line
  join_else <- tk == "ELSE" & prev == "'}'"
  tt$nl[join_else] <- 0L
  tt$sp[join_else] <- 1L
  tt
}

# Layout ----------------------------------------------------------------------

# One pass, left to right: each argument list, chain or `{ }` block gets its layout ("one", "fill",
# "per" or "rows") when the pass reaches it, from the columns already laid out to its left; its sites
# are then broken accordingly. A list that would start past 60% of `width` hangs: it breaks after `(`.
ystyle_wrap <- function(tt, cons, width, hard_width, short_arg, short_verb, widow, indent_by) {
  n <- nrow(tt)
  con <- cons$con
  site_of <- cons$site_of
  role <- cons$role
  is_site <- site_of > 0
  # sites that can ever break (a non-hanging list never breaks after its opener or before its closer)
  breakable <- is_site & (role %in% c("comma", "pipe", "op") | con$hang[pmax(site_of, 1L)])
  written_nl <- tt$nl
  # every site starts joined; the pass re-inserts the breaks it needs
  tt$nl[is_site] <- 0L
  tt$sp[is_site] <- ifelse(role[is_site] %in% c("pipe", "op"), 1L, 0L)
  mode <- rep("one", nrow(con))
  hanging <- logical(nrow(con))
  # blocks that always go one statement per line are broken up front, so the lists around them see it
  block_break <- function(i) if (role[i] == "stmt") max(written_nl[i], 1L) else 1L
  forced <- which(con$kind == "brace" & con$forced)
  mode[forced] <- "per"
  for (i in which(is_site & site_of %in% forced)) {
    tt$nl[i] <- block_break(i)
  }
  will_hang_list <- function(k) {
    to <- if (con$hang[k]) con$last[k] else con$last_comma[k]
    con$kind[k] == "list" && to > 0 && any(tt$nl[con$first[k]:to] > 0)
  }
  # opener sites of hanging lists that will surely go one per line: a filled chunk ends there
  will_hang <- logical(n)
  for (k in which(con$kind == "list" & con$hang)) {
    if (will_hang_list(k)) {
      will_hang[is_site & site_of == k & role == "open"] <- TRUE
    }
  }
  deep_col <- 0.6 * width
  decide_at <- split(seq_len(nrow(con)), factor(con$decide_at, levels = seq_len(n)))
  fill_ends <- split(seq_len(nrow(con)), factor(con$last, levels = seq_len(n)))
  multiline <- str_detect(tt$text, "\n")
  nchars <- ifelse(multiline, Inf, nchar(tt$text))
  base <- attr(tt, "base_indent") %||% 0L
  col <- integer(n)
  ends <- integer(n)
  line_ind <- integer(n)
  cur_ind <- base
  pos <- base
  encloses <- function(k, l) con$first[k] <= con$first[l] && con$last[k] >= con$last[l]
  # end column of the run from token `from` (starting at `start`) that stays on one line if every
  # undecided site is joined: through token `through`, then on to the next break or site
  run_end <- function(from, start, through) {
    p <- start + nchars[from]
    j <- from + 1L
    while (j <= n) {
      if (j > through && (tt$nl[j] > 0 || breakable[j])) {
        break
      }
      if (tt$nl[j] > 0) {
        return(Inf)
      }
      p <- p + tt$sp[j] + nchars[j]
      j <- j + 1L
    }
    p
  }
  # end column of a filled chunk starting at site i of construct l: up to the next site of l or of a
  # construct around it, or the next line break
  chunk_end <- function(i, l, start) {
    p <- start + nchars[i]
    j <- i + 1L
    while (j <= n && tt$nl[j] == 0 && !(breakable[j] && encloses(site_of[j], l)) && !will_hang[j]) {
      p <- p + tt$sp[j] + nchars[j]
      j <- j + 1L
    }
    p
  }
  # TRUE if the term of condition l that ends before site i has a line break in it
  term_broken <- function(i, l) {
    before <- con$first[l]:(i - 1L)
    term <- max(con$first[l], before[site_of[before] == l])
    i - 1L > term && any(tt$nl[(term + 1L):(i - 1L)] > 0)
  }
  decide <- function(l, fits_end) {
    w <- cons$items[[l]]
    short <- all(w <= if (con$kind[l] == "chain") short_verb else short_arg)
    fits_w <- fits_end <= width
    fits_h <- fits_end <= hard_width
    # a line break inside any argument but the last puts a list one per line, and inside any argument
    # at all, a hanging list (`list()` of R6 members)
    if (will_hang_list(l)) {
      return("per")
    }
    switch(con$style[l],
      # a chain with one pipe stays on one line if it fits within width
      chain = if ((short && fits_h) || (length(w) == 2 && fits_w)) "one" else "per",
      item = if (short && fits_h) "one" else "per",
      sig = if ((short && fits_h) || fits_w) "one" else if (short) "fill" else "per",
      fill = if ((short && fits_h) || fits_w) "one" else "fill",
      "one"
    )
  }
  for (i in seq_len(n)) {
    if (is_site[i]) {
      l <- site_of[i]
      r <- role[i]
      joined_at <- pos + tt$sp[i]
      want <- if (con$kind[l] == "brace") {
        mode[l] == "per"
      } else if (r == "open" && hanging[l]) {
        TRUE
      } else {
        switch(mode[l],
          per = r %in% c("comma", "pipe", "op") || con$hang[l],
          # a condition also breaks after a term that itself took more than one line
          fill = (r %in% c("comma", "op") && chunk_end(i, l, joined_at) > width) ||
            (r == "op" && term_broken(i, l)),
          # tribble(): one row per line
          rows = r != "comma" || cons$arg_no[i] %% con$ncol[l] == 0,
          FALSE
        )
      }
      if (want && con$kind[l] == "brace") {
        tt$nl[i] <- block_break(i)
        tt$sp[i] <- 0L
      } else if (want) {
        tt$nl[i] <- 1L
        broken_at <- line_indent(tt, i, col, line_ind, base, indent_by)
        # only break if it moves the text left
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
    ends[i] <- pos
    for (l in decide_at[[i]]) {
      if (con$kind[l] == "brace") {
        # a block with one statement stays on its line if it fits: `if (a) {b}`
        if (!con$forced[l]) {
          mode[l] <- if (run_end(i, col[i], con$last[l]) <= width) "one" else "per"
        }
        next
      }
      mode[l] <- if (con$hard[l]) {
        "per"
      } else if (con$style[l] == "rows") {
        "rows"
      } else {
        decide(l, run_end(i, col[i], con$last[l]))
      }
      # a list that starts far right and doesn't fit hangs instead of making a narrow column
      hanging[l] <- con$kind[l] == "list" && mode[l] != "one" && col[i] + 1 > deep_col
    }
    # no widows: a filled list's short last line joins the line above if it stays within hard_width
    # (not a condition's: those keep to width)
    for (l in fill_ends[[i]]) {
      if (mode[l] != "fill" || con$kind[l] == "logic") {
        next
      }
      first <- con$first[l]
      broken <- which(is_site & site_of == l & tt$nl > 0 & seq_len(n) > first & seq_len(n) <= i)
      if (!length(broken)) {
        next
      }
      s <- max(broken)
      if (any(tt$nl[seq_len(i - s) + s] > 0)) {
        next
      }
      line_end <- run_end(i, col[i], i)
      joined_col <- ends[s - 1]
      if (line_end - col[s] <= widow * width && joined_col + line_end - col[s] <= hard_width) {
        delta <- joined_col - col[s]
        tt$nl[s] <- 0L
        tt$sp[s] <- 0L
        col[s:i] <- col[s:i] + delta
        ends[s:i] <- ends[s:i] + delta
        line_ind[s:i] <- line_ind[s - 1]
        cur_ind <- line_ind[s - 1]
        pos <- pos + delta
      }
    }
  }
  tt
}
