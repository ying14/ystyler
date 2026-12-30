long_code <- "library(tidyverse)\n\n# Long vectors and nested lists\ndat <- list(id=c(101,102,103,104,105,106,107,108),\n            group=c(\"A\",\"B\",\"A\",\"C\",\"B\",\"A\",\"C\",\"B\"),\n            value=c(12.5,18.2,NA,24.1,16.8,19.3,27.4,NA))\n\n# Multiline function definition with defaults\nsummarize_data <- function(data, group_var=\"group\", value_var=\"value\",\n                           min_n=2, remove_missing=TRUE, verbose=FALSE) {\n  if (remove_missing) { data <- data %>% filter(!is.na(.data[[value_var]])) }\n  result <- data %>% group_by(.data[[group_var]]) %>%\n    summarise(n=n(), mean=mean(.data[[value_var]]), sd=sd(.data[[value_var]]), .groups=\"drop\") %>%\n    filter(n >= min_n) %>% mutate(se=sd/sqrt(n), lower=mean-qnorm(0.975)*se, upper=mean+qnorm(0.975)*se)\n  if (verbose) {\n    for (i in seq_len(nrow(result))) {\n      if (is.finite(result$mean[i])) {\n        message(sprintf(\"Group %s: mean = %.2f (n = %d)\", result[[group_var]][i], result$mean[i], result$n[i]))\n      } else { warning(\"Non-finite mean encountered.\") }\n    }\n  }\n  result\n}\n\n# Nested loops, conditionals, and multiline calls\nanalyze <- function(data, thresholds=c(10,20,30)) {\n  out <- list()\n  for (t in thresholds) {\n    for (g in unique(data$group)) {\n      d <- data %>% filter(group == g, !is.na(value)) %>%\n        mutate(category=if_else(value >= t, \"high\", \"low\"))\n      if (nrow(d) > 0) { out[[paste(g,t,sep=\"_\")]] <- summarize_data(d, group_var=\"category\", min_n=1, verbose=TRUE) }\n    }\n  }\n  out\n}\n\n# Anonymous functions, nested calls, and long expressions\nresult <- as_tibble(dat) %>%\n  mutate(label=map_chr(group, ~ if (.x == \"A\") { \"Control\" } else if (.x == \"B\") { \"Experimental\" } else { \"Reference\" })) %>%\n  group_by(label) %>% summarise(values=list(value), .groups=\"drop\") %>%\n  mutate(stats=map(values, ~ list(mean=mean(.x,na.rm=TRUE), median=median(.x,na.rm=TRUE), n=sum(!is.na(.x)))))\n\nprint(summarize_data(as_tibble(dat), min_n=1, verbose=TRUE))\nstr(analyze(as_tibble(dat)), max.level=2)"

# small snippets covering the layout rules
snippets <- list(
  nested = "x <- foo(alpha, beta, bar(gamma, delta, epsilon), zeta)",
  pipe = "res <- dat %>% filter(x > 1) %>% mutate(y = map(v, function(z) {\n list(a = mean(z), b = sd(z))\n})) %>% arrange(y)",
  comments = "f(a, # first\n  b,\n  # own line\n  c)",
  blank = "list(a = 1,\n\n     b = 2)",
  brackets = "x[[i]][j, k] <- y[[list(aa, bb, cc)[[1]]]]",
  strings = "paste(\"one\nline two\", alpha, beta)",
  ifelse = "if (a) {\n  b(x, y)\n} else if (c) {\n  d\n} else {\n  e\n}",
  bodyless = "f <- function(x)\n  x + 1",
  ggplot = "ggplot(d, aes(x, y)) + geom_point(size = 2) + facet_wrap(~ g) + theme_bw()",
  formula = "lm(y ~ a + b + c, data = d, weights = w)",
  empty_arg = "x[, 1]; x[1, ]; f(a, , b)",
  semicolons = "a <- 1; b <- c(1, 2, 3); d <- a + b"
)

# the original oneline cases (from data-raw/oneline_testing.R)
oneline_cases <- list(
  "original case" = "var1 <- 1\nvar2 <- 2\nadd <- function(x, y) {\n  answer <- var1 + var2\n  return(answer)\n}\nvar3 <- add(var1,var2)\nprint(var3 < -1)",
  "`x < -1` keeps space; `x<-1` stays assignment" = "x <- 1\ny <- x < -1\nz <- x<-1\nc(y, z)",
  "comment in between"                           = "x <- 1\ny <- x <  # a comment in between\n  -1\ny",
  "`repeat break` does not become `repeatbreak`" = "x <- 0\nrepeat break\nx",
  "`1 else 2` keeps the space after the number" = "f <- function(x) if (x) 1 else 2\nf(FALSE)",
  "double negation / double `!` are not merged"="x <- 1\nz <- - -x\nw <- !!TRUE\nc(z, w)",
  "`switch` fall-through (`a = ,`) survives"="f <- function(x) switch(x,\n a = ,\n b = 'ab',\n 'other')\nf('a')",
  "native pipe and `\\(x)` lambda"="f <- \\(x) x |> sqrt()\nf(4)",
  "`=` assignment followed by a negative number"="x = -1\ny <- x\ny",
  "newline after if (...) and before else" = "f <- function(x) {\n  if (x)\n    1\n  else\n    2\n}\nf(TRUE)",
  "newline after function(...)"            = "f <- function(x)\n  x + 1\nf(1)",
  "brace on the next line"                 = "f <- function(x)\n{\n  x + 1\n}\nf(1)",
  "newline after for (...)"                = "s <- 0\nfor (i in 1:3)\n  s <- s + i\ns",
  "explicit ; followed by a newline"        = "x <- 1;\ny <- 2\nx + y",
  "explicit ; inside a block"               = "f <- function() {\n  a <- 1;\n  b <- 2\n  a + b\n}\nf()",
  "operator at the start of a line"         = "x <- (1\n  + 2)\nx",
  "operator starting a line inside a call"  = "x <- sum(1,\n  2\n  + 3)\nx",
  "newline INSIDE a string literal is preserved (value unchanged)" = "x <- 'a\nb'\nnchar(x)",
  "irregular spacing collapses"              = "x   <-   5\ny <- if    (x   >   1)    'a'   else   'b'\ny"
)
