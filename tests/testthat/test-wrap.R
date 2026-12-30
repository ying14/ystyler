widths <- c(1, 20, 30, 50, 80, 120)

test_that("wrap_text keeps the program and is idempotent at every width", {
  for (code in c(snippets, list(long_code))) {
    for (w in widths) {
      out <- wrap_text(code, w)
      expect_true(same_program(code, out))
      expect_identical(wrap_text(out, w), out)
    }
  }
})

test_that("rewrapping depends only on the final width", {
  for (code in c(snippets, list(long_code))) {
    for (w1 in widths) {
      for (w2 in widths) {
        expect_identical(wrap_text(wrap_text(code, w1), w2), wrap_text(code, w2))
      }
    }
  }
})

test_that("nested calls align under their own paren", {
  expect_identical(wrap_text(snippets$nested, 30), c(
    "x <- foo(alpha,beta,",
    "         bar(gamma,delta,",
    "             epsilon),zeta)"
  ))
})

test_that("pipes continue one level in, and brace bodies are indented", {
  expect_identical(wrap_text(snippets$pipe, 50), c(
    "res <- dat %>% filter(x > 1) %>%",
    "  mutate(y = map(v,function(z) {",
    "    list(a = mean(z),b = sd(z))",
    "  })) %>% arrange(y)"
  ))
})

test_that("comments and blank lines stay where they are", {
  out <- wrap_text(snippets$comments, 80)
  expect_identical(out, c("f(a, # first", "  b,", "  # own line", "  c)") %>%
                     wrap_text(80))
  expect_match(out[1], "# first$")
  expect_identical(wrap_text(snippets$blank, 80), c("list(a = 1,", "", "     b = 2)"))
})

test_that("short code is joined onto one line", {
  expect_identical(wrap_text("foo(a,\n    b,\n    c)", 80), "foo(a,b,c)")
  expect_identical(wrap_text("foo(a,\n    b)", 80, comma_space = 1), "foo(a, b)")
})

test_that("lines fit when the pieces are short enough", {
  expect_lte(max(nchar(wrap_text(snippets$nested, 30))), 30)
})

test_that("the indent of the first line is kept", {
  expect_identical(wrap_text("    foo(alpha, beta)", 15), c("    foo(alpha,", "        beta)"))
})

test_that("unparseable code gives a clear error", {
  expect_error(wrap_text("foo(", 80), "parse")
})

test_that("multi-line strings are left exactly as they are", {
  code <- "x <- f(\"select *\n   \n  from t\", alpha, beta)"
  out <- wrap_text(code, 10)
  expect_true(same_program(code, out))
  expect_true("   " %in% out)
})

test_that("parse errors with braces in the message are reported", {
  expect_error(wrap_text("f <- function(x) {", 80), "parse")
})

test_that("a body is indented from where its head starts, not from a wrapped signature", {
  code <- "f <- function(alpha, beta, gamma, delta) {\n  x <- 1\n  if (alpha > beta && gamma > delta) {\n    y\n  }\n}"
  expect_identical(wrap_text(code, 30), c(
    "f <- function(alpha,beta,",
    "              gamma,delta) {",
    "  x <- 1",
    "  if (alpha > beta && gamma > delta) {",
    "    y",
    "  }",
    "}"
  ))
})
