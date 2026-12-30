test_that("a selection that starts mid-line is measured from its real column", {
  # starts at column 9, as in `result <- f(...)`
  sel <- "f(alpha, beta, gamma, delta)"
  out <- restyle_selection(sel, 9L, wrap_text, width = 30L)
  lines <- str_split(out, "\n")[[1]]
  expect_equal(lines[1], "f(alpha,beta,gamma,")
  expect_equal(lines[2], "          delta)")
  expect_true(all(nchar(lines) + c(8L, rep(0L, length(lines) - 1L)) <= 30L))
})

test_that("a selection that starts at column 1 keeps its indent", {
  out <- restyle_selection(c("  x <- 1", "  y <- 2"), 1L, oneline_text)
  expect_equal(out, "  x<-1;y<-2")
})

test_that("a trailing line break is kept", {
  expect_equal(restyle_selection("x <- 1\ny <- 2\n", 1L, oneline_text), "x<-1;y<-2\n")
  expect_equal(restyle_selection("x <- 1\ny <- 2", 1L, oneline_text), "x<-1;y<-2")
})

test_that("comments can be kept or dropped", {
  sel <- "x <- 1 # one\ny <- 2\n"
  expect_equal(restyle_selection(sel, 1L, oneline_text, keep_comments = TRUE), "x<-1 # one\ny<-2\n")
  expect_equal(restyle_selection(sel, 1L, oneline_text, keep_comments = FALSE), "x<-1;y<-2\n")
})
