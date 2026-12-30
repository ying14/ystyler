run <- function(code) utils::capture.output(eval(parse(text = code), new.env()))

test_that("the original cases keep their program and their output", {
  for (code in oneline_cases) {
    for (kc in c(TRUE, FALSE)) {
      out <- oneline_text(code, keep_comments = kc)
      expect_true(same_program(code, out, comments = kc))
      expect_identical(run(out), run(code))
    }
  }
})

test_that("statements are joined with ; and spaces kept only where needed", {
  expect_identical(oneline_text(oneline_cases[[1]]),
                   "var1<-1;var2<-2;add<-function(x,y){answer<-var1+var2;return(answer)};var3<-add(var1,var2);print(var3< -1)")
  expect_identical(oneline_text("x <- 0\nrepeat break\nx"), "x<-0;repeat break;x")
  expect_identical(oneline_text("f <- function(x) if (x) 1 else 2"), "f<-function(x)if(x)1 else 2")
  expect_identical(oneline_text("x <- 1;\ny <- 2"), "x<-1;y<-2")
})

test_that("a comment ends its line, or is dropped", {
  code <- "x <- 1 # one\n# own line\ny <- 2\nz <- f(a, # arg\n  b)"
  expect_identical(oneline_text(code), c("x<-1 # one", "# own line", "y<-2;z<-f(a, # arg", "b)"))
  expect_identical(oneline_text(code, keep_comments = FALSE), "x<-1;y<-2;z<-f(a,b)")
})

test_that("long results are split into full lines, at statements where possible", {
  code <- paste0("x", 1:200, " <- as.character(", 1:200, ")")
  out <- oneline_text(code, max_chars = 100)
  expect_true(all(nchar(out) <= 100))
  expect_false(any(str_detect(out, "^[;,]")))
  # every line holds whole statements
  expect_true(all(str_detect(out, "\\)$")))
  expect_identical(paste(out, collapse = ";"), oneline_text(code, max_chars = Inf))
})

test_that("a long statement fills lines instead of leaving a short one", {
  code <- c("a <- 1", paste0("b <- c(", paste(1:1500, collapse = ","), ")"), "d <- 2")
  out <- oneline_text(code, max_chars = 4096)
  expect_length(out, 2)
  expect_true(all(nchar(out) <= 4096))
  expect_true(nchar(out[1]) > 4000)
})

test_that("max_chars = Inf gives one line", {
  code <- c("a <- 1", paste0("b <- c(", paste(1:1500, collapse = ","), ")"), "d <- 2")
  expect_length(oneline_text(code, max_chars = Inf), 1)
})

test_that("the long sample keeps its program at several widths", {
  for (w in c(40, 100, 4096)) {
    for (kc in c(TRUE, FALSE)) {
      out <- oneline_text(long_code, keep_comments = kc, max_chars = w)
      expect_true(same_program(long_code, out, comments = kc))
    }
  }
})

test_that("the indent of the first line is kept", {
  expect_identical(oneline_text("    a <- 1\n    b <- 2"), "    a<-1;b<-2")
})

test_that("a closing paren on its own line is not a new statement", {
  expect_identical(oneline_text("x <- list(\n  a = 1,\n  b = 2\n)\ny"), "x<-list(a=1,b=2);y")
  expect_identical(oneline_text("f <- function() {\n  g(\n    a\n  )\n}"), "f<-function(){g(a)}")
})
