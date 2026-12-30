lines_of <- function(...) c(...)
# these tests were written for width 100; pin it so they don't depend on the console width
ystyle_text <- function(text, width = 100L, ...) {
  ystyler::ystyle_text(text, width = width, ...)
}

test_that("width defaults to the console width, and hard_width to 1.2 times width", {
  code <- "x <- some_function(alpha_value,beta_value,gamma_value,delta_value)"
  style_at <- function(w) {
    old <- options(cli.width = w)
    on.exit(options(old))
    ystyler::ystyle_text(code)
  }
  expect_equal(style_at(100), code)
  expect_equal(style_at(40), ystyler::ystyle_text(code, width = 40, hard_width = 48))
  expect_equal(style_at(40), c("x <- some_function(alpha_value,", "                   beta_value,",
                              "                   gamma_value,", "                   delta_value)"))
})

test_that("signatures: one per line when a parameter is long, one line when all are short", {
  long_sig <- paste0("dada2_pipeline <- function(pooldirs, targetdir, dbname = \"refseq_rna\", include.taxid = FALSE, ",
                     "phylo.tree = TRUE, envir = parent.frame()) {\n  x\n}")
  expect_equal(ystyle_text(long_sig), lines_of(
    "dada2_pipeline <- function(pooldirs,",
    "                           targetdir,",
    "                           dbname=\"refseq_rna\",",
    "                           include.taxid=FALSE,",
    "                           phylo.tree=TRUE,",
    "                           envir=parent.frame()) {",
    "  x",
    "}"))
  short_sig <- c("pull_in_mrn_chunks <- function(mrns,", "  fn=NULL,", "  expr=NULL,", "  chunk.size=NULL,",
                 "  n.groups=NULL,", "  ...) {", "  1", "}")
  expect_equal(ystyle_text(short_sig), lines_of(
    "pull_in_mrn_chunks <- function(mrns,fn=NULL,expr=NULL,chunk.size=NULL,n.groups=NULL,...) {",
    "  1",
    "}"))
})

test_that("mutate() goes one per line once an argument is long, even when it fits", {
  expect_equal(ystyle_text("      mutate(table=paste0(tolower(creator),\".\",name),access=as.logical(access))"),
               lines_of("      mutate(table=paste0(tolower(creator),\".\",name),",
                        "             access=as.logical(access))"))
  expect_equal(ystyle_text("mutate(a = 1,\n       b = x + y)"), "mutate(a=1,b=x+y)")
})

test_that("short arguments stay on one line up to the hard width", {
  x <- "              med_class_all = paste2(ndc.class.epc,ndc.class.cs,ndc.class.ext,ndc.class.moa,ndc.class.pe,sep=\"|\")"
  expect_gt(nchar(x), 100)
  expect_equal(ystyle_text(x), x)
})

test_that("fill lists are filled to the width, without a widow last line", {
  x <- paste0("bk.annotations <- read_tsv(bk.blast.file,col_names=c(\"qseqid\",\"sseqid\",\"pident\",\"length\",",
              "\"mismatch\",\"gapopen\",\"qstart\",\"qend\",\"sstart\",\"send\",\"evalue\",\"bitscore\",\"qlen\",\"slen\"))")
  expect_equal(ystyle_text(x), lines_of(
    "bk.annotations <- read_tsv(bk.blast.file,",
    "                           col_names=c(\"qseqid\",\"sseqid\",\"pident\",\"length\",\"mismatch\",\"gapopen\",",
    "                                       \"qstart\",\"qend\",\"sstart\",\"send\",\"evalue\",\"bitscore\",\"qlen\",\"slen\"))"))
  expect_equal(ystyle_text("x <- list(yt.pal,\n          yt.pal,\n          phage.virus.palette)"),
               "x <- list(yt.pal,yt.pal,phage.virus.palette)")
})

test_that("chains: one line if short, otherwise break after every pipe", {
  p1 <- "  seqtab <- rowSums(seqtab) %>% as.data.frame() %>% setNames(\"seqtab\") %>% rownames_to_column(\"sample\")"
  expect_equal(ystyle_text(p1), p1)
  expect_equal(ystyle_text("  physub <- ssub$sample %>%\n    prune_samples(phy) %>%\n    phy.collapse()"),
               "  physub <- ssub$sample %>% prune_samples(phy) %>% phy.collapse()")
  expect_equal(ystyle_text("  dict <- oligos %>% select(barcode,sample_name) %>%\n    mutate(barcode=str_replace(barcode,\"\\t\",\"\"))"),
               lines_of("  dict <- oligos %>%",
                        "    select(barcode,sample_name) %>%",
                        "    mutate(barcode=str_replace(barcode,\"\\t\",\"\"))"))
  # a chain with one pipe stays on one line if it fits
  one_pipe <- "      data <- data %>% mutate(drug_name=drug_name_route)"
  expect_equal(ystyle_text(one_pipe), one_pipe)
})

test_that("case_when() one per line uses a hanging indent", {
  x <- "out <- case_when(x == 1 ~ \"one\", x == 2 ~ \"two\", is.na(x) ~ \"missing value here\", TRUE ~ \"other\")"
  expect_equal(ystyle_text(x), lines_of(
    "out <- case_when(",
    "  x==1 ~ \"one\",",
    "  x==2 ~ \"two\",",
    "  is.na(x) ~ \"missing value here\",",
    "  TRUE ~ \"other\"",
    ")"))
})

test_that("rename tables keep `=` spaced and go one per line", {
  expect_equal(ystyle_text("x <- select(tbl, is_prn=OO_IS_PRN, is_suspended=OO_IS_SUSP, admit_number=OO_ADM_NUM)"),
               lines_of("x <- select(tbl,",
                        "            is_prn = OO_IS_PRN,",
                        "            is_suspended = OO_IS_SUSP,",
                        "            admit_number = OO_ADM_NUM)"))
  expect_equal(ystyle_text("select(a = b, c)"), "select(a=b,c)")
})

test_that("R6 classes keep `=` spaced", {
  x <- c("census_data <- R6Class(\"census_data\",inherit=patient_data,public=list(",
         "  mrn=NA,", "  pull=function(x=1) {", "    f(a = 1)", "  }", "))")
  expect_equal(ystyle_text(x), c("census_data <- R6Class(\"census_data\",inherit = patient_data,public = list(",
                                 "  mrn = NA,", "  pull = function(x=1) {", "    f(a=1)", "  }", "))"))
})

test_that("spacing", {
  expect_equal(ystyle_text("y <- x[x > 1 & !is.na(x),] ; z <- -x + y * 2 ; w <- ~ a + b ; f(a = -1, b = !c)"),
               c("y <- x[x>1 & !is.na(x),]", "z <- -x+y*2", "w <- ~a+b", "f(a=-1,b=!c)"))
  expect_equal(ystyle_text("for(i in 1:n) g( i )"), "for (i in 1:n) g(i)")
  expect_equal(ystyle_text("x <- y %>% f(a=1)|>g() %in% h"), "x <- y %>% f(a=1) |> g() %in% h")
  # `=` as assignment is spaced; comparisons and arithmetic are tight
  expect_equal(ystyle_text("a=1\nb = a == 2 / 3 - 1"), c("a = 1", "b = a==2/3-1"))
  # `+` is spaced in formulas and ggplot chains
  expect_equal(ystyle_text("fit <- lm(y~a+b,data=d)"), "fit <- lm(y ~ a + b,data=d)")
  expect_equal(ystyle_text("p <- ggplot(d,aes(x,y))+geom_point()"), "p <- ggplot(d,aes(x,y)) + geom_point()")
  # comments keep their distance
  expect_equal(ystyle_text("x <- 1   # note"), "x <- 1   # note")
})

test_that("braces are added to if/else bodies that are statements", {
  expect_equal(add_braces("if (a) b else c"), "if (a) {b} else {c}")
  expect_equal(add_braces("x <- if (a) b else c"), "x <- if (a) b else c")
  expect_equal(add_braces("f(if (a) b)"), "f(if (a) b)")
  expect_equal(add_braces("if (done) return(y)"), "if (done) return(y)")
  expect_equal(add_braces("if (done) return(y) else z"), "if (done) {return(y)} else {z}")
  expect_equal(add_braces(c("f <- function(x) {", "  if (x > 1)", "    y <- 2", "  else if (x < 0) y <- 3 else y <- 4",
                            "  y", "}")),
               c("f <- function(x) {", "  if (x > 1) {", "    y <- 2", "  } else if (x < 0) {y <- 3} else {y <- 4}",
                 "  y", "}"))
  # a comment after a body stays after it
  expect_equal(add_braces(c("if (a) b # why", "z")), c("if (a) {b} # why", "z"))
  expect_equal(add_braces(c("{", "  if (a)", "    b # why", "  else c", "}")),
               c("{", "  if (a) {", "    b # why", "  } else {c}", "}"))
  # nested: the inner if becomes a statement once the outer body is braced
  expect_equal(add_braces("if (a) if (b) c else d"), "if (a) {if (b) {c} else {d}}")
})

test_that("{ } blocks put their statements on lines of their own", {
  expect_equal(ystyle_text("f<-function(x){x}\nif(a){b}else{c}"),
               c("f <- function(x) {", "  x", "}", "if (a) {", "  b", "} else {", "  c", "}"))
  expect_equal(ystyle_text("res <- map(values, function(v) {list(mean = mean(v), n = length(v))})"),
               c("res <- map(values,function(v) {", "  list(mean=mean(v),n=length(v))", "})"))
  expect_equal(ystyle_text("while (x) {x <- f(x)}"), c("while (x) {", "  x <- f(x)", "}"))
  expect_equal(ystyle_text("y <- map(x, ~ {.x + 1})"), c("y <- map(x,~{", "  .x+1", "})"))
  # a block that is an argument, with one statement, stays on one line if it fits
  expect_equal(ystyle_text("res <- tryCatch({read_csv(f)}, error = function(e) NULL)"),
               "res <- tryCatch({read_csv(f)},error=function(e) NULL)")
  expect_equal(ystyle_text("g <- function(x) f({{x}})"), "g <- function(x) f({{x}})")
  # the guard `if (cond) return(x)` stays as it is
  expect_equal(ystyle_text("g <- function(x) {\n  if (is.null(x)) return(NULL)\n  x\n}"),
               c("g <- function(x) {", "  if (is.null(x)) return(NULL)", "  x", "}"))
})

test_that("statements joined with `;` go on lines of their own", {
  expect_equal(ystyle_text("a <- 1; b <- 2 # two"), c("a <- 1", "b <- 2 # two"))
  expect_equal(ystyle_text("f <- function() {a <- 1; a}"), c("f <- function() {", "  a <- 1", "  a", "}"))
})

test_that("a comment puts a list one per line", {
  expect_equal(ystyle_text(c("f(a, # first", "  b, c)")), c("f(a, # first", "  b,", "  c)"))
  expect_equal(ystyle_text(c("lst <- list(a=1, # first", "b=2,c=3)")),
               c("lst <- list(", "  a=1, # first", "  b=2,", "  c=3", ")"))
})

test_that("ggplot chains break after every `+` when they don't fit", {
  x <- "p <- ggplot(d,aes(x,y))+geom_point(size=2)+facet_wrap(~g)+theme_bw()+labs(title='A fairly long title here')"
  expect_equal(ystyle_text(x), c("p <- ggplot(d,aes(x,y)) +", "  geom_point(size=2) +", "  facet_wrap(~g) +",
                                 "  theme_bw() +", "  labs(title='A fairly long title here')"))
})

test_that("tribble() goes one row per line", {
  expect_equal(ystyle_text("dict <- tribble(~organism,~label,'bacterial','16S','fungal','ITS-1')"),
               c("dict <- tribble(", "  ~organism,~label,", "  'bacterial','16S',", "  'fungal','ITS-1'", ")"))
})

test_that("a list that starts far right hangs", {
  x <- paste0(strrep(" ", 50), "x <- some_function_name(first_argument_value,second_argument_value,third_argument)")
  expect_equal(ystyle_text(x), c(paste0(strrep(" ", 50), "x <- some_function_name("),
                                 paste0(strrep(" ", 52), "first_argument_value,second_argument_value,third_argument)")))
})

test_that("ystyle doesn't depend on line breaks: it undoes oneline", {
  for (code in c(snippets, list(long_code), oneline_cases)) {
    styled <- ystyle_text(oneline_text(code, keep_comments = FALSE))
    expect_identical(ystyle_text(oneline_text(styled)), styled)
  }
})

test_that("ystyle keeps the program and is stable", {
  for (code in c(snippets, list(long_code))) {
    out <- ystyle_text(code)
    expect_true(same_program(add_braces(code), out))
    expect_identical(ystyle_text(out), out)
  }
})

test_that("blank lines around the code are kept", {
  x <- c("", "x <- 1", "", "")
  expect_equal(ystyle_text(x), x)
  expect_equal(wrap_text(x), x)
  expect_equal(oneline_text(c("", "x <- 1", "y <- 2", "")), c("", "x<-1;y<-2", ""))
})

test_that("the first line's indent is kept", {
  expect_equal(ystyle_text("    x<-f(a = 1)"), "    x <- f(a=1)")
})

test_that("long conditions break after the operator, filled", {
  expect_equal(ystyle_text("d %>% filter(first_condition>=10 & second_condition<=20 & third_condition==30 & other_thing!='a')", width = 60),
               c("d %>%", "  filter(first_condition>=10 & second_condition<=20 &",
                 "         third_condition==30 & other_thing!='a')"))
  expect_equal(ystyle_text("bad <- is.na(first_long_name) & !grepl(pattern,second_long_name) & third_long_name>0", width = 60),
               c("bad <- is.na(first_long_name) &", "  !grepl(pattern,second_long_name) & third_long_name>0"))
  expect_equal(ystyle_text("ok <- a & b | c"), "ok <- a & b | c")
})

test_that("a condition breaks at its loosest operator first", {
  expect_equal(ystyle_text("ok <- first_name>1 & second_name>2 | third_name>3 & fourth_name>4", width = 40),
               c("ok <- first_name>1 & second_name>2 |", "  third_name>3 & fourth_name>4"))
})

test_that("a condition among other arguments is indented past them", {
  expect_equal(ystyle_text("mutate(d,flag=first_long_name<=0.001 | (second_long_name<=0.01 & n>=10),y=2)", width = 50),
               c("mutate(d,", "       flag=first_long_name<=0.001 |", "         (second_long_name<=0.01 & n>=10),",
                 "       y=2)"))
  expect_equal(ystyle_text("if (is.null(first_long_name) || length(second_long_name)==0) {y}", width = 40),
               c("if (is.null(first_long_name) ||", "    length(second_long_name)==0) {", "  y", "}"))
})

test_that("a term that takes more than one line ends its line", {
  expect_equal(ystyle_text("ok <- some_function(first_long_name,second_long_name) & z", width = 40),
               c("ok <- some_function(first_long_name,", "                    second_long_name) &", "  z"))
})

test_that("conditions are stable and round-trip with oneline at narrow widths", {
  code <- c("d %>% filter(aaaa>=10 & (bbbbbb<=20 | ccccc==30) & !is.na(dddddddd) | eeeeee %in% c(1,2,3))",
            "if (aaaaaaaa || bbbbbbbbbbb && ccccccccccccc) {y <- d[d$aaaa>1 & d$bbbb<2,]}")
  for (w in c(30, 50, 80)) {
    y <- ystyle_text(code, width = w)
    expect_equal(ystyle_text(y, width = w), y)
    expect_equal(ystyle_text(oneline_text(y), width = w), y)
  }
})

test_that("a comment after an operator keeps the next line's indent", {
  code <- c("x <- a %>% # why", "  filter(b) %>%", "  # own line", "  mutate(c)")
  expect_equal(ystyle_text(code), code)
  expect_equal(wrap_text(code), code)
})
