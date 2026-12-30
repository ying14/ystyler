# ystyler

Compact, wrap and restyle R code, from the R console or with RStudio addins.

| Function | What it does | RStudio addin |
|---|---|---|
| `ystyle_text()` | Restyles code in Ying Taur's style | Ystyle |
| `wrap_text()` | Wraps code to a width | Wrap to console width |
| `oneline_text()` | Puts code on as few lines as possible | One line; One line, drop comments |
| `add_braces()` | Puts `{ }` around `if`/`else` bodies | |

These functions change only the layout of the code, not what it does (`ystyle_text()` and `add_braces()` also
add braces around `if`/`else` bodies).

## Installation

``` r
remotes::install_github("ying14/ystyler")
```

## RStudio addins

Select some code, then choose an addin from the **Addins** menu. To give one a keyboard shortcut, use
**Tools > Modify Keyboard Shortcuts** and search for its name.

## Examples

### Restyle

``` r
code <- "dat <- raw %>% filter(keep) %>% mutate(table = paste0(tolower(creator), '.', name), access = as.logical(access))
if (nrow(dat) == 0) dat <- NULL else dat <- dat %>% arrange(table)"

cat(ystyle_text(code, width = 80), sep = "\n")
#> dat <- raw %>%
#>   filter(keep) %>%
#>   mutate(table=paste0(tolower(creator),'.',name),
#>          access=as.logical(access))
#> if (nrow(dat)==0) {
#>   dat <- NULL
#> } else {
#>   dat <- dat %>% arrange(table)
#> }
```

The width defaults to that of the console. The layout is decided from the code alone, not from how it was laid
out before. All the rules are in `?ystyle_text`.

### Wrap

``` r
code <- "x <- foo(alpha, beta, gamma(delta, epsilon), zeta) %>% bar(eta, theta)"

cat(wrap_text(code, 30), sep = "\n")
#> x <- foo(alpha,beta,
#>          gamma(delta,epsilon),
#>          zeta) %>%
#>   bar(eta,theta)
```

Wrapping again to another width gives the same result as wrapping the original code.

### One line

``` r
cat(oneline_text("x <- 1\nif (x < 2) {\n  print('yes') # say it\n}", keep_comments = FALSE), sep = "\n")
#> x<-1;if(x<2){print('yes')}
```

By default, comments are kept and each one ends its line. Lines are at most 4096 characters, the most that
RStudio runs from one line with Ctrl+Enter.

## License

GPL-2
