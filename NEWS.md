# ystyler (development version)

* `oneline_text()` and `wrap_text()` replace the styler-based `style_text_oneline()` and
  `style_text_wrap()`, which are removed along with the other styler rule functions.
* New RStudio addins: "One line", "One line, drop comments" and "Wrap to console width". They
  replace the old oneline and wrap-to-40/1-character addins.
* New `ystyle_text()` restyles code in Ying's style: braces on `if`/`else` bodies (`add_braces()`),
  tight spacing, and a layout for each argument list and `%>%` chain (one line, filled, or one per
  line) decided from the rules in the style interview. New "Ystyle" addin.
* `wrap_text()` and `oneline_text()` keep blank lines at the start and end of the code. A value
  continued on the next line after `name =` is indented one more level.
* `ystyle_text()` now decides the whole layout by rule, so it gives the same result before and after
  `oneline_text()`: `;` becomes a line break, every `{ }` block puts its statements on lines of their
  own, comparisons and arithmetic are tight while `=` as assignment and `%op%`s are spaced, `+` is
  spaced in formulas and ggplot chains (which wrap like pipes), a list holding a comment goes one per
  line, `tribble()` goes one row per line, and a list that starts far right hangs after `(`.
* `ystyle_text()` and the "Ystyle" addin now wrap to the console width by default, with
  `hard_width` at 1.2 times `width`, instead of a fixed 100 and 120.
* `ystyle_text()` breaks long conditions after `&`, `|`, `&&` and `||`.
* `ystyle_text()` and `wrap_text()` keep the indent of a continued statement when a comment follows the
  operator, as in `a %>% # note`.
