# sampsizer 1.0.0

* Initial release.
* ANOVA results are reported as eta-squared or partial eta-squared and overall
  linear regression as R², as articles report them (the functions still take
  Cohen's f and f²; the app takes eta-squared and R²). Study plans keep the final
  sample size divisible by the number of equal groups.
* G*Power 3.1 procedures: exact correlation (bivariate normal model), linear
  multiple regression (R² deviation from zero and R² increase), logistic and
  Poisson regression, t tests and their Wilcoxon counterparts (A.R.E. method),
  one-way, factorial, repeated-measures and mixed ANOVA, ANCOVA, χ² tests, and
  the exact McNemar test for paired proportions (`ss_mcnemar()`, exact
  unconditional power with both of G*Power's two-tailed alpha-balancing options).
* `ss_power()` and `ss_sensitivity()` give the power at other sample sizes and
  the minimum detectable effect for any power-based calculation (G*Power's post
  hoc and sensitivity analyses). The app shows both for a sample size fixed in
  advance.
* Every function checks its inputs and stops with a message that names the
  argument and its allowed range.
* Precision-based and epidemiological formulas: Cochran (proportion, mean) with
  the finite population correction, Slovin/Yamane, Krejcie and Morgan, Buderer's
  sensitivity and specificity, case-control and cohort studies, rare events, and
  regression rules of thumb.
* Study plans: the largest requirement across analyses, design effect for
  multi-center and cluster designs, attrition, and stratified allocation with a
  minimum per stratum, with manuscript text, formulas and references.
* Power for t, F and χ² tests comes from 'pwr' (Champely, 2020) wherever pwr
  matches G*Power's noncentrality. Unequal groups follow G*Power's rounding rule
  (smallest total N at the exact ratio, then each group rounded up).
* `ss_formulas()` returns the formulas of a calculation or study plan in LaTeX
  and plain text, with a glossary of every symbol, and the whole set as ready
  LaTeX source (`$latex`). A symbol with two meanings (such as d) is listed
  with both.
* `manuscript_text()` writes plain text, HTML (formulas as MathJax LaTeX, or as
  Unicode text with `math = "unicode"`) or LaTeX (`format = "latex"`, which
  compiles with pdfLaTeX).
* Effect size conversion and interpretation (Cohen, Sawilowsky, Funder & Ozer,
  Chen et al.).
* `plot()` methods take `restore = FALSE` to keep the plot coordinates (used for
  the app's hover readout).
* Shiny app (`run_app()`) with hover help, G*Power-style "Determine" pop-ups,
  effect size sliders, Reset to defaults, guidance on finding each value in
  published studies, plots, and manuscript text with rendered formulas. "Copy
  for Word" pastes the formulas as editable equations, "Copy for Google Docs"
  as text, and "Copy for LaTeX" as source. The buttons also work inside IDE
  viewer panes.
