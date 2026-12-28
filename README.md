# sampsizer

sampsizer is an R package and a Shiny app for sample size calculation. It
reproduces the G*Power 3.1 procedures for the tests most often reported in
journal articles. It also adds survey, diagnostic and epidemiological formulas,
study plans that combine several analyses, and copy-ready manuscript text.

Every input has hover help. Each calculator also explains where to find its
values in a published study and which symbols to look for (r, ηp², F(df₁, df₂),
OR, …). A **Determine ⇒** pop-up, like G*Power's drawer, computes the effect
size from reported means and SDs, t, F, χ², R², correlation tables, 2 × 2 tables
and more. A slider beside each effect size marks the small, medium and large
benchmarks.

Each result comes with a power plot (hover to read the power at any N), the
manuscript text with its formulas, a symbol glossary and the references. Three
buttons copy the manuscript text:

- **Copy for Word**: the formulas paste as editable Word equations.
- **Copy for Google Docs**: the formulas paste as text, because Google Docs
  cannot import equations.
- **Copy for LaTeX**: source that compiles with pdfLaTeX, XeLaTeX or LuaLaTeX
  (needs the amsmath and url packages).

The buttons also work when the app runs inside the RStudio or Positron viewer.

## Installation

```r
# install.packages("pak")
pak::pak("jllcalorio/sampsizer")
```

## The app

```r
sampsizer::run_app()
```

| Menu | Calculators |
|:--|:--|
| Correlation & regression | Pearson / Spearman / Kendall correlation · linear regression (R² ≠ 0) · hierarchical regression or single predictor (ΔR²) · logistic regression · Poisson regression · rules of thumb |
| Means | independent-samples t test / Mann–Whitney U · paired t test / Wilcoxon signed-rank · one-sample t test |
| ANOVA | one-way · factorial (two-way) and ANCOVA · repeated measures (within) · mixed ANOVA between effect · mixed ANOVA group × time interaction |
| Categorical | χ² test of independence and goodness of fit · McNemar test (paired yes/no outcome) |
| Surveys | proportion / prevalence (Cochran) · mean (Cochran) · Slovin / Yamane · Krejcie & Morgan |
| Clinical & epi | diagnostic accuracy: sensitivity and specificity (Buderer) or AUC, estimated or tested (Hajian-Tilaki) · case-control · cohort / two proportions · rare diseases and events |
| Study plan | several analyses (largest N wins) · design effect for multi-center or cluster designs · attrition · stratified (proportional or Neyman) allocation with a minimum per stratum · manuscript text |

Defaults: two-tailed tests, α = .05 and power = .80. All other defaults follow
G*Power, except that the logistic-regression predictor is binary by default.

## In R

```r
library(sampsizer)

ss_correlation(rho = 0.3)                         # N = 84
ss_ttest_ind(d = 0.5)                             # 64 per group
ss_anova_oneway(f = 0.25, groups = 4)
ss_logistic(or = 1.5, prob_h0 = 0.2)              # binary predictor
ss_mcnemar(or = 2, p_disc = 0.3)                  # paired yes/no outcome: N pairs
ss_anova_rm(f = 0.25, measurements = 3, es_spec = "cohen")  # G*Power "as in Cohen (1988)"
ss_diagnostic(auc = 0.80, precision = 0.05)       # AUC with a 95% CI of ±0.05
ss_diagnostic(auc = 0.80, auc0 = 0.70)            # test AUC = 0.80 against 0.70

x <- ss_ttest_ind(d = 0.5)
ss_power(x, n = 100)                              # power with N = 100 (post hoc)
ss_sensitivity(x, n = 100)                        # smallest detectable d (sensitivity)

es_f(F = 4.56, df1 = 2, df2 = 87)                 # effect size from a study
interpret_es(0.35, "d")                           # "small-to-medium"

plan <- ss_plan(ss_anova_oneway(f = 0.25, groups = 4),
                ss_regression(f2 = 0.15, predictors = 5),
                attrition = 0.10,
                strata = c(Grade7 = 300, Grade8 = 280, Grade9 = 250, Grade10 = 30),
                min_stratum = 10)
plan
cat(manuscript_text(plan))
cat(manuscript_text(plan, format = "latex"))      # or "html"
ss_formulas(plan)$symbols                         # every symbol and its meaning
plot(plan)
```

## Accuracy

The test file `tests/test-gpower.R` checks the results against the worked
examples of the G*Power 3.1 manual and against published G*Power output. These
include the exact correlation model, both multiple-regression tests, logistic
and Poisson regression (Demidenko, Hsieh, Signorini), t tests, the A.R.E.
method for Wilcoxon tests, one-way, factorial and repeated-measures ANOVA, and
the exact McNemar test. The case-control and cohort formulas are checked against
the examples in OpenEpi's documentation, the AUC sample sizes against
Hajian-Tilaki's (2014) Table 5 and, for the test against a null AUC, the
part of her Table 6 that follows her Eq. 7.5, and the "as in Cohen (1988)" repeated-measures
option against the G*Power result in Lakens (2013).

Power for the t, F and χ² tests is computed with the
[pwr](https://CRAN.R-project.org/package=pwr) package (Champely, 2020):
`pwr.t2n.test()`, `pwr.t.test()`, `pwr.f2.test()`, `pwr.anova.test()` and
`pwr.chisq.test()`. Where pwr cannot reproduce G*Power, sampsizer uses its own
code:

- Correlation: `pwr.r.test()` uses the Fisher z approximation (ρ = .3 gives
  N = 85). G*Power uses the exact distribution of r (N = 84).
- R² increase, factorial ANOVA and ANCOVA: pwr's noncentrality is
  λ = f²(u + v + 1). G*Power uses λ = f²N, and the two differ when other
  predictors or factors are in the model.
- Logistic regression, Poisson regression, repeated-measures ANOVA and the
  McNemar test: pwr has no procedure for them.

Unequal groups follow G*Power's rounding rule. sampsizer finds the smallest
total N that reaches the power at the exact allocation ratio, then rounds each
group up. For d = 0.5 and N₂/N₁ = 0.01, this gives n₁ = 3,174 and n₂ = 32
(N = 3,206, power = .8033), the same as G*Power.

Notes:

- Spearman and Kendall correlations use the Bonett and Wright (2000)
  approximation, because G*Power has no rank-correlation procedure.
- As in G*Power, one-way and repeated-measures ANOVA use equal group sizes, so
  N is a multiple of the number of groups.
- The McNemar test's exact power is summed in full. G*Power stops the sum early,
  which can lower its power in the fifth decimal place (0.839343 instead of
  0.839357 in its manual's example).
- G*Power's "as in Cohen (1988)" repeated-measures option uses λ = f²N (Lakens,
  2013). G*Power does not document where the nonsphericity correction ε enters
  it; sampsizer multiplies λ by ε once, as in the other two options. With the
  default ε = 1 this makes no difference.
- The Wald test used for logistic regression loses power when the odds ratio is
  extreme (Hauck & Donner, 1977), so the required N rises again past some odds
  ratio. sampsizer then adds a note to the result and the manuscript text.
- For logistic regression with `r2_other > 0`, sampsizer follows the published
  G*Power equations (Demidenko with variance correction). The manual's own
  example for this case (N = 395) equals the procedure without variance
  correction.

sampsizer is independent software. It is not affiliated with or endorsed by
the authors of G*Power.

## Citation

Calorio, J. L. (2026). *sampsizer: Sample size calculations replicating G*Power
procedures* (R package version 1.0.0).
https://github.com/jllcalorio/sampsizer

Each calculation's manuscript text cites the method papers it relies on.

## Development

Code in `R/` must stay ASCII for CRAN, so write a symbol such as ρ as the escape `"\u03c1"` inside R strings.
You can write the symbols directly and then run `Rscript dev/ascii_escape.R .`, which converts them, before `R CMD check`. The app (`inst/app`) is plain UTF-8.

## License

MIT
