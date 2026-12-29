# Regression checks against published G*Power 3.1 output (manual examples and
# G*Power protocols) and against textbook formulas. Run by R CMD check.
library(sampsizer)

near <- function(x, y, tol = 1e-6) isTRUE(abs(x - y) <= tol)
out <- function(x, name) x$outputs[[name]]

# Correlation, exact (manual ch. 3): N = 1928, critical r .570748 / .627920
x <- ss_correlation(rho = 0.65, rho0 = 0.60, power = 0.95)
stopifnot(x$n == 1928, near(out(x, "Lower critical r"), 0.570748, 1e-6),
          near(out(x, "Upper critical r"), 0.627920, 1e-6), near(x$power, 0.950028, 1e-6))
stopifnot(ss_correlation(0.3)$n == 84, ss_correlation(0.5)$n == 29)

# Linear multiple regression (manual ch. 13-14)
stopifnot(ss_regression(0.15, 5)$n == 92,
          near(ss_regression(0.1111111, 5)$power_fun(95), 0.673586, 1e-6),
          near(ss_regression(0.0714286, 9, 4, alpha = 0.01)$power_fun(90), 0.241297, 1e-6),
          ss_regression(0.0714286, 9, 4, alpha = 0.01)$n == 242)

# Logistic regression (manual ch. 29)
stopifnot(ss_logistic(1.5, 0.5, power = 0.95, x_dist = "normal", method = "hsieh")$n == 317,
          ss_logistic(1.5, 0.5, power = 0.95, x_dist = "normal")$n == 337,
          ss_logistic(1.5, 0.5, power = 0.95, x_dist = "normal", method = "demidenko")$n == 355,
          ss_logistic(prob_h0 = 0.05, prob_h1 = 0.10, power = 0.95)$n == 1437,
          ss_logistic(prob_h0 = 0.05, prob_h1 = 0.10, power = 0.95, x_par = 0.2)$n == 2158)
x <- ss_logistic(or = 4.950767, prob_h0 = 0.4635431, power = 0.90, tails = 1,
                 x_dist = "normal", x_par = c(-0.19705, 0.3688502))
stopifnot(x$n == 117, near(x$power, 0.9001455, 1e-6))
# without variance correction and with X parm pi = .8 (manual ch. 29); a published protocol
# (AsPredicted #et85j: OR = 2.333333, Pr(Y = 1 | X = 1) H0 = .5) gives 190
stopifnot(ss_logistic(prob_h0 = 0.05, prob_h1 = 0.10, power = 0.95, method = "demidenko")$n == 1498,
          ss_logistic(prob_h0 = 0.05, prob_h1 = 0.10, power = 0.95, x_par = 0.8)$n == 2368,
          ss_logistic(or = 2.333333, prob_h0 = 0.5)$n == 190)

# Poisson regression (manual ch. 30)
stopifnot(ss_poisson(1.3, 0.85, tails = 1, power = 0.95, x_dist = "binomial", method = "signorini")$n == 697,
          ss_poisson(1.3, 0.85, tails = 1, power = 0.95, x_dist = "binomial")$n == 649,
          ss_poisson(1.3, 0.85, tails = 1, power = 0.95, x_dist = "binomial", method = "demidenko")$n == 655,
          near(ss_poisson(exp(-0.1), exp(0.5), method = "demidenko")$power_fun(200), 0.444593, 1e-6))

# t tests (manual ch. 19-21; G*Power protocols for the A.R.E. method)
x <- ss_ttest_ind(0.5)
stopifnot(x$n == 128, near(x$power, 0.8014596, 1e-6), ss_ttest_ind(0.5, ratio = 2)$n == 144)
# Unequal allocation as in G*Power 3.1.9.7 (d = .5, N2/N1 = .01): 3174 + 32 = 3206
x <- ss_ttest_ind(0.5, ratio = 0.01)
stopifnot(x$groups[[1]] == 3174, x$groups[[2]] == 32, near(x$power, 0.8033011, 1e-6),
          near(x$outputs[[1]], 2.8142761, 1e-6))
x <- ss_ttest_ind(0.9076923, tails = 1, power = 0.95, test = "wilcoxon", parent = "min_are")
stopifnot(x$n == 64, near(out(x, "Df"), 53.296, 1e-6), near(x$power, 0.9541689, 1e-6))
x <- ss_ttest_paired(0.7084529, tails = 1, test = "wilcoxon", parent = "normal")
stopifnot(x$n == 15, near(x$power, 0.8150214, 1e-6))
stopifnot(ss_ttest_paired(0.5)$n == 34, near(ss_ttest_paired(0.421637)$power_fun(50), 0.832114, 1e-6),
          ss_ttest_one(0.625, tails = 1, power = 0.95)$n == 30,
          ss_ttest_one(0.1, alpha = 0.01, power = 0.90)$n == 1492)

# ANOVA (manual ch. 10-11; G*Power protocols for repeated measures)
x <- ss_anova_oneway(0.25, 10, power = 0.95)
stopifnot(x$n == 390, near(x$power, 0.952363, 1e-6), ss_anova_oneway(0.25, 3)$n == 159)
stopifnot(ss_anova_factorial(0.1, 8, 30, power = 0.95)$n == 2283,
          near(ss_anova_factorial(0.2450722, 4, 36)$power_fun(108), 0.475635, 1e-6))
# Lakens (2013): partial eta-squared .71, two measurements, power .95 gives N = 8 in G*Power "as in
# Cohen (1988)"; "as in SPSS" (lambda = f^2 df2) gives 9. G*Power "as in Cohen" gives N = 47 for
# partial eta-squared .256 with three measurements (lambda = f^2 N, not f^2 df2, which gives 25).
stopifnot(ss_anova_rm(sqrt(0.71 / 0.29), 1, 2, es_spec = "spss", power = 0.95)$n == 9,
          ss_anova_rm(sqrt(0.71 / 0.29), 1, 2, es_spec = "cohen", power = 0.95)$n == 8,
          ss_anova_rm(sqrt(0.256 / 0.744), 1, 3, es_spec = "cohen", power = 0.95)$n == 47,
          ss_anova_rm(sqrt(0.256 / 0.744), 1, 3, es_spec = "spss", power = 0.95)$n == 25)
stopifnot(ss_anova_rm(0.10, 1, 4, 0.2, power = 0.99)$n == 472,
          ss_anova_rm(0.25, 1, 4, 0.5, power = 0.95)$n == 36,
          ss_anova_rm(0.22, 3, 3, 0.5)$n == 36,
          ss_anova_rm(0.30, 2, 2, 0.5, effect = "between", power = 0.90)$n == 90)

# Chi-square, precision formulas and epidemiology
stopifnot(ss_chisq(0.3, 1)$n == 88, ss_proportion()$n == 385, ss_slovin(1000)$n == 286,
          ss_krejcie_morgan(1000)$n == 278, ss_diagnostic()$n == 692, ss_rare_event(0.001)$n == 2995)
# AUC with CI half-width W, per group of diseased and non-diseased: Hajian-Tilaki (2014), Table 5
auc <- function(a, w) ss_diagnostic(auc = a, precision = w, design = "case-control")$groups[[1]]
stopifnot(auc(0.60, 0.03) == 665, auc(0.98, 0.03) == 42, auc(0.60, 0.05) == 240, auc(0.95, 0.05) == 50,
          ss_diagnostic(auc = 0.8, prevalence = 0.5)$n == 2 * auc(0.8, 0.05))
# AUC tested against AUC0 (Eq. 7.5), per group: Table 6 at AUC0 = .70 (most of Table 6 does not follow
# Eq. 7.5; its binormal variance does reproduce Table 7); power_fun() and ss_sensitivity() invert it
t6 <- function(d) ss_diagnostic(auc = 0.70 + d, auc0 = 0.70, design = "case-control")$groups[[1]]
x <- ss_diagnostic(auc = 0.85, auc0 = 0.75, prevalence = 0.3)
stopifnot(t6(0.10) == 108, t6(0.12) == 74, t6(0.15) == 46, x$power >= 0.80,
          x$power_fun(x$n - 2) < 0.80, near(x$power_fun(400, ss_sensitivity(x, 400)), 0.80, 1e-8))
# Case-control and cohort studies, Kelsey / Fleiss / Fleiss with continuity correction (OpenEpi
# documentation); with 2 controls per case the controls come from the unrounded number of cases
g <- function(fun, ...) vapply(c("kelsey", "fleiss", "fleiss_cc"), function(m) fun(..., method = m)$groups, c(0, 0))
stopifnot(g(ss_case_control, or = 2, p0 = 0.4)[1, ] == c(134, 133, 144),
          g(ss_case_control, or = 1.87, p0 = 0.4, ratio = 2) == c(122, 244, 122, 243, 131, 262),
          g(ss_cohort, p0 = 0.2, p1 = 0.4)[1, ] == c(83, 82, 91))

# McNemar test (manual ch. 5: OR = .25, 40% discordant pairs). One-tailed, N = 50: the exact sum
# gives .839357 (as the Exact package's enumeration; G*Power stops its sum early: .839343) and
# actual alpha .032579. Two-tailed with alpha/2 in the minor tail: the manual's five values.
# With 99% discordant pairs the power is saw-toothed: N = 74 is the first to reach .80, N = 76 falls below
x <- ss_mcnemar(0.25, 0.4, tails = 1)
stopifnot(near(ss_power(x, 50), 0.839357, 1e-6),
          near(sampsizer:::.mcnemar(50, 0.25, 0.4, 0.05, 1, FALSE)$alpha, 0.032579, 1e-6),
          all(abs(ss_power(ss_mcnemar(0.25, 0.4, balance = "minor"), c(50, 75, 100, 125, 150)) -
                  c(0.798241, 0.930639, 0.980441, 0.994839, 0.998658)) < 1e-6),
          near(ss_power(ss_mcnemar(0.25, 0.4), 50), 0.740153, 1e-6),
          ss_mcnemar(0.5, 0.99)$n == 74, ss_power(ss_mcnemar(0.5, 0.99), 76) < 0.8)

# Post hoc power and sensitivity invert the power function; the search finds the first effect
# size that reaches the power even past the peak of a Wald test (logistic OR = 2000)
x <- ss_ttest_ind(0.5)
e <- ss_sensitivity(x, c(128, 200))
a <- ss_logistic(or = 2000)
stopifnot(near(ss_power(x, 128), 0.8014596, 1e-6), near(e[1], 0.4990692, 1e-6),
          near(x$power_fun(200, e[2]), 0.80, 1e-8), ss_sensitivity(ss_case_control(or = 0.5), 300) < 1,
          is.na(ss_sensitivity(ss_logistic(or = 0.6), 100)), ss_sensitivity(a, a$n) < 10,
          near(a$power_fun(a$n, ss_sensitivity(a, a$n)), 0.80, 1e-8))
# past that peak the result carries a note (Hauck & Donner, 1977), also in the manuscript text
stopifnot(!is.null(a$note), grepl("Hauck & Donner, 1977", manuscript_text(a), fixed = TRUE),
          is.null(ss_logistic(or = 3)$note))

# Effect sizes, interpretation, plan and allocation
stopifnot(near(es_dz(m1 = 0, m2 = 0.4, sd1 = 1, sd2 = 1, r = 0.55), 0.421637, 1e-6),
          near(es_f(eta2 = 0.0588235), 0.25, 1e-6),
          interpret_es(0.5, "d")$label == "medium", interpret_es(0.35, "d")$label == "small-to-medium",
          interpret_es(1.3, "d")$label == "very large-to-huge")
p <- ss_plan(ss_anova_oneway(), ss_regression(), attrition = 0.10,
             strata = c(A = 600, B = 300, C = 20), min_stratum = 10)
stopifnot(p$governing == 1, p$steps$n[2] == 225, sum(p$allocation$n) == p$n,
          p$allocation$n[3] == 10, grepl("Therefore, the target sample size is N = ", manuscript_text(p)))
# a stratum smaller than the minimum is taken in full (census), and the formula says so
stopifnot(allocate_strata(100, sizes = c(A = 500, B = 8), min_n = 10)$n == c(99, 8),
          grepl("\\min\\left(N_h", tail(ss_formulas(p)$blocks, 1)[[1]]$tex, fixed = TRUE))
# Neyman allocation n_h ~ N_h S_h (Cochran, 1977): 385 x (12000, 9600, 3000, 1600)/26200, rounded up;
# a stratum allocated more than it has is taken in full and its surplus goes to the others
pn <- ss_plan(ss_anova_oneway(), strata = c(A = 1200, B = 800, C = 150, D = 40), strata_sd = c(10, 12, 20, 40))
stopifnot(allocate_strata(385, sizes = c(A = 1200, B = 800, C = 150, D = 40), sd = c(10, 12, 20, 40))$n == c(177, 142, 45, 24),
          allocate_strata(100, sizes = c(A = 1000, B = 20), sd = c(1, 50))$n == c(80, 20),
          sum(pn$allocation$n) == pn$n, pn$n %% 5 == 0, grepl("Neyman", manuscript_text(pn)))

# Final N divides into equal groups after every adjustment; paired designs count pairs
ok <- function(p, g) p$n %% g == 0 && sum(p$groups) == p$n && (is.null(p$allocation) || sum(p$allocation$n) == p$n)
a1 <- ss_anova_oneway()
stopifnot(ok(ss_plan(a1, attrition = 0.13, strata = c(A = 311, B = 207, C = 93)), 5),
          ok(ss_plan(a1, icc = 0.05, n_clusters = 13), 5),
          ok(ss_plan(a1, icc = 0.05, cluster_size = 7, attrition = 0.1, strata = c(A = 900, B = 100)), 5),
          ss_plan(ss_anova_factorial(df_num = 2, groups = 6))$n %% 6 == 0,
          ss_plan(a1, ss_anova_factorial(df_num = 2, groups = 6), attrition = 0.1)$n %% 30 == 0,
          ss_plan(ss_ttest_paired(0.5), attrition = 0.1)$n == ceiling(34 / 0.9),
          ss_plan(a1)$steps$step[1] == "Required sample size",
          # a single calculation keeps its G*Power N; a fully censused population explains the shortfall
          grepl("target sample size is N = 158", manuscript_text(ss_anova_factorial(df_num = 2, groups = 6))),
          grepl("cannot be reached", tail(ss_plan(a1, strata = c(A = 100, B = 57))$steps$detail, 1)))

# ANOVA and linear regression report eta-squared / R-squared, and power_fun() takes that metric
r <- ss_regression()
stopifnot(a1$es$type == "eta2", near(a1$power_fun(a1$n, a1$es$value), a1$power),
          r$es$type == "R2", near(r$power_fun(r$n, r$es$value), r$power),
          interpret_es(a1$es$value, "eta2")$label == "medium", interpret_es(0.06, "eta2")$label == "medium",
          interpret_es(r$es$value, "R2")$label == "medium")

# LaTeX export: one subscript group per run (no "double subscript" error), escaped specials, and
# ASCII only for every calculator, so the copy compiles with pdfLaTeX
stopifnot(identical(sampsizer:::.tex_text("z\u2081\u208b\u03b1/\u2082, R\u00b2, 95% & n\u2081"),
                    "$z_{1-}\\alpha $/$_{2}$, $R^{2}$, 95\\% \\& $n_{1}$"))
fns <- setdiff(ls("package:sampsizer", pattern = "^ss_"),
               c("ss_plan", "ss_formulas", "ss_references", "ss_power", "ss_sensitivity"))
tex <- c(vapply(fns, function(f) manuscript_text(do.call(f, list()), format = "latex"), ""),
         manuscript_text(p, format = "latex"), manuscript_text(ss_diagnostic(auc = 0.8), format = "latex"),
         manuscript_text(ss_diagnostic(auc = 0.8, auc0 = 0.7), format = "latex"),
         manuscript_text(ss_plan(ss_ttest_ind(0.5, test = "wilcoxon"), ss_correlation(0.3, method = "spearman"),
                                 ss_anova_rm(0.25, 2, 3, 0.5, effect = "interaction"), icc = 0.05, cluster_size = 20),
                         format = "latex"))
stopifnot(length(fns) >= 20, !grepl("[^\n -~]", paste(tex, collapse = "")))

# Every symbol a formula uses has a glossary entry
calcs <- c(lapply(fns, function(f) do.call(f, list())),
           list(ss_correlation(method = "kendall"), ss_correlation(0.65, 0.6), ss_regression(tested = 2),
                ss_logistic(method = "hsieh"), ss_poisson(method = "signorini"), ss_ttest_ind(test = "wilcoxon"),
                ss_anova_factorial(covariates = 2), ss_anova_rm(effect = "interaction"), ss_anova_rm(es_spec = "spss"),
                ss_anova_rm(effect = "between", es_spec = "cohen"),
                ss_proportion(relative = TRUE, population = 500), ss_rule_of_thumb(type = "epv"),
                ss_cohort(method = "kelsey"), ss_rare_event(0.01, population = 500), ss_diagnostic(auc = 0.8),
                ss_diagnostic(auc = 0.8, design = "case-control"), ss_diagnostic(auc = 0.8, auc0 = 0.7),
                ss_diagnostic(auc = 0.8, auc0 = 0.7, design = "case-control")))
keys <- c(unlist(lapply(calcs, `[[`, "symbols")),
          unlist(lapply(ss_formulas(ss_plan(ss_anova_oneway(), icc = 0.05, cluster_size = 10, attrition = 0.1,
                                            strata = c(A = 100, B = 50), min_stratum = 20, strata_sd = c(3, 4)))$blocks, `[[`, "symbols")))
stopifnot(all(keys %in% names(sampsizer:::.sym)))

# Labels and plot symbols stay Unicode in a C locale, where R names list("\u03b1" = 1) "<U+03B1>"
labs <- unlist(lapply(calcs, function(x) names(c(x$inputs, x$outputs))))
stopifnot("Significance level \u03b1" %in% labs, !any(grepl("<U+", labs, fixed = TRUE)),
          identical(names(sampsizer:::.uni_names(list("R<U+00B2> <U+03B1>" = 1))), "R\u00b2 \u03b1"),
          all(vapply(c("\u03c1", "\u03c1\u209b", "\u03c4", "exp(\u03b2\u2081)", "\u03b7\u00b2", "partial \u03b7\u00b2", "R\u00b2", "f\u00b2"),
                     function(s) is.language(sampsizer:::.sym_expr(s)), TRUE)))

# Invalid inputs stop with a message instead of returning nonsense
err <- function(expr) inherits(tryCatch(expr, error = function(e) e), "error")
stopifnot(err(ss_ttest_ind(d = -0.5)), err(ss_correlation(rho = 0.3, rho0 = 0.3)), err(ss_mcnemar(or = 1)),
          err(ss_plan(ss_ttest_ind(), attrition = 1)), err(ss_plan(ss_ttest_ind(), labels = 1)),
          err(es_or(p0 = 0, p1 = 0.2)), err(ss_power(ss_proportion(), 100)), err(ss_power(x, 10.5)),
          err(allocate_strata(100, sizes = c(A = 10.5, B = 20))), err(allocate_strata(100, sizes = c(A = 10, B = 20), sd = 1)),
          err(ss_diagnostic(auc0 = 0.7)), err(ss_diagnostic(auc = 0.7, auc0 = 0.7)))

# The app builds in a C (non-UTF-8) locale with its labels intact, not as "Kendall's <U+03C4>". Keep this
# check last: it changes the locale and the working directory.
Sys.setlocale("LC_CTYPE", "C")
setwd(system.file("app", package = "sampsizer"))
app <- eval(parse("app.R", encoding = "UTF-8"))   # assigned, because printing a Shiny app runs it
txt <- rapply(ui, identity, "character", how = "unlist")
stopifnot(any(grepl("Kendall's \u03c4", txt, fixed = TRUE)), !any(grepl("U+", txt, fixed = TRUE)))
