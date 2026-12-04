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
stopifnot(ss_anova_rm(0.10, 1, 4, 0.2, power = 0.99)$n == 472,
          ss_anova_rm(0.25, 1, 4, 0.5, power = 0.95)$n == 36,
          ss_anova_rm(0.22, 3, 3, 0.5)$n == 36,
          ss_anova_rm(0.30, 2, 2, 0.5, effect = "between", power = 0.90)$n == 90)

# Chi-square, precision formulas and epidemiology
stopifnot(ss_chisq(0.3, 1)$n == 88, ss_proportion()$n == 385, ss_slovin(1000)$n == 286,
          ss_krejcie_morgan(1000)$n == 278, ss_diagnostic()$n == 692, ss_rare_event(0.001)$n == 2995)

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
fns <- setdiff(ls("package:sampsizer", pattern = "^ss_"), c("ss_plan", "ss_formulas", "ss_references"))
tex <- c(vapply(fns, function(f) manuscript_text(do.call(f, list()), format = "latex"), ""),
         manuscript_text(p, format = "latex"),
         manuscript_text(ss_plan(ss_ttest_ind(0.5, test = "wilcoxon"), ss_correlation(0.3, method = "spearman"),
                                 ss_anova_rm(0.25, 2, 3, 0.5, effect = "interaction"), icc = 0.05, cluster_size = 20),
                         format = "latex"))
stopifnot(length(fns) >= 20, !grepl("[^\n -~]", paste(tex, collapse = "")))
