# t tests and their Wilcoxon (A.R.E.) counterparts ----------------------------
# Power comes from pwr::pwr.t2n.test() / pwr::pwr.t.test(), which use the same
# noncentral t distribution as G*Power. The A.R.E. method multiplies the sample
# size by the asymptotic relative efficiency k of the parent distribution.

.are <- c(min_are = 0.864, normal = 3 / pi, laplace = 1.5, logistic = pi^2 / 9,
          uniform = 1)
.parent_lab <- c(min_are = "min ARE", normal = "Normal", laplace = "Laplace",
                 logistic = "Logistic", uniform = "Uniform")

#' Sample size for comparing two independent means
#'
#' Replicates G*Power 3.1 "t tests - Means: Difference between two independent
#' means (two groups)" (independent-samples t test) and, with
#' `test = "wilcoxon"`, "Means: Wilcoxon-Mann-Whitney test (two groups)"
#' (Mann-Whitney U test) by the A.R.E. method: the t-test computation with the
#' sample size multiplied by the asymptotic relative efficiency k of the
#' parent distribution (Lehmann, 1975).
#'
#' Power is \eqn{P(|t'| > t_{1-\alpha/2})} for noncentral t with
#' \eqn{\delta = d\sqrt{k n_1 n_2/(n_1 + n_2)}} and
#' \eqn{df = k(n_1 + n_2) - 2} (k = 1 for the t test), computed with
#' [pwr::pwr.t2n.test()]. As in G*Power, the total N is the smallest whole
#' number reaching the target power with the groups in the exact ratio N2/N1
#' (fractional group sizes), after which each group is rounded up.
#'
#' @param d Cohen's d (G*Power default 0.5). See [es_d()].
#' @param ratio Allocation ratio N2/N1 (1 = equal groups).
#' @param alpha Significance level.
#' @param power Desired power.
#' @param tails 1 or 2.
#' @param test `"t"` (independent-samples t test) or `"wilcoxon"`
#'   (Wilcoxon-Mann-Whitney / Mann-Whitney U, A.R.E. method).
#' @param parent Parent distribution for the Wilcoxon test: `"min_are"`
#'   (k = 0.864, most conservative), `"normal"` (3/pi), `"laplace"` (1.5),
#'   `"logistic"` (pi^2/9) or `"uniform"` (1).
#' @return An object of class `ssc`.
#' @references
#' Champely, S. (2020). *pwr: Basic functions for power analysis* (R package
#' version 1.3-0). <https://CRAN.R-project.org/package=pwr>
#'
#' Faul, F., Erdfelder, E., Lang, A.-G., & Buchner, A. (2007). G*Power 3: A
#' flexible statistical power analysis program for the social, behavioral,
#' and biomedical sciences. *Behavior Research Methods*, 39(2), 175-191.
#' \doi{10.3758/BF03193146}
#'
#' Guenther, W. C. (1981). Sample size formulas for normal theory t tests.
#' *The American Statistician*, 35(4), 243-244.
#' \doi{10.1080/00031305.1981.10479363}
#'
#' Lehmann, E. L. (1975). *Nonparametrics: Statistical methods based on
#' ranks*. Holden-Day.
#' @examples
#' ss_ttest_ind(d = 0.5)                     # 64 per group
#' ss_ttest_ind(d = 0.5, ratio = 2)
#' ss_ttest_ind(d = 0.5, test = "wilcoxon", parent = "laplace")
#' @export
ss_ttest_ind <- function(d = 0.5, ratio = 1, alpha = 0.05, power = 0.80,
                         tails = 2, test = c("t", "wilcoxon"),
                         parent = c("min_are", "normal", "laplace", "logistic", "uniform")) {
  test <- match.arg(test)
  parent <- match.arg(parent)
  .chk(d, "d", 0, Inf, TRUE)
  .chk(ratio, "ratio", 0, Inf, TRUE)
  .chk_ap(alpha, power)
  .chk_tails(tails)
  k <- if (test == "t") 1 else .are[[parent]]
  alt <- .alt(tails)
  p2 <- function(n1, n2, es = d) .pwr(pwr::pwr.t2n.test(n1 = k * n1, n2 = k * n2, d = es, sig.level = alpha, alternative = alt))
  pf <- function(n, es = d) p2(n / (1 + ratio), n * ratio / (1 + ratio), es)
  zab <- stats::qnorm(1 - alpha / tails) + stats::qnorm(power)
  lo <- ceiling(2 / k * (1 + ratio) / min(1, ratio))
  N0 <- .min_n(pf, power, lo = lo, start = (1 + ratio) * (1 + 1 / ratio) * zab^2 / (k * d^2))
  n1 <- ceiling(N0 / (1 + ratio) - 1e-9)
  n2 <- ceiling(N0 * ratio / (1 + ratio) - 1e-9)
  N <- n1 + n2
  df <- k * N - 2
  ncp <- d * sqrt(k * n1 * n2 / N)
  tc <- stats::qt(1 - alpha / tails, df)
  pw <- p2(n1, n2)
  wil <- test == "wilcoxon"
  inputs <- list(`Tail(s)` = .tail_lab(tails))
  if (wil) inputs[["Parent distribution"]] <- .parent_lab[[parent]]
  inputs <- c(inputs, list(`Effect size d` = d, "Significance level \u03b1" = alpha,
                           "Power (1 \u2212 \u03b2)" = power, "Allocation ratio N\u2082/N\u2081" = ratio))
  outputs <- list("Noncentrality parameter \u03b4" = ncp, `Critical t` = tc, Df = df,
                  `Sample size group 1` = n1, `Sample size group 2` = n2,
                  `Total sample size` = N, `Actual power` = pw)
  es <- list(type = "d", value = d, symbol = "d")
  name <- if (wil) "Mann\u2013Whitney U test (Wilcoxon rank-sum test)" else "independent-samples t test"
  za_t <- if (tails == 2) "z_{1-\\alpha/2}" else "z_{1-\\alpha}"
  za_u <- if (tails == 2) "z\u2081\u208b\u03b1/\u2082" else "z\u2081\u208b\u03b1"
  tex <- c(
    if (wil) "\\delta = d\\sqrt{\\frac{k\\,n_1 n_2}{n_1 + n_2}}, \\qquad df = k(n_1 + n_2) - 2" else
      "\\delta = d\\sqrt{\\frac{n_1 n_2}{n_1 + n_2}}, \\qquad df = n_1 + n_2 - 2",
    sprintf("1-\\beta = P\\left(|t'_{df,\\,\\delta}| > t_{%s,\\,df}\\right)", if (tails == 2) "1-\\alpha/2" else "1-\\alpha"),
    sprintf("n_1 \\approx \\left(1 + \\frac{1}{r}\\right)\\frac{(%s + z_{1-\\beta})^{2}}{%sd^{2}} + \\frac{%s^{2}}{4}, \\qquad n_2 = r\\,n_1", za_t, if (wil) "k\\," else "", za_t)
  )
  text <- sprintf("%sPower = P(|t\u2032(df, \u03b4)| > t\u2081\u208b\u03b1%s(df)) with noncentrality \u03b4 = d\u221a(%sn\u2081n\u2082/(n\u2081 + n\u2082)) and df = %s; the total N is the smallest whole number reaching the target power with n\u2082/n\u2081 = r, and each group is then rounded up. Closed-form approximation (Guenther, 1981): n\u2081 \u2248 (1 + 1/r)(%s + z\u2081\u208b\u03b2)\u00b2/%s + %s\u00b2/4.",
                  if (wil) sprintf("A.R.E. method with k = %s (%s parent). ", .fmt(k, 4), .parent_lab[[parent]]) else "",
                  if (tails == 2) "/\u2082" else "", if (wil) "k\u00b7" else "",
                  if (wil) "k(n\u2081 + n\u2082) \u2212 2" else "n\u2081 + n\u2082 \u2212 2", za_u, if (wil) "(k\u00b7d\u00b2)" else "d\u00b2", za_u)
  sentence <- sprintf(
    "For the %s (%s), an a priori power analysis%s indicated that a total sample size of N = %s (n\u2081 = %s, n\u2082 = %s) was required to detect an effect of Cohen's d = %s%s with \u03b1 = %s and power (1 \u2212 \u03b2) = %s (actual power = %s; \u03b4 = %s, critical t(%s) = %s).",
    name, if (tails == 2) "two-tailed" else "one-tailed",
    if (wil) sprintf(" using the asymptotic relative efficiency method (%s parent distribution, A.R.E. = %s)", .parent_lab[[parent]], .apa(k, 3)) else "",
    .n_fmt(N), .n_fmt(n1), .n_fmt(n2), .apa(d, 2), .es_phrase(es), .apa(alpha, 2, FALSE),
    .apa(power, 2, FALSE), .apa(pw, 3, FALSE), .apa(ncp, 2), .fmt(round(df, 2)), .apa(tc, 2))
  .ssc(test = if (wil) "Means: Wilcoxon-Mann-Whitney test (two groups)" else
         "Means: Difference between two independent means (two groups)",
       name = name, inputs = inputs, outputs = outputs, n = N, power = pw,
       es = es, groups = c(`Group 1` = n1, `Group 2` = n2),
       method = paste0(if (wil) sprintf("A.R.E. method, %s parent (k = %s); ", .parent_lab[[parent]], .fmt(k, 5)) else "",
                       "noncentral t distribution (pwr; Champely, 2020)"),
       formula = list(tex = tex, text = text), sentence = sentence,
       refs = c("faul2007", "guenther1981", if (wil) "lehmann1975", "cohen1988"),
       power_fun = pf, target = power,
       dist = list(family = "t", df = df, ncp = ncp, tails = tails, crit = tc),
       symbols = c("delta", "d_cohen", if (wil) "k_are", "n1", "n2", "df", "beta", "t_nc", "t_crit",
                   "alpha", "r_ratio", "z_a", "z_b"))
}

.ss_t1 <- function(d, alpha, power, tails, test, parent, design) {
  test <- match.arg(test, c("t", "wilcoxon"))
  parent <- match.arg(parent, names(.are))
  .chk(d, if (design == "paired") "dz" else "d", 0, Inf, TRUE)
  .chk_ap(alpha, power)
  .chk_tails(tails)
  k <- if (test == "t") 1 else .are[[parent]]
  type <- if (design == "paired") "paired" else "one.sample"
  pf <- function(n, es = d) .pwr(pwr::pwr.t.test(n = k * n, d = es, sig.level = alpha, type = type,
                                                  alternative = .alt(tails)))
  zab <- stats::qnorm(1 - alpha / tails) + stats::qnorm(power)
  n <- .min_n(pf, power, lo = ceiling(2 / k), start = zab^2 / (k * d^2))
  df <- k * n - 1
  ncp <- d * sqrt(k * n)
  tc <- stats::qt(1 - alpha / tails, df)
  wil <- test == "wilcoxon"
  sym <- if (design == "paired") "dz" else "d"
  inputs <- list(`Tail(s)` = .tail_lab(tails))
  if (wil) inputs[["Parent distribution"]] <- .parent_lab[[parent]]
  inputs[[paste("Effect size", sym)]] <- d
  inputs <- c(inputs, list("Significance level \u03b1" = alpha, "Power (1 \u2212 \u03b2)" = power))
  outputs <- list("Noncentrality parameter \u03b4" = ncp, `Critical t` = tc, Df = df,
                  `Total sample size` = n, `Actual power` = pf(n))
  es <- list(type = if (design == "paired") "dz" else "d", value = d, symbol = sym)
  name <- if (design == "paired") {
    if (wil) "Wilcoxon signed-rank test (matched pairs)" else "paired-samples t test"
  } else {
    if (wil) "one-sample Wilcoxon signed-rank test" else "one-sample t test"
  }
  za_t <- if (tails == 2) "z_{1-\\alpha/2}" else "z_{1-\\alpha}"
  za_u <- if (tails == 2) "z\u2081\u208b\u03b1/\u2082" else "z\u2081\u208b\u03b1"
  sym_t <- if (design == "paired") "d_z" else "d"
  tex <- c(
    sprintf("\\delta = %s\\sqrt{%sN}, \\qquad df = %sN - 1", sym_t, if (wil) "k\\," else "", if (wil) "k\\," else ""),
    sprintf("1-\\beta = P\\left(|t'_{df,\\,\\delta}| > t_{%s,\\,df}\\right)", if (tails == 2) "1-\\alpha/2" else "1-\\alpha"),
    sprintf("N \\approx \\frac{(%s + z_{1-\\beta})^{2}}{%s%s^{2}} + \\frac{%s^{2}}{2}", za_t, if (wil) "k\\," else "", sym_t, za_t),
    if (design == "paired") "d_z = \\frac{|\\mu_1 - \\mu_2|}{\\sigma_{diff}}, \\qquad \\sigma_{diff} = \\sqrt{\\sigma_1^{2} + \\sigma_2^{2} - 2\\rho\\,\\sigma_1\\sigma_2}" else
      "d = \\frac{|\\mu - \\mu_0|}{\\sigma}"
  )
  text <- sprintf("%sPower = P(|t\u2032(df, \u03b4)| > t\u2081\u208b\u03b1%s(df)) with \u03b4 = %s\u221a(%sN) and df = %sN \u2212 1; N is the smallest sample size giving the target power. Closed-form approximation (Guenther, 1981): N \u2248 (%s + z\u2081\u208b\u03b2)\u00b2/%s + %s\u00b2/2.%s",
                  if (wil) sprintf("A.R.E. method with k = %s (%s parent). ", .fmt(k, 4), .parent_lab[[parent]]) else "",
                  if (tails == 2) "/\u2082" else "", sym, if (wil) "k\u00b7" else "", if (wil) "k\u00b7" else "",
                  za_u, if (wil) sprintf("(k\u00b7%s\u00b2)", sym) else paste0(sym, "\u00b2"), za_u,
                  if (design == "paired") " Effect size dz = |\u03bc\u2081 \u2212 \u03bc\u2082|/\u03c3diff, with \u03c3diff = \u221a(\u03c3\u2081\u00b2 + \u03c3\u2082\u00b2 \u2212 2\u03c1\u03c3\u2081\u03c3\u2082)." else " Effect size d = |\u03bc \u2212 \u03bc\u2080|/\u03c3.")
  sentence <- sprintf(
    "For the %s (%s), an a priori power analysis%s indicated that a total sample size of N = %s%s was required to detect an effect of Cohen's %s = %s%s with \u03b1 = %s and power (1 \u2212 \u03b2) = %s (actual power = %s; \u03b4 = %s, critical t(%s) = %s).",
    name, if (tails == 2) "two-tailed" else "one-tailed",
    if (wil) sprintf(" using the asymptotic relative efficiency method (%s parent distribution, A.R.E. = %s)", .parent_lab[[parent]], .apa(k, 3)) else "",
    .n_fmt(n), if (design == "paired") " pairs" else "", sym, .apa(d, 2), .es_phrase(es),
    .apa(alpha, 2, FALSE), .apa(power, 2, FALSE), .apa(pf(n), 3, FALSE),
    .apa(ncp, 2), .fmt(round(df, 2)), .apa(tc, 2))
  .ssc(test = if (design == "paired") {
    if (wil) "Means: Wilcoxon signed-rank test (matched pairs)" else
      "Means: Difference between two dependent means (matched pairs)"
  } else {
    if (wil) "Means: Wilcoxon signed-rank test (one sample case)" else
      "Means: Difference from constant (one sample case)"
  }, name = name, inputs = inputs, outputs = outputs, n = n, power = pf(n), es = es,
  method = paste0(if (wil) sprintf("A.R.E. method, %s parent (k = %s); ", .parent_lab[[parent]], .fmt(k, 5)) else "",
                  "noncentral t distribution (pwr; Champely, 2020)"),
  formula = list(tex = tex, text = text), sentence = sentence,
  refs = c("faul2007", "guenther1981", if (wil) "lehmann1975", if (design == "paired") "lakens2013", "cohen1988"),
  power_fun = pf, target = power,
  dist = list(family = "t", df = df, ncp = ncp, tails = tails, crit = tc),
  symbols = c("delta", if (design == "paired") "dz" else "d_cohen", if (wil) "k_are", "N", "df", "beta",
              "t_nc", "t_crit", "alpha", "z_a", "z_b",
              if (design == "paired") c("mu1", "mu2", "sigma_diff", "sigma1", "sigma2", "rho_meas") else c("mu", "mu0", "sigma")))
}

#' Sample size for paired (dependent) means or a one-sample mean
#'
#' `ss_ttest_paired()` replicates G*Power 3.1 "Means: Difference between two
#' dependent means (matched pairs)" (paired-samples t test; pre-post designs)
#' and `ss_ttest_one()` "Means: Difference from constant (one sample case)".
#' With `test = "wilcoxon"` both become the Wilcoxon signed-rank test by the
#' A.R.E. method. Power uses noncentral t with \eqn{\delta = d\sqrt{kN}} and
#' \eqn{df = kN - 1}, computed with [pwr::pwr.t.test()].
#'
#' @param dz Cohen's dz: mean of the differences divided by their SD
#'   (G*Power default 0.5). See [es_dz()].
#' @param d Cohen's d for a one-sample test: \eqn{|\mu - \mu_0|/\sigma}.
#' @inheritParams ss_ttest_ind
#' @return An object of class `ssc`.
#' @references
#' Champely, S. (2020). *pwr: Basic functions for power analysis* (R package
#' version 1.3-0). <https://CRAN.R-project.org/package=pwr>
#'
#' Faul, F., Erdfelder, E., Lang, A.-G., & Buchner, A. (2007). G*Power 3: A
#' flexible statistical power analysis program for the social, behavioral,
#' and biomedical sciences. *Behavior Research Methods*, 39(2), 175-191.
#' \doi{10.3758/BF03193146}
#'
#' Lakens, D. (2013). Calculating and reporting effect sizes to facilitate
#' cumulative science: A practical primer for t-tests and ANOVAs.
#' *Frontiers in Psychology*, 4, 863. \doi{10.3389/fpsyg.2013.00863}
#' @examples
#' ss_ttest_paired(dz = 0.5)                   # N = 34
#' ss_ttest_one(d = 0.625, tails = 1, power = 0.95)   # N = 30
#' ss_ttest_paired(dz = 0.5, test = "wilcoxon", parent = "normal")
#' @export
ss_ttest_paired <- function(dz = 0.5, alpha = 0.05, power = 0.80, tails = 2,
                            test = c("t", "wilcoxon"),
                            parent = c("min_are", "normal", "laplace", "logistic", "uniform")) {
  .ss_t1(dz, alpha, power, tails, test[1], parent[1], "paired")
}

#' @rdname ss_ttest_paired
#' @export
ss_ttest_one <- function(d = 0.5, alpha = 0.05, power = 0.80, tails = 2,
                         test = c("t", "wilcoxon"),
                         parent = c("min_are", "normal", "laplace", "logistic", "uniform")) {
  .ss_t1(d, alpha, power, tails, test[1], parent[1], "one")
}
