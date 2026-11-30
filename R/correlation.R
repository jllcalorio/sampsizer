# Exact distribution of the sample correlation coefficient -----------------
#
# For n bivariate-normal pairs with correlation rho, t = r * sqrt(n - 2) /
# sqrt(1 - r^2) is, conditional on the x values, noncentral t with n - 2 df
# and ncp = theta * sqrt(V), where theta = rho / sqrt(1 - rho^2) and
# V ~ chi-square(n - 1). Integrating over V gives the exact CDF of r.

# Noncentral t CDF, vectorised over ncp. Above |ncp| = 37.62 stats::pt() switches
# to a normal approximation, so integrate over the chi-square denominator there.
.pnt <- function(q, df, ncp) {
  out <- numeric(length(ncp))
  small <- abs(ncp) <= 37.5
  out[small] <- suppressWarnings(stats::pt(q, df, ncp[small]))
  lim <- stats::qchisq(c(1e-15, 1 - 1e-15), df)
  for (i in which(!small)) {
    g <- function(w) stats::pnorm(q * sqrt(w / df) - ncp[i]) * stats::dchisq(w, df)
    out[i] <- stats::integrate(g, lim[1], lim[2], rel.tol = 1e-12,
                               abs.tol = 1e-15, subdivisions = 1000L)$value
  }
  out
}

# P(R <= q) for the sample correlation of n pairs with population rho.
.pcor <- function(q, rho, n) {
  if (q <= -1) return(0)
  if (q >= 1) return(1)
  df <- n - 2
  tq <- q * sqrt(df / (1 - q^2))
  if (rho == 0) return(stats::pt(tq, df))
  th <- rho / sqrt(1 - rho^2)
  g <- function(v) .pnt(tq, df, th * sqrt(v)) * stats::dchisq(v, n - 1)
  lim <- stats::qchisq(c(1e-15, 1 - 1e-15), n - 1)
  stats::integrate(g, lim[1], lim[2], rel.tol = 1e-11, abs.tol = 1e-14,
                   subdivisions = 1000L)$value
}

# Quantile of the sample correlation distribution.
.qcor <- function(p, rho, n) {
  if (rho == 0) {
    t <- stats::qt(p, n - 2)
    return(t / sqrt(t^2 + n - 2))
  }
  se <- 1 / sqrt(max(n - 3, 1))
  zq <- stats::qnorm(p)
  f <- function(r) .pcor(r, rho, n) - p
  lo <- tanh(atanh(rho) + (zq - 4) * se)
  hi <- tanh(atanh(rho) + (zq + 4) * se)
  if (f(lo) > 0) lo <- -1 + 1e-12
  if (f(hi) < 0) hi <- 1 - 1e-12
  stats::uniroot(f, c(lo, hi), tol = 1e-13)$root
}

# Power of the test of H0: rho = rho0, as computed by G*Power (exact
# distribution for N < 10000, Fisher z approximation otherwise).
.cor_power <- function(n, rho, rho0, alpha, tails) {
  a <- alpha / tails
  up <- rho > rho0
  if (n >= 10000) {
    z <- stats::qnorm(1 - a)
    se <- 1 / sqrt(n - 3)
    m1 <- (atanh(rho) - atanh(rho0)) / se
    crit <- tanh(atanh(rho0) + c(-1, 1) * z * se)
    return(list(power = .pow_z(m1, 1, alpha, tails), lower = crit[1],
                upper = crit[2], exact = FALSE))
  }
  lower <- if (tails == 2 || !up) .qcor(a, rho0, n) else NA_real_
  upper <- if (tails == 2 || up) .qcor(1 - a, rho0, n) else NA_real_
  pw <- 0
  if (!is.na(lower)) pw <- pw + .pcor(lower, rho, n)
  if (!is.na(upper)) pw <- pw + 1 - .pcor(upper, rho, n)
  list(power = pw, lower = lower, upper = upper, exact = TRUE)
}

# Bonett & Wright (2000) Fisher-z power for Spearman and Kendall correlations.
.cor_bw_power <- function(n, rho, rho0, alpha, tails, method) {
  v <- if (method == "spearman") (1 + rho^2 / 2) / (n - 3) else 0.437 / (n - 4)
  .pow_z((atanh(rho) - atanh(rho0)) / sqrt(v), 1, alpha, tails)
}

#' Sample size for a correlation (Pearson, Spearman or Kendall)
#'
#' Replicates G*Power 3.1 "Exact - Correlation: Bivariate normal model"
#' (Faul et al., 2009): the test of \eqn{H_0: \rho = \rho_0} based on the
#' exact sampling distribution of Pearson's r. This is the right G*Power test
#' for an ordinary Pearson correlation. For Spearman's rank correlation or
#' Kendall's tau, the Fisher-z variance approximations of Bonett and Wright
#' (2000) are available through `method`.
#'
#' The exact CDF of r is evaluated as a mixture of noncentral t distributions,
#' which is mathematically identical to the algorithm of Barabesi and Greco
#' (2002) used by G*Power. As in G*Power's default options, the Fisher z
#' approximation is used when N >= 10,000.
#'
#' @param rho Expected population correlation under H1 (G*Power:
#'   "Correlation rho H1"). Use the correlation reported in previous studies
#'   (r, rho or r_s). G*Power default 0.3.
#' @param rho0 Correlation under H0 (G*Power: "Correlation rho H0"),
#'   usually 0.
#' @param alpha Significance level (type I error rate).
#' @param power Desired power, 1 - beta.
#' @param tails Number of tails, 1 or 2.
#' @param method `"pearson"` (exact, as in G*Power), `"spearman"` or
#'   `"kendall"` (Bonett & Wright, 2000 approximation; `rho` is then the
#'   expected Spearman rho or Kendall tau).
#' @return An object of class `ssc` (see [print.ssc()]) with the input and
#'   output parameters, the required total sample size `n`, the actual power,
#'   the formula and a manuscript-ready sentence.
#' @references
#' Barabesi, L., & Greco, L. (2002). A note on the exact computation of the
#' Student t, Snedecor F and sample correlation coefficient distribution
#' functions. *Journal of the Royal Statistical Society: Series D*, 51(1),
#' 105-110. \doi{10.1111/1467-9884.00302}
#'
#' Bonett, D. G., & Wright, T. A. (2000). Sample size requirements for
#' estimating Pearson, Kendall and Spearman correlations. *Psychometrika*,
#' 65(1), 23-28. \doi{10.1007/BF02294183}
#'
#' Faul, F., Erdfelder, E., Buchner, A., & Lang, A.-G. (2009). Statistical
#' power analyses using G*Power 3.1: Tests for correlation and regression
#' analyses. *Behavior Research Methods*, 41(4), 1149-1160.
#' \doi{10.3758/BRM.41.4.1149}
#' @examples
#' ss_correlation(rho = 0.3)                  # two-tailed, power .80
#' ss_correlation(rho = 0.65, rho0 = 0.60, power = 0.95)  # G*Power manual
#' ss_correlation(rho = 0.3, method = "spearman")
#' @export
ss_correlation <- function(rho = 0.3, rho0 = 0, alpha = 0.05, power = 0.80,
                           tails = 2, method = c("pearson", "spearman", "kendall")) {
  method <- match.arg(method)
  .chk(rho, "rho", -1, 1, TRUE, TRUE)
  .chk(rho0, "rho0", -1, 1, TRUE, TRUE)
  .chk_ap(alpha, power)
  .chk_tails(tails)
  if (abs(rho - rho0) < 1e-6) stop("`rho` must differ from `rho0`.", call. = FALSE)
  zab <- stats::qnorm(1 - alpha / tails) + stats::qnorm(power)
  start <- (zab / abs(atanh(rho) - atanh(rho0)))^2 + 3
  sym <- switch(method, pearson = "\u03c1", spearman = "\u03c1\u209b", kendall = "\u03c4")
  coef_name <- switch(method, pearson = "Pearson correlation",
                      spearman = "Spearman rank correlation",
                      kendall = "Kendall's tau correlation")
  if (method == "pearson") {
    pf <- function(n, es = rho) if (n < 3) NA_real_ else .cor_power(n, es, rho0, alpha, tails)$power
    n <- .min_n(pf, power, lo = 4, start = start)
    r <- .cor_power(n, rho, rho0, alpha, tails)
    crit <- if (tails == 2) {
      list(`Lower critical r` = r$lower, `Upper critical r` = r$upper)
    } else {
      stats::setNames(list(if (rho > rho0) r$upper else r$lower), "Critical r")
    }
    method_lab <- if (r$exact) "Exact distribution of r (Barabesi & Greco, 2002)" else
      "Large-sample Fisher z approximation (N \u2265 10,000)"
    dist <- list(family = "r", n = n, rho = rho, rho0 = rho0, tails = tails,
                 crit = unlist(crit, use.names = FALSE))
    refs <- c("faul2009", "barabesi2002", "cohen1988")
  } else {
    lo <- if (method == "spearman") 4 else 5
    pf <- function(n, es = rho) if (n <= lo - 1) NA_real_ else .cor_bw_power(n, es, rho0, alpha, tails, method)
    n <- .min_n(pf, power, lo = lo, start = start)
    r <- list(power = pf(n))
    crit <- list(`Critical z` = stats::qnorm(1 - alpha / tails))
    method_lab <- "Fisher z with the Bonett & Wright (2000) variance"
    se <- sqrt(if (method == "spearman") (1 + rho^2 / 2) / (n - 3) else 0.437 / (n - 4))
    dist <- list(family = "z", m1 = (atanh(rho) - atanh(rho0)) / se, s1 = 1,
                 tails = tails, crit = stats::qnorm(1 - alpha / tails))
    refs <- c("bonett2000", "cohen1988")
  }
  inputs <- list(`Tail(s)` = .tail_lab(tails))
  inputs[[paste0("Correlation ", sym, " under H\u2081")]] <- rho
  inputs[["Significance level \u03b1"]] <- alpha
  inputs[["Power (1 \u2212 \u03b2)"]] <- power
  inputs[[paste0("Correlation ", sym, " under H\u2080")]] <- rho0
  outputs <- c(crit, list(`Total sample size` = n, `Actual power` = r$power))
  es <- if (rho0 == 0) list(type = "r", value = abs(rho), symbol = sym) else
    list(type = "q", value = abs(atanh(rho) - atanh(rho0)), symbol = "Cohen's q")
  tex <- if (method == "pearson") c(
    "1-\\beta = P\\left(r \\le r_{L} \\mid \\rho_{1}, N\\right) + P\\left(r \\ge r_{U} \\mid \\rho_{1}, N\\right)",
    "N \\approx \\left( \\frac{z_{1-\\alpha/2} + z_{1-\\beta}}{z_{\\rho_1} - z_{\\rho_0}} \\right)^{2} + 3, \\qquad z_{\\rho} = \\tfrac{1}{2}\\ln\\frac{1+\\rho}{1-\\rho}"
  ) else c(
    sprintf("N = %d + %s \\left( \\frac{z_{1-\\alpha/2} + z_{1-\\beta}}{z_{%s_1} - z_{%s_0}} \\right)^{2}",
            if (method == "spearman") 3L else 4L,
            if (method == "spearman") "\\left(1 + \\frac{\\rho_s^{2}}{2}\\right)" else "0.437",
            if (method == "spearman") "\\rho" else "\\tau", if (method == "spearman") "\\rho" else "\\tau")
  )
  text <- if (method == "pearson") {
    "Power = P(r \u2264 r_L | \u03c1\u2081, N) + P(r \u2265 r_U | \u03c1\u2081, N), where r_L and r_U are the critical values from the exact sampling distribution of r under H\u2080; N is the smallest sample size giving the target power. Closed-form approximation: N \u2248 [(z\u2081\u208b\u03b1/\u2082 + z\u2081\u208b\u03b2) / (z(\u03c1\u2081) \u2212 z(\u03c1\u2080))]\u00b2 + 3, with Fisher's z(\u03c1) = \u00bd ln[(1 + \u03c1)/(1 \u2212 \u03c1)]."
  } else if (method == "spearman") {
    "N = 3 + (1 + \u03c1\u209b\u00b2/2) \u00d7 [(z\u2081\u208b\u03b1/\u2082 + z\u2081\u208b\u03b2) / (z(\u03c1\u209b\u2081) \u2212 z(\u03c1\u209b\u2080))]\u00b2, with Fisher's z(\u03c1) = \u00bd ln[(1 + \u03c1)/(1 \u2212 \u03c1)] (Bonett & Wright, 2000)."
  } else {
    "N = 4 + 0.437 \u00d7 [(z\u2081\u208b\u03b1/\u2082 + z\u2081\u208b\u03b2) / (z(\u03c4\u2081) \u2212 z(\u03c4\u2080))]\u00b2, with Fisher's z(\u03c4) = \u00bd ln[(1 + \u03c4)/(1 \u2212 \u03c4)] (Bonett & Wright, 2000)."
  }
  if (tails == 1) text <- gsub("\u03b1/\u2082", "\u03b1", text, fixed = TRUE)
  if (tails == 1) tex <- gsub("\\alpha/2", "\\alpha", tex, fixed = TRUE)
  lab <- .es_phrase(es)
  sentence <- sprintf(
    "For the %s, an a priori power analysis (%s test; %s) indicated that a total sample size of N = %s was required to detect a correlation of %s = %s%s against H\u2080: %s = %s, with \u03b1 = %s and power (1 \u2212 \u03b2) = %s (actual power = %s).",
    coef_name, if (tails == 2) "two-tailed" else "one-tailed",
    if (method == "pearson") "exact bivariate normal model as in G*Power 3.1" else "Fisher z approximation of Bonett & Wright, 2000",
    .n_fmt(n), sym, .apa(rho, 2, FALSE), lab, sym, if (rho0 == 0) "0" else .apa(rho0, 2, FALSE),
    .apa(alpha, 2, FALSE), .apa(power, 2, FALSE), .apa(r$power, 3, FALSE))
  .ssc(test = "Correlation: Bivariate normal model",
       name = coef_name, inputs = inputs, outputs = outputs, n = n,
       power = r$power, es = es, method = method_lab,
       formula = list(tex = tex, text = text), sentence = sentence, refs = refs,
       power_fun = pf, dist = dist, target = power,
       es_axis = .axis(sym, rho, lim = c(-0.99, 0.99), null = rho0),
       symbols = if (method == "pearson") c("beta", "r_sample", "r_L", "r_U", "rho1", "rho0", "N", "z_a", "z_b", "z_fisher") else
         c("N", if (method == "spearman") c("rho_s1", "rho_s0") else c("tau1", "tau0"), "z_a", "z_b", "z_fisher"),
       plot_fun = if (method == "pearson" && rho0 != 0) function(n, es = rho) {
         .pow_z((atanh(es) - atanh(rho0)) * sqrt(n - 3), 1, alpha, tails)
       })
}
