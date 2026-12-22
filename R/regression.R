# Linear multiple regression -------------------------------------------------

#' Sample size for linear multiple regression (R-squared tests)
#'
#' Replicates two G*Power 3.1 F tests (fixed model):
#' * "Linear multiple regression: Fixed model, R2 deviation from zero"
#'   (`tested = predictors`): does the whole model explain variance? Used for
#'   simple and multiple linear regression.
#' * "Linear multiple regression: Fixed model, R2 increase"
#'   (`tested < predictors`): does a set of `tested` predictors add to the
#'   others (hierarchical regression, R-squared change)? With `tested = 1` it
#'   tests a single regression coefficient (two-tailed).
#'
#' Power is \eqn{P(F' > F_{1-\alpha}(q, N - p - 1))}, where \eqn{F'} is
#' noncentral F with \eqn{\lambda = f^2 N} (Faul et al., 2009).
#'
#' @param f2 Cohen's f-squared (G*Power default 0.15, "medium"). From
#'   R-squared: \eqn{f^2 = R^2/(1 - R^2)}; see [es_f2()].
#' @param predictors Total number of predictors in the model (p).
#' @param tested Number of predictors being tested (q); equals `predictors`
#'   for the R-squared deviation from zero test.
#' @param alpha Significance level.
#' @param power Desired power.
#' @return An object of class `ssc`.
#' @references
#' Cohen, J. (1988). *Statistical power analysis for the behavioral
#' sciences* (2nd ed.). Lawrence Erlbaum Associates.
#'
#' Faul, F., Erdfelder, E., Buchner, A., & Lang, A.-G. (2009). Statistical
#' power analyses using G*Power 3.1: Tests for correlation and regression
#' analyses. *Behavior Research Methods*, 41(4), 1149-1160.
#' \doi{10.3758/BRM.41.4.1149}
#' @examples
#' ss_regression(f2 = 0.15, predictors = 5)
#' ss_regression(f2 = 0.0714286, predictors = 9, tested = 4, alpha = 0.01)
#' @export
ss_regression <- function(f2 = 0.15, predictors = 5, tested = predictors,
                          alpha = 0.05, power = 0.80) {
  .chk(f2, "f2", 0, Inf, TRUE)
  .chk(predictors, "predictors", 1, 1000, int = TRUE)
  .chk(tested, "tested", 1, predictors, int = TRUE)
  .chk_ap(alpha, power)
  inc <- tested < predictors
  # pwr's lambda = f2 (u + v + 1) equals G*Power's f2 N only for the omnibus test.
  # The overall model is reported as R-squared, an increase as f-squared; power_fun() takes that metric.
  es0 <- if (inc) f2 else f2 / (1 + f2)
  pf <- function(n, es = es0) {
    if (inc) .pow_f(es * n, tested, n - predictors - 1, alpha) else
      .pwr(pwr::pwr.f2.test(u = predictors, v = n - predictors - 1, f2 = es / (1 - es), sig.level = alpha))
  }
  start <- ((stats::qnorm(1 - alpha) + stats::qnorm(power))^2 + tested) / f2
  n <- .min_n(pf, power, lo = predictors + 2, start = start)
  df2 <- n - predictors - 1
  fc <- stats::qf(1 - alpha, tested, df2)
  inputs <- list("Effect size f\u00b2" = f2, "Significance level \u03b1" = alpha,
                 "Power (1 \u2212 \u03b2)" = power)
  if (inc) {
    inputs[["Number of tested predictors"]] <- tested
    inputs[["Total number of predictors"]] <- predictors
  } else {
    inputs <- c(list("Effect size R\u00b2" = es0), inputs, list(`Number of predictors` = predictors))
  }
  outputs <- list("Noncentrality parameter \u03bb" = f2 * n, `Critical F` = fc,
                  `Numerator df` = tested, `Denominator df` = df2,
                  `Total sample size` = n, `Actual power` = pf(n))
  test <- if (inc) "Linear multiple regression: Fixed model, R\u00b2 increase" else
    "Linear multiple regression: Fixed model, R\u00b2 deviation from zero"
  name <- if (inc) {
    if (tested == 1) "multiple linear regression (test of a single predictor)" else
      "hierarchical multiple regression (R\u00b2 change)"
  } else if (predictors == 1) "simple linear regression" else "multiple linear regression"
  tex <- c("1-\\beta = P\\left(F'_{q,\\,N-p-1,\\,\\lambda} > F_{1-\\alpha;\\,q,\\,N-p-1}\\right), \\qquad \\lambda = f^{2} N",
           if (inc) "f^{2} = \\frac{R^{2}_{full} - R^{2}_{reduced}}{1 - R^{2}_{full}}" else "f^{2} = \\frac{R^{2}}{1 - R^{2}}")
  text <- sprintf("Power = P(F\u2032(q, N \u2212 p \u2212 1; \u03bb) > F\u2081\u208b\u03b1(q, N \u2212 p \u2212 1)), with noncentrality \u03bb = f\u00b2 \u00d7 N, q = %d tested predictor(s) and p = %d predictor(s) in total; N is the smallest sample size giving the target power. %s",
                  tested, predictors,
                  if (inc) "f\u00b2 = (R\u00b2full \u2212 R\u00b2reduced)/(1 \u2212 R\u00b2full)." else "f\u00b2 = R\u00b2/(1 \u2212 R\u00b2).")
  es <- if (inc) list(type = "f2", value = f2, symbol = "f\u00b2") else list(type = "R2", value = es0, symbol = "R\u00b2")
  sentence <- sprintf(
    "For the %s with %s, an a priori power analysis (F test) indicated that a total sample size of N = %s was required to detect an effect of %s = %s%s with \u03b1 = %s and power (1 \u2212 \u03b2) = %s (actual power = %s; \u03bb = %s, critical F(%d, %s) = %s).",
    name,
    if (inc) sprintf("%d tested predictor(s) among %d predictors", tested, predictors) else
      sprintf("%d predictor%s", predictors, if (predictors > 1) "s" else ""),
    .n_fmt(n), es$symbol, if (inc) .apa(f2, 2) else .apa(es0, 3, FALSE),
    .es_phrase(es, if (inc) sprintf("partial R\u00b2 = %s", .apa(f2 / (1 + f2), 3, FALSE)) else sprintf("Cohen's f\u00b2 = %s", .apa(f2, 2))),
    .apa(alpha, 2, FALSE), .apa(power, 2, FALSE),
    .apa(pf(n), 3, FALSE), .apa(f2 * n, 2), tested, .n_fmt(df2), .apa(fc, 2))
  .ssc(test = test, name = name, inputs = inputs, outputs = outputs, n = n,
       power = pf(n), es = es, es_axis = .axis(es$symbol, es$value, lim = c(0, if (inc) Inf else 1)),
       method = if (inc) "Noncentral F distribution" else "Noncentral F distribution (pwr; Champely, 2020)",
       formula = list(tex = tex, text = text), sentence = sentence,
       refs = c("faul2009", "cohen1988"), power_fun = pf, target = power,
       dist = list(family = "F", df1 = tested, df2 = df2, ncp = f2 * n, crit = fc),
       symbols = c("beta", "F_nc", "F_crit", "alpha", "q_tested", "p_pred", "N", "lambda", "f2",
                   if (inc) c("R2_full", "R2_reduced") else "R2"))
}

# Predictor distributions for logistic and Poisson regression --------------

.xd_defaults <- list(binomial = c(pi = 0.5), normal = c(mean = 0, sd = 1),
                     lognormal = c(meanlog = 0, sdlog = 1), poisson = c(lambda = 1),
                     uniform = c(min = 0, max = 1), exponential = c(rate = 1))

.x_dist <- function(dist, par) {
  def <- .xd_defaults[[dist]]
  if (is.null(par)) par <- def
  if (!is.numeric(par) || length(par) != length(def) || !all(is.finite(par)))
    stop(sprintf("`x_par` for a %s predictor needs %d finite number(s): %s.",
                 dist, length(def), paste(names(def), collapse = ", ")), call. = FALSE)
  par <- stats::setNames(as.numeric(par), names(def))
  bad <- switch(dist,
                binomial = !(par[1] > 0 && par[1] < 1), normal = par[2] <= 0,
                lognormal = par[2] <= 0, poisson = par[1] <= 0,
                uniform = par[2] <= par[1], exponential = par[1] <= 0)
  if (bad) stop(sprintf("`x_par` for a %s predictor needs %s.", dist,
                        switch(dist, binomial = "0 < pi < 1", normal = "sd > 0", lognormal = "sdlog > 0",
                               poisson = "lambda > 0", uniform = "min < max", exponential = "rate > 0")), call. = FALSE)
  list(dist = dist, par = par)
}

# E[X^k w(X)] for k = 0, 1, 2 where w(x) = h(b0 + b1 x).
.xmoments <- function(h, b0, b1, xd, log_link) {
  p <- xd$par
  if (xd$dist %in% c("binomial", "poisson")) {
    x <- if (xd$dist == "binomial") 0:1 else
      0:(stats::qpois(1 - 1e-15, p[1] * max(1, if (log_link) exp(b1) else 1)) + 25)
    fx <- if (xd$dist == "binomial") c(1 - p[1], p[1]) else stats::dpois(x, p[1])
    w <- fx * h(b0 + b1 * x)
    return(c(sum(w), sum(w * x), sum(w * x^2)))
  }
  # Integrate over u with X = tr(u): u = log(X) for the lognormal, u = X otherwise.
  tr <- identity
  if (xd$dist == "lognormal") {
    lo <- p[1] - 12 * p[2]
    hi <- p[1] + 12 * p[2] + 2 * p[2]^2
    fu <- function(u) stats::dnorm(u, p[1], p[2])
    tr <- exp
  } else if (xd$dist == "normal") {
    ctr <- p[1] + if (log_link) b1 * p[2]^2 else 0
    lo <- ctr - 12 * p[2]
    hi <- ctr + 12 * p[2]
    fu <- function(u) stats::dnorm(u, p[1], p[2])
  } else if (xd$dist == "uniform") {
    lo <- p[1]
    hi <- p[2]
    fu <- function(u) stats::dunif(u, p[1], p[2])
  } else {
    rate <- p[1] - if (log_link) b1 else 0
    if (rate <= 0) stop("The Poisson-regression information is infinite for an exponential predictor when exp(b1) >= exp(rate).", call. = FALSE)
    lo <- 0
    hi <- 60 / rate
    fu <- function(u) stats::dexp(u, p[1])
  }
  g <- function(u, k) fu(u) * tr(u)^k * h(b0 + b1 * tr(u))
  vapply(0:2, function(k) stats::integrate(g, lo, hi, k = k, rel.tol = 1e-10,
                                           subdivisions = 1000L)$value, 0)
}

# Variance of b1-hat for one observation: element [2, 2] of the inverse
# Fisher information matrix.
.vbeta <- function(m) m[1] / (m[1] * m[3] - m[2]^2)

.x_label <- function(xd) {
  p <- xd$par
  switch(xd$dist,
         binomial = sprintf("Binomial (\u03c0 = %s)", .fmt(p[1], 4)),
         normal = sprintf("Normal (\u03bc = %s, \u03c3 = %s)", .fmt(p[1], 4), .fmt(p[2], 4)),
         lognormal = sprintf("Lognormal (\u03bc = %s, \u03c3 = %s)", .fmt(p[1], 4), .fmt(p[2], 4)),
         poisson = sprintf("Poisson (\u03bb = %s)", .fmt(p[1], 4)),
         uniform = sprintf("Uniform (a = %s, b = %s)", .fmt(p[1], 4), .fmt(p[2], 4)),
         exponential = sprintf("Exponential (\u03bb = %s)", .fmt(p[1], 4)))
}

.x_inputs <- function(xd) {
  p <- xd$par
  l <- list(`X distribution` = tools::toTitleCase(xd$dist))
  nm <- switch(xd$dist, binomial = "X parm \u03c0", normal = c("X parm \u03bc", "X parm \u03c3"),
               lognormal = c("X parm \u03bc", "X parm \u03c3"), poisson = "X parm \u03bb",
               uniform = c("X parm a", "X parm b"), exponential = "X parm \u03bb")
  c(l, stats::setNames(as.list(unname(p)), nm))
}

.method_choices <- c("demidenko_vc", "demidenko", "hsieh", "signorini")

.method_label <- function(m) switch(m,
  demidenko_vc = "Large-sample z test, Demidenko (2007) with variance correction",
  demidenko = "Large-sample z test, Demidenko (2007) without variance correction",
  hsieh = "Large-sample z test, Hsieh et al. (1998)",
  signorini = "Large-sample z test, Signorini (1991)")

# Logistic regression --------------------------------------------------------

#' Sample size for logistic regression
#'
#' Replicates G*Power 3.1 "z tests - Logistic regression" for the Wald test of
#' one predictor X, with the large-sample procedures of Demidenko (2007; the
#' G*Power default, with variance correction) or Hsieh et al. (1998).
#' Other covariates are handled with the Hsieh et al. (1998) correction
#' \eqn{N' = N/(1 - R^2)}.
#'
#' Effect size: G*Power's two probabilities \eqn{p_1} = Pr(Y=1|X=1) under H0,
#' the event probability when X has no effect (for a binary X, the outcome
#' rate in the reference group X = 0), and \eqn{p_2} = Pr(Y=1|X=1) under H1 (the
#' outcome rate when X = 1, or one unit above X = 0). The odds ratio is
#' \eqn{OR = [p_2/(1-p_2)]/[p_1/(1-p_1)]}.
#'
#' For a fixed N, the power of the Wald test rises with the odds ratio only up
#' to a point and then falls (Hauck & Donner, 1977), so a very extreme odds
#' ratio can need a larger N than a moderate one. When the odds ratio lies past
#' that point, the result carries a `note` (shown by `print()` and added to
#' the manuscript sentence).
#'
#' @param or Odds ratio for a one-unit increase in X, i.e. exposed (X = 1)
#'   versus reference (X = 0) for a binary X. G*Power default 1.5. Ignored
#'   when `prob_h1` is given.
#' @param prob_h0 Pr(Y = 1 | X = 1) under H0: baseline event probability.
#'   G*Power default 0.2.
#' @param prob_h1 Optional Pr(Y = 1 | X = 1) under H1; if given, the odds
#'   ratio is computed from `prob_h0` and `prob_h1`.
#' @param alpha Significance level.
#' @param power Desired power.
#' @param tails 1 or 2.
#' @param r2_other R-squared of X regressed on the other covariates
#'   (G*Power "R2 other X"); 0 when X is the only predictor. From a VIF:
#'   \eqn{R^2 = 1 - 1/VIF}.
#' @param x_dist Distribution of X: `"binomial"` (binary X; default here),
#'   `"normal"` (G*Power's default), `"lognormal"`, `"poisson"`, `"uniform"`
#'   or `"exponential"`.
#' @param x_par Parameters of the X distribution, in order: binomial `pi`
#'   (proportion with X = 1, default 0.5); normal `mean`, `sd` (0, 1);
#'   lognormal `meanlog`, `sdlog` (0, 1); poisson `lambda` (1); uniform `min`,
#'   `max` (0, 1); exponential `rate` (1).
#' @param method `"demidenko_vc"` (default), `"demidenko"` or `"hsieh"`
#'   (binary or standard-normal X only).
#' @return An object of class `ssc`.
#' @references
#' Demidenko, E. (2007). Sample size determination for logistic regression
#' revisited. *Statistics in Medicine*, 26(18), 3385-3397.
#' \doi{10.1002/sim.2771}
#'
#' Faul, F., Erdfelder, E., Buchner, A., & Lang, A.-G. (2009). Statistical
#' power analyses using G*Power 3.1: Tests for correlation and regression
#' analyses. *Behavior Research Methods*, 41(4), 1149-1160.
#' \doi{10.3758/BRM.41.4.1149}
#'
#' Hauck, W. W., & Donner, A. (1977). Wald's test as applied to hypotheses in
#' logit analysis. *Journal of the American Statistical Association*,
#' 72(360a), 851-853. \doi{10.1080/01621459.1977.10479969}
#'
#' Hsieh, F. Y., Bloch, D. A., & Larsen, M. D. (1998). A simple method of
#' sample size calculation for linear and logistic regression. *Statistics in
#' Medicine*, 17(14), 1623-1634.
#' \doi{10.1002/(SICI)1097-0258(19980730)17:14<1623::AID-SIM871>3.0.CO;2-S}
#' @examples
#' ss_logistic()
#' ss_logistic(prob_h0 = 0.05, prob_h1 = 0.10, power = 0.95)
#' ss_logistic(or = 1.5, prob_h0 = 0.5, power = 0.95, x_dist = "normal")
#' @export
ss_logistic <- function(or = 1.5, prob_h0 = 0.2, prob_h1 = NULL, alpha = 0.05,
                        power = 0.80, tails = 2, r2_other = 0,
                        x_dist = c("binomial", "normal", "lognormal", "poisson", "uniform", "exponential"),
                        x_par = NULL, method = c("demidenko_vc", "demidenko", "hsieh")) {
  x_dist <- match.arg(x_dist)
  method <- match.arg(method)
  .chk(prob_h0, "prob_h0", 0, 1, TRUE, TRUE)
  if (!is.null(prob_h1)) {
    .chk(prob_h1, "prob_h1", 0, 1, TRUE, TRUE)
    or <- (prob_h1 / (1 - prob_h1)) / (prob_h0 / (1 - prob_h0))
  }
  .chk(or, "or", 0, Inf, TRUE)
  if (abs(log(or)) < 1e-8) stop("The odds ratio must differ from 1.", call. = FALSE)
  .chk_ap(alpha, power)
  .chk_tails(tails)
  .chk(r2_other, "r2_other", 0, 1, hi_open = TRUE)
  xd <- .x_dist(x_dist, x_par)
  b0 <- stats::qlogis(prob_h0)
  b1 <- log(or)
  p2 <- stats::plogis(b0 + b1)
  note <- NULL
  if (method == "hsieh" && !(x_dist == "binomial" ||
                             (x_dist == "normal" && all(xd$par == c(0, 1))))) {
    method <- "demidenko_vc"
    note <- "Hsieh et al. (1998) needs a binary or standard-normal X; switched to Demidenko (2007), as G*Power does."
  }
  za <- stats::qnorm(1 - alpha / tails)
  if (method == "hsieh") {
    if (x_dist == "normal") {
      pf <- function(n, es = or) stats::pnorm(sqrt(n * (1 - r2_other) * prob_h0 * (1 - prob_h0)) * abs(log(es)) - za)
      n0 <- (za + stats::qnorm(power))^2 / (prob_h0 * (1 - prob_h0) * b1^2)
    } else {
      B <- xd$par[1]
      pf <- function(n, es = or) {
        q2 <- stats::plogis(b0 + log(es))
        pb <- (1 - B) * prob_h0 + B * q2
        num <- sqrt(n * (1 - r2_other) * (prob_h0 - q2)^2 * (1 - B)) - za * sqrt(pb * (1 - pb) / B)
        stats::pnorm(num / sqrt(prob_h0 * (1 - prob_h0) + q2 * (1 - q2) * (1 - B) / B))
      }
      pb <- (1 - B) * prob_h0 + B * p2
      n0 <- (za * sqrt(pb * (1 - pb) / B) + stats::qnorm(power) *
               sqrt(prob_h0 * (1 - prob_h0) + p2 * (1 - p2) * (1 - B) / B))^2 /
        ((prob_h0 - p2)^2 * (1 - B))
    }
    n <- ceiling(n0 / (1 - r2_other) - 1e-9)
    dist <- list(family = "z", m1 = sign(b1) * (stats::qnorm(pf(n)) + za), s1 = 1,
                 tails = tails, crit = za)
  } else {
    h <- function(eta) stats::plogis(eta) * (1 - stats::plogis(eta))
    v1_of <- function(es) .vbeta(.xmoments(h, b0, es, xd, FALSE))
    s1_of <- function(es, v1) {
      if (method == "demidenko") return(1)
      mu <- .xmoments(function(eta) stats::plogis(eta), b0, es, xd, FALSE)[1]
      v0 <- .vbeta(.xmoments(h, stats::qlogis(mu), 0, xd, FALSE))
      a <- switch(x_dist, lognormal = 0.75, binomial = 0.85, 1)
      sqrt((a * v0 + (1 - a) * v1) / v1)
    }
    v1 <- v1_of(b1)
    s1 <- s1_of(b1, v1)
    pf <- function(n, es = or) {
      b <- log(es)
      if (isTRUE(all.equal(b, b1))) {
        v <- v1
        s <- s1
      } else {
        v <- v1_of(b)
        s <- s1_of(b, v)
      }
      .pow_z(b * sqrt(n * (1 - r2_other) / v), s, alpha, tails)
    }
    start <- v1 * (za + stats::qnorm(power) * s1)^2 / (b1^2 * (1 - r2_other))
    n <- .min_n(pf, power, lo = 2, start = start)
    dist <- list(family = "z", m1 = b1 * sqrt(n * (1 - r2_other) / v1), s1 = s1,
                 tails = tails, crit = za)
  }
  inputs <- c(list(`Tail(s)` = .tail_lab(tails), `Odds ratio` = or,
                   "Pr(Y = 1 | X = 1) under H\u2080" = prob_h0,
                   "Pr(Y = 1 | X = 1) under H\u2081" = p2,
                   "Significance level \u03b1" = alpha, "Power (1 \u2212 \u03b2)" = power,
                   "R\u00b2 other X" = r2_other), .x_inputs(xd))
  outputs <- list(`Critical z` = sign(b1) * za, `Total sample size` = n,
                  `Actual power` = pf(n))
  es <- list(type = "or", value = or, symbol = "OR")
  tex <- if (method == "hsieh") {
    if (x_dist == "normal") "N = \\frac{(z_{1-\\alpha/2} + z_{1-\\beta})^{2}}{p_1(1-p_1)\\,\\beta_1^{2}\\,(1-R^{2})}" else
      "N = \\frac{\\left[z_{1-\\alpha/2}\\sqrt{\\bar p(1-\\bar p)/B} + z_{1-\\beta}\\sqrt{p_1(1-p_1) + p_2(1-p_2)(1-B)/B}\\right]^{2}}{(p_1-p_2)^{2}(1-B)(1-R^{2})}"
  } else c(
    "z = \\hat\\beta_1/SE(\\hat\\beta_1) \\sim N(m_1, s_1) \\text{ under } H_1, \\qquad m_1 = \\beta_1\\sqrt{N(1-R^{2})/v_1}",
    "s_1 = \\sqrt{\\frac{a\\,v_0 + (1-a)\\,v_1}{v_1}}, \\qquad N \\approx \\frac{v_1\\,(z_{1-\\alpha/2} + z_{1-\\beta}\\,s_1)^{2}}{\\beta_1^{2}(1-R^{2})}, \\qquad \\beta_1 = \\ln(OR)"
  )
  text <- if (method == "hsieh") {
    "Hsieh et al. (1998) formula: N = (z\u2081\u208b\u03b1/\u2082 + z\u2081\u208b\u03b2)\u00b2 / [p\u2081(1 \u2212 p\u2081)\u03b2\u2081\u00b2] for a standard-normal X, or N = [z\u2081\u208b\u03b1/\u2082\u221a(p\u0304(1 \u2212 p\u0304)/B) + z\u2081\u208b\u03b2\u221a(p\u2081(1 \u2212 p\u2081) + p\u2082(1 \u2212 p\u2082)(1 \u2212 B)/B)]\u00b2 / [(p\u2081 \u2212 p\u2082)\u00b2(1 \u2212 B)] for a binary X with B = Pr(X = 1); then N\u2032 = N/(1 \u2212 R\u00b2)."
  } else {
    sprintf("Wald test z = \u03b2\u0302\u2081/SE(\u03b2\u0302\u2081) ~ N(m\u2081, s\u2081) under H\u2081 (Demidenko, 2007), with \u03b2\u2081 = ln(OR), m\u2081 = \u03b2\u2081\u221a(N(1 \u2212 R\u00b2)/v\u2081) and s\u2081 = \u221a[(a\u00b7v\u2080 + (1 \u2212 a)\u00b7v\u2081)/v\u2081], where v\u2081 and v\u2080 are the variances of \u03b2\u0302\u2081 (inverse Fisher information) under H\u2081 and H\u2080 and a = %s; N \u2248 v\u2081(z\u2081\u208b\u03b1/\u2082 + z\u2081\u208b\u03b2\u00b7s\u2081)\u00b2 / [\u03b2\u2081\u00b2(1 \u2212 R\u00b2)], refined to the smallest N reaching the target power.",
            if (method == "demidenko") "0 (no variance correction)" else switch(x_dist, lognormal = "0.75", binomial = "0.85", "1"))
  }
  if (tails == 1) {
    text <- gsub("\u03b1/\u2082", "\u03b1", text, fixed = TRUE)
    tex <- gsub("\\alpha/2", "\\alpha", tex, fixed = TRUE)
  }
  pr <- function(x) .apa(x, 3, FALSE)
  # Hauck-Donner effect: past some odds ratio the Wald test loses power as the effect grows
  hd <- isTRUE(.safe(pf)(n, exp(1.05 * b1)) < pf(n))
  sentence <- sprintf(
    "For the binary logistic regression, an a priori power analysis (%s Wald z test; %s) indicated that a total sample size of N = %s was required to detect an odds ratio of OR = %s%s, corresponding to Pr(Y = 1 | X = 1) = %s versus %s under H\u2080, with \u03b1 = %s and power (1 \u2212 \u03b2) = %s (actual power = %s). The predictor was assumed to follow a %s distribution%s.",
    if (tails == 2) "two-tailed" else "one-tailed", .method_label(method), .n_fmt(n),
    .apa(or, 2), .es_phrase(es), pr(p2), pr(prob_h0), .apa(alpha, 2, FALSE),
    .apa(power, 2, FALSE), pr(pf(n)), tolower(.x_label(xd)),
    if (r2_other > 0) sprintf(" and its R\u00b2 with the other covariates to be %s", .apa(r2_other, 2, FALSE)) else "")
  if (hd) sentence <- paste(sentence, "The assumed odds ratio lies beyond the value at which the Wald test is most powerful (Hauck & Donner, 1977), so the required sample size increases with the odds ratio.")
  .ssc(test = "Logistic regression", name = "binary logistic regression",
       inputs = inputs, outputs = outputs, n = n, power = pf(n), es = es,
       method = paste(c(.method_label(method), note), collapse = ". "),
       formula = list(tex = tex, text = text), sentence = sentence,
       refs = c("faul2009", if (method == "hsieh") "hsieh1998" else "demidenko2007",
                "hsieh1998", "chen2010"),
       power_fun = pf, dist = dist, target = power,
       es_axis = .axis("OR", or, ratio = TRUE),
       symbols = if (method == "hsieh") {
         c("N", "z_a", "z_b", if (x_dist == "normal") c("p1_logit", "beta1_logit") else c("p1_logit", "p2_logit", "pbar", "B_prop"), "R2_other")
       } else c("z_wald", "beta1_logit", "se", "m1", "s1", "N", "R2_other", "v1", "v0", "a_vc", "z_a", "z_b", "OR"),
       note = if (hd) "The odds ratio lies beyond the value at which the Wald test is most powerful (Hauck & Donner, 1977): at this N, an odds ratio further from 1 would give less power, so the required N grows with the effect. Check that so extreme an odds ratio is plausible; a likelihood-ratio test does not lose power this way.")
}

# Poisson regression ---------------------------------------------------------

#' Sample size for Poisson regression
#'
#' Replicates G*Power 3.1 "z tests - Poisson regression": the Wald test of
#' one predictor X on an event rate (counts per unit of exposure). The
#' default large-sample procedure is Demidenko (2007) with variance
#' correction, which G*Power recommends; Signorini (1991) is available to
#' check published results.
#'
#' @param rate_ratio Exp(beta1): the rate ratio for a one-unit increase in X
#'   (exposed vs. unexposed for a binary X; incidence rate ratio, IRR).
#'   G*Power default 1.3 (a 30% increase).
#' @param base_rate Base rate exp(beta0): the mean event rate under H0 (rate
#'   when X = 0). G*Power default 0.85.
#' @param exposure Mean exposure time (the time unit in which events are
#'   counted). G*Power default 1.
#' @param alpha Significance level.
#' @param power Desired power.
#' @param tails 1 or 2.
#' @param r2_other R-squared of X with the other covariates.
#' @param x_dist,x_par Distribution of X and its parameters, as in
#'   [ss_logistic()]; G*Power's default is a standard normal X.
#' @param method `"demidenko_vc"` (default), `"demidenko"` or `"signorini"`.
#' @return An object of class `ssc`.
#' @references
#' Demidenko, E. (2007). Sample size determination for logistic regression
#' revisited. *Statistics in Medicine*, 26(18), 3385-3397.
#' \doi{10.1002/sim.2771}
#'
#' Signorini, D. F. (1991). Sample size for Poisson regression.
#' *Biometrika*, 78(2), 446-450. \doi{10.1093/biomet/78.2.446}
#' @examples
#' ss_poisson()
#' ss_poisson(1.3, 0.85, tails = 1, power = 0.95, x_dist = "binomial",
#'            method = "signorini")
#' @export
ss_poisson <- function(rate_ratio = 1.3, base_rate = 0.85, exposure = 1,
                       alpha = 0.05, power = 0.80, tails = 2, r2_other = 0,
                       x_dist = c("normal", "binomial", "lognormal", "poisson", "uniform", "exponential"),
                       x_par = NULL, method = c("demidenko_vc", "demidenko", "signorini")) {
  x_dist <- match.arg(x_dist)
  method <- match.arg(method)
  .chk(rate_ratio, "rate_ratio", 0, Inf, TRUE)
  if (abs(log(rate_ratio)) < 1e-8) stop("`rate_ratio` must differ from 1.", call. = FALSE)
  .chk(base_rate, "base_rate", 0, Inf, TRUE)
  .chk(exposure, "exposure", 0, Inf, TRUE)
  .chk_ap(alpha, power)
  .chk_tails(tails)
  .chk(r2_other, "r2_other", 0, 1, hi_open = TRUE)
  xd <- .x_dist(x_dist, x_par)
  if (x_dist == "lognormal" && rate_ratio > 1)
    stop("For a lognormal X the Poisson-regression information diverges when exp(b1) > 1.", call. = FALSE)
  b0 <- log(base_rate)
  b1 <- log(rate_ratio)
  za <- stats::qnorm(1 - alpha / tails)
  parts <- function(es) {
    v1 <- .vbeta(.xmoments(exp, b0, es, xd, TRUE))
    if (method == "signorini") {
      v0 <- .vbeta(.xmoments(exp, b0, 0, xd, TRUE))
      return(c(v = v0, s = sqrt(v1 / v0)))
    }
    if (method == "demidenko") return(c(v = v1, s = 1))
    mu <- .xmoments(exp, b0, es, xd, TRUE)[1]
    v0 <- .vbeta(.xmoments(exp, log(mu), 0, xd, TRUE))
    a <- if (x_dist == "lognormal") 0.75 else 1
    c(v = v1, s = sqrt((a * v0 + (1 - a) * v1) / v1))
  }
  pp <- tryCatch(parts(b1), error = function(e)
    stop("The variance of the coefficient could not be computed (", conditionMessage(e),
         "); `rate_ratio`, `base_rate` or `x_par` may be too extreme.", call. = FALSE))
  pf <- function(n, es = rate_ratio) {
    b <- log(es)
    q <- if (isTRUE(all.equal(b, b1))) pp else parts(b)
    .pow_z(b * sqrt(n * (1 - r2_other) * exposure / q[["v"]]), q[["s"]], alpha, tails)
  }
  start <- pp[["v"]] * (za + stats::qnorm(power) * pp[["s"]])^2 / (b1^2 * (1 - r2_other) * exposure)
  n <- .min_n(pf, power, lo = 2, start = start)
  inputs <- c(list(`Tail(s)` = .tail_lab(tails), "Exp(\u03b2\u2081)" = rate_ratio,
                   "Significance level \u03b1" = alpha, "Power (1 \u2212 \u03b2)" = power,
                   "Base rate exp(\u03b2\u2080)" = base_rate, `Mean exposure` = exposure,
                   "R\u00b2 other X" = r2_other), .x_inputs(xd))
  outputs <- list(`Critical z` = sign(b1) * za, `Total sample size` = n,
                  `Actual power` = pf(n))
  tex <- c("z = \\hat\\beta_1/SE(\\hat\\beta_1) \\sim N(m_1, s_1) \\text{ under } H_1, \\qquad \\beta_1 = \\ln[\\exp(\\beta_1)]",
           if (method == "signorini")
             "m_1 = \\beta_1\\sqrt{N(1-R^{2})\\,t/v_0}, \\quad s_1 = \\sqrt{v_1/v_0}, \\qquad N = \\frac{(z_{1-\\alpha/2}\\sqrt{v_0} + z_{1-\\beta}\\sqrt{v_1})^{2}}{t\\,\\beta_1^{2}\\,(1-R^{2})}"
           else "m_1 = \\beta_1\\sqrt{N(1-R^{2})\\,t/v_1}, \\quad N \\approx \\frac{v_1 (z_{1-\\alpha/2} + z_{1-\\beta} s_1)^{2}}{t\\,\\beta_1^{2}\\,(1-R^{2})}")
  text <- sprintf("Wald test z = \u03b2\u0302\u2081/SE(\u03b2\u0302\u2081) ~ N(m\u2081, s\u2081) under H\u2081, with \u03b2\u2081 = ln(rate ratio), exposure t, and v\u2080, v\u2081 the variances of \u03b2\u0302\u2081 (inverse Fisher information, including the base rate) under H\u2080 and H\u2081. %s",
                  if (method == "signorini") "Signorini (1991): m\u2081 = \u03b2\u2081\u221a(N(1 \u2212 R\u00b2)t/v\u2080), s\u2081 = \u221a(v\u2081/v\u2080), i.e. N = (z\u2081\u208b\u03b1/\u2082\u221av\u2080 + z\u2081\u208b\u03b2\u221av\u2081)\u00b2 / [t\u03b2\u2081\u00b2(1 \u2212 R\u00b2)]." else
                    sprintf("Demidenko (2007): m\u2081 = \u03b2\u2081\u221a(N(1 \u2212 R\u00b2)t/v\u2081), s\u2081 = %s; N \u2248 v\u2081(z\u2081\u208b\u03b1/\u2082 + z\u2081\u208b\u03b2\u00b7s\u2081)\u00b2 / [t\u03b2\u2081\u00b2(1 \u2212 R\u00b2)], refined to the smallest N reaching the target power.",
                            if (method == "demidenko") "1" else "\u221a[(a\u00b7v\u2080 + (1 \u2212 a)\u00b7v\u2081)/v\u2081] (variance correction)"))
  if (tails == 1) {
    text <- gsub("\u03b1/\u2082", "\u03b1", text, fixed = TRUE)
    tex <- gsub("\\alpha/2", "\\alpha", tex, fixed = TRUE)
  }
  sentence <- sprintf(
    "For the Poisson regression, an a priori power analysis (%s Wald z test; %s) indicated that a total sample size of N = %s was required to detect a rate ratio of exp(\u03b2\u2081) = %s, assuming a base rate of exp(\u03b2\u2080) = %s events per unit of exposure, a mean exposure of %s, \u03b1 = %s and power (1 \u2212 \u03b2) = %s (actual power = %s). The predictor was assumed to follow a %s distribution%s.",
    if (tails == 2) "two-tailed" else "one-tailed", .method_label(method), .n_fmt(n),
    .apa(rate_ratio, 2), .fmt(base_rate, 4), .fmt(exposure, 4), .apa(alpha, 2, FALSE),
    .apa(power, 2, FALSE), .apa(pf(n), 3, FALSE), tolower(.x_label(xd)),
    if (r2_other > 0) sprintf(" and its R\u00b2 with the other covariates to be %s", .apa(r2_other, 2, FALSE)) else "")
  .ssc(test = "Poisson regression", name = "Poisson regression", inputs = inputs,
       outputs = outputs, n = n, power = pf(n),
       es = list(type = NULL, value = rate_ratio, symbol = "exp(\u03b2\u2081)"),
       method = .method_label(method), formula = list(tex = tex, text = text),
       sentence = sentence,
       refs = c("faul2009", if (method == "signorini") "signorini1991" else "demidenko2007", "hsieh1998"),
       power_fun = pf, target = power, es_axis = .axis("exp(\u03b2\u2081)", rate_ratio, ratio = TRUE),
       symbols = c("z_wald", "beta1_pois", "se", "m1", "s1", "N", "R2_other", "t_exposure", "v0", "v1", "z_a", "z_b"),
       dist = list(family = "z", m1 = b1 * sqrt(n * (1 - r2_other) * exposure / pp[["v"]]),
                   s1 = pp[["s"]], tails = tails, crit = za))
}
