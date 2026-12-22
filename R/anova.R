# ANOVA (F tests) --------------------------------------------------------------

.f_outputs <- function(lambda, fc, df1, df2, n, pw, with_df1 = TRUE) {
  l <- list("Noncentrality parameter \u03bb" = lambda, `Critical F` = fc)
  if (with_df1) l[["Numerator df"]] <- df1
  c(l, list(`Denominator df` = df2, `Total sample size` = n, `Actual power` = pw))
}

# ANOVA effects are reported as (partial) eta-squared; power_fun() takes that metric.
.eta <- function(f) f^2 / (1 + f^2)
.eta_f <- function(eta2) sqrt(eta2 / (1 - eta2))
.es_eta <- function(f, symbol = "partial \u03b7\u00b2") list(type = "eta2", value = .eta(f), symbol = symbol)

.f_sentence <- function(what, n, f, es, alpha, power, pw, lambda, df1, df2, fc, extra = "") {
  sprintf("For the %s, an a priori power analysis (F test) indicated that a total sample size of N = %s%s was required to detect an effect of %s = %s%s with \u03b1 = %s and power (1 \u2212 \u03b2) = %s (actual power = %s; \u03bb = %s, critical F(%s, %s) = %s).",
          what, .n_fmt(n), extra, es$symbol, .apa(es$value, 3, FALSE),
          .es_phrase(es, sprintf("Cohen's f = %s", .apa(f, 2))),
          .apa(alpha, 2, FALSE), .apa(power, 2, FALSE), .apa(pw, 3, FALSE),
          .apa(lambda, 2), .fmt(round(df1, 2)), .fmt(round(df2, 2)), .apa(fc, 2))
}

#' Sample size for a one-way ANOVA
#'
#' Replicates G*Power 3.1 "F tests - ANOVA: Fixed effects, omnibus, one-way":
#' noncentral F with \eqn{\lambda = f^2 N}, \eqn{df_1 = k - 1} and
#' \eqn{df_2 = N - k}.
#'
#' @param f Cohen's f (G*Power default 0.25, "medium"). From (partial)
#'   eta-squared: \eqn{f = \sqrt{\eta^2/(1 - \eta^2)}}; see [es_f()].
#' @param groups Number of groups, k (G*Power default 5).
#' @param alpha Significance level.
#' @param power Desired power.
#' @return An object of class `ssc`.
#' @references
#' Cohen, J. (1988). *Statistical power analysis for the behavioral
#' sciences* (2nd ed.). Lawrence Erlbaum Associates.
#'
#' Faul, F., Erdfelder, E., Lang, A.-G., & Buchner, A. (2007). G*Power 3: A
#' flexible statistical power analysis program for the social, behavioral,
#' and biomedical sciences. *Behavior Research Methods*, 39(2), 175-191.
#' \doi{10.3758/BF03193146}
#' @examples
#' ss_anova_oneway(f = 0.25, groups = 5)
#' ss_anova_oneway(f = 0.25, groups = 10, power = 0.95)
#' @export
ss_anova_oneway <- function(f = 0.25, groups = 5, alpha = 0.05, power = 0.80) {
  .chk(f, "f", 0, Inf, TRUE)
  .chk(groups, "groups", 2, 1000, int = TRUE)
  .chk_ap(alpha, power)
  pf <- function(n, es = .eta(f)) .pwr(pwr::pwr.anova.test(k = groups, n = n / groups, f = .eta_f(es), sig.level = alpha))
  start <- ((stats::qnorm(1 - alpha) + stats::qnorm(power))^2 + groups - 1) / f^2
  # G*Power assumes equal group sizes here, so N is a multiple of k.
  n <- groups * .min_n(function(m) pf(groups * m), power, lo = 2, start = start / groups)
  df2 <- n - groups
  fc <- stats::qf(1 - alpha, groups - 1, df2)
  es <- .es_eta(f, "\u03b7\u00b2")
  per <- ceiling(n / groups)
  tex <- c("1-\\beta = P\\left(F'_{k-1,\\,N-k,\\,\\lambda} > F_{1-\\alpha;\\,k-1,\\,N-k}\\right), \\qquad \\lambda = f^{2} N",
           "f = \\frac{\\sigma_m}{\\sigma} = \\sqrt{\\frac{\\eta^{2}}{1-\\eta^{2}}}, \\qquad \\sigma_m = \\sqrt{\\textstyle\\sum_i w_i(\\mu_i - \\bar\\mu)^{2}}")
  text <- sprintf("Power = P(F\u2032(k \u2212 1, N \u2212 k; \u03bb) > F\u2081\u208b\u03b1(k \u2212 1, N \u2212 k)) with \u03bb = f\u00b2 \u00d7 N and k = %d groups; N is the smallest sample size giving the target power. Effect size f = \u03c3m/\u03c3 = \u221a(\u03b7\u00b2/(1 \u2212 \u03b7\u00b2)).", groups)
  .ssc(test = "ANOVA: Fixed effects, omnibus, one-way", name = "one-way ANOVA",
       inputs = list("Effect size \u03b7\u00b2" = es$value, `Cohen's f` = f, "Significance level \u03b1" = alpha,
                     "Power (1 \u2212 \u03b2)" = power, `Number of groups` = groups),
       es_axis = .axis(es$symbol, es$value, lim = c(0, 1)),
       outputs = .f_outputs(f^2 * n, fc, groups - 1, df2, n, pf(n)), n = n,
       power = pf(n), es = es, groups = stats::setNames(rep(per, groups), paste("Group", seq_len(groups))),
       method = "Noncentral F distribution (pwr; Champely, 2020)", formula = list(tex = tex, text = text),
       sentence = .f_sentence(sprintf("one-way ANOVA comparing %d groups", groups), n, f, es, alpha,
                              power, pf(n), f^2 * n, groups - 1, df2, fc,
                              if (n %% groups == 0) sprintf(" (%s per group)", .n_fmt(n / groups)) else
                                sprintf(" (about %s per group; %s for equal groups)", .n_fmt(per), .n_fmt(per * groups))),
       refs = c("faul2007", "cohen1988", "sawilowsky2009"), power_fun = pf, target = power,
       dist = list(family = "F", df1 = groups - 1, df2 = df2, ncp = f^2 * n, crit = fc),
       symbols = c("beta", "F_nc", "F_crit", "alpha", "k_groups", "N", "lambda", "f", "sigma_m", "sigma",
                   "eta2", "w_i", "mu_i", "mu_bar"))
}

#' Sample size for factorial ANOVA, ANCOVA and planned contrasts
#'
#' Replicates G*Power 3.1 "ANOVA: Fixed effects, special, main effects and
#' interactions" (two-way / factorial ANOVA; also planned contrasts with
#' `df_num = 1`) and, with `covariates > 0`, "ANCOVA: Fixed effects, main
#' effects and interactions". Noncentral F with \eqn{\lambda = f^2 N},
#' \eqn{df_1} = numerator df and \eqn{df_2 = N - groups - covariates}.
#'
#' Numerator df: main effect of a factor with a levels: a - 1; interaction
#' A x B: (a - 1)(b - 1); A x B x C: (a - 1)(b - 1)(c - 1). Number of
#' groups: the number of cells, a x b (x c).
#'
#' @param f Cohen's f of the effect tested (default 0.25). See [es_f()].
#' @param df_num Numerator degrees of freedom of the effect (default 1, a
#'   2 x 2 design).
#' @param groups Total number of groups (cells) in the design (default 4).
#' @param covariates Number of covariates (ANCOVA); 0 for ANOVA.
#' @param alpha Significance level.
#' @param power Desired power.
#' @param effect Optional label of the effect tested (for example
#'   `"A x B interaction"`), used in the manuscript sentence.
#' @return An object of class `ssc`.
#' @references
#' Faul, F., Erdfelder, E., Lang, A.-G., & Buchner, A. (2007). G*Power 3: A
#' flexible statistical power analysis program for the social, behavioral,
#' and biomedical sciences. *Behavior Research Methods*, 39(2), 175-191.
#' \doi{10.3758/BF03193146}
#' @examples
#' ss_anova_factorial(f = 0.25, df_num = 1, groups = 4)
#' ss_anova_factorial(f = 0.1, df_num = 8, groups = 30, power = 0.95)
#' ss_anova_factorial(f = 0.25, df_num = 1, groups = 2, covariates = 1)
#' @export
ss_anova_factorial <- function(f = 0.25, df_num = 1, groups = 4, covariates = 0,
                               alpha = 0.05, power = 0.80, effect = NULL) {
  .chk(f, "f", 0, Inf, TRUE)
  .chk(df_num, "df_num", 1, 1000, int = TRUE)
  .chk(groups, "groups", 1, 10000, int = TRUE)
  .chk(covariates, "covariates", 0, 1000, int = TRUE)
  .chk_ap(alpha, power)
  if (!is.null(effect) && !(is.character(effect) && length(effect) == 1L && !is.na(effect)))
    stop("`effect` must be a single character string (a label such as \"A x B interaction\").", call. = FALSE)
  pf <- function(n, es = .eta(f)) .pow_f(.eta_f(es)^2 * n, df_num, n - groups - covariates, alpha)
  start <- ((stats::qnorm(1 - alpha) + stats::qnorm(power))^2 + df_num) / f^2
  n <- .min_n(pf, power, lo = groups + covariates + 1, start = start)
  df2 <- n - groups - covariates
  fc <- stats::qf(1 - alpha, df_num, df2)
  es <- .es_eta(f)
  anc <- covariates > 0
  inputs <- list("Effect size partial \u03b7\u00b2" = es$value, `Cohen's f` = f, "Significance level \u03b1" = alpha,
                 "Power (1 \u2212 \u03b2)" = power, `Numerator df` = df_num,
                 `Number of groups` = groups)
  if (anc) inputs[["Number of covariates"]] <- covariates
  what <- paste0(if (anc) sprintf("ANCOVA (%d covariate%s, %d groups)", covariates, if (covariates > 1) "s" else "", groups) else
    sprintf("factorial ANOVA (%d groups/cells)", groups),
    if (!is.null(effect) && nzchar(effect)) paste0(", ", effect) else "",
    sprintf(", numerator df = %d", df_num))
  tex <- c(sprintf("1-\\beta = P\\left(F'_{df_1,\\,N-g%s,\\,\\lambda} > F_{1-\\alpha;\\,df_1,\\,N-g%s}\\right), \\qquad \\lambda = f^{2} N",
                   if (anc) "-c" else "", if (anc) "-c" else ""),
           "f = \\sqrt{\\frac{\\eta^{2}}{1-\\eta^{2}}}",
           "df_1(A) = a-1, \\quad df_1(A\\times B) = (a-1)(b-1), \\quad g = a \\times b")
  text <- sprintf("Power = P(F\u2032(df\u2081, N \u2212 g%s; \u03bb) > F\u2081\u208b\u03b1(df\u2081, N \u2212 g%s)) with \u03bb = f\u00b2 \u00d7 N, numerator df\u2081 = %d, g = %d groups (cells)%s; N is the smallest sample size giving the target power. Numerator df: a \u2212 1 for a main effect, (a \u2212 1)(b \u2212 1) for an A \u00d7 B interaction. Effect size f = \u221a(\u03b7\u00b2/(1 \u2212 \u03b7\u00b2)), with \u03b7\u00b2 the partial eta-squared.",
                  if (anc) " \u2212 c" else "", if (anc) " \u2212 c" else "", df_num, groups,
                  if (anc) sprintf(" and c = %d covariate(s)", covariates) else "")
  res <- .ssc(test = if (anc) "ANCOVA: Fixed effects, main effects and interactions" else
         "ANOVA: Fixed effects, special, main effects and interactions",
       name = if (anc) "ANCOVA" else "factorial ANOVA", inputs = inputs,
       outputs = .f_outputs(f^2 * n, fc, df_num, df2, n, pf(n), with_df1 = FALSE), n = n,
       power = pf(n), es = es, method = "Noncentral F distribution",
       formula = list(tex = tex, text = text),
       sentence = .f_sentence(what, n, f, es, alpha, power, pf(n), f^2 * n, df_num, df2, fc),
       refs = c("faul2007", "cohen1988", "sawilowsky2009"), power_fun = pf, target = power,
       dist = list(family = "F", df1 = df_num, df2 = df2, ncp = f^2 * n, crit = fc),
       es_axis = .axis(es$symbol, es$value, lim = c(0, 1)),
       symbols = c("beta", "F_nc", "F_crit", "alpha", "df1", "g_cells", if (anc) "c_cov", "N", "lambda", "f",
                   "eta2", "a_levels", "b_levels"))
  res$cells <- groups   # ss_plan() rounds its final N to equal cells; the G*Power N here is not rounded
  res
}

#' Sample size for repeated-measures and mixed ANOVA
#'
#' Replicates the three G*Power 3.1 repeated-measures F tests:
#' * `effect = "within"`: "ANOVA: Repeated measures, within factors" (the
#'   time / condition effect; one-way repeated-measures ANOVA when
#'   `groups = 1`).
#' * `effect = "between"`: "ANOVA: Repeated measures, between factors" (the
#'   group main effect of a mixed design).
#' * `effect = "interaction"`: "ANOVA: Repeated measures, within-between
#'   interaction" (group x time; mixed / split-plot ANOVA).
#'
#' With the G*Power default effect size specification (`es_spec = "gpower"`),
#' \eqn{\lambda = f^2 N m \epsilon/(1 - \rho)} for within and interaction effects
#' (\eqn{df_1 = (m - 1)\epsilon} or \eqn{(k - 1)(m - 1)\epsilon},
#' \eqn{df_2 = (N - k)(m - 1)\epsilon}) and
#' \eqn{\lambda = f^2 N m/(1 + (m - 1)\rho)} for between effects
#' (\eqn{df_1 = k - 1}, \eqn{df_2 = N - k}) (Faul et al., 2007).
#' The other two specifications take f from a partial eta-squared as SPSS
#' reports it, which already contains the correlation among the measures, so
#' `rho` is not used: `es_spec = "spss"` ("as in SPSS") gives
#' \eqn{\lambda = f^2 \, df_2} and `es_spec = "cohen"` ("as in Cohen (1988)",
#' the option G*Power recommends) gives \eqn{\lambda = f^2 N \epsilon}, or
#' \eqn{f^2 N} for between effects (Lakens, 2013). The degrees of freedom are
#' the same under all three. For within and interaction effects with three or
#' more measurements, "as in Cohen (1988)" needs more participants than "as in
#' SPSS", because \eqn{df_2} grows with \eqn{m - 1} and N does not; otherwise
#' the two give nearly the same N.
#'
#' @param f Cohen's f (default 0.25).
#' @param groups Number of groups, k (default 2; use 1 for a purely
#'   within-subjects design).
#' @param measurements Number of measurements (repetitions), m (default 2).
#' @param rho Correlation among the repeated measures (default 0.5; used
#'   only when `es_spec = "gpower"`).
#' @param epsilon Nonsphericity correction (Greenhouse-Geisser) epsilon,
#'   between 1/(m - 1) and 1 (default 1; not used for between effects).
#' @param effect `"within"`, `"between"` or `"interaction"`.
#' @param es_spec Effect size specification: `"gpower"` (G*Power default),
#'   `"spss"` or `"cohen"`.
#' @param alpha Significance level.
#' @param power Desired power.
#' @return An object of class `ssc`.
#' @references
#' Faul, F., Erdfelder, E., Lang, A.-G., & Buchner, A. (2007). G*Power 3: A
#' flexible statistical power analysis program for the social, behavioral,
#' and biomedical sciences. *Behavior Research Methods*, 39(2), 175-191.
#' \doi{10.3758/BF03193146}
#'
#' Lakens, D. (2013). Calculating and reporting effect sizes to facilitate
#' cumulative science: A practical primer for t-tests and ANOVAs.
#' *Frontiers in Psychology*, 4, 863. \doi{10.3389/fpsyg.2013.00863}
#' @examples
#' ss_anova_rm(effect = "within", groups = 1, measurements = 4, power = 0.95)
#' ss_anova_rm(effect = "between", f = 0.3, power = 0.90)
#' ss_anova_rm(effect = "interaction")
#' @export
ss_anova_rm <- function(f = 0.25, groups = 2, measurements = 2, rho = 0.5,
                        epsilon = 1, effect = c("within", "between", "interaction"),
                        es_spec = c("gpower", "spss", "cohen"), alpha = 0.05, power = 0.80) {
  effect <- match.arg(effect)
  es_spec <- match.arg(es_spec)
  .chk(f, "f", 0, Inf, TRUE)
  .chk(groups, "groups", 1, 1000, int = TRUE)
  .chk(measurements, "measurements", 2, 1000, int = TRUE)
  .chk(rho, "rho", -1, 1, TRUE, TRUE)
  m <- measurements
  k <- groups
  if (effect == "between") {
    if (k < 2) stop("A between-subjects effect needs at least 2 groups.", call. = FALSE)
    epsilon <- 1
  }
  if (effect == "interaction" && k < 2) stop("An interaction needs at least 2 groups.", call. = FALSE)
  .chk(epsilon, "epsilon", 1 / (m - 1), 1)
  .chk_ap(alpha, power)
  dfs <- function(n) switch(effect,
                            between = c(k - 1, n - k),
                            within = c((m - 1) * epsilon, (n - k) * (m - 1) * epsilon),
                            interaction = c((k - 1) * (m - 1) * epsilon, (n - k) * (m - 1) * epsilon))
  lam <- function(n, es) {
    if (es_spec == "spss") return(es^2 * dfs(n)[2])
    # Lakens (2013): "as in Cohen (1988)" uses N where "as in SPSS" uses df2. G*Power does not document
    # where epsilon enters; here it multiplies lambda once, as in the other two specifications.
    if (es_spec == "cohen") return(es^2 * n * epsilon)
    if (effect == "between") es^2 * n * m / (1 + (m - 1) * rho) else es^2 * n * m * epsilon / (1 - rho)
  }
  pf <- function(n, es = .eta(f)) {
    d <- dfs(n)
    .pow_f(lam(n, .eta_f(es)), d[1], d[2], alpha)
  }
  # As in G*Power, groups have equal size, so N is a multiple of k.
  n <- k * .min_n(function(np) pf(k * np), power, lo = 2, start = 2)
  d <- dfs(n)
  fc <- stats::qf(1 - alpha, d[1], d[2])
  es <- .es_eta(f)
  inputs <- list("Effect size partial \u03b7\u00b2" = es$value, `Cohen's f` = f, "Significance level \u03b1" = alpha,
                 "Power (1 \u2212 \u03b2)" = power, `Number of groups` = k,
                 `Number of measurements` = m)
  if (es_spec == "gpower") inputs[["Corr among rep measures"]] <- rho
  if (effect != "between") inputs[["Nonsphericity correction \u03b5"]] <- epsilon
  spec_lab <- switch(es_spec, gpower = "as in G*Power 3.0", spss = "as in SPSS", cohen = "as in Cohen (1988)")
  inputs[["Effect size specification"]] <- if (es_spec == "gpower") paste(spec_lab, "(default)") else spec_lab
  test <- switch(effect, between = "ANOVA: Repeated measures, between factors",
                 within = "ANOVA: Repeated measures, within factors",
                 interaction = "ANOVA: Repeated measures, within-between interaction")
  what <- switch(effect,
                 between = sprintf("between-subjects (group) effect of a mixed ANOVA with %d groups and %d measurements", k, m),
                 within = if (k == 1) sprintf("one-way repeated-measures ANOVA with %d measurements", m) else
                   sprintf("within-subjects (time) effect of a mixed ANOVA with %d groups and %d measurements", k, m),
                 interaction = sprintf("group \u00d7 time interaction of a mixed (split-plot) ANOVA with %d groups and %d measurements", k, m))
  lam_tex <- if (es_spec == "spss") "\\lambda = f^{2}\\,df_2" else if (es_spec == "cohen")
    paste0("\\lambda = f^{2} N", if (effect != "between") "\\varepsilon") else if (effect == "between")
    "\\lambda = \\frac{f^{2} N m}{1 + (m-1)\\rho}" else "\\lambda = \\frac{f^{2} N m \\varepsilon}{1-\\rho}"
  df_tex <- switch(effect, between = "df_1 = k-1, \\quad df_2 = N-k",
                   within = "df_1 = (m-1)\\varepsilon, \\quad df_2 = (N-k)(m-1)\\varepsilon",
                   interaction = "df_1 = (k-1)(m-1)\\varepsilon, \\quad df_2 = (N-k)(m-1)\\varepsilon")
  tex <- c("1-\\beta = P\\left(F'_{df_1,\\,df_2,\\,\\lambda} > F_{1-\\alpha;\\,df_1,\\,df_2}\\right)",
           paste0(lam_tex, ", \\qquad ", df_tex),
           "f = \\sqrt{\\frac{\\eta^{2}}{1-\\eta^{2}}}")
  lam_txt <- if (es_spec == "spss") "\u03bb = f\u00b2 \u00d7 df\u2082 (f from the SPSS partial \u03b7\u00b2)" else if (es_spec == "cohen")
    paste0("\u03bb = f\u00b2\u00b7N", if (effect != "between") "\u00b7\u03b5", " (f from the SPSS partial \u03b7\u00b2)") else if (effect == "between")
    "\u03bb = f\u00b2\u00b7N\u00b7m/(1 + (m \u2212 1)\u03c1)" else "\u03bb = f\u00b2\u00b7N\u00b7m\u00b7\u03b5/(1 \u2212 \u03c1)"
  df_txt <- switch(effect, between = "df\u2081 = k \u2212 1 and df\u2082 = N \u2212 k",
                   within = "df\u2081 = (m \u2212 1)\u03b5 and df\u2082 = (N \u2212 k)(m \u2212 1)\u03b5",
                   interaction = "df\u2081 = (k \u2212 1)(m \u2212 1)\u03b5 and df\u2082 = (N \u2212 k)(m \u2212 1)\u03b5")
  text <- sprintf("Power = P(F\u2032(df\u2081, df\u2082; \u03bb) > F\u2081\u208b\u03b1(df\u2081, df\u2082)) with %s, %s, k = %d group(s), m = %d measurements%s; N is the smallest sample size giving the target power. Effect size f = \u221a(\u03b7\u00b2/(1 \u2212 \u03b7\u00b2)), with \u03b7\u00b2 the partial eta-squared.",
                  lam_txt, df_txt, k, m,
                  paste0("", if (es_spec == "gpower") sprintf(", \u03c1 = %s among repeated measures", .fmt(rho, 3)),
                         if (effect != "between") sprintf(" and \u03b5 = %s", .fmt(epsilon, 3))))
  sent <- .f_sentence(what, n, f, es, alpha, power, pf(n), lam(n, f), d[1], d[2], fc,
                      if (k > 1 && n %% k == 0) sprintf(" (%s per group)", .n_fmt(n / k)) else "")
  if (es_spec == "gpower") sent <- sub(" with \u03b1", sprintf(", assuming a correlation of %s among the repeated measures%s, with \u03b1",
                                                         .apa(rho, 2, FALSE),
                                                         if (effect != "between") sprintf(" and a nonsphericity correction \u03b5 = %s", .fmt(epsilon, 3)) else ""),
                                       sent, fixed = TRUE)
  .ssc(test = test, name = switch(effect, between = "mixed ANOVA (between-subjects effect)",
                                  within = if (k == 1) "repeated-measures ANOVA" else "mixed ANOVA (within-subjects effect)",
                                  interaction = "mixed ANOVA (within-between interaction)"),
       inputs = inputs, outputs = .f_outputs(lam(n, f), fc, d[1], d[2], n, pf(n)), n = n,
       power = pf(n), es = es,
       groups = if (k > 1) stats::setNames(rep(ceiling(n / k), k), paste("Group", seq_len(k))),
       method = paste("Noncentral F distribution; effect size", spec_lab),
       formula = list(tex = tex, text = text), sentence = sent,
       refs = c("faul2007", if (es_spec != "gpower") "lakens2013", "cohen1988", "sawilowsky2009"),
       power_fun = pf, target = power,
       dist = list(family = "F", df1 = d[1], df2 = d[2], ncp = lam(n, f), crit = fc),
       symbols = c("beta", "F_nc", "F_crit", "alpha", "df1", "df2", "lambda", "f", "N", "m_meas",
                   "eta2", if (es_spec == "gpower") "rho_rm", if (effect != "between") "epsilon", "k_groups"),
       es_axis = .axis(es$symbol, es$value, lim = c(0, 1)))
}

# Chi-square tests ---------------------------------------------------------------

#' Sample size for chi-square tests (goodness of fit, contingency tables)
#'
#' Replicates G*Power 3.1 "chi-square tests - Goodness-of-fit tests:
#' Contingency tables": noncentral chi-square with \eqn{\lambda = w^2 N}. Use it
#' for the chi-square test of independence (association) in an r x c table,
#' with \eqn{df = (r - 1)(c - 1)}, and for the goodness-of-fit test with k
#' categories, with \eqn{df = k - 1}.
#'
#' @param w Cohen's w (G*Power default 0.3, "medium"); see [es_w()]. For a
#'   2 x 2 table w equals phi; otherwise \eqn{w = V\sqrt{\min(r, c) - 1}}.
#' @param df Degrees of freedom (G*Power default 5).
#' @param alpha Significance level.
#' @param power Desired power.
#' @return An object of class `ssc`.
#' @references
#' Cohen, J. (1988). *Statistical power analysis for the behavioral
#' sciences* (2nd ed.). Lawrence Erlbaum Associates.
#'
#' Faul, F., Erdfelder, E., Lang, A.-G., & Buchner, A. (2007). G*Power 3: A
#' flexible statistical power analysis program for the social, behavioral,
#' and biomedical sciences. *Behavior Research Methods*, 39(2), 175-191.
#' \doi{10.3758/BF03193146}
#' @examples
#' ss_chisq(w = 0.3, df = 1)
#' ss_chisq(w = 0.3, df = 5)
#' @export
ss_chisq <- function(w = 0.3, df = 5, alpha = 0.05, power = 0.80) {
  .chk(w, "w", 0, Inf, TRUE)
  .chk(df, "df", 1, 10000, int = TRUE)
  .chk_ap(alpha, power)
  pf <- function(n, es = w) .pwr(pwr::pwr.chisq.test(w = es, N = n, df = df, sig.level = alpha))
  start <- ((stats::qnorm(1 - alpha) + stats::qnorm(power))^2 + df) / w^2
  n <- .min_n(pf, power, lo = 2, start = start)
  cc <- stats::qchisq(1 - alpha, df)
  es <- list(type = "w", value = w, symbol = "w")
  tex <- c("1-\\beta = P\\left(\\chi'^{2}_{df,\\,\\lambda} > \\chi^{2}_{1-\\alpha;\\,df}\\right), \\qquad \\lambda = w^{2} N",
           "w = \\sqrt{\\textstyle\\sum_i \\frac{(p_{1i} - p_{0i})^{2}}{p_{0i}}}, \\qquad df = (r-1)(c-1) \\text{ or } k-1")
  text <- sprintf("Power = P(\u03c7\u2032\u00b2(df; \u03bb) > \u03c7\u00b2\u2081\u208b\u03b1(df)) with \u03bb = w\u00b2 \u00d7 N and df = %d; N is the smallest sample size giving the target power. Effect size w = \u221a\u03a3[(p\u2081\u1d62 \u2212 p\u2080\u1d62)\u00b2/p\u2080\u1d62]; df = (r \u2212 1)(c \u2212 1) for an r \u00d7 c table or k \u2212 1 for k categories.", df)
  sentence <- sprintf("For the chi-square test (df = %d), an a priori power analysis indicated that a total sample size of N = %s was required to detect an effect of Cohen's w = %s%s with \u03b1 = %s and power (1 \u2212 \u03b2) = %s (actual power = %s; \u03bb = %s, critical \u03c7\u00b2(%d) = %s).",
                      df, .n_fmt(n), .apa(w, 2), .es_phrase(es), .apa(alpha, 2, FALSE),
                      .apa(power, 2, FALSE), .apa(pf(n), 3, FALSE), .apa(w^2 * n, 2), df, .apa(cc, 2))
  .ssc(test = "Goodness-of-fit tests: Contingency tables", name = "chi-square test",
       inputs = list(`Effect size w` = w, "Significance level \u03b1" = alpha,
                     "Power (1 \u2212 \u03b2)" = power, Df = df),
       outputs = list("Noncentrality parameter \u03bb" = w^2 * n, "Critical \u03c7\u00b2" = cc,
                      `Total sample size` = n, `Actual power` = pf(n)),
       n = n, power = pf(n), es = es, method = "Noncentral chi-square distribution (pwr; Champely, 2020)",
       formula = list(tex = tex, text = text), sentence = sentence,
       refs = c("faul2007", "cohen1988"), power_fun = pf, target = power,
       dist = list(family = "chisq", df = df, ncp = w^2 * n, crit = cc),
       symbols = c("beta", "chi_nc", "chi_crit", "alpha", "df", "lambda", "w", "N", "p0i", "p1i",
                   "r_rows", "c_cols", "k_cat"))
}
