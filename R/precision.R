# Precision-based (survey) sample sizes ----------------------------------------

.zconf <- function(conf) stats::qnorm(1 - (1 - conf) / 2)

.fpc <- function(n0, population) {
  if (is.null(population) || is.na(population)) return(n0)
  n0 / (1 + (n0 - 1) / population)
}

.chk_pop <- function(population) {
  if (!is.null(population) && !is.na(population)) .chk(population, "population", 1, Inf, int = TRUE)
}

.pct <- function(x) paste0(format(signif(100 * x, 4), trim = TRUE, scientific = FALSE, drop0trailing = TRUE), "%")

#' Sample size to estimate a proportion or prevalence (Cochran's formula)
#'
#' Cochran's (1977) formula \eqn{n_0 = z^2 p(1 - p)/e^2} for estimating a
#' proportion (e.g. a prevalence) with margin of error e, optionally with the
#' finite population correction \eqn{n = n_0 / [1 + (n_0 - 1)/N]}. With
#' `relative = TRUE` the margin is relative to p, \eqn{e = \epsilon p}, which
#' is recommended for rare conditions (Lwanga & Lemeshow, 1991).
#'
#' The finite population correction applies to precision-based estimates of
#' proportions and means when the population is small (say n0 above 5% of N).
#' It is not applied to hypothesis-test (power-based) sample sizes.
#'
#' @param p Expected proportion (default 0.5, the most conservative value).
#' @param margin Margin of error: absolute (default 0.05, i.e. plus/minus 5
#'   percentage points) or, with `relative = TRUE`, a fraction of `p`.
#' @param conf Confidence level (default 0.95).
#' @param population Population size N for the finite population
#'   correction; `NULL` for a large (infinite) population.
#' @param relative Is `margin` relative to `p`?
#' @return An object of class `ssc`.
#' @references
#' Cochran, W. G. (1977). *Sampling techniques* (3rd ed.). John Wiley & Sons.
#'
#' Lwanga, S. K., & Lemeshow, S. (1991). *Sample size determination in
#' health studies: A practical manual*. World Health Organization.
#' @examples
#' ss_proportion()                              # 385
#' ss_proportion(population = 1200)             # with finite population correction
#' ss_proportion(p = 0.02, margin = 0.2, relative = TRUE)   # rare condition
#' @export
ss_proportion <- function(p = 0.5, margin = 0.05, conf = 0.95, population = NULL,
                          relative = FALSE) {
  .chk(p, "p", 0, 1, TRUE, TRUE)
  .chk(margin, "margin", 0, if (relative) 1 else 0.5, TRUE)
  .chk(conf, "conf", 0, 1, TRUE, TRUE)
  .chk_pop(population)
  z <- .zconf(conf)
  e <- if (relative) margin * p else margin
  n0 <- z^2 * p * (1 - p) / e^2
  fin <- !is.null(population) && !is.na(population)
  n <- ceiling(.fpc(n0, population) - 1e-9)
  inputs <- list(`Expected proportion p` = p)
  inputs[[if (relative) "Relative precision \u03b5 (fraction of p)" else "Margin of error e"]] <- margin
  inputs[["Confidence level"]] <- conf
  inputs[["Population size N"]] <- if (fin) population else "Large (no correction)"
  outputs <- list(z = z, `Absolute margin of error` = e,
                  "n\u2080 (infinite population)" = n0)
  if (fin) outputs[["n after finite population correction"]] <- .fpc(n0, population)
  outputs[["Sample size"]] <- n
  tex <- c(if (relative) "n_0 = \\frac{z_{1-\\alpha/2}^{2}\\,(1-p)}{\\varepsilon^{2}\\,p}" else
    "n_0 = \\frac{z_{1-\\alpha/2}^{2}\\,p(1-p)}{e^{2}}",
    "n = \\frac{n_0}{1 + \\frac{n_0 - 1}{N}} \\quad \\text{(finite population correction)}")
  text <- paste0(if (relative) "n\u2080 = z\u00b2(1 \u2212 p)/(\u03b5\u00b2p), the relative-precision form of n\u2080 = z\u00b2p(1 \u2212 p)/e\u00b2 with e = \u03b5p (Lwanga & Lemeshow, 1991)" else
    "n\u2080 = z\u00b2p(1 \u2212 p)/e\u00b2 (Cochran, 1977)",
    "; finite population correction n = n\u2080/[1 + (n\u2080 \u2212 1)/N], applied when the population size N is known.")
  sentence <- sprintf("The sample size for estimating a proportion was computed with Cochran's (1977) formula%s, assuming an expected proportion of p = %s, a %s of %s and a %s confidence level (z = %s), which gives n\u2080 = %s%s.",
                      if (relative) " with relative precision (Lwanga & Lemeshow, 1991)" else "",
                      .apa(p, 2, FALSE), if (relative) "relative precision" else "margin of error",
                      if (relative) sprintf("\u00b1%s of p (absolute margin \u00b1%s)", .pct(margin), .fmt(e, 4)) else paste0("\u00b1", .pct(margin)),
                      .pct(conf), .apa(z, 2), .n_fmt(ceiling(n0 - 1e-9)),
                      if (fin) sprintf("; with the finite population correction for N = %s, n = n\u2080/[1 + (n\u2080 \u2212 1)/N] = %s",
                                       .n_fmt(population), .n_fmt(n)) else "")
  .ssc(test = "Estimating a proportion (Cochran's formula)", name = "estimation of a proportion",
       inputs = inputs, outputs = outputs, n = n, method = "Normal approximation (Wald interval)",
       formula = list(tex = tex, text = text), sentence = sentence,
       refs = c("cochran1977", if (relative) "lwanga1991"), precision = TRUE,
       symbols = c("n0", "z_conf", "p_prop", if (relative) "eps_rel" else "e_margin", "n", "N_pop"),
       curve = list(xlab = if (relative) "Relative precision \u03b5" else "Margin of error e", x = margin,
                    fun = function(m) ceiling(.fpc(z^2 * p * (1 - p) / (if (relative) m * p else m)^2, population) - 1e-9),
                    range = c(margin / 3, margin * 3)))
}

#' Sample size to estimate a mean (Cochran's formula)
#'
#' \eqn{n_0 = z^2\sigma^2/e^2}, with the optional finite population correction
#' (Cochran, 1977).
#'
#' @param sd Expected population standard deviation (from a pilot study or
#'   the literature).
#' @param margin Margin of error in the units of the outcome.
#' @inheritParams ss_proportion
#' @return An object of class `ssc`.
#' @references
#' Cochran, W. G. (1977). *Sampling techniques* (3rd ed.). John Wiley & Sons.
#' @examples
#' ss_mean(sd = 10, margin = 2)
#' ss_mean(sd = 10, margin = 2, population = 500)
#' @export
ss_mean <- function(sd = 10, margin = 2, conf = 0.95, population = NULL) {
  .chk(sd, "sd", 0, Inf, TRUE)
  .chk(margin, "margin", 0, Inf, TRUE)
  .chk(conf, "conf", 0, 1, TRUE, TRUE)
  .chk_pop(population)
  z <- .zconf(conf)
  n0 <- (z * sd / margin)^2
  fin <- !is.null(population) && !is.na(population)
  n <- ceiling(.fpc(n0, population) - 1e-9)
  outputs <- list(z = z, "n\u2080 (infinite population)" = n0)
  if (fin) outputs[["n after finite population correction"]] <- .fpc(n0, population)
  outputs[["Sample size"]] <- n
  sentence <- sprintf("The sample size for estimating a mean was computed with Cochran's (1977) formula n\u2080 = z\u00b2\u03c3\u00b2/e\u00b2, assuming a standard deviation of \u03c3 = %s, a margin of error of \u00b1%s and a %s confidence level (z = %s), which gives n\u2080 = %s%s.",
                      .fmt(sd, 4), .fmt(margin, 4), .pct(conf), .apa(z, 2), .n_fmt(ceiling(n0 - 1e-9)),
                      if (fin) sprintf("; with the finite population correction for N = %s, n = %s", .n_fmt(population), .n_fmt(n)) else "")
  .ssc(test = "Estimating a mean (Cochran's formula)", name = "estimation of a mean",
       inputs = list("Standard deviation \u03c3" = sd, `Margin of error e` = margin,
                     `Confidence level` = conf,
                     `Population size N` = if (fin) population else "Large (no correction)"),
       outputs = outputs, n = n, method = "Normal approximation",
       formula = list(tex = c("n_0 = \\frac{z_{1-\\alpha/2}^{2}\\,\\sigma^{2}}{e^{2}}",
                              "n = \\frac{n_0}{1 + \\frac{n_0 - 1}{N}}"),
                      text = "n\u2080 = z\u00b2\u03c3\u00b2/e\u00b2 (Cochran, 1977); finite population correction n = n\u2080/[1 + (n\u2080 \u2212 1)/N] when N is known."),
       sentence = sentence, refs = "cochran1977", precision = TRUE,
       symbols = c("n0", "z_conf", "sigma_pop", "e_units", "n", "N_pop"),
       curve = list(xlab = "Margin of error e", x = margin,
                    fun = function(m) ceiling(.fpc((z * sd / m)^2, population) - 1e-9),
                    range = c(margin / 3, margin * 3)))
}

#' Slovin's (Yamane's) formula
#'
#' \eqn{n = N/(1 + Ne^2)}. It equals Cochran's formula for a proportion with
#' p = 0.5, z = 2 (about 95.4% confidence) and an approximate finite population
#' correction, so it is only appropriate for estimating a proportion in a
#' finite population (Tejada & Punzalan, 2012). It does not give the sample
#' size for a hypothesis test.
#'
#' @param population Population size N.
#' @param margin Margin of error e (default 0.05).
#' @return An object of class `ssc`.
#' @references
#' Tejada, J. J., & Punzalan, J. R. B. (2012). On the misuse of Slovin's
#' formula. *The Philippine Statistician*, 61(1), 129-136.
#'
#' Yamane, T. (1967). *Statistics: An introductory analysis* (2nd ed.).
#' Harper and Row.
#' @examples
#' ss_slovin(population = 1000)    # 286
#' @export
ss_slovin <- function(population = 1000, margin = 0.05) {
  .chk(population, "population", 1, Inf, int = TRUE)
  .chk(margin, "margin", 0, 0.5, TRUE)
  n_raw <- population / (1 + population * margin^2)
  n <- ceiling(n_raw - 1e-9)
  sentence <- sprintf("The sample size was computed with Slovin's (Yamane, 1967) formula n = N/(1 + Ne\u00b2) for a population of N = %s and a margin of error of e = %s, which gives n = %s.",
                      .n_fmt(population), .apa(margin, 2, FALSE), .n_fmt(n))
  .ssc(test = "Slovin's / Yamane's formula", name = "Slovin's formula",
       inputs = list(`Population size N` = population, `Margin of error e` = margin),
       outputs = list(`n (unrounded)` = n_raw, `Sample size` = n), n = n,
       method = "Yamane (1967)",
       formula = list(tex = "n = \\frac{N}{1 + N e^{2}}",
                      text = "n = N/(1 + Ne\u00b2) (Yamane, 1967), equivalent to Cochran's formula with p = .5, z \u2248 2 and a finite population correction."),
       sentence = sentence, refs = c("yamane1967", "tejada2012"), precision = TRUE,
       symbols = c("n", "N_pop", "e_margin"),
       curve = list(xlab = "Population size N", x = population,
                    fun = function(N) ceiling(N / (1 + N * margin^2) - 1e-9),
                    range = c(max(10, population / 10), population * 10), log = TRUE))
}

#' Krejcie and Morgan's (1970) formula
#'
#' \eqn{s = \chi^2 N P(1 - P) / [d^2 (N - 1) + \chi^2 P (1 - P)]}, the formula
#' behind the popular Krejcie-Morgan table (chi-square with 1 df at the
#' confidence level, P = 0.5, d = 0.05).
#'
#' @param population Population size N.
#' @param margin Degree of accuracy d (default 0.05).
#' @param p Population proportion P (default 0.5).
#' @param conf Confidence level (default 0.95, chi-square = 3.841).
#' @return An object of class `ssc`.
#' @references
#' Krejcie, R. V., & Morgan, D. W. (1970). Determining sample size for
#' research activities. *Educational and Psychological Measurement*, 30(3),
#' 607-610. \doi{10.1177/001316447003000308}
#' @examples
#' ss_krejcie_morgan(population = 1000)   # 278
#' @export
ss_krejcie_morgan <- function(population = 1000, margin = 0.05, p = 0.5, conf = 0.95) {
  .chk(population, "population", 1, Inf, int = TRUE)
  .chk(margin, "margin", 0, 0.5, TRUE)
  .chk(p, "p", 0, 1, TRUE, TRUE)
  .chk(conf, "conf", 0, 1, TRUE, TRUE)
  x2 <- stats::qchisq(conf, 1)
  f <- function(N) x2 * N * p * (1 - p) / (margin^2 * (N - 1) + x2 * p * (1 - p))
  n <- ceiling(f(population) - 1e-9)
  sentence <- sprintf("The sample size was determined with the formula of Krejcie and Morgan (1970), s = \u03c7\u00b2NP(1 \u2212 P)/[d\u00b2(N \u2212 1) + \u03c7\u00b2P(1 \u2212 P)], for a population of N = %s, P = %s, a degree of accuracy d = %s and \u03c7\u00b2 = %s (1 df, %s confidence), which gives s = %s.",
                      .n_fmt(population), .apa(p, 2, FALSE), .apa(margin, 2, FALSE), .apa(x2, 3),
                      .pct(conf), .n_fmt(n))
  .ssc(test = "Krejcie & Morgan (1970)", name = "Krejcie and Morgan's formula",
       inputs = list(`Population size N` = population, `Degree of accuracy d` = margin,
                     `Population proportion P` = p, `Confidence level` = conf),
       outputs = list("\u03c7\u00b2 (1 df)" = x2, `s (unrounded)` = f(population), `Sample size` = n),
       n = n, method = "Krejcie & Morgan (1970)",
       formula = list(tex = "s = \\frac{\\chi^{2} N P(1-P)}{d^{2}(N-1) + \\chi^{2} P(1-P)}",
                      text = "s = \u03c7\u00b2NP(1 \u2212 P)/[d\u00b2(N \u2212 1) + \u03c7\u00b2P(1 \u2212 P)] (Krejcie & Morgan, 1970)."),
       sentence = sentence, refs = "krejcie1970", precision = TRUE,
       symbols = c("s_km", "chi2_1", "N_pop", "P_prop", "d_accuracy"),
       curve = list(xlab = "Population size N", x = population,
                    fun = function(N) ceiling(f(N) - 1e-9),
                    range = c(max(10, population / 10), population * 10), log = TRUE))
}

#' Rules of thumb for regression sample sizes
#'
#' * `type = "green"`: Green (1991): N >= 50 + 8k to test the overall model
#'   and N >= 104 + k to test individual predictors (medium effects).
#' * `type = "epv"`: events per variable for logistic regression (Peduzzi et
#'   al., 1996): \eqn{N = EPV \times k / p}, where p is the proportion of the
#'   less frequent outcome category.
#'
#' Rules of thumb are rough checks; prefer a power analysis
#' ([ss_regression()], [ss_logistic()]) and report the larger N.
#'
#' @param predictors Number of predictors k.
#' @param type `"green"` or `"epv"`.
#' @param prevalence Expected proportion with the outcome (for `"epv"`).
#' @param epv Events per variable (default 10).
#' @return An object of class `ssc`.
#' @references
#' Green, S. B. (1991). How many subjects does it take to do a regression
#' analysis? *Multivariate Behavioral Research*, 26(3), 499-510.
#' \doi{10.1207/s15327906mbr2603_7}
#'
#' Peduzzi, P., Concato, J., Kemper, E., Holford, T. R., & Feinstein, A. R.
#' (1996). A simulation study of the number of events per variable in
#' logistic regression analysis. *Journal of Clinical Epidemiology*, 49(12),
#' 1373-1379. \doi{10.1016/S0895-4356(96)00236-3}
#' @examples
#' ss_rule_of_thumb(predictors = 5)
#' ss_rule_of_thumb(predictors = 5, type = "epv", prevalence = 0.2)
#' @export
ss_rule_of_thumb <- function(predictors = 5, type = c("green", "epv"),
                             prevalence = 0.2, epv = 10) {
  type <- match.arg(type)
  .chk(predictors, "predictors", 1, 1000, int = TRUE)
  k <- predictors
  if (type == "green") {
    n <- max(50 + 8 * k, 104 + k)
    return(.ssc(test = "Rule of thumb: Green (1991)", name = "regression rule of thumb",
                inputs = list(`Number of predictors k` = k),
                outputs = list(`Overall model (50 + 8k)` = 50 + 8 * k,
                               `Individual predictors (104 + k)` = 104 + k,
                               `Sample size (larger of the two)` = n),
                n = n, method = "Green (1991)",
                formula = list(tex = "N \\ge 50 + 8k \\;\\text{(overall model)}, \\qquad N \\ge 104 + k \\;\\text{(individual predictors)}",
                               text = "N \u2265 50 + 8k to test the overall model and N \u2265 104 + k to test individual predictors (Green, 1991)."),
                sentence = sprintf("By Green's (1991) rules of thumb for k = %d predictors, at least N = %d participants are needed to test the overall model (50 + 8k) and N = %d to test individual predictors (104 + k); the larger, N = %d, was taken.",
                                   k, 50 + 8 * k, 104 + k, n),
                refs = "green1991", symbols = c("N", "k_pred")))
  }
  .chk(prevalence, "prevalence", 0, 1, TRUE, TRUE)
  .chk(epv, "epv", 1, 1000)
  pm <- min(prevalence, 1 - prevalence)
  n <- ceiling(epv * k / pm - 1e-9)
  .ssc(test = "Rule of thumb: events per variable (Peduzzi et al., 1996)",
       name = "logistic regression events-per-variable rule",
       inputs = list(`Number of predictors k` = k, `Expected outcome proportion` = prevalence,
                     `Events per variable (EPV)` = epv),
       outputs = list("Events needed (EPV \u00d7 k)" = epv * k, `Sample size` = n), n = n,
       method = "Peduzzi et al. (1996)",
       formula = list(tex = "N = \\frac{EPV \\times k}{p_{min}}",
                      text = "N = EPV \u00d7 k / p, where p is the proportion of the less frequent outcome category (Peduzzi et al., 1996)."),
       sentence = sprintf("Following the events-per-variable rule (EPV = %s; Peduzzi et al., 1996), %s events are needed for k = %d predictors; with an expected outcome proportion of %s, this requires N = %s.",
                          .fmt(epv), .n_fmt(epv * k), k, .apa(pm, 2, FALSE), .n_fmt(n)),
       refs = "peduzzi1996", symbols = c("N", "EPV", "k_pred", "p_min"))
}
