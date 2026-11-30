# Diagnostic accuracy, case-control, cohort and rare-event sample sizes --------

#' Sample size for diagnostic accuracy (sensitivity and specificity)
#'
#' Buderer's (1996) method for estimating sensitivity (Se) and specificity
#' (Sp) with a confidence interval of half-width W.
#'
#' * `design = "prospective"` (cross-sectional / consecutive recruitment):
#'   disease prevalence P determines how many diseased and non-diseased
#'   people a sample contains, \eqn{N_{Se} = z^2 Se(1-Se)/(W^2 P)},
#'   \eqn{N_{Sp} = z^2 Sp(1-Sp)/(W^2(1-P))}, \eqn{N = \max(N_{Se}, N_{Sp})}.
#' * `design = "case-control"` (diseased and non-diseased recruited
#'   separately, useful for rare diseases where a prevalence-based N is
#'   unfeasible): \eqn{n_{D} = z^2 Se(1-Se)/W^2} cases and
#'   \eqn{n_{\bar D} = z^2 Sp(1-Sp)/W^2} non-cases (Hajian-Tilaki, 2014).
#'
#' @param sens Expected sensitivity (default 0.90).
#' @param spec Expected specificity (default 0.85).
#' @param prevalence Disease prevalence in the target population (default
#'   0.20); not used by the case-control design.
#' @param precision Half-width W of the confidence interval (default 0.05).
#' @param conf Confidence level (default 0.95).
#' @param design `"prospective"` or `"case-control"`.
#' @return An object of class `ssc`.
#' @references
#' Buderer, N. M. F. (1996). Statistical methodology: I. Incorporating the
#' prevalence of disease into the sample size calculation for sensitivity and
#' specificity. *Academic Emergency Medicine*, 3(9), 895-900.
#' \doi{10.1111/j.1553-2712.1996.tb03538.x}
#'
#' Hajian-Tilaki, K. (2014). Sample size estimation in diagnostic test
#' studies of biomedical informatics. *Journal of Biomedical Informatics*,
#' 48, 193-204. \doi{10.1016/j.jbi.2014.02.013}
#' @examples
#' ss_diagnostic()
#' ss_diagnostic(prevalence = 0.01)                      # rare disease
#' ss_diagnostic(design = "case-control")
#' @export
ss_diagnostic <- function(sens = 0.90, spec = 0.85, prevalence = 0.20,
                          precision = 0.05, conf = 0.95,
                          design = c("prospective", "case-control")) {
  design <- match.arg(design)
  .chk(sens, "sens", 0, 1, TRUE, TRUE)
  .chk(spec, "spec", 0, 1, TRUE, TRUE)
  .chk(prevalence, "prevalence", 0, 1, TRUE, TRUE)
  .chk(precision, "precision", 0, 0.5, TRUE, TRUE)
  .chk(conf, "conf", 0, 1, TRUE, TRUE)
  z <- .zconf(conf)
  dis <- z^2 * sens * (1 - sens) / precision^2
  non <- z^2 * spec * (1 - spec) / precision^2
  cc <- design == "case-control"
  fun <- function(se, sp) {
    a <- z^2 * se * (1 - se) / precision^2
    b <- z^2 * sp * (1 - sp) / precision^2
    if (cc) ceiling(a - 1e-9) + ceiling(b - 1e-9) else
      ceiling(max(a / prevalence, b / (1 - prevalence)) - 1e-9)
  }
  inputs <- list(`Expected sensitivity Se` = sens, `Expected specificity Sp` = spec)
  if (!cc) inputs[["Prevalence P"]] <- prevalence
  inputs <- c(inputs, list(`Precision W (CI half-width)` = precision,
                           `Confidence level` = conf,
                           Design = if (cc) "Case-control (separate recruitment)" else "Prospective (consecutive / cross-sectional)"))
  if (cc) {
    n <- ceiling(dis - 1e-9) + ceiling(non - 1e-9)
    outputs <- list(z = z, `Diseased (cases) needed` = ceiling(dis - 1e-9),
                    `Non-diseased (controls) needed` = ceiling(non - 1e-9),
                    `Total sample size` = n)
    groups <- c(Diseased = ceiling(dis - 1e-9), `Non-diseased` = ceiling(non - 1e-9))
    tex <- c("n_{D} = \\frac{z_{1-\\alpha/2}^{2}\\,Se(1-Se)}{W^{2}}, \\qquad n_{\\bar D} = \\frac{z_{1-\\alpha/2}^{2}\\,Sp(1-Sp)}{W^{2}}",
             "N = n_{D} + n_{\\bar D}")
    text <- "n(diseased) = z\u00b2Se(1 \u2212 Se)/W\u00b2 and n(non-diseased) = z\u00b2Sp(1 \u2212 Sp)/W\u00b2, recruited separately (Hajian-Tilaki, 2014); N = n(diseased) + n(non-diseased)."
    sentence <- sprintf("For the diagnostic accuracy study, with diseased and non-diseased participants recruited separately, %s diseased and %s non-diseased participants (N = %s) were required to estimate an expected sensitivity of %s and specificity of %s with a %s confidence interval half-width of \u00b1%s (Buderer, 1996; Hajian-Tilaki, 2014).",
                        .n_fmt(groups[1]), .n_fmt(groups[2]), .n_fmt(n), .pct(sens), .pct(spec), .pct(conf), .pct(precision))
  } else {
    n1 <- dis / prevalence
    n2 <- non / (1 - prevalence)
    n <- ceiling(max(n1, n2) - 1e-9)
    outputs <- list(z = z, `Diseased needed (TP + FN)` = ceiling(dis - 1e-9),
                    `Non-diseased needed (FP + TN)` = ceiling(non - 1e-9),
                    `N based on sensitivity` = ceiling(n1 - 1e-9),
                    `N based on specificity` = ceiling(n2 - 1e-9),
                    `Total sample size` = n,
                    `Expected diseased in sample` = ceiling(n * prevalence - 1e-9),
                    `Expected non-diseased in sample` = ceiling(n * (1 - prevalence) - 1e-9))
    groups <- NULL
    tex <- c("N_{Se} = \\frac{z_{1-\\alpha/2}^{2}\\,Se(1-Se)}{W^{2}\\,P}, \\qquad N_{Sp} = \\frac{z_{1-\\alpha/2}^{2}\\,Sp(1-Sp)}{W^{2}\\,(1-P)}",
             "N = \\max(N_{Se}, N_{Sp})")
    text <- "N(Se) = z\u00b2Se(1 \u2212 Se)/(W\u00b2P), N(Sp) = z\u00b2Sp(1 \u2212 Sp)/[W\u00b2(1 \u2212 P)], N = max[N(Se), N(Sp)] (Buderer, 1996)."
    sentence <- sprintf("For the diagnostic accuracy study, Buderer's (1996) formula indicated that a total of N = %s participants was required to estimate an expected sensitivity of %s and specificity of %s with a %s confidence interval half-width of \u00b1%s, given a disease prevalence of %s (N based on sensitivity = %s; based on specificity = %s; the %s requirement was binding).",
                        .n_fmt(n), .pct(sens), .pct(spec), .pct(conf), .pct(precision), .pct(prevalence),
                        .n_fmt(ceiling(n1 - 1e-9)), .n_fmt(ceiling(n2 - 1e-9)),
                        if (n1 >= n2) "sensitivity" else "specificity")
  }
  .ssc(test = "Diagnostic accuracy: sensitivity and specificity (Buderer, 1996)",
       name = "diagnostic accuracy study", inputs = inputs, outputs = outputs, n = n,
       groups = groups, method = if (cc) "Case-control sampling" else "Buderer (1996)",
       formula = list(tex = tex, text = text), sentence = sentence,
       refs = c("buderer1996", if (cc) "hajian2014"), precision = TRUE,
       symbols = if (cc) c("n_D", "n_ND", "z_conf", "Se", "Sp", "W_prec", "N") else c("N_Se", "N_Sp", "z_conf", "Se", "Sp", "W_prec", "P_prev", "N"),
       curve = list(xlab = "Prevalence P", x = prevalence, grid = fun,
                    fun = function(p) {
                      if (cc) return(rep(n, length(p)))
                      ceiling(pmax(dis / p, non / (1 - p)) - 1e-9)
                    }, range = c(0.005, 0.95), log = TRUE))
}

# Two independent proportions (Fleiss, Kelsey) used by case-control and cohort.
.two_prop <- function(p1, p0, ratio, alpha, power, method) {
  za <- stats::qnorm(1 - alpha / 2)
  zb <- stats::qnorm(power)
  r <- ratio
  d <- abs(p1 - p0)
  pb <- (p1 + r * p0) / (r + 1)
  qb <- 1 - pb
  if (method == "kelsey") {
    n1 <- (za + zb)^2 * pb * qb * (r + 1) / (r * d^2)
    pw <- function(n) stats::pnorm(d * sqrt(r * n / ((r + 1) * pb * qb)) - za)
  } else {
    n1 <- (za * sqrt((r + 1) * pb * qb) + zb * sqrt(r * p1 * (1 - p1) + p0 * (1 - p0)))^2 / (r * d^2)
    pw_f <- function(n) stats::pnorm((d * sqrt(r * n) - za * sqrt((r + 1) * pb * qb)) /
                                       sqrt(r * p1 * (1 - p1) + p0 * (1 - p0)))
    if (method == "fleiss_cc") {
      n1 <- n1 / 4 * (1 + sqrt(1 + 2 * (r + 1) / (n1 * r * d)))^2
      pw <- function(n) pw_f(max(n - (r + 1) / (2 * r * d), 0)^2 / n)
    } else {
      pw <- pw_f
    }
  }
  n1 <- ceiling(n1 - 1e-9)
  list(n1 = n1, n0 = ceiling(r * n1 - 1e-9), power = pw(n1), pw = pw, za = za)
}

.tp_label <- c(fleiss_cc = "Fleiss with continuity correction",
               fleiss = "Fleiss (without continuity correction)",
               kelsey = "Kelsey")

.tp_tex <- function(method) c(
  if (method == "kelsey") "n_1 = \\frac{(z_{1-\\alpha/2} + z_{1-\\beta})^{2}\\,\\bar p\\bar q\\,(r+1)}{r\\,(p_1 - p_0)^{2}}" else
    "n_1 = \\frac{\\left[z_{1-\\alpha/2}\\sqrt{(r+1)\\bar p\\bar q} + z_{1-\\beta}\\sqrt{r p_1 q_1 + p_0 q_0}\\right]^{2}}{r\\,(p_1 - p_0)^{2}}",
  if (method == "fleiss_cc") "n_1' = \\frac{n_1}{4}\\left[1 + \\sqrt{1 + \\frac{2(r+1)}{n_1 r |p_1 - p_0|}}\\right]^{2}",
  "\\bar p = \\frac{p_1 + r p_0}{r+1}, \\qquad n_0 = r\\,n_1")

.tp_text <- function(method) paste0(
  if (method == "kelsey") "Kelsey et al. (1996): n\u2081 = (z\u2081\u208b\u03b1/\u2082 + z\u2081\u208b\u03b2)\u00b2\u00b7p\u0304q\u0304\u00b7(r + 1)/[r(p\u2081 \u2212 p\u2080)\u00b2]" else
    "Fleiss: n\u2081 = [z\u2081\u208b\u03b1/\u2082\u221a((r + 1)p\u0304q\u0304) + z\u2081\u208b\u03b2\u221a(rp\u2081q\u2081 + p\u2080q\u2080)]\u00b2/[r(p\u2081 \u2212 p\u2080)\u00b2]",
  if (method == "fleiss_cc") ", with the continuity correction n\u2081\u2032 = (n\u2081/4)[1 + \u221a(1 + 2(r + 1)/(n\u2081r|p\u2081 \u2212 p\u2080|))]\u00b2 (Fleiss et al., 2003)" else "",
  "; p\u0304 = (p\u2081 + rp\u2080)/(r + 1), q = 1 \u2212 p, and n\u2080 = r\u00b7n\u2081.")

#' Sample size for an unmatched case-control study
#'
#' The classic formulas for comparing the proportion exposed among cases
#' (\eqn{p_1}) and controls (\eqn{p_0}), with \eqn{p_1 = OR\,p_0 / (1 + p_0(OR - 1))}
#' (Fleiss et al., 2003; Kelsey et al., 1996), as implemented by OpenEpi. The
#' case-control design is the standard design for rare diseases.
#'
#' @param or Odds ratio to detect (default 2).
#' @param p0 Proportion of controls exposed (default 0.30).
#' @param ratio Number of controls per case (default 1).
#' @param alpha Two-sided significance level.
#' @param power Desired power.
#' @param method `"fleiss_cc"` (Fleiss with continuity correction; default,
#'   the most conservative), `"fleiss"` or `"kelsey"`.
#' @return An object of class `ssc`.
#' @references
#' Fleiss, J. L., Levin, B., & Paik, M. C. (2003). *Statistical methods for
#' rates and proportions* (3rd ed.). John Wiley & Sons.
#' \doi{10.1002/0471445428}
#'
#' Kelsey, J. L., Whittemore, A. S., Evans, A. S., & Thompson, W. D. (1996).
#' *Methods in observational epidemiology* (2nd ed.). Oxford University
#' Press.
#' @examples
#' ss_case_control(or = 2, p0 = 0.3)
#' ss_case_control(or = 2, p0 = 0.3, ratio = 2, method = "kelsey")
#' @export
ss_case_control <- function(or = 2, p0 = 0.30, ratio = 1, alpha = 0.05,
                            power = 0.80, method = c("fleiss_cc", "fleiss", "kelsey")) {
  method <- match.arg(method)
  .chk(or, "or", 0, Inf, TRUE)
  if (abs(log(or)) < 1e-8) stop("The odds ratio must differ from 1.", call. = FALSE)
  .chk(p0, "p0", 0, 1, TRUE, TRUE)
  .chk(ratio, "ratio", 0, 100, TRUE)
  .chk_ap(alpha, power)
  p1 <- or * p0 / (1 + p0 * (or - 1))
  r <- .two_prop(p1, p0, ratio, alpha, power, method)
  n <- r$n1 + r$n0
  es <- list(type = "or", value = or, symbol = "OR")
  .ssc(test = "Unmatched case-control study", name = "unmatched case-control study",
       inputs = list(`Odds ratio OR` = or, "Proportion of controls exposed p\u2080" = p0,
                     `Controls per case r` = ratio, "Significance level \u03b1 (two-sided)" = alpha,
                     "Power (1 \u2212 \u03b2)" = power, Method = .tp_label[[method]]),
       outputs = list("Proportion of cases exposed p\u2081" = p1, Cases = r$n1, Controls = r$n0,
                      `Total sample size` = n, `Actual power` = r$power),
       n = n, power = r$power, es = es, groups = c(Cases = r$n1, Controls = r$n0),
       method = .tp_label[[method]],
       formula = list(tex = c(.tp_tex(method), "p_1 = \\frac{OR\\,p_0}{1 + p_0(OR - 1)}"),
                      text = paste(.tp_text(method), "Proportion of cases exposed p\u2081 = OR\u00b7p\u2080/[1 + p\u2080(OR \u2212 1)].")),
       sentence = sprintf("For the unmatched case-control study, %s cases and %s controls (%s control%s per case; N = %s) were required to detect an odds ratio of %s%s, assuming %s of controls exposed (%s of cases), with a two-sided \u03b1 = %s and power (1 \u2212 \u03b2) = %s (%s method; Fleiss et al., 2003).",
                          .n_fmt(r$n1), .n_fmt(r$n0), .fmt(ratio), if (ratio == 1) "" else "s", .n_fmt(n),
                          .apa(or, 2), .es_phrase(es), .pct(p0), .pct(round(p1, 4)), .apa(alpha, 2, FALSE),
                          .apa(power, 2, FALSE), .tp_label[[method]]),
       refs = c("fleiss2003", if (method == "kelsey") "kelsey1996", "chen2010"),
       symbols = c("n1_cases", "n0_controls", "z_a", "z_b", "p1_cases", "p0_controls", "pbar", "q_comp", "r_controls", "OR"),
       power_fun = function(n, es = or) {
         q1 <- es * p0 / (1 + p0 * (es - 1))
         .two_prop(q1, p0, ratio, alpha, power, method)$pw(n / (1 + ratio))
       }, target = power, es_axis = .axis("OR", or, ratio = TRUE),
       dist = list(family = "z", m1 = stats::qnorm(r$power) + r$za, s1 = 1, tails = 2, crit = r$za))
}

#' Sample size for a cohort study or trial comparing two proportions
#'
#' Compares the risk of the outcome in an exposed (or treated) group,
#' \eqn{p_1 = RR \times p_0}, with an unexposed (control) group, \eqn{p_0},
#' using the formulas of Fleiss et al. (2003) or Kelsey et al. (1996).
#'
#' @param rr Risk ratio (relative risk) to detect (default 2). Ignored when
#'   `p1` is given.
#' @param p0 Risk in the unexposed (control) group (default 0.10).
#' @param p1 Optional risk in the exposed (treated) group.
#' @param ratio Number unexposed per exposed participant (default 1).
#' @inheritParams ss_case_control
#' @return An object of class `ssc`.
#' @references
#' Fleiss, J. L., Levin, B., & Paik, M. C. (2003). *Statistical methods for
#' rates and proportions* (3rd ed.). John Wiley & Sons.
#' \doi{10.1002/0471445428}
#' @examples
#' ss_cohort(rr = 2, p0 = 0.10)
#' ss_cohort(p0 = 0.30, p1 = 0.20)    # a trial: 30% vs 20% events
#' @export
ss_cohort <- function(rr = 2, p0 = 0.10, p1 = NULL, ratio = 1, alpha = 0.05,
                      power = 0.80, method = c("fleiss_cc", "fleiss", "kelsey")) {
  method <- match.arg(method)
  .chk(p0, "p0", 0, 1, TRUE, TRUE)
  if (is.null(p1)) {
    .chk(rr, "rr", 0, Inf, TRUE)
    p1 <- rr * p0
  }
  .chk(p1, "p1 (= rr * p0)", 0, 1, TRUE, TRUE)
  rr <- p1 / p0
  if (abs(p1 - p0) < 1e-8) stop("The two risks must differ.", call. = FALSE)
  .chk(ratio, "ratio", 0, 100, TRUE)
  .chk_ap(alpha, power)
  r <- .two_prop(p1, p0, ratio, alpha, power, method)
  n <- r$n1 + r$n0
  h <- abs(2 * asin(sqrt(p1)) - 2 * asin(sqrt(p0)))
  es <- list(type = "h", value = h, symbol = "Cohen's h")
  .ssc(test = "Cohort study / two independent proportions", name = "comparison of two proportions",
       inputs = list(`Risk ratio RR` = rr, "Risk in unexposed (control) p\u2080" = p0,
                     "Risk in exposed (treated) p\u2081" = p1, `Unexposed per exposed r` = ratio,
                     "Significance level \u03b1 (two-sided)" = alpha, "Power (1 \u2212 \u03b2)" = power,
                     Method = .tp_label[[method]]),
       outputs = list(`Cohen's h` = h, Exposed = r$n1, Unexposed = r$n0,
                      `Total sample size` = n, `Actual power` = r$power),
       n = n, power = r$power, es = es, groups = c(Exposed = r$n1, Unexposed = r$n0),
       method = .tp_label[[method]],
       formula = list(tex = .tp_tex(method), text = .tp_text(method)),
       sentence = sprintf("For the comparison of two proportions (cohort study or trial), %s exposed and %s unexposed participants (N = %s) were required to detect a risk ratio of %s (%s vs %s; Cohen's h = %s%s) with a two-sided \u03b1 = %s and power (1 \u2212 \u03b2) = %s (%s method; Fleiss et al., 2003).",
                          .n_fmt(r$n1), .n_fmt(r$n0), .n_fmt(n), .apa(rr, 2), .pct(p1), .pct(p0),
                          .apa(h, 2), .es_phrase(es), .apa(alpha, 2, FALSE), .apa(power, 2, FALSE),
                          .tp_label[[method]]),
       refs = c("fleiss2003", if (method == "kelsey") "kelsey1996", "cohen1988"),
       symbols = c("n1_exposed", "n0_unexposed", "z_a", "z_b", "p1_exposed", "p0_unexposed", "pbar", "q_comp", "r_unexposed"),
       power_fun = function(n, es = rr) .two_prop(es * p0, p0, ratio, alpha, power, method)$pw(n / (1 + ratio)),
       target = power, es_axis = .axis("RR", rr, ratio = TRUE, lim = c(0, 1 / p0)),
       dist = list(family = "z", m1 = stats::qnorm(r$power) + r$za, s1 = 1, tails = 2, crit = r$za))
}

#' Sample size to detect a rare disease or event
#'
#' The number of people to examine so that at least one case is observed
#' with probability `conf` when the prevalence (or event rate) is `p`:
#' \eqn{n = \ln(1 - conf)/\ln(1 - p)}, which for 95% is about 3/p (the "rule
#' of three"; Hanley & Lippman-Hand, 1983). Equivalently, if no case is seen
#' among n people, the upper 95% confidence bound for p is about 3/n. For a
#' finite population of size N with \eqn{D = pN} cases, Cannon and Roe's
#' (1982) formula \eqn{n = [1 - (1 - conf)^{1/D}](N - (D - 1)/2)} is used.
#'
#' @param p Expected prevalence or event rate (e.g. 0.001 = 1 in 1,000).
#' @param conf Probability of detecting at least one case (default 0.95).
#' @param population Optional population size N.
#' @return An object of class `ssc`.
#' @references
#' Cannon, R. M., & Roe, R. T. (1982). *Livestock disease surveys: A field
#' manual for veterinarians*. Australian Government Publishing Service.
#'
#' Eypasch, E., Lefering, R., Kum, C. K., & Troidl, H. (1995). Probability
#' of adverse events that have not yet occurred: A statistical reminder.
#' *BMJ*, 311(7005), 619-620. \doi{10.1136/bmj.311.7005.619}
#'
#' Hanley, J. A., & Lippman-Hand, A. (1983). If nothing goes wrong, is
#' everything all right? Interpreting zero numerators. *JAMA*, 249(13),
#' 1743-1745. \doi{10.1001/jama.1983.03330370053031}
#' @examples
#' ss_rare_event(p = 0.001)             # 2,995 (rule of three: 3,000)
#' ss_rare_event(p = 0.01, population = 500)
#' @export
ss_rare_event <- function(p = 0.001, conf = 0.95, population = NULL) {
  .chk(p, "p", 0, 1, TRUE, TRUE)
  .chk(conf, "conf", 0, 1, TRUE, TRUE)
  .chk_pop(population)
  n_inf <- ceiling(log(1 - conf) / log(1 - p) - 1e-9)
  fin <- !is.null(population) && !is.na(population)
  outputs <- list(`Sample size (binomial)` = n_inf,
                  "Rule-of-three approximation (\u2212ln(1 \u2212 conf)/p)" = ceiling(-log(1 - conf) / p - 1e-9))
  n <- n_inf
  if (fin) {
    D <- max(1, p * population)
    n <- min(population, ceiling((1 - (1 - conf)^(1 / D)) * (population - (D - 1) / 2) - 1e-9))
    outputs[["Expected cases in population D"]] <- D
    outputs[["Sample size (finite population)"]] <- n
  }
  outputs[["Sample size"]] <- n
  sentence <- sprintf("To detect at least one case with %s probability when the expected prevalence is %s (1 in %s), %s people were required, n = ln(1 \u2212 %s)/ln(1 \u2212 p)%s (Hanley & Lippman-Hand, 1983).",
                      .pct(conf), .pct(p), .n_fmt(round(1 / p)), .n_fmt(n), .apa(conf, 2, FALSE),
                      if (fin) sprintf(", adjusted for a finite population of N = %s (Cannon & Roe, 1982)", .n_fmt(population)) else "")
  .ssc(test = "Rare disease / event detection", name = "rare event detection",
       inputs = list(`Expected prevalence p` = p, "Probability of detecting \u2265 1 case" = conf,
                     `Population size N` = if (fin) population else "Large (no correction)"),
       outputs = outputs, n = n, method = "Binomial probability of zero cases",
       formula = list(tex = c("n = \\frac{\\ln(1 - \\text{conf})}{\\ln(1 - p)} \\approx \\frac{3}{p} \\;\\; (95\\%)",
                              "n_{finite} = \\left[1 - (1 - \\text{conf})^{1/D}\\right]\\left(N - \\frac{D - 1}{2}\\right), \\qquad D = pN"),
                      text = "n = ln(1 \u2212 conf)/ln(1 \u2212 p), about 3/p at 95% (rule of three); for a finite population, n = [1 \u2212 (1 \u2212 conf)^(1/D)](N \u2212 (D \u2212 1)/2) with D = pN cases (Cannon & Roe, 1982)."),
       sentence = sentence, refs = c("hanley1983", "eypasch1995", if (fin) "cannon1982"), precision = TRUE,
       symbols = c("n", "conf", "p_prev_rare", if (fin) c("n_finite", "D_cases", "N_pop")),
       curve = list(xlab = "Expected prevalence p", x = p,
                    fun = function(q) ceiling(log(1 - conf) / log(1 - q) - 1e-9),
                    range = c(p / 10, min(0.5, p * 10)), log = TRUE))
}
