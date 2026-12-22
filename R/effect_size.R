# Effect size benchmarks and conversions -------------------------------------

.bench <- list(
  d = list(list(source = "Cohen, 1988", ext = "Sawilowsky, 2009",
                cut = c(`very small` = 0.01, small = 0.2, medium = 0.5,
                        large = 0.8, `very large` = 1.2, huge = 2))),
  r = list(list(source = "Cohen, 1988", cut = c(small = 0.1, medium = 0.3, large = 0.5)),
           list(source = "Funder & Ozer, 2019",
                cut = c(`very small` = 0.05, small = 0.1, medium = 0.2,
                        large = 0.3, `very large` = 0.4))),
  q = list(list(source = "Cohen, 1988", cut = c(small = 0.1, medium = 0.3, large = 0.5))),
  f = list(list(source = "Cohen, 1988", ext = "Sawilowsky, 2009",
                note = "very small, very large and huge: Sawilowsky's d benchmarks as f = d/2",
                cut = c(`very small` = 0.005, small = 0.1, medium = 0.25,
                        large = 0.4, `very large` = 0.6, huge = 1))),
  eta2 = list(list(source = "Cohen, 1988", ext = "Sawilowsky, 2009",
                   note = "very large and huge: Sawilowsky's d benchmarks converted to eta-squared",
                   cut = c(small = 0.01, medium = 0.06, large = 0.14,
                           `very large` = 0.265, huge = 0.5))),
  f2 = list(list(source = "Cohen, 1988", cut = c(small = 0.02, medium = 0.15, large = 0.35))),
  R2 = list(list(source = "Cohen, 1988", cut = c(small = 0.02, medium = 0.13, large = 0.26))),
  w = list(list(source = "Cohen, 1988", cut = c(small = 0.1, medium = 0.3, large = 0.5))),
  h = list(list(source = "Cohen, 1988", cut = c(small = 0.2, medium = 0.5, large = 0.8))),
  or = list(list(source = "Chen et al., 2010", cut = c(small = 1.68, medium = 3.47, large = 6.71)))
)
.bench$dz <- .bench$d

.label_cut <- function(v, cut, tol = 0.01) {
  nm <- names(cut)
  hit <- which(abs(v - cut) <= tol * cut)
  if (length(hit)) return(nm[hit[1]])
  if (v < cut[1]) return(paste("below", nm[1]))
  if (v > cut[length(cut)]) return(nm[length(cut)])
  i <- max(which(cut < v))
  paste0(nm[i], "-to-", nm[i + 1])
}

#' Interpret an effect size against published benchmarks
#'
#' Classifies an effect size as very small, small, medium, large, very large
#' or huge, including in-between categories such as "small-to-medium" and
#' "medium-to-large". A value within 1% of a benchmark (2.5% for eta-squared and
#' R-squared, whose benchmarks are rounded) takes that benchmark's name; a value between two benchmarks is labelled "lower-to-upper".
#'
#' Benchmarks: Cohen (1988) for all indices, extended with very small
#' (0.01), very large (1.2) and huge (2.0) for d by Sawilowsky (2009); the
#' same extension is applied to f (f = d/2) and eta-squared. For correlations
#' the empirically derived scale of Funder and Ozer (2019) is also reported
#' (very small .05, small .10, medium .20, large .30, very large .40). Odds
#' ratios use Chen, Cohen and Chen (2010); values below 1 are inverted.
#'
#' @param value Numeric effect size (sign is ignored).
#' @param type One of `"d"`, `"dz"`, `"r"`, `"q"` (difference between
#'   Fisher-z transformed correlations), `"f"`, `"f2"`, `"eta2"` (eta-squared
#'   or partial eta-squared), `"R2"`, `"w"`, `"h"` or `"or"`.
#' @return A data frame with columns `source`, `label` and `benchmarks`
#'   (zero rows for an unknown `type`); attribute `cuts` holds the benchmark
#'   values of each row as named numeric vectors.
#' @references
#' Chen, H., Cohen, P., & Chen, S. (2010). How big is a big odds ratio?
#' Interpreting the magnitudes of odds ratios in epidemiological studies.
#' *Communications in Statistics - Simulation and Computation*, 39(4),
#' 860-864. \doi{10.1080/03610911003650383}
#'
#' Cohen, J. (1988). *Statistical power analysis for the behavioral
#' sciences* (2nd ed.). Lawrence Erlbaum Associates.
#'
#' Funder, D. C., & Ozer, D. J. (2019). Evaluating effect size in
#' psychological research: Sense and nonsense. *Advances in Methods and
#' Practices in Psychological Science*, 2(2), 156-168.
#' \doi{10.1177/2515245919847202}
#'
#' Sawilowsky, S. S. (2009). New effect size rules of thumb. *Journal of
#' Modern Applied Statistical Methods*, 8(2), 597-599.
#' \doi{10.22237/jmasm/1257035100}
#' @examples
#' interpret_es(0.5, "d")
#' interpret_es(0.35, "d")
#' interpret_es(0.3, "r")
#' interpret_es(0.18, "f")
#' @export
interpret_es <- function(value, type) {
  sets <- .bench[[type]]
  empty <- data.frame(source = character(), label = character(),
                      benchmarks = character())
  if (is.null(sets) || !is.numeric(value) || length(value) != 1L || !is.finite(value))
    return(empty)
  v <- abs(value)
  if (type == "or" && v < 1) v <- 1 / v
  out <- do.call(rbind, lapply(sets, function(s) {
    # published eta-squared and R-squared benchmarks are rounded conversions (f = .25 is .0588, not .06)
    lab <- .label_cut(v, s$cut, if (type %in% c("eta2", "R2")) 0.025 else 0.01)
    ext <- !is.null(s$ext) && grepl("very|huge", lab)
    data.frame(source = if (ext) paste(s$source, s$ext, sep = "; ") else s$source,
               label = lab,
               benchmarks = paste0(paste(names(s$cut), s$cut, sep = " = ", collapse = ", "),
                                   if (!is.null(s$note)) paste0(" (", s$note, ")") else ""))
  }))
  attr(out, "cuts") <- lapply(sets, function(s) s$cut)
  out
}

# " (medium effect; Cohen, 1988; extra)" for manuscript sentences.
.es_phrase <- function(es, extra = NULL) {
  lab <- if (is.null(es$type)) NULL else interpret_es(es$value, es$type)
  bits <- if (!is.null(lab) && nrow(lab)) {
    l <- lab$label[1]
    c(if (grepl("^below ", l)) paste0("smaller than a ", sub("^below ", "", l), " effect") else paste(l, "effect"),
      lab$source[1])
  }
  bits <- c(bits, extra)
  if (!length(bits)) "" else paste0(" (", paste(bits, collapse = "; "), ")")
}

# Conversions ---------------------------------------------------------------

.need <- function(...) all(!vapply(list(...), is.null, TRUE))

#' Cohen's d for two independent groups
#'
#' Computes Cohen's d from group means and standard deviations, or from an
#' independent-samples t statistic. With group sizes, the SD is pooled
#' (weighted by n - 1); this is the "SD sigma within each group" that G*Power
#' asks for when n1 != n2. Without group sizes the root mean square of the
#' two SDs is used, as in G*Power's "n1 = n2" option (Cohen, 1988, p. 44).
#'
#' @param m1,m2 Group means.
#' @param sd1,sd2 Group standard deviations.
#' @param n1,n2 Group sizes (optional for means/SDs, required for `t`).
#' @param t Independent-samples t statistic (alternative input).
#' @return Cohen's d (absolute value) with attribute `sd_pooled`.
#' @references
#' Cohen, J. (1988). *Statistical power analysis for the behavioral
#' sciences* (2nd ed.). Lawrence Erlbaum Associates.
#'
#' Lakens, D. (2013). Calculating and reporting effect sizes to facilitate
#' cumulative science: A practical primer for t-tests and ANOVAs.
#' *Frontiers in Psychology*, 4, 863. \doi{10.3389/fpsyg.2013.00863}
#' @examples
#' es_d(m1 = 24.1, m2 = 21.3, sd1 = 5.2, sd2 = 6.0)
#' es_d(m1 = 24.1, m2 = 21.3, sd1 = 5.2, sd2 = 6.0, n1 = 40, n2 = 65)
#' es_d(t = 2.45, n1 = 30, n2 = 30)
#' @export
es_d <- function(m1 = NULL, m2 = NULL, sd1 = NULL, sd2 = NULL, n1 = NULL,
                 n2 = NULL, t = NULL) {
  if (!is.null(t)) {
    if (!.need(n1, n2)) stop("`n1` and `n2` are needed with `t`.", call. = FALSE)
    .chk(t, "t")
    .chk(n1, "n1", 1, Inf)
    .chk(n2, "n2", 1, Inf)
    return(structure(abs(t) * sqrt(1 / n1 + 1 / n2), sd_pooled = NA_real_))
  }
  if (!.need(m1, m2, sd1, sd2)) stop("Give `m1`, `m2`, `sd1`, `sd2` (or `t`).", call. = FALSE)
  .chk(m1, "m1")
  .chk(m2, "m2")
  .chk(sd1, "sd1", 0, Inf, TRUE)
  .chk(sd2, "sd2", 0, Inf, TRUE)
  if (.need(n1, n2)) {
    .chk(n1, "n1", 1, Inf)
    .chk(n2, "n2", 1, Inf)
    if (n1 + n2 <= 2) stop("`n1 + n2` must be larger than 2.", call. = FALSE)
  }
  sp <- if (.need(n1, n2)) sqrt(((n1 - 1) * sd1^2 + (n2 - 1) * sd2^2) / (n1 + n2 - 2)) else
    sqrt((sd1^2 + sd2^2) / 2)
  structure(abs(m1 - m2) / sp, sd_pooled = sp)
}

#' Cohen's dz for paired (dependent) means or one sample
#'
#' Computes the effect size used by G*Power's matched-pairs and one-sample
#' t tests from (a) the mean and SD of the differences, (b) the two
#' group means and SDs plus their correlation, (c) a paired or one-sample t
#' statistic and n, or (d) a sample mean, a test value and an SD.
#'
#' @param mean_diff,sd_diff Mean and SD of the paired differences.
#' @param m1,m2,sd1,sd2 Means and SDs of the two measurements.
#' @param r Correlation between the two measurements (pre-post correlation).
#' @param t,n A paired (or one-sample) t statistic and the number of pairs.
#' @param mu0 Test value for a one-sample design (`m1` is the sample mean
#'   and `sd1` its SD).
#' @return Cohen's dz (absolute value) with attribute `sd_diff`.
#' @references
#' Cohen, J. (1988). *Statistical power analysis for the behavioral
#' sciences* (2nd ed.). Lawrence Erlbaum Associates.
#'
#' Lakens, D. (2013). Calculating and reporting effect sizes to facilitate
#' cumulative science: A practical primer for t-tests and ANOVAs.
#' *Frontiers in Psychology*, 4, 863. \doi{10.3389/fpsyg.2013.00863}
#' @examples
#' es_dz(mean_diff = 2.1, sd_diff = 4.2)
#' es_dz(m1 = 0, m2 = 0.4, sd1 = 1, sd2 = 1, r = 0.55)
#' es_dz(t = 3.1, n = 30)
#' @export
es_dz <- function(mean_diff = NULL, sd_diff = NULL, m1 = NULL, m2 = NULL,
                  sd1 = NULL, sd2 = NULL, r = NULL, t = NULL, n = NULL,
                  mu0 = NULL) {
  if (!is.null(t)) {
    if (is.null(n)) stop("`n` is needed with `t`.", call. = FALSE)
    .chk(t, "t")
    .chk(n, "n", 1, Inf)
    return(structure(abs(t) / sqrt(n), sd_diff = NA_real_))
  }
  if (.need(mean_diff, sd_diff)) {
    .chk(mean_diff, "mean_diff")
    .chk(sd_diff, "sd_diff", 0, Inf, TRUE)
    return(structure(abs(mean_diff) / sd_diff, sd_diff = sd_diff))
  }
  if (.need(m1, sd1, mu0)) {
    .chk(m1, "m1")
    .chk(sd1, "sd1", 0, Inf, TRUE)
    .chk(mu0, "mu0")
    return(structure(abs(m1 - mu0) / sd1, sd_diff = sd1))
  }
  if (!.need(m1, m2, sd1, sd2, r))
    stop("Give `mean_diff` and `sd_diff`; or `m1`, `m2`, `sd1`, `sd2`, `r`; or `t` and `n`.",
         call. = FALSE)
  .chk(m1, "m1")
  .chk(m2, "m2")
  .chk(sd1, "sd1", 0, Inf, TRUE)
  .chk(sd2, "sd2", 0, Inf, TRUE)
  .chk(r, "r", -1, 1)
  sdd <- sqrt(max(0, sd1^2 + sd2^2 - 2 * r * sd1 * sd2))
  if (sdd < 1e-12) stop("These SDs and `r` make the SD of the differences zero.", call. = FALSE)
  structure(abs(m1 - m2) / sdd, sd_diff = sdd)
}

#' Cohen's f for ANOVA designs
#'
#' Computes Cohen's f from eta-squared / partial eta-squared, from a reported
#' F statistic, from variances (G*Power's "From variances"), or from group
#' means (G*Power's "Effect size from means").
#'
#' @param eta2 Eta-squared or partial eta-squared (G*Power "Direct").
#' @param F,df1,df2 An F statistic with its numerator and denominator df.
#' @param var_effect,var_error Variance explained by the effect and the
#'   error (within-group) variance; sums of squares work too.
#' @param means Vector of group means.
#' @param sd Common within-group SD, or a vector of group SDs (pooled with
#'   `n`).
#' @param n Group sizes (default equal).
#' @return Cohen's f with attribute `eta2` (partial eta-squared).
#' @references
#' Cohen, J. (1988). *Statistical power analysis for the behavioral
#' sciences* (2nd ed.). Lawrence Erlbaum Associates.
#'
#' Faul, F., Erdfelder, E., Lang, A.-G., & Buchner, A. (2007). G*Power 3: A
#' flexible statistical power analysis program for the social, behavioral,
#' and biomedical sciences. *Behavior Research Methods*, 39(2), 175-191.
#' \doi{10.3758/BF03193146}
#' @examples
#' es_f(eta2 = 0.06)
#' es_f(F = 4.56, df1 = 2, df2 = 87)
#' es_f(means = c(10, 12, 15), sd = 5)
#' @export
es_f <- function(eta2 = NULL, F = NULL, df1 = NULL, df2 = NULL,
                 var_effect = NULL, var_error = NULL, means = NULL, sd = NULL,
                 n = NULL) {
  f2 <- if (!is.null(eta2)) {
    .chk(eta2, "eta2", 0, 1, hi_open = TRUE)
    eta2 / (1 - eta2)
  } else if (!is.null(F)) {
    if (!.need(df1, df2)) stop("`df1` and `df2` are needed with `F`.", call. = FALSE)
    .chk(F, "F", 0, Inf)
    .chk(df1, "df1", 0, Inf, TRUE)
    .chk(df2, "df2", 0, Inf, TRUE)
    F * df1 / df2
  } else if (.need(var_effect, var_error)) {
    .chk(var_effect, "var_effect", 0, Inf)
    .chk(var_error, "var_error", 0, Inf, TRUE)
    var_effect / var_error
  } else if (.need(means, sd)) {
    if (!is.numeric(means) || length(means) < 2 || !all(is.finite(means)))
      stop("`means` must hold two or more finite numbers.", call. = FALSE)
    if (!is.numeric(sd) || !length(sd) %in% c(1, length(means)) || !all(is.finite(sd) & sd > 0))
      stop("`sd` must be one positive number or one per group.", call. = FALSE)
    if (!is.null(n) && (!is.numeric(n) || !length(n) %in% c(1, length(means)) || !all(is.finite(n) & n > 0)))
      stop("`n` must be one positive number or one per group.", call. = FALSE)
    n <- if (is.null(n)) rep(1, length(means)) else rep_len(n, length(means))
    sw <- if (length(sd) > 1) sqrt(sum((n - 1) * sd^2) / sum(n - 1)) else sd
    if (length(sd) > 1 && all(n == 1)) sw <- sqrt(mean(sd^2))
    w <- n / sum(n)
    sum(w * (means - sum(w * means))^2) / sw^2
  } else {
    stop("Give `eta2`; or `F`, `df1`, `df2`; or `var_effect`, `var_error`; or `means`, `sd`.",
         call. = FALSE)
  }
  structure(sqrt(f2), eta2 = f2 / (1 + f2))
}

#' Cohen's f-squared for multiple regression
#'
#' Computes f-squared from R-squared, from an F test, from an R-squared change
#' (hierarchical regression), or from correlations among predictors and the
#' outcome (G*Power's "From predictor correlations":
#' \eqn{R^2 = r_{yx}' R_{xx}^{-1} r_{yx}}).
#'
#' @param R2 R-squared of the model (or partial R-squared for an increase).
#' @param F,df1,df2 An F statistic (overall model or F change) and its df.
#' @param delta_R2,R2_full R-squared change and the full model R-squared:
#'   \eqn{f^2 = \Delta R^2 / (1 - R^2_{full})}.
#' @param r_yx Vector of correlations between each predictor and the outcome.
#' @param R_xx Correlation matrix among the predictors.
#' @return Cohen's f-squared with attribute `R2`.
#' @references
#' Cohen, J. (1988). *Statistical power analysis for the behavioral
#' sciences* (2nd ed.). Lawrence Erlbaum Associates.
#' @examples
#' es_f2(R2 = 0.13)
#' es_f2(F = 16.2, df1 = 4, df2 = 195)
#' es_f2(delta_R2 = 0.05, R2_full = 0.30)
#' es_f2(r_yx = c(0.3, 0.4), R_xx = matrix(c(1, 0.2, 0.2, 1), 2))
#' @export
es_f2 <- function(R2 = NULL, F = NULL, df1 = NULL, df2 = NULL, delta_R2 = NULL,
                  R2_full = NULL, r_yx = NULL, R_xx = NULL) {
  f2 <- if (!is.null(R2)) {
    .chk(R2, "R2", 0, 1, hi_open = TRUE)
    R2 / (1 - R2)
  } else if (!is.null(F)) {
    if (!.need(df1, df2)) stop("`df1` and `df2` are needed with `F`.", call. = FALSE)
    .chk(F, "F", 0, Inf)
    .chk(df1, "df1", 0, Inf, TRUE)
    .chk(df2, "df2", 0, Inf, TRUE)
    F * df1 / df2
  } else if (.need(delta_R2, R2_full)) {
    .chk(R2_full, "R2_full", 0, 1, hi_open = TRUE)
    .chk(delta_R2, "delta_R2", 0, R2_full)
    delta_R2 / (1 - R2_full)
  } else if (.need(r_yx, R_xx)) {
    if (!is.numeric(r_yx) || !all(is.finite(r_yx) & abs(r_yx) < 1))
      stop("`r_yx` must hold correlations between -1 and 1.", call. = FALSE)
    R_xx <- as.matrix(R_xx)
    if (!is.numeric(R_xx) || !all(is.finite(R_xx)) || nrow(R_xx) != ncol(R_xx) || nrow(R_xx) != length(r_yx))
      stop("`R_xx` must be a square correlation matrix with one row per element of `r_yx`.", call. = FALSE)
    if (any(eigen(R_xx, symmetric = TRUE, only.values = TRUE)$values <= 0))
      stop("The predictor correlation matrix is not positive definite.", call. = FALSE)
    r2 <- drop(t(r_yx) %*% solve(R_xx, r_yx))
    if (r2 >= 1) stop("These correlations imply R-squared >= 1.", call. = FALSE)
    r2 / (1 - r2)
  } else {
    stop("Give `R2`; or `F`, `df1`, `df2`; or `delta_R2`, `R2_full`; or `r_yx`, `R_xx`.",
         call. = FALSE)
  }
  structure(f2, R2 = f2 / (1 + f2))
}

#' Cohen's w for chi-square tests
#'
#' Computes Cohen's w from cell probabilities under H0 and H1 (G*Power's
#' "Determine" table), from a contingency table of counts or proportions, from
#' a chi-square statistic, or from Cramer's V.
#'
#' @param p0,p1 Vectors of cell probabilities under H0 and H1.
#' @param table Matrix of counts (or proportions) of a contingency table;
#'   H0 cell probabilities are the products of the margins (independence).
#' @param chisq,n A chi-square statistic and the total sample size.
#' @param V,k Cramer's V and the smaller table dimension, min(rows, columns).
#' @return Cohen's w with attribute `df` when it can be derived.
#' @references
#' Cohen, J. (1988). *Statistical power analysis for the behavioral
#' sciences* (2nd ed.). Lawrence Erlbaum Associates.
#' @examples
#' es_w(p0 = rep(0.25, 4), p1 = c(0.4, 0.2, 0.2, 0.2))
#' es_w(table = matrix(c(30, 20, 15, 35), 2))
#' es_w(chisq = 8.4, n = 150)
#' es_w(V = 0.24, k = 3)
#' @export
es_w <- function(p0 = NULL, p1 = NULL, table = NULL, chisq = NULL, n = NULL,
                 V = NULL, k = NULL) {
  if (!is.null(table)) {
    tab <- as.matrix(table)
    if (!is.numeric(tab) || !all(is.finite(tab)) || any(tab < 0) || sum(tab) <= 0)
      stop("`table` must hold non-negative counts.", call. = FALSE)
    if (nrow(tab) < 2 || ncol(tab) < 2)
      stop("`table` needs at least 2 rows and 2 columns (use `p0` and `p1` for a goodness-of-fit test).", call. = FALSE)
    p <- tab / sum(tab)
    e <- outer(rowSums(p), colSums(p))
    if (any(e == 0)) stop("A row or column of `table` sums to zero.", call. = FALSE)
    return(structure(sqrt(sum((p - e)^2 / e)), df = (nrow(p) - 1) * (ncol(p) - 1)))
  }
  if (.need(p0, p1)) {
    if (length(p0) != length(p1)) stop("`p0` and `p1` must have the same length.", call. = FALSE)
    if (!is.numeric(p0) || !is.numeric(p1) || length(p0) < 2 || !all(is.finite(c(p0, p1))) ||
        any(p0 <= 0) || any(p1 < 0) || sum(p1) <= 0)
      stop("`p0` and `p1` must be two or more probabilities (or counts), with every `p0` above 0.", call. = FALSE)
    p0 <- p0 / sum(p0)
    p1 <- p1 / sum(p1)
    return(structure(sqrt(sum((p1 - p0)^2 / p0)), df = length(p0) - 1))
  }
  if (.need(chisq, n)) {
    .chk(chisq, "chisq", 0, Inf)
    .chk(n, "n", 0, Inf, TRUE)
    return(structure(sqrt(chisq / n), df = NA_real_))
  }
  if (.need(V, k)) {
    .chk(V, "V", 0, 1)
    .chk(k, "k", 2, Inf, int = TRUE)
    return(structure(V * sqrt(k - 1), df = NA_real_))
  }
  stop("Give `p0` and `p1`; or `table`; or `chisq` and `n`; or `V` and `k`.", call. = FALSE)
}

#' Odds ratio from probabilities, a risk ratio, or a logistic coefficient
#'
#' @param p0 Probability of the outcome in the reference group (G*Power:
#'   "Pr(Y=1|X=1) H0").
#' @param p1 Probability of the outcome in the comparison group (G*Power:
#'   "Pr(Y=1|X=1) H1").
#' @param rr Risk ratio (relative risk); converted with Zhang and Yu (1998).
#' @param b Logistic regression coefficient B (log odds ratio).
#' @return The odds ratio with attribute `p1`.
#' @references
#' Zhang, J., & Yu, K. F. (1998). What's the relative risk? A method of
#' correcting the odds ratio in cohort studies of common outcomes. *JAMA*,
#' 280(19), 1690-1691. \doi{10.1001/jama.280.19.1690}
#' @examples
#' es_or(p0 = 0.2, p1 = 0.3)
#' es_or(p0 = 0.2, rr = 1.5)
#' es_or(b = 0.405)
#' @export
es_or <- function(p0 = NULL, p1 = NULL, rr = NULL, b = NULL) {
  if (!is.null(p0)) .chk(p0, "p0", 0, 1, TRUE, TRUE)
  or <- if (!is.null(b)) {
    .chk(b, "b")
    exp(b)
  } else if (.need(p0, p1)) {
    .chk(p1, "p1", 0, 1, TRUE, TRUE)
    (p1 / (1 - p1)) / (p0 / (1 - p0))
  } else if (.need(p0, rr)) {
    .chk(rr, "rr", 0, Inf, TRUE)
    if (rr * p0 >= 1) stop("`rr * p0` must be below 1.", call. = FALSE)
    rr * (1 - p0) / (1 - rr * p0)
  } else {
    stop("Give `p0` and `p1`; or `p0` and `rr`; or `b`.", call. = FALSE)
  }
  if (!is.finite(or) || or <= 0) stop("`b` is too extreme: the odds ratio would be 0 or infinite.", call. = FALSE)
  p1 <- if (!is.null(p0)) or * p0 / (1 - p0 + or * p0) else NA_real_
  structure(or, p1 = p1)
}

#' Pearson's r from other reported statistics
#'
#' Converts a coefficient of determination, a t statistic, Spearman's rho
#' (\eqn{r = 2\sin(\pi\rho_s/6)}) or Kendall's tau
#' (\eqn{r = \sin(\pi\tau/2)}) to Pearson's r, assuming bivariate normality
#' (Kruskal, 1958).
#'
#' @param r2 Coefficient of determination (sign of r is taken as positive).
#' @param t,df A t statistic of a correlation or simple regression slope and
#'   its degrees of freedom (N - 2).
#' @param spearman Spearman's rank correlation.
#' @param kendall Kendall's tau.
#' @return Pearson's r.
#' @references
#' Kruskal, W. H. (1958). Ordinal measures of association. *Journal of the
#' American Statistical Association*, 53(284), 814-861.
#' \doi{10.1080/01621459.1958.10501481}
#' @examples
#' es_r(r2 = 0.09)
#' es_r(t = 2.5, df = 48)
#' es_r(spearman = 0.30)
#' @export
es_r <- function(r2 = NULL, t = NULL, df = NULL, spearman = NULL, kendall = NULL) {
  if (!is.null(r2)) return(sqrt(.chk(r2, "r2", 0, 1)))
  if (.need(t, df)) {
    .chk(t, "t")
    .chk(df, "df", 0, Inf, TRUE)
    return(t / sqrt(t^2 + df))
  }
  if (!is.null(spearman)) return(2 * sin(pi * .chk(spearman, "spearman", -1, 1) / 6))
  if (!is.null(kendall)) return(sin(pi * .chk(kendall, "kendall", -1, 1) / 2))
  stop("Give `r2`; or `t` and `df`; or `spearman`; or `kendall`.", call. = FALSE)
}

#' Standard deviation from a standard error or confidence interval
#'
#' Recovers a group's SD when a study reports a standard error (SE, SEM) or a
#' confidence interval for the mean instead (Cochrane Handbook, section
#' 6.5.2.2): \eqn{SD = SE\sqrt{n}} and
#' \eqn{SD = \sqrt{n}(U - L) / (2 t_{1-\alpha/2, n-1})}.
#'
#' @param n Group size.
#' @param se Standard error of the mean.
#' @param lower,upper Confidence limits for the mean.
#' @param level Confidence level of the interval.
#' @return The standard deviation.
#' @references
#' Higgins, J. P. T., Thomas, J., Chandler, J., Cumpston, M., Li, T.,
#' Page, M. J., & Welch, V. A. (Eds.). (2019). *Cochrane handbook for
#' systematic reviews of interventions* (2nd ed.). Wiley.
#' \doi{10.1002/9781119536604}
#' @examples
#' sd_from(n = 25, se = 1.2)
#' sd_from(n = 25, lower = 10.2, upper = 15.8)
#' @export
sd_from <- function(n, se = NULL, lower = NULL, upper = NULL, level = 0.95) {
  if (!is.null(se)) {
    .chk(n, "n", 1, Inf)
    return(.chk(se, "se", 0, Inf) * sqrt(n))
  }
  if (!.need(lower, upper)) stop("Give `se`, or `lower` and `upper`.", call. = FALSE)
  .chk(n, "n", 2, Inf)
  .chk(lower, "lower")
  .chk(upper, "upper", lower, Inf, TRUE)
  .chk(level, "level", 0, 1, TRUE, TRUE)
  sqrt(n) * (upper - lower) / (2 * stats::qt(1 - (1 - level) / 2, n - 1))
}
