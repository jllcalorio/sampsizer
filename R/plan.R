# Study plan: combine calculations, adjust, allocate, and write it up ---------

.gcd <- function(a, b) if (b == 0) a else .gcd(b, a %% b)

# Number of equal groups (or design cells) an analysis assumes; 1 when its total need not divide.
.n_equal <- function(z) {
  if (!is.null(z$cells)) z$cells else if (length(z$groups) > 1 && length(unique(z$groups)) == 1) length(z$groups) else 1
}

.refs <- c(
  faul2007 = "Faul, F., Erdfelder, E., Lang, A.-G., & Buchner, A. (2007). G*Power 3: A flexible statistical power analysis program for the social, behavioral, and biomedical sciences. Behavior Research Methods, 39(2), 175\u2013191. https://doi.org/10.3758/BF03193146",
  faul2009 = "Faul, F., Erdfelder, E., Buchner, A., & Lang, A.-G. (2009). Statistical power analyses using G*Power 3.1: Tests for correlation and regression analyses. Behavior Research Methods, 41(4), 1149\u20131160. https://doi.org/10.3758/BRM.41.4.1149",
  cohen1988 = "Cohen, J. (1988). Statistical power analysis for the behavioral sciences (2nd ed.). Lawrence Erlbaum Associates.",
  sawilowsky2009 = "Sawilowsky, S. S. (2009). New effect size rules of thumb. Journal of Modern Applied Statistical Methods, 8(2), 597\u2013599. https://doi.org/10.22237/jmasm/1257035100",
  funder2019 = "Funder, D. C., & Ozer, D. J. (2019). Evaluating effect size in psychological research: Sense and nonsense. Advances in Methods and Practices in Psychological Science, 2(2), 156\u2013168. https://doi.org/10.1177/2515245919847202",
  chen2010 = "Chen, H., Cohen, P., & Chen, S. (2010). How big is a big odds ratio? Interpreting the magnitudes of odds ratios in epidemiological studies. Communications in Statistics\u2014Simulation and Computation, 39(4), 860\u2013864. https://doi.org/10.1080/03610911003650383",
  barabesi2002 = "Barabesi, L., & Greco, L. (2002). A note on the exact computation of the Student t, Snedecor F and sample correlation coefficient distribution functions. Journal of the Royal Statistical Society: Series D (The Statistician), 51(1), 105\u2013110. https://doi.org/10.1111/1467-9884.00302",
  bonett2000 = "Bonett, D. G., & Wright, T. A. (2000). Sample size requirements for estimating Pearson, Kendall and Spearman correlations. Psychometrika, 65(1), 23\u201328. https://doi.org/10.1007/BF02294183",
  demidenko2007 = "Demidenko, E. (2007). Sample size determination for logistic regression revisited. Statistics in Medicine, 26(18), 3385\u20133397. https://doi.org/10.1002/sim.2771",
  hsieh1998 = "Hsieh, F. Y., Bloch, D. A., & Larsen, M. D. (1998). A simple method of sample size calculation for linear and logistic regression. Statistics in Medicine, 17(14), 1623\u20131634. https://doi.org/10.1002/(SICI)1097-0258(19980730)17:14<1623::AID-SIM871>3.0.CO;2-S",
  hauck1977 = "Hauck, W. W., & Donner, A. (1977). Wald's test as applied to hypotheses in logit analysis. Journal of the American Statistical Association, 72(360a), 851\u2013853. https://doi.org/10.1080/01621459.1977.10479969",
  signorini1991 = "Signorini, D. F. (1991). Sample size for Poisson regression. Biometrika, 78(2), 446\u2013450. https://doi.org/10.1093/biomet/78.2.446",
  guenther1981 = "Guenther, W. C. (1981). Sample size formulas for normal theory t tests. The American Statistician, 35(4), 243\u2013244. https://doi.org/10.1080/00031305.1981.10479363",
  lehmann1975 = "Lehmann, E. L. (1975). Nonparametrics: Statistical methods based on ranks. Holden-Day.",
  lakens2013 = "Lakens, D. (2013). Calculating and reporting effect sizes to facilitate cumulative science: A practical primer for t-tests and ANOVAs. Frontiers in Psychology, 4, 863. https://doi.org/10.3389/fpsyg.2013.00863",
  cochran1977 = "Cochran, W. G. (1977). Sampling techniques (3rd ed.). John Wiley & Sons.",
  lwanga1991 = "Lwanga, S. K., & Lemeshow, S. (1991). Sample size determination in health studies: A practical manual. World Health Organization.",
  yamane1967 = "Yamane, T. (1967). Statistics: An introductory analysis (2nd ed.). Harper and Row.",
  tejada2012 = "Tejada, J. J., & Punzalan, J. R. B. (2012). On the misuse of Slovin's formula. The Philippine Statistician, 61(1), 129\u2013136.",
  krejcie1970 = "Krejcie, R. V., & Morgan, D. W. (1970). Determining sample size for research activities. Educational and Psychological Measurement, 30(3), 607\u2013610. https://doi.org/10.1177/001316447003000308",
  green1991 = "Green, S. B. (1991). How many subjects does it take to do a regression analysis? Multivariate Behavioral Research, 26(3), 499\u2013510. https://doi.org/10.1207/s15327906mbr2603_7",
  peduzzi1996 = "Peduzzi, P., Concato, J., Kemper, E., Holford, T. R., & Feinstein, A. R. (1996). A simulation study of the number of events per variable in logistic regression analysis. Journal of Clinical Epidemiology, 49(12), 1373\u20131379. https://doi.org/10.1016/S0895-4356(96)00236-3",
  buderer1996 = "Buderer, N. M. F. (1996). Statistical methodology: I. Incorporating the prevalence of disease into the sample size calculation for sensitivity and specificity. Academic Emergency Medicine, 3(9), 895\u2013900. https://doi.org/10.1111/j.1553-2712.1996.tb03538.x",
  mcnemar1947 = "McNemar, Q. (1947). Note on the sampling error of the difference between correlated proportions or percentages. Psychometrika, 12(2), 153\u2013157. https://doi.org/10.1007/BF02295996",
  hajian2014 = "Hajian-Tilaki, K. (2014). Sample size estimation in diagnostic test studies of biomedical informatics. Journal of Biomedical Informatics, 48, 193\u2013204. https://doi.org/10.1016/j.jbi.2014.02.013",
  fleiss2003 = "Fleiss, J. L., Levin, B., & Paik, M. C. (2003). Statistical methods for rates and proportions (3rd ed.). John Wiley & Sons. https://doi.org/10.1002/0471445428",
  kelsey1996 = "Kelsey, J. L., Whittemore, A. S., Evans, A. S., & Thompson, W. D. (1996). Methods in observational epidemiology (2nd ed.). Oxford University Press.",
  hanley1983 = "Hanley, J. A., & Lippman-Hand, A. (1983). If nothing goes wrong, is everything all right? Interpreting zero numerators. JAMA, 249(13), 1743\u20131745. https://doi.org/10.1001/jama.1983.03330370053031",
  eypasch1995 = "Eypasch, E., Lefering, R., Kum, C. K., & Troidl, H. (1995). Probability of adverse events that have not yet occurred: A statistical reminder. BMJ, 311(7005), 619\u2013620. https://doi.org/10.1136/bmj.311.7005.619",
  cannon1982 = "Cannon, R. M., & Roe, R. T. (1982). Livestock disease surveys: A field manual for veterinarians. Australian Government Publishing Service.",
  kish1965 = "Kish, L. (1965). Survey sampling. John Wiley & Sons.",
  eldridge2006 = "Eldridge, S. M., Ashby, D., & Kerry, S. (2006). Sample size for cluster randomized trials: Effect of coefficient of variation of cluster size and analysis method. International Journal of Epidemiology, 35(5), 1292\u20131300. https://doi.org/10.1093/ije/dyl129",
  hemming2011 = "Hemming, K., Girling, A. J., Sitch, A. J., Marsh, J., & Lilford, R. J. (2011). Sample size calculations for cluster randomised controlled trials with a fixed number of clusters. BMC Medical Research Methodology, 11, 102. https://doi.org/10.1186/1471-2288-11-102",
  champely2020 = "Champely, S. (2020). pwr: Basic functions for power analysis (R package version 1.3-0). https://CRAN.R-project.org/package=pwr"
)

# Citation patterns: the reference list holds exactly the works cited in a text.
.ref_pat <- c(
  faul2007 = "Faul et al\\., 2007", faul2009 = "Faul et al\\., (2007, )?2009",
  cohen1988 = "Cohen,? \\(?1988|Cohen's \\(1988\\)", sawilowsky2009 = "Sawilowsky,? \\(?2009",
  funder2019 = "Funder & Ozer,? \\(?2019", chen2010 = "Chen et al\\.,? \\(?2010",
  barabesi2002 = "Barabesi & Greco,? \\(?2002", bonett2000 = "Bonett & Wright,? \\(?2000",
  demidenko2007 = "Demidenko,? \\(?2007", hsieh1998 = "Hsieh et al\\.,? \\(?1998",
  hauck1977 = "Hauck & Donner,? \\(?1977",
  signorini1991 = "Signorini,? \\(?1991", guenther1981 = "Guenther,? \\(?1981",
  lehmann1975 = "Lehmann,? \\(?1975", lakens2013 = "Lakens,? \\(?2013",
  cochran1977 = "Cochran('s)?,? \\(?1977", lwanga1991 = "Lwanga & Lemeshow,? \\(?1991",
  yamane1967 = "Yamane,? \\(?1967", tejada2012 = "Tejada & Punzalan,? \\(?2012",
  krejcie1970 = "Krejcie (and|&) Morgan,? \\(?1970", green1991 = "Green('s)?,? \\(?1991",
  peduzzi1996 = "Peduzzi et al\\.,? \\(?1996", buderer1996 = "Buderer('s)?,? \\(?1996",
  hajian2014 = "Hajian-Tilaki,? \\(?2014", mcnemar1947 = "McNemar,? \\(?1947", fleiss2003 = "Fleiss et al\\.,? \\(?2003",
  kelsey1996 = "Kelsey et al\\.,? \\(?1996", hanley1983 = "Hanley & Lippman-Hand,? \\(?1983",
  eypasch1995 = "Eypasch et al\\.,? \\(?1995", cannon1982 = "Cannon & Roe,? \\(?1982",
  kish1965 = "Kish,? \\(?1965", eldridge2006 = "Eldridge et al\\.,? \\(?2006",
  hemming2011 = "Hemming et al\\.,? \\(?2011", champely2020 = "Champely,? \\(?2020"
)

.cited <- function(text) {
  text <- paste(text, collapse = " ")
  names(.ref_pat)[vapply(.ref_pat, grepl, TRUE, x = text)]
}

.self_year <- function() {
  d <- suppressWarnings(tryCatch(utils::packageDescription("sampsizer", fields = "Date"), error = function(e) NA))
  if (is.null(d) || is.na(d)) format(Sys.Date(), "%Y") else substr(d, 1, 4)
}

.ref_self <- function() {
  v <- .self_version()
  yr <- .self_year()
  sprintf("Calorio, J. L. (%s). sampsizer: Sample size calculations replicating G*Power procedures (R package version %s). https://github.com/jllcalorio/sampsizer", yr, v)
}

.self_version <- function() {
  suppressWarnings(tryCatch(as.character(utils::packageVersion("sampsizer")), error = function(e) "1.0.0"))
}

#' Reference list for sample size calculations
#'
#' Returns the APA-style references cited by one or more calculations (all
#' references when `keys` is `NULL`).
#'
#' @param keys Character vector of reference keys (as stored in the `refs`
#'   element of an `ssc` object), or `NULL`.
#' @return A character vector of formatted references, sorted
#'   alphabetically.
#' @examples
#' ss_references(ss_ttest_ind()$refs)
#' @export
ss_references <- function(keys = NULL) {
  out <- if (is.null(keys)) unname(.refs) else unname(.refs[intersect(keys, names(.refs))])
  sort(c(out, .ref_self()))
}

#' Allocate a sample to strata (proportional or Neyman allocation)
#'
#' Proportional allocation \eqn{n_h = \lceil n \times W_h \rceil}, where
#' \eqn{W_h} is the share of stratum h, or, when the standard deviations
#' \eqn{S_h} of the outcome in the strata are given, Neyman (optimum)
#' allocation \eqn{n_h = \lceil n W_h S_h / \sum_h W_h S_h \rceil}, which
#' gives the most precise estimate of the overall mean for a fixed n (Cochran,
#' 1977). An optional minimum per stratum is applied next. When population
#' sizes are given, no stratum receives more people than it has (it is then
#' fully enumerated); under Neyman allocation its surplus goes to the other
#' strata in proportion to \eqn{W_h S_h} (Cochran, 1977). Because each stratum
#' is rounded up and raised to the minimum, the allocated total can exceed `n`.
#'
#' @param n Total sample size to allocate (after all other adjustments).
#' @param sizes Named numeric vector of stratum population sizes.
#' @param props Named numeric vector of stratum proportions or percentages
#'   (used when `sizes` is `NULL`); rescaled to sum to 1.
#' @param min_n Optional minimum sample size per stratum.
#' @param sd Optional standard deviations of the outcome in the strata, in the
#'   order of `sizes` or `props`, for Neyman allocation.
#' @return A data frame with columns `stratum`, `share`, `proportional`
#'   (unrounded proportional allocation), `neyman` (unrounded Neyman
#'   allocation, only with `sd`), `n` (allocated) and `note`.
#' @references
#' Cochran, W. G. (1977). *Sampling techniques* (3rd ed.). John Wiley & Sons.
#' @examples
#' allocate_strata(385, sizes = c(A = 1200, B = 800, C = 150, D = 40), min_n = 10)
#' allocate_strata(385, sizes = c(A = 1200, B = 800, C = 150, D = 40),
#'                 sd = c(10, 12, 20, 40))
#' @export
allocate_strata <- function(n, sizes = NULL, props = NULL, min_n = NULL, sd = NULL) {
  .chk(n, "n", 1, Inf)
  w <- if (!is.null(sizes)) sizes else props
  if (is.null(w) || !is.numeric(w) || length(w) < 1 || any(!is.finite(w)) || any(w <= 0))
    stop("Give positive stratum `sizes` or `props`.", call. = FALSE)
  if (!is.null(sizes) && any(abs(sizes - round(sizes)) > 1e-9))
    stop("`sizes` must be whole numbers (the population size of each stratum).", call. = FALSE)
  nm <- names(w)
  if (is.null(nm) || any(!nzchar(nm))) nm <- paste("Stratum", seq_along(w))
  share <- w / sum(w)
  prop_n <- n * share
  target <- unname(prop_n)
  ney <- .given(sd)
  if (ney) {
    if (!is.numeric(sd) || length(sd) != length(w) || any(!is.finite(sd)) || any(sd <= 0))
      stop("`sd` must give a positive standard deviation for each stratum.", call. = FALSE)
    ws <- unname(share * sd)
    target <- n * ws / sum(ws)
    if (!is.null(sizes)) {
      # a stratum allocated more than it has is taken in full; the rest is reallocated to the others
      full <- rep(FALSE, length(w))
      while (any(over <- !full & target > sizes)) {
        full <- full | over
        target <- ifelse(full, unname(sizes), (n - sum(sizes[full])) * ws / sum(ws[!full]))
      }
    }
  }
  alloc <- ceiling(target - 1e-9)
  note <- rep("", length(w))
  if (.given(min_n)) {
    .chk(min_n, "min_n", 0, Inf)
    low <- alloc < min_n
    alloc[low] <- ceiling(min_n)
    note[low] <- sprintf("raised to the minimum of %s", .n_fmt(ceiling(min_n)))
  }
  if (!is.null(sizes)) {
    over <- alloc >= sizes
    alloc[over] <- sizes[over]
    note[over] <- "census of the whole stratum"
  }
  out <- data.frame(stratum = nm, share = unname(share), proportional = unname(prop_n), stringsAsFactors = FALSE)
  if (ney) out$neyman <- unname(target)
  out$n <- unname(alloc)
  out$note <- note
  out
}

#' Combine sample size calculations into a study plan
#'
#' When analyses assume equal groups (ANOVA groups or cells, mixed-design
#' groups, 1:1 two-group designs), the final sample size is also kept divisible
#' by the number of groups (by the least common multiple across analyses):
#' with a fixed number of clusters the cluster size is rounded up accordingly,
#' and any remaining shortfall is added after the last adjustment (spread over
#' the strata when there are any). A paired design counts pairs, so it needs no
#' such rounding.
#'
#' When a study has several planned analyses, the sample size is the largest
#' requirement among them, so that no analysis is underpowered. The governing
#' sample size is then adjusted, in this order, for (1) clustering in
#' multi-center or cluster designs (design effect), (2) attrition,
#' non-response or dropout, and (3) stratified allocation (proportional, or
#' Neyman when the stratum standard deviations are given; see
#' [allocate_strata()]) with an optional minimum per stratum. The finite population correction belongs
#' to the precision-based formulas and is set in those calculations (see
#' [ss_proportion()]).
#'
#' Design effect with a known average cluster (center) size m:
#' \eqn{DEFF = 1 + [(CV^2 + 1)m - 1]\rho_{ICC}} (Kish, 1965; Eldridge et al.,
#' 2006). With a fixed number of clusters k, the cluster size is
#' \eqn{m = N(1 - \rho)/[k - N(1 + CV^2)\rho]} (Hemming et al., 2011).
#' Attrition: \eqn{N/(1 - d)} for an attrition rate d.
#'
#' @param ... One or more `ssc` objects (or a single list of them).
#' @param icc Intracluster (intraclass) correlation coefficient for clustering
#'   within centers or clusters; `NULL` for no clustering.
#' @param cluster_size Average number of participants per center/cluster.
#' @param n_clusters Number of centers/clusters (used when `cluster_size` is
#'   `NULL`).
#' @param cv Coefficient of variation of the cluster sizes (0 = equal sizes).
#' @param attrition Expected attrition (dropout / non-response) rate, e.g.
#'   0.10; `NULL` or 0 for none.
#' @param strata,strata_type Named numeric vector of stratum population sizes
#'   (`strata_type = "sizes"`) or proportions (`"props"`); `NULL` for none.
#' @param min_stratum Optional minimum sample size per stratum.
#' @param strata_sd Optional standard deviations of the outcome in the strata,
#'   in the order of `strata`, for Neyman (optimum) allocation (Cochran, 1977).
#' @param labels Optional character labels for the analyses (for example
#'   hypothesis names) used in the manuscript text.
#' @return `ss_plan()`: an object of class `ssc_plan`. `print()` returns `x`
#'   invisibly.
#' @references
#' Eldridge, S. M., Ashby, D., & Kerry, S. (2006). Sample size for cluster
#' randomized trials: Effect of coefficient of variation of cluster size and
#' analysis method. *International Journal of Epidemiology*, 35(5),
#' 1292-1300. \doi{10.1093/ije/dyl129}
#'
#' Hemming, K., Girling, A. J., Sitch, A. J., Marsh, J., & Lilford, R. J.
#' (2011). Sample size calculations for cluster randomised controlled trials
#' with a fixed number of clusters. *BMC Medical Research Methodology*, 11,
#' 102. \doi{10.1186/1471-2288-11-102}
#'
#' Kish, L. (1965). *Survey sampling*. John Wiley & Sons.
#' @examples
#' p <- ss_plan(ss_anova_oneway(f = 0.25, groups = 4),
#'              ss_regression(f2 = 0.15, predictors = 5),
#'              attrition = 0.10,
#'              strata = c(Grade7 = 300, Grade8 = 280, Grade9 = 250, Grade10 = 30),
#'              min_stratum = 10)
#' p
#' cat(manuscript_text(p))
#' @export
ss_plan <- function(..., icc = NULL, cluster_size = NULL, n_clusters = NULL, cv = 0,
                    attrition = NULL, strata = NULL, strata_type = c("sizes", "props"),
                    min_stratum = NULL, strata_sd = NULL, labels = NULL) {
  strata_type <- match.arg(strata_type)
  calcs <- list(...)
  if (length(calcs) == 1L && is.list(calcs[[1]]) && !inherits(calcs[[1]], "ssc")) calcs <- calcs[[1]]
  if (!length(calcs) || !all(vapply(calcs, inherits, TRUE, "ssc")))
    stop("Give one or more results of the ss_*() functions.", call. = FALSE)
  if (!is.null(labels) && (!is.character(labels) || length(labels) != length(calcs)))
    stop("`labels` must be a character vector with one label per calculation.", call. = FALSE)
  # optional settings are checked before they are compared with zero below
  if (.given(icc)) .chk(icc, "icc", 0, 1, hi_open = TRUE)
  if (.given(attrition)) .chk(attrition, "attrition", 0, 1, hi_open = TRUE)
  if (.given(min_stratum)) .chk(min_stratum, "min_stratum", 0, Inf)
  ns <- vapply(calcs, function(x) as.numeric(x$n), 0)
  gov <- which.max(ns)
  n <- ns[gov]
  groups <- calcs[[gov]]$groups
  eq <- Reduce(function(a, b) a * b / .gcd(a, b), vapply(calcs, .n_equal, 0), 1)
  steps <- data.frame(step = if (length(calcs) > 1) "Required sample size (largest across analyses)" else "Required sample size", n = n,
                      detail = calcs[[gov]]$name, stringsAsFactors = FALSE)
  ghist <- list(required = groups)
  adj <- function(g, f) if (is.null(g)) NULL else ceiling(g * f - 1e-9)
  deff <- NULL
  if (.given(icc) && icc > 0) {
    .chk(cv, "cv", 0, 10)
    if (.given(cluster_size)) {
      .chk(cluster_size, "cluster_size", 1, Inf)
      deff <- 1 + ((cv^2 + 1) * cluster_size - 1) * icc
      n_new <- if (is.null(groups)) ceiling(n * deff - 1e-9) else sum(adj(groups, deff))
      groups <- adj(groups, deff)
      detail <- sprintf("DEFF = 1 + [(CV\u00b2 + 1)m \u2212 1] \u00d7 ICC = %s (m = %s, ICC = %s, CV = %s)",
                        .fmt(deff, 4), .fmt(cluster_size), .fmt(icc), .fmt(cv))
      cl <- list(mode = "size", m = cluster_size, k = ceiling(n_new / cluster_size))
    } else {
      if (!.given(n_clusters)) stop("Give `cluster_size` or `n_clusters` with `icc`.", call. = FALSE)
      .chk(n_clusters, "n_clusters", 2, Inf, int = TRUE)
      den <- n_clusters - n * (1 + cv^2) * icc
      if (den <= 0)
        stop(sprintf("With ICC = %s, at least %d centers/clusters are needed for N = %s; add clusters or use a cluster size.",
                     .fmt(icc), floor(n * (1 + cv^2) * icc) + 1, .n_fmt(n)), call. = FALSE)
      m <- ceiling(n * (1 - icc) / den - 1e-9)
      m_step <- eq / .gcd(eq, n_clusters)   # k x m must also split into the equal groups
      m <- m_step * ceiling(m / m_step)
      n_new <- n_clusters * m
      deff <- n_new / n
      groups <- if (.n_equal(list(groups = groups)) > 1) groups * 0 + ceiling(n_new / length(groups)) else adj(groups, deff)
      detail <- sprintf("k = %d centers/clusters of m = %s: m = N(1 \u2212 ICC)/[k \u2212 N(1 + CV\u00b2)ICC] (ICC = %s, CV = %s); effective DEFF = %s",
                        n_clusters, .n_fmt(m), .fmt(icc), .fmt(cv), .fmt(deff, 4))
      if (m_step > 1) detail <- sprintf("%s; m rounded up to a multiple of %s so that N splits into equal groups", detail, .n_fmt(m_step))
      cl <- list(mode = "number", m = m, k = n_clusters)
    }
    steps <- rbind(steps, data.frame(step = "After the design effect (clustering / multi-center)",
                                     n = n_new, detail = detail))
    ghist$deff <- groups
    n <- n_new
    cl$icc <- icc
    cl$cv <- cv
  } else {
    cl <- NULL
  }
  if (.given(attrition) && attrition > 0) {
    before <- n
    groups <- adj(groups, 1 / (1 - attrition))
    n <- if (is.null(groups)) ceiling(n / (1 - attrition) - 1e-9) else sum(groups)
    steps <- rbind(steps, data.frame(step = "After attrition / non-response",
                                     n = n, detail = sprintf("N/(1 \u2212 %s) = %s/(1 \u2212 %s)", .fmt(attrition), .n_fmt(before), .fmt(attrition))))
    ghist$attrition <- groups
  }
  alloc <- NULL
  if (!is.null(strata) && length(strata)) {
    alloc <- if (strata_type == "sizes") allocate_strata(n, sizes = strata, min_n = min_stratum, sd = strata_sd) else
      allocate_strata(n, props = strata, min_n = min_stratum, sd = strata_sd)
    n <- sum(alloc$n)
    steps <- rbind(steps, data.frame(step = "After stratified allocation", n = n,
                                     detail = sprintf("%s allocation, rounded up%s", if (is.null(alloc$neyman)) "proportional" else "Neyman",
                                                      if (.given(min_stratum)) sprintf(", minimum %s per stratum", .n_fmt(ceiling(min_stratum))) else "")))
  }
  rounded <- NULL
  if (n %% eq != 0) {
    target <- eq * ceiling(n / eq)
    if (!is.null(alloc)) {
      extra <- numeric(nrow(alloc))
      room <- if (strata_type == "sizes") unname(floor(strata)) - alloc$n else rep(Inf, nrow(alloc))
      while (sum(extra) < target - n && any(extra < room)) {
        open <- which(extra < room)
        i <- open[which.min((alloc$n + extra - (alloc$neyman %||% alloc$proportional))[open])]
        extra[i] <- extra[i] + 1
      }
      alloc$n <- alloc$n + extra
      alloc$note <- ifelse(extra > 0, paste0(alloc$note, ifelse(nzchar(alloc$note), "; ", ""), "+", extra, " for equal groups"), alloc$note)
      target <- n + sum(extra)   # short of a multiple only when every stratum is already a census
    }
    if (target > n) rounded <- list(from = n, to = target, groups = eq)
    n <- target
    steps <- rbind(steps, data.frame(step = "Rounded up for equal groups", n = n,
                                     detail = if (n %% eq == 0) sprintf("next multiple of %s (equal groups)", .n_fmt(eq)) else
                                       sprintf("every stratum is sampled in full, so a multiple of %s cannot be reached", .n_fmt(eq))))
  }
  if (.n_equal(list(groups = groups)) > 1) groups <- groups * 0 + ceiling(n / length(groups))
  structure(list(calcs = calcs, labels = labels, required = ns, governing = gov,
                 steps = steps, n = n, groups = groups, deff = deff, cluster = cl,
                 attrition = if (.given(attrition) && attrition > 0) attrition else NULL,
                 allocation = alloc, min_stratum = min_stratum, strata_sd = if (!is.null(alloc$neyman)) strata_sd,
                 strata_type = if (!is.null(alloc)) strata_type, group_history = ghist,
                 equal_groups = eq, rounded = rounded),
            class = "ssc_plan")
}

#' @rdname ss_plan
#' @param x An `ssc_plan` object.
#' @export
print.ssc_plan <- function(x, ...) {
  # labels padded to a common display width (not bytes, so non-ASCII names align); numbers right-aligned
  pad <- function(s) paste0(s, strrep(" ", max(nchar(s, type = "width")) - nchar(s, type = "width")))
  num <- function(n) formatC(.n_fmt(n), width = max(nchar(.n_fmt(n))))
  multi <- length(x$calcs) > 1
  cat("Sample size plan\n\nPlanned analyses\n")
  cat(sprintf("  %s %s  N = %s\n", ifelse(multi & seq_along(x$calcs) == x$governing, "*", " "),
              pad(.calc_labels(x)), num(x$required)), sep = "")
  if (multi) cat("  (* governing analysis: largest requirement)\n")
  cat("\nSteps\n")
  cat(sprintf("  %s  N = %s\n", pad(x$steps$step), num(x$steps$n)), sep = "")
  if (!is.null(x$allocation)) {
    a <- x$allocation
    cat(if (is.null(a$neyman)) "\nAllocation by stratum\n" else "\nAllocation by stratum (Neyman)\n")
    cat(sprintf("  %s  %5.1f%%  n = %s%s\n", pad(a$stratum), 100 * a$share, num(a$n),
                ifelse(nzchar(a$note), paste0("  (", a$note, ")"), "")), sep = "")
  }
  cat(sprintf("\nFinal sample size: N = %s\n", .n_fmt(x$n)))
  invisible(x)
}

.calc_labels <- function(x) {
  base <- vapply(x$calcs, function(z) z$name, "")
  if (is.null(x$labels)) base else ifelse(nzchar(x$labels), paste0(x$labels, " (", base, ")"), base)
}

.grp_txt <- function(g) {
  if (length(unique(g)) == 1L) sprintf("%s per group", .n_fmt(g[1])) else
    paste(names(g), .n_fmt(g), sep = " = ", collapse = ", ")
}

.join <- function(x) {
  if (length(x) <= 1) return(x)
  paste0(paste(x[-length(x)], collapse = ", "), if (length(x) > 2) ", and " else " and ", x[length(x)])
}

#' Manuscript text for a sample size calculation
#'
#' Writes a copy-ready "Sample size calculation" section: the methods, the
#' input and output parameters, the formulas with a glossary of their symbols,
#' and the references. For an `ssc_plan` it also explains the choice of the
#' largest requirement across analyses and every adjustment (design effect,
#' attrition, stratification).
#'
#' @param x An `ssc` object (one calculation) or an `ssc_plan` object.
#' @param details Include a G*Power-style list of the input and output
#'   parameters of each calculation?
#' @param formulas Include the formulas and the symbol glossary?
#' @param references Include the reference list?
#' @param format `"text"` (plain text), `"html"` (HTML with clickable links)
#'   or `"latex"` (LaTeX source that compiles with pdfLaTeX, XeLaTeX or
#'   LuaLaTeX; needs the amsmath and url, or hyperref, packages).
#' @param math How `format = "html"` writes the formulas: `"tex"` as LaTeX in
#'   MathJax delimiters (for display in a browser; the app turns these into
#'   Word equations), or `"unicode"` as plain text (for Google Docs and other
#'   editors that cannot import equations).
#' @return A single character string.
#' @examples
#' cat(manuscript_text(ss_ttest_ind(d = 0.5)))
#' cat(manuscript_text(ss_ttest_ind(d = 0.5), format = "latex"))
#' @export
manuscript_text <- function(x, details = TRUE, formulas = TRUE, references = TRUE,
                            format = c("text", "html", "latex"), math = c("tex", "unicode")) {
  format <- match.arg(format)
  math <- match.arg(math)
  if (inherits(x, "ssc")) {
    x$cells <- NULL   # one calculation on its own keeps its G*Power N; only study plans round to equal cells
    x <- ss_plan(x)
  }
  if (!inherits(x, "ssc_plan")) stop("`x` must be an ssc or ssc_plan object.", call. = FALSE)
  calcs <- x$calcs
  k <- length(calcs)
  refs_all <- unlist(lapply(calcs, function(z) z$refs))
  gp <- any(c("faul2007", "faul2009") %in% refs_all)
  prec <- vapply(calcs, function(z) isTRUE(z$precision), TRUE)
  lab <- .calc_labels(x)
  intro <- sprintf("The minimum sample size was determined a priori using %s with the sampsizer R package (version %s; Calorio, %s)%s%s.",
                   if (all(prec)) "precision-based sample size formulas" else if (any(prec)) "power analysis and precision-based formulas" else "power analysis",
                   .self_version(), .self_year(),
                   if (gp) ", which reproduces the G*Power 3.1 procedures (Faul et al., 2007, 2009)" else "",
                   if ("champely2020" %in% refs_all) "; power for t, F and \u03c7\u00b2 tests was computed with the pwr package (Champely, 2020)" else "")
  body <- vapply(seq_len(k), function(i) {
    s <- calcs[[i]]$sentence
    if (!is.null(x$labels) && nzchar(x$labels[i])) s <- paste0(x$labels[i], ": ", s)
    s
  }, "")
  paras <- c(intro, if (k > 1) paste("Sample sizes were calculated separately for each planned analysis.", paste(body, collapse = " ")) else body)
  if (k > 1) {
    g <- x$governing
    ties <- which(x$required == x$required[g])
    others <- setdiff(seq_len(k), ties)
    paras <- c(paras, paste0(
      sprintf("The largest requirement, N = %s for the %s, was adopted as the minimum sample size so that every planned analysis is adequately powered",
              .n_fmt(x$required[g]), .join(lab[ties])),
      if (length(others)) sprintf("; it exceeds the N = %s required for the %s, whereas adopting a smaller requirement would leave the %s underpowered.",
                                  .join(.n_fmt(x$required[others])), .join(lab[others]), .join(lab[ties])) else "."))
  }
  st <- x$steps
  if (!is.null(x$cluster)) {
    cl <- x$cluster
    i <- which(st$step == "After the design effect (clustering / multi-center)")
    g_d <- x$group_history$deff
    paras <- c(paras, if (cl$mode == "size") {
      sprintf("To account for the clustering of participants within centers (multi-center design) or clusters, with an assumed intracluster correlation coefficient of ICC = %s, an average cluster size of m = %s%s, the sample size was multiplied by the design effect DEFF = 1 + [(CV\u00b2 + 1)m \u2212 1] \u00d7 ICC = %s (Kish, 1965; Eldridge et al., 2006)%s, giving N = %s (about %s centers/clusters).",
              .apa(cl$icc, 3, FALSE), .fmt(cl$m), if (cl$cv > 0) sprintf(" and a coefficient of variation of cluster sizes of CV = %s", .apa(cl$cv, 2)) else " and equal cluster sizes",
              .apa(x$deff, 2), if (length(g_d) > 1) sprintf(" and rounded up for each group (%s)", .grp_txt(g_d)) else "",
              .n_fmt(st$n[i]), .n_fmt(cl$k))
    } else {
      sprintf("To account for the clustering of participants within the k = %d centers (multi-center design) or clusters, with an assumed intracluster correlation coefficient of ICC = %s%s, the number of participants per center was calculated as m = N(1 \u2212 ICC)/[k \u2212 N(1 + CV\u00b2)ICC] = %s (Hemming et al., 2011), giving N = %s (effective design effect %s).",
              cl$k, .apa(cl$icc, 3, FALSE), if (cl$cv > 0) sprintf(" and a coefficient of variation of cluster sizes of CV = %s", .apa(cl$cv, 2)) else "",
              .n_fmt(cl$m), .n_fmt(st$n[i]), .apa(x$deff, 2))
    })
  }
  if (!is.null(x$attrition)) {
    i <- which(st$step == "After attrition / non-response")
    g_a <- x$group_history$attrition
    paras <- c(paras, if (length(g_a) > 1) {
      sprintf("Allowing for an anticipated attrition (dropout or non-response) rate of %s, each group was inflated by 1/(1 \u2212 %s) and rounded up (%s), giving N = %s.",
              .pct(x$attrition), .apa(x$attrition, 2, FALSE), .grp_txt(g_a), .n_fmt(st$n[i]))
    } else {
      sprintf("Allowing for an anticipated attrition (dropout or non-response) rate of %s, the sample size was inflated to N = %s/(1 \u2212 %s) = %s, rounded up.",
              .pct(x$attrition), .n_fmt(st$n[i - 1]), .apa(x$attrition, 2, FALSE), .n_fmt(st$n[i]))
    })
  }
  if (!is.null(x$allocation)) {
    a <- x$allocation
    has_min <- .given(x$min_stratum)
    how <- if (is.null(a$neyman)) "in proportion to their size (n\u2095 = N \u00d7 W\u2095, where W\u2095 is the share of stratum h)" else
      sprintf("by Neyman (optimum) allocation (Cochran, 1977), in proportion to their size times the assumed standard deviation of the outcome, S\u2095 (%s), so that n\u2095 = N \u00d7 W\u2095S\u2095/\u03a3W\u2095S\u2095, where W\u2095 is the share of stratum h",
              paste0(a$stratum, " = ", vapply(x$strata_sd, .fmt, "", 4), collapse = ", "))
    paras <- c(paras, sprintf("The sample was allocated to the %d strata %s, rounding up%s: %s. Because of the rounding%s, the allocated total is N = %s.",
                              nrow(a), how, if (has_min) sprintf(" and with a minimum of %s participants per stratum", .n_fmt(ceiling(x$min_stratum))) else "",
                              paste0(a$stratum, " = ", .n_fmt(a$n), ifelse(nzchar(a$note), paste0(" (", a$note, ")"), ""), collapse = "; "),
                              paste0(if (has_min) " and the minimum per stratum" else "",
                                     if (!is.null(x$rounded)) sprintf(", and the additions for %s equal groups", .n_fmt(x$rounded$groups)) else ""),
                              .n_fmt(x$n)))
  } else if (!is.null(x$rounded)) {
    paras <- c(paras, sprintf("So that the participants can be divided into equal groups, the sample size was rounded up from N = %s to the next multiple of %s, N = %s (%s per group).",
                              .n_fmt(x$rounded$from), .n_fmt(x$rounded$groups), .n_fmt(x$n), .n_fmt(x$n / x$rounded$groups)))
  }
  paras <- c(paras, sprintf("Therefore, the target sample size is N = %s.", .n_fmt(x$n)))
  det <- lapply(seq_len(k), function(i) {
    z <- calcs[[i]]
    list(title = paste0(i, ". ", lab[i]), sub = paste0(z$test, if (!is.null(z$method)) paste0("; ", z$method) else ""),
         inputs = z$inputs, outputs = z$outputs)
  })
  fo <- ss_formulas(x)
  # The plain text is assembled first: the citation scan reads it.
  kv <- function(l) paste0("  ", names(l), ": ", vapply(l, .fmt, ""), collapse = "\n")
  txt <- paste(c("Sample size calculation", paras), collapse = "\n\n")
  if (details) txt <- paste0(txt, "\n\nCalculation details\n\n", paste(vapply(det, function(d)
    sprintf("%s\n%s\nInput parameters\n%s\nOutput parameters\n%s", d$title, d$sub, kv(d$inputs), kv(d$outputs)), ""), collapse = "\n\n"))
  if (formulas) txt <- paste0(txt, "\n\nFormulas\n\n",
                              paste(vapply(fo$blocks, function(b) paste0(b$title, ": ", b$text), ""), collapse = "\n"),
                              if (nrow(fo$symbols)) paste0("\n\nSymbols: ", paste0(fo$symbols$text, " = ", fo$symbols$meaning, collapse = "; "), "."))
  cites <- ss_references(.cited(txt))
  if (format == "text") {
    if (references) txt <- paste0(txt, "\n\nReferences\n\n", paste(cites, collapse = "\n"))
    return(txt)
  }
  if (format == "latex") {
    tt <- .tex_text
    rows <- function(l) paste0(tt(names(l)), " & ", tt(vapply(l, .fmt, "")), " \\\\")
    out <- c(sprintf("%% Sample size calculation (sampsizer %s). Needs \\usepackage{amsmath} and \\usepackage{url} or hyperref.",
                     .self_version()),
             "\\subsection*{Sample size calculation}", "", paste0(tt(paras), "\n"))
    if (details) out <- c(out, "\\subsubsection*{Calculation details}", "", unlist(lapply(det, function(d) c(
      paste0("\\noindent\\textbf{", tt(d$title), "}\\\\"), paste0("\\textit{", tt(d$sub), "}"), "",
      "\\noindent\\begin{tabular}{@{}ll@{}}", "\\hline", "\\multicolumn{2}{@{}l}{\\textbf{Input parameters}} \\\\", rows(d$inputs),
      "\\multicolumn{2}{@{}l}{\\textbf{Output parameters}} \\\\", rows(d$outputs), "\\hline", "\\end{tabular}", ""))))
    if (formulas) out <- c(out, "\\subsubsection*{Formulas}", "", fo$latex, "")
    if (references) out <- c(out, "\\subsubsection*{References}", "",
                             paste0("\\noindent\\hangindent=2em ", .tex_ref(cites), "\\par"))
    return(paste(out, collapse = "\n"))
  }
  h <- function(s) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", s, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  link <- function(s) gsub("(https?://[^ ]+[^ .,;)])", "<a href=\"\\1\" target=\"_blank\" rel=\"noopener\">\\1</a>", h(s))
  # inline styles, because a table pasted into a word processor keeps those and drops CSS classes
  td <- "<td style=\"padding:1px 18px 1px 0;vertical-align:top\">"
  th <- function(s) paste0("<tr><th colspan=\"2\" style=\"text-align:left;padding:6px 0 2px\">", s, "</th></tr>")
  rows <- function(l) paste0("<tr>", td, h(names(l)), "</td>", td, h(vapply(l, .fmt, "")), "</td></tr>", collapse = "")
  out <- c("<h3>Sample size calculation</h3>", paste0("<p>", h(paras), "</p>"))
  if (details) out <- c(out, "<h4>Calculation details</h4>", vapply(det, function(d) paste0(
    "<p><b>", h(d$title), "</b><br><i>", h(d$sub), "</i></p>",
    "<table class=\"ms-tab\" style=\"border-collapse:collapse;border-top:1px solid #444;border-bottom:1px solid #444\">",
    th("Input parameters"), rows(d$inputs), th("Output parameters"), rows(d$outputs), "</table>"), ""))
  tex <- math == "tex"
  if (formulas) out <- c(out, "<h4>Formulas</h4>", vapply(fo$blocks, function(b) paste0(
    "<p class=\"ms-ftitle\"><b>", h(b$title), "</b></p>",
    if (tex) paste0("<div class=\"ms-math\">\\[", b$tex, "\\]</div>", collapse = "") else paste0("<p>", h(b$text), "</p>", collapse = "")), ""),
    if (nrow(fo$symbols)) paste0("<p><b>Symbols</b></p><ul class=\"ms-sym\">",
                                 paste0("<li>", if (tex) paste0("\\(", fo$symbols$tex, "\\)") else h(fo$symbols$text), ": ",
                                        h(fo$symbols$meaning), "</li>", collapse = ""), "</ul>"))
  if (references) out <- c(out, "<h4>References</h4>", paste0("<ol class=\"ms-refs\">", paste0("<li>", link(cites), "</li>", collapse = ""), "</ol>"))
  paste(out, collapse = "\n")
}
