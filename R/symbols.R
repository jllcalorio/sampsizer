# Symbols used in the formulas and the formula listing of a calculation or plan.
# Each entry: LaTeX, plain text, meaning. Keys are context specific, because the
# same letter can mean different things in different formulas (k = groups,
# clusters, A.R.E., ...); the glossary merges them by the displayed symbol.

.sym <- list(
  N = c("N", "N", "total sample size"),
  n = c("n", "n", "required sample size"),
  n0 = c("n_0", "n\u2080", "sample size for a very large (infinite) population"),
  n1 = c("n_1", "n\u2081", "sample size of group 1"),
  n2 = c("n_2", "n\u2082", "sample size of group 2"),
  alpha = c("\\alpha", "\u03b1", "significance level (type I error rate)"),
  beta = c("\\beta", "\u03b2", "type II error rate; 1 \u2212 \u03b2 is the power"),
  z_a = c("z_{1-\\alpha/2}", "z\u2081\u208b\u03b1/\u2082", "standard normal quantile for the significance level (z\u2081\u208b\u03b1 for a one-tailed test)"),
  z_b = c("z_{1-\\beta}", "z\u2081\u208b\u03b2", "standard normal quantile for the power"),
  z_conf = c("z_{1-\\alpha/2}", "z", "standard normal quantile for the confidence level (1.96 for 95%)"),
  df = c("df", "df", "degrees of freedom"),
  df1 = c("df_1", "df\u2081", "numerator degrees of freedom of the tested effect"),
  df2 = c("df_2", "df\u2082", "denominator (error) degrees of freedom"),
  lambda = c("\\lambda", "\u03bb", "noncentrality parameter under H\u2081"),
  delta = c("\\delta", "\u03b4", "noncentrality parameter of the t distribution under H\u2081"),
  t_nc = c("t'", "t\u2032", "noncentral t statistic under H\u2081"),
  t_crit = c("t_{1-\\alpha/2,\\,df}", "t\u2081\u208b\u03b1/\u2082", "critical t value (t\u2081\u208b\u03b1 for a one-tailed test)"),
  F_nc = c("F'", "F\u2032", "noncentral F statistic under H\u2081"),
  F_crit = c("F_{1-\\alpha}", "F\u2081\u208b\u03b1", "critical F value"),
  chi_nc = c("\\chi'^{2}", "\u03c7\u2032\u00b2", "noncentral chi-square statistic under H\u2081"),
  chi_crit = c("\\chi^{2}_{1-\\alpha}", "\u03c7\u00b2\u2081\u208b\u03b1", "critical chi-square value"),
  d_cohen = c("d", "d", "Cohen's d, the standardized mean difference"),
  dz = c("d_z", "dz", "Cohen's dz, the mean of the paired differences divided by their SD"),
  f = c("f", "f", "Cohen's f, the SD of the means divided by the within-group SD"),
  f2 = c("f^{2}", "f\u00b2", "Cohen's f\u00b2, explained variance divided by unexplained variance"),
  w = c("w", "w", "Cohen's w"),
  p0i = c("p_{0i}", "p\u2080\u1d62", "probability of cell i under H\u2080"),
  p1i = c("p_{1i}", "p\u2081\u1d62", "probability of cell i under H\u2081"),
  R2 = c("R^{2}", "R\u00b2", "proportion of variance explained by the model"),
  R2_full = c("R^{2}_{full}", "R\u00b2full", "R\u00b2 of the model including the tested predictors"),
  R2_reduced = c("R^{2}_{reduced}", "R\u00b2reduced", "R\u00b2 of the model without the tested predictors"),
  R2_other = c("R^{2}", "R\u00b2", "R\u00b2 of the predictor of interest with the other covariates (R\u00b2 other X)"),
  q_tested = c("q", "q", "number of tested predictors"),
  p_pred = c("p", "p", "total number of predictors"),
  k_pred = c("k", "k", "number of predictors"),
  k_groups = c("k", "k", "number of groups"),
  k_are = c("k", "k", "asymptotic relative efficiency (A.R.E.) of the rank test"),
  k_clusters = c("k", "k", "number of centers or clusters"),
  k_cat = c("k", "k", "number of categories (goodness of fit)"),
  g_cells = c("g", "g", "number of groups (cells) in the design"),
  c_cov = c("c", "c", "number of covariates"),
  a_levels = c("a", "a", "number of levels of factor A"),
  b_levels = c("b", "b", "number of levels of factor B"),
  r_ratio = c("r", "r", "allocation ratio n\u2082/n\u2081"),
  r_controls = c("r", "r", "number of controls per case"),
  r_unexposed = c("r", "r", "number of unexposed participants per exposed participant"),
  r_rows = c("r", "r", "number of rows of the contingency table"),
  c_cols = c("c", "c", "number of columns of the contingency table"),
  m_meas = c("m", "m", "number of repeated measurements"),
  m_cluster = c("m", "m", "average number of participants per center or cluster"),
  rho_rm = c("\\rho", "\u03c1", "correlation among the repeated measurements"),
  rho_meas = c("\\rho", "\u03c1", "correlation between the two measurements"),
  epsilon = c("\\varepsilon", "\u03b5", "nonsphericity correction (Greenhouse\u2013Geisser \u03b5)"),
  sigma_m = c("\\sigma_m", "\u03c3m", "standard deviation of the group means"),
  sigma = c("\\sigma", "\u03c3", "common within-group standard deviation"),
  eta2 = c("\\eta^{2}", "\u03b7\u00b2", "proportion of variance explained by the effect"),
  w_i = c("w_i", "w\u1d62", "relative size of group i, n\u1d62/N"),
  mu_i = c("\\mu_i", "\u03bc\u1d62", "mean of group i"),
  mu_bar = c("\\bar\\mu", "\u03bc\u0304", "grand mean"),
  mu1 = c("\\mu_1", "\u03bc\u2081", "mean of measurement 1"),
  mu2 = c("\\mu_2", "\u03bc\u2082", "mean of measurement 2"),
  sigma1 = c("\\sigma_1", "\u03c3\u2081", "SD of measurement 1"),
  sigma2 = c("\\sigma_2", "\u03c3\u2082", "SD of measurement 2"),
  sigma_diff = c("\\sigma_{diff}", "\u03c3diff", "SD of the paired differences"),
  mu = c("\\mu", "\u03bc", "expected population mean"),
  mu0 = c("\\mu_0", "\u03bc\u2080", "test value (mean under H\u2080)"),
  sigma_pop = c("\\sigma", "\u03c3", "population standard deviation"),
  r_sample = c("r", "r", "sample correlation coefficient"),
  r_L = c("r_L", "r_L", "lower critical correlation"),
  r_U = c("r_U", "r_U", "upper critical correlation"),
  rho1 = c("\\rho_1", "\u03c1\u2081", "correlation under H\u2081"),
  rho0 = c("\\rho_0", "\u03c1\u2080", "correlation under H\u2080"),
  rho_s1 = c("\\rho_{s1}", "\u03c1\u209b\u2081", "Spearman's rank correlation under H\u2081"),
  rho_s0 = c("\\rho_{s0}", "\u03c1\u209b\u2080", "Spearman's rank correlation under H\u2080"),
  tau1 = c("\\tau_1", "\u03c4\u2081", "Kendall's \u03c4 under H\u2081"),
  tau0 = c("\\tau_0", "\u03c4\u2080", "Kendall's \u03c4 under H\u2080"),
  z_fisher = c("z_{\\rho}", "z(\u03c1)", "Fisher's z transformation, \u00bd ln[(1 + \u03c1)/(1 \u2212 \u03c1)]"),
  z_wald = c("z", "z", "Wald test statistic, \u03b2\u0302\u2081/SE(\u03b2\u0302\u2081)"),
  beta1_logit = c("\\beta_1", "\u03b2\u2081", "logistic regression coefficient of X, ln(OR)"),
  beta1_pois = c("\\beta_1", "\u03b2\u2081", "Poisson regression coefficient of X, ln(rate ratio)"),
  se = c("SE", "SE", "standard error"),
  m1 = c("m_1", "m\u2081", "mean of the Wald statistic under H\u2081"),
  s1 = c("s_1", "s\u2081", "standard deviation of the Wald statistic under H\u2081"),
  v0 = c("v_0", "v\u2080", "variance of \u03b2\u0302\u2081 under H\u2080 (inverse Fisher information)"),
  v1 = c("v_1", "v\u2081", "variance of \u03b2\u0302\u2081 under H\u2081 (inverse Fisher information)"),
  a_vc = c("a", "a", "variance-correction weight (0.85 binomial, 0.75 lognormal, 1 otherwise; 0 without correction)"),
  OR = c("OR", "OR", "odds ratio"),
  p1_logit = c("p_1", "p\u2081", "event rate in the reference group (X = 0) or at the mean of X"),
  p2_logit = c("p_2", "p\u2082", "event rate when X = 1"),
  pbar = c("\\bar p", "p\u0304", "weighted average of the two proportions"),
  B_prop = c("B", "B", "proportion of the sample with X = 1"),
  t_exposure = c("t", "t", "mean exposure time"),
  p_prop = c("p", "p", "expected proportion"),
  e_margin = c("e", "e", "margin of error (half-width of the confidence interval)"),
  eps_rel = c("\\varepsilon", "\u03b5", "relative precision (fraction of p)"),
  e_units = c("e", "e", "margin of error in the units of the outcome"),
  N_pop = c("N", "N", "population size"),
  s_km = c("s", "s", "required sample size"),
  chi2_1 = c("\\chi^{2}", "\u03c7\u00b2", "chi-square value with 1 df at the confidence level (3.841 for 95%)"),
  P_prop = c("P", "P", "population proportion"),
  d_accuracy = c("d", "d", "degree of accuracy (margin of error)"),
  EPV = c("EPV", "EPV", "events per variable"),
  p_min = c("p_{min}", "p_min", "proportion in the less frequent outcome category"),
  N_Se = c("N_{Se}", "N(Se)", "sample size based on sensitivity"),
  N_Sp = c("N_{Sp}", "N(Sp)", "sample size based on specificity"),
  Se = c("Se", "Se", "expected sensitivity"),
  Sp = c("Sp", "Sp", "expected specificity"),
  W_prec = c("W", "W", "precision, the half-width of the confidence interval"),
  P_prev = c("P", "P", "disease prevalence"),
  n_D = c("n_{D}", "n(D)", "number of diseased participants"),
  n_ND = c("n_{\\bar D}", "n(D\u0304)", "number of non-diseased participants"),
  AUC = c("AUC", "AUC", "expected area under the ROC curve"),
  AUC0 = c("AUC_{0}", "AUC\u2080", "area under the ROC curve under the null hypothesis"),
  V_auc = c("V(AUC)", "V(AUC)", "variance of the estimated AUC per diseased participant (binormal model)"),
  a_bin = c("a", "a", "binormal separation parameter of the ROC curve"),
  R_ratio = c("R", "R", "number of non-diseased participants per diseased participant"),
  Phi_inv = c("\\Phi^{-1}", "\u03a6\u207b\u00b9", "inverse of the standard normal distribution function"),
  OR_mc = c("OR", "OR", "odds ratio of the discordant pairs, \u03c0\u2081\u2082/\u03c0\u2082\u2081"),
  pi12 = c("\\pi_{12}", "\u03c0\u2081\u2082", "proportion of pairs with a yes under the treatment and a no under the standard condition"),
  pi21 = c("\\pi_{21}", "\u03c0\u2082\u2081", "proportion of pairs with a no under the treatment and a yes under the standard condition"),
  pi_D = c("\\pi_D", "\u03c0_D", "proportion of discordant pairs, \u03c0\u2081\u2082 + \u03c0\u2082\u2081"),
  n_disc = c("n_{D}", "n_D", "number of discordant pairs"),
  f12 = c("f_{12}", "f\u2081\u2082", "number of pairs with a yes under the treatment and a no under the standard condition"),
  n1_cases = c("n_1", "n\u2081", "number of cases"),
  n0_controls = c("n_0", "n\u2080", "number of controls"),
  n1_exposed = c("n_1", "n\u2081", "number of exposed participants"),
  n0_unexposed = c("n_0", "n\u2080", "number of unexposed participants"),
  p1_cases = c("p_1", "p\u2081", "proportion of cases exposed"),
  p0_controls = c("p_0", "p\u2080", "proportion of controls exposed"),
  p1_exposed = c("p_1", "p\u2081", "risk in the exposed group"),
  p0_unexposed = c("p_0", "p\u2080", "risk in the unexposed group"),
  q_comp = c("q", "q", "1 \u2212 p of the corresponding proportion"),
  conf = c("\\text{conf}", "conf", "probability of detecting at least one case"),
  p_prev_rare = c("p", "p", "expected prevalence or event rate"),
  n_finite = c("n_{finite}", "n(finite)", "sample size for a finite population"),
  D_cases = c("D", "D", "expected number of cases in the population, pN"),
  DEFF = c("DEFF", "DEFF", "design effect"),
  CV = c("CV", "CV", "coefficient of variation of the cluster sizes"),
  icc = c("\\rho_{ICC}", "ICC", "intracluster correlation coefficient"),
  N_adj = c("N_{adj}", "N_adj", "sample size after the adjustment"),
  d_attr = c("d", "d", "expected attrition (dropout or non-response) rate"),
  n_h = c("n_h", "n\u2095", "sample size of stratum h"),
  W_h = c("W_h", "W\u2095", "share of stratum h in the population"),
  N_h = c("N_h", "N\u2095", "population size of stratum h"),
  n_min = c("n_{min}", "n_min", "minimum sample size per stratum"),
  S_h = c("S_h", "S\u2095", "standard deviation of the outcome in stratum h")
)

# Merge the symbols of several formula blocks. A symbol with one meaning is
# listed once; a symbol whose meaning differs between blocks lists each
# meaning with the analysis it belongs to.
.glossary <- function(blocks) {
  rows <- do.call(rbind, lapply(blocks, function(b) {
    keys <- unique(intersect(b$symbols, names(.sym)))
    if (!length(keys)) return(NULL)
    data.frame(tex = vapply(.sym[keys], `[`, "", 1), text = vapply(.sym[keys], `[`, "", 2),
               meaning = vapply(.sym[keys], `[`, "", 3), where = b$title, stringsAsFactors = FALSE)
  }))
  if (is.null(rows)) return(data.frame(tex = character(), text = character(), meaning = character()))
  out <- lapply(unique(rows$tex), function(s) {
    r <- rows[rows$tex == s, ]
    m <- unique(r$meaning)
    meaning <- if (length(m) == 1) m else paste(vapply(m, function(mm)
      paste0(mm, " (", paste(unique(r$where[r$meaning == mm]), collapse = "; "), ")"), ""), collapse = "; ")
    data.frame(tex = s, text = r$text[1], meaning = meaning, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

#' Formulas of a sample size calculation or study plan
#'
#' Collects the formulas behind a calculation (or every analysis and
#' adjustment of a study plan, in the order they are applied) and a glossary
#' of the symbols they use. When the same symbol means different things in
#' different formulas (for example k = number of groups in an ANOVA but number
#' of clusters in a design effect), each meaning is listed with its analysis.
#'
#' @param x An `ssc` object or an `ssc_plan` object.
#' @return A list with `blocks` (each with `title`, `tex` = LaTeX formulas,
#'   `text` = plain-text description and `symbols` = symbol keys),
#'   `symbols`, a data frame with columns `tex`, `text` and `meaning`, and
#'   `latex`, the formulas and the symbol glossary as LaTeX source (needs the
#'   amsmath package).
#' @examples
#' f <- ss_formulas(ss_plan(ss_anova_oneway(), attrition = 0.1))
#' f$symbols
#' cat(f$latex)
#' @export
ss_formulas <- function(x) {
  if (inherits(x, "ssc")) x <- ss_plan(x)
  if (!inherits(x, "ssc_plan")) stop("`x` must be an ssc or ssc_plan object.", call. = FALSE)
  lab <- .calc_labels(x)
  k <- length(x$calcs)
  blocks <- lapply(seq_len(k), function(i) {
    z <- x$calcs[[i]]
    list(title = if (k > 1) paste0(i, ". ", lab[i]) else lab[i],
         tex = z$formula$tex, text = z$formula$text, symbols = z$symbols)
  })
  if (!is.null(x$cluster)) {
    fixed <- x$cluster$mode == "number"
    blocks <- c(blocks, list(list(
      title = "Design effect (multi-center or cluster design)",
      tex = c("DEFF = 1 + \\left[(CV^{2} + 1)\\,m - 1\\right]\\rho_{ICC}",
              if (fixed) "m = \\frac{N(1-\\rho_{ICC})}{k - N(1 + CV^{2})\\rho_{ICC}}"),
      text = paste0("DEFF = 1 + [(CV\u00b2 + 1)m \u2212 1] \u00d7 ICC (Kish, 1965; Eldridge et al., 2006)",
                    if (fixed) "; with k centers, m = N(1 \u2212 ICC)/[k \u2212 N(1 + CV\u00b2)ICC] (Hemming et al., 2011)" else "", "."),
      symbols = c("DEFF", "CV", "m_cluster", "icc", if (fixed) c("N", "k_clusters")))))
  }
  if (!is.null(x$attrition)) blocks <- c(blocks, list(list(
    title = "Attrition", tex = "N_{adj} = \\frac{N}{1 - d}",
    text = "N_adj = N/(1 \u2212 d), rounded up.", symbols = c("N_adj", "N", "d_attr"))))
  if (!is.null(x$allocation)) {
    has_min <- .given(x$min_stratum)
    cap <- identical(x$strata_type, "sizes")   # known stratum sizes: a stratum cannot give more than it has
    ney <- !is.null(x$allocation$neyman)
    core <- if (ney) "\\left\\lceil N \\times \\frac{W_h S_h}{\\sum_h W_h S_h} \\right\\rceil" else "\\left\\lceil N \\times W_h \\right\\rceil"
    if (has_min) core <- paste0("\\max\\left(", core, ",\\; n_{min}\\right)")
    if (cap) core <- paste0("\\min\\left(N_h,\\; ", core, "\\right)")
    blocks <- c(blocks, list(list(
      title = if (ney) "Stratified (Neyman) allocation" else "Stratified (proportional) allocation",
      tex = paste0("n_h = ", core, if (cap) ", \\qquad W_h = \\frac{N_h}{\\sum_h N_h}"),
      text = paste0(if (ney) "n\u2095 = \u2308N \u00d7 W\u2095S\u2095/\u03a3W\u2095S\u2095\u2309 (Neyman allocation; Cochran, 1977)" else "n\u2095 = \u2308N \u00d7 W\u2095\u2309",
                    if (cap) " with W\u2095 = N\u2095/\u03a3N\u2095",
                    if (has_min) ", raised to the minimum per stratum (n_min)",
                    if (cap) ", and at most the stratum's population N\u2095 (census)",
                    if (cap && ney) ", its surplus going to the other strata", "."),
      symbols = c("n_h", "N", "W_h", if (ney) "S_h", if (has_min) "n_min", if (cap) "N_h"))))
  }
  sy <- .glossary(blocks)
  latex <- c(unlist(lapply(blocks, function(b) c(paste0("\\noindent\\textbf{", .tex_text(b$title), "}"),
                                                 paste0("\\[", b$tex, "\\]"), ""))),
             if (nrow(sy)) c("\\noindent\\textbf{Symbols}", "\\begin{itemize}",
                             paste0("\\item $", sy$tex, "$: ", .tex_text(sy$meaning)), "\\end{itemize}"))
  list(blocks = blocks, symbols = sy, latex = paste(latex, collapse = "\n"))
}
