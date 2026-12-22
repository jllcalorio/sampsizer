#' sampsizer: sample size calculations replicating G*Power
#'
#' Sample size calculations for the statistical tests most used in journal
#' articles, reproducing the algorithms of G*Power 3.1 (Faul et al., 2007,
#' 2009), plus precision-based, diagnostic and epidemiological formulas, study
#' plans with several analyses, design effects, attrition, stratified
#' allocation and manuscript-ready text. Launch the point-and-click app with
#' [run_app()].
#'
#' @section Tests (G*Power 3.1 procedures):
#' * Correlation, exact bivariate normal model: [ss_correlation()]
#' * Linear multiple regression (R-squared deviation from zero, R-squared
#'   increase): [ss_regression()]
#' * Logistic regression: [ss_logistic()]; Poisson regression: [ss_poisson()]
#' * Two independent means (t test, Mann-Whitney U): [ss_ttest_ind()]
#' * Paired means and one sample (t test, Wilcoxon signed-rank):
#'   [ss_ttest_paired()], [ss_ttest_one()]
#' * One-way ANOVA: [ss_anova_oneway()]; factorial ANOVA and ANCOVA:
#'   [ss_anova_factorial()]; repeated-measures and mixed ANOVA:
#'   [ss_anova_rm()]
#' * Chi-square tests (contingency tables, goodness of fit): [ss_chisq()]
#' * McNemar test (paired proportions): [ss_mcnemar()]
#' * Power at a given sample size and minimum detectable effect (post hoc and
#'   sensitivity analyses): [ss_power()], [ss_sensitivity()]
#'
#' @section Precision-based and epidemiological formulas:
#' [ss_proportion()], [ss_mean()], [ss_slovin()], [ss_krejcie_morgan()],
#' [ss_diagnostic()], [ss_case_control()], [ss_cohort()],
#' [ss_rare_event()], [ss_rule_of_thumb()].
#'
#' @section Effect sizes, plans and reporting:
#' [es_d()], [es_dz()], [es_f()], [es_f2()], [es_w()], [es_or()], [es_r()],
#' [sd_from()], [interpret_es()], [ss_plan()], [allocate_strata()],
#' [manuscript_text()], [ss_references()], [plot.ssc()].
#'
#' @references
#' Faul, F., Erdfelder, E., Lang, A.-G., & Buchner, A. (2007). G*Power 3: A
#' flexible statistical power analysis program for the social, behavioral,
#' and biomedical sciences. *Behavior Research Methods*, 39(2), 175-191.
#' \doi{10.3758/BF03193146}
#'
#' Faul, F., Erdfelder, E., Buchner, A., & Lang, A.-G. (2009). Statistical
#' power analyses using G*Power 3.1: Tests for correlation and regression
#' analyses. *Behavior Research Methods*, 41(4), 1149-1160.
#' \doi{10.3758/BRM.41.4.1149}
#' @keywords internal
"_PACKAGE"

#' Launch the sample size calculator app
#'
#' Opens the Shiny application: every calculator with G*Power-style input
#' and output parameters, hover help on each field, guidance on where to find
#' each value in published studies, a "Determine" drawer to compute effect
#' sizes from reported statistics, plots, a study plan for several analyses
#' with attrition, design effect and stratification, and copy-ready
#' manuscript text.
#'
#' @param ... Arguments passed to [shiny::runApp()], such as `port` or
#'   `launch.browser`.
#' @return The value returned by [shiny::runApp()]; called for its side
#'   effect.
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
#' @export
run_app <- function(...) {
  dir <- system.file("app", package = "sampsizer")
  if (!nzchar(dir)) stop("The app folder was not found; please reinstall sampsizer.", call. = FALSE)
  shiny::shinyOptions(sampsizer.theme = .app_theme())
  shiny::runApp(dir, ...)
}

.app_theme <- function() {
  bslib::bs_theme(
    version = 5, primary = "#1b64be", secondary = "#666666",
    base_font = bslib::font_collection("system-ui", "-apple-system", "Segoe UI",
                                       "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
    "font-size-base" = "0.94rem", "border-radius" = "0.5rem"
  )
}
