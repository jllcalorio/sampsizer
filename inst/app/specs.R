# Content of every calculator: labels, hover help, "Determine" methods and the
# "where to find the values" guides. Sourced by app.R.

ex <- function(...) paste0("<code class='ex'>", paste0(...), "</code>")
r4 <- function(x) format(signif(x, 4))
show_es <- function(sym, value, how) sprintf("<div class='ss-det-val'>%s = <b>%s</b></div><div class='small'>%s</div>", sym, r4(value), how)
tails_of <- function(v) as.numeric(v$tails)
need_pos <- function(...) {
  x <- c(...)
  if (any(is.na(x))) stop("Fill in every field.", call. = FALSE)
}

guide <- function(called, look, map, missing = NULL, extra = NULL) {
  tagList(
    h5("What this test is called in articles"), p(HTML(called)),
    h5("What to look for in a study"), tags$ul(lapply(look, function(l) tags$li(HTML(l)))),
    h5("Which value goes into which field"),
    tags$table(class = "table table-sm ss-map",
               tags$thead(tags$tr(tags$th("Field"), tags$th("Where to find it, or what to enter"))),
               tags$tbody(lapply(map, function(r) tags$tr(tags$td(HTML(r[1])), tags$td(HTML(r[2])))))),
    if (!is.null(missing)) tagList(h5("If the study does not report it"),
                                   tags$ul(lapply(missing, function(l) tags$li(HTML(l))))),
    if (!is.null(extra)) HTML(extra))
}

TIP <- list(
  tails = "<b>Two-tailed</b> tests an effect in either direction (H₁: effect ≠ 0) and is the standard choice. Choose <b>one-tailed</b> only if a direction was stated in advance and an effect in the other direction would be ignored. <br><i>G*Power field: Tail(s)</i>",
  alpha = "Probability of a false positive (type I error). Keep <b>.05</b> unless your field, a regulator or a multiple-testing correction asks for less (e.g. Bonferroni: .05 ÷ number of tests). <br><i>G*Power field: α err prob</i>",
  power = "Probability of detecting the effect if it truly exists. <b>.80</b> is the usual minimum; .90 or .95 for confirmatory or clinical studies. β = 1 − power is the type II error rate. <br><i>G*Power field: Power (1−β err prob)</i>",
  r2_other = "0 when X is the only predictor (or unrelated to the other predictors). Otherwise the R² of X regressed on the other covariates: <b>R² = 1 − 1/VIF</b> (or 1 − tolerance), or r² for one covariate correlated r with X. Each increase multiplies N by 1/(1 − R²). <br><i>G*Power field: R² other X</i>",
  x_dist = "Describes the <b>predictor X</b>, not the outcome. <b>Binomial</b>: a yes/no predictor (exposed vs unexposed, intervention vs control, male vs female), the usual case. <b>Normal</b>: a continuous, roughly symmetric predictor (age, test score); with mean 0 and SD 1 the effect is per one-SD increase. <b>Lognormal</b>: continuous, positive and right-skewed (income, biomarker levels). <b>Poisson</b>: a count (number of children). <b>Uniform</b>: spread evenly over a range. <b>Exponential</b>: positive and strongly right-skewed (waiting times). <br><i>G*Power field: X distribution</i>",
  x_pi = "Expected proportion of participants with X = 1 (e.g. the proportion exposed, or allocated to the intervention). 0.5 (equal groups) needs the fewest participants. <br><i>G*Power field: X parm π</i>",
  x_mu = "Mean of X (for a lognormal X, the mean of log X). Keep 0 with SD 1 to work with a standardized predictor. <br><i>G*Power field: X parm μ</i>",
  x_sd = "Standard deviation of X (for a lognormal X, the SD of log X). <br><i>G*Power field: X parm σ</i>",
  x_lambda = "Mean of the count predictor X. <br><i>G*Power field: X parm λ</i>",
  x_rate = "Rate λ of the exponential predictor, i.e. 1 ÷ its mean. <br><i>G*Power field: X parm λ</i>",
  x_ab = "Smallest and largest possible values of X. <br><i>G*Power fields: X parm a, X parm b</i>",
  parent = "Assumed shape of the outcome for the nonparametric test (A.R.E. method). <b>min ARE</b> (0.864) is the safest choice when the shape is unknown: it gives the largest N. Normal (0.955) for roughly normal data, Laplace (1.5) for peaked, heavy-tailed data, Logistic (1.097), Uniform (1.0). <br><i>G*Power field: Parent distribution</i>",
  conf = "Confidence level of the interval, usually <b>0.95</b> (z = 1.96). 0.90 gives a smaller sample, 0.99 a larger one.",
  population = "Leave <b>empty</b> for a large population. If the population is small and known (e.g. 1,200 employees of one company), the <b>finite population correction</b> n = n₀/[1 + (n₀ − 1)/N] lowers the sample size. It matters when n₀ is more than about 5% of N.",
  fixed_n = "When the number of participants is fixed in advance (a class, a clinic's patients, an existing data set), enter it to see the power for the effect size above (G*Power: post hoc analysis) and the smallest effect size that reaches the target power with that N (G*Power: sensitivity analysis). Use the effect size you planned for, not the one a completed study observed: such \"observed power\" only restates its p value.",
  plan_intro = "Each calculator's <b>Add to study plan</b> button adds its result here. With several planned analyses (e.g. a one-way ANOVA and a multiple regression), the study needs the <b>largest</b> of their sample sizes so that none of them is underpowered. The adjustments below are applied to that number, and the manuscript text explains every step.",
  deff = "For participants recruited in clusters (schools, clinics, hospitals, barangays) or across several centers (<b>multi-center</b> studies): people in the same cluster resemble each other, so the sample is inflated by the design effect DEFF = 1 + [(CV² + 1)m − 1] × ICC (Kish, 1965; Eldridge et al., 2006). Not needed for an individually randomized multi-center trial analysed with center as a stratification factor.",
  icc = "Intracluster (intraclass) correlation: the share of the outcome's variance that lies between centers or clusters. Typical values are 0.01–0.05 for health-services and school studies and rarely above 0.20. Use the ICC of similar multi-center or cluster studies; 0.05 is a common assumption.",
  m = "Expected average number of participants per center or cluster (e.g. students sampled per school).",
  k = "Use when the number of centers is fixed (e.g. 8 participating hospitals). The app then computes how many participants each center needs: m = N(1 − ICC)/[k − N(1 + CV²)ICC] (Hemming et al., 2011). With too few centers the target cannot be reached and the app shows the minimum number.",
  cv = "Variation in center sizes: SD of the cluster sizes ÷ their mean. 0 = equal sizes. Unequal sizes inflate the design effect; values of 0.4–0.7 are common when sites differ in size (Eldridge et al., 2006).",
  attr = "Inflates the sample for people who drop out, refuse or return unusable data: <b>N ÷ (1 − rate)</b>. Note that N × (1 + rate) under-corrects. Use the dropout or non-response rate of similar studies; 10–20% is common.",
  strata = "Distributes the final sample over subgroups (grade levels, departments, municipalities) in proportion to their size, <b>after</b> all other adjustments, or by Neyman allocation (tick it below). Each stratum is rounded up, so the total can end slightly higher.",
  neyman = "Neyman (optimum) allocation gives each stratum a share proportional to its size × the standard deviation of the main outcome in it, n<sub>h</sub> = N·W<sub>h</sub>S<sub>h</sub>/ΣW<sub>h</sub>S<sub>h</sub> (Cochran, 1977): more variable strata get more participants, which makes the overall estimate more precise for the same N. Add the SD as a third column, e.g. <code>Grade 7, 300, 12</code>; SDs from a pilot or earlier survey are fine, and only their ratios matter. A stratum that would receive more than its population is sampled in full and its surplus goes to the others.",
  strata_tbl = "One stratum per line as <b>name, value</b>, e.g. <code>Grade 7, 300</code>. Values are population counts or percentages, as chosen above. You can paste two columns from a spreadsheet.",
  min_stratum = "Optional. Strata whose proportional share is smaller receive at least this many participants (e.g. 10), so every subgroup can be described. Leave empty for purely proportional allocation. Because it is applied last, the total sample can increase."
)

inp_tails <- function() sel("tails", "Tail(s)", c("Two-tailed" = "2", "One-tailed" = "1"), "2", TIP$tails)
inp_alpha <- function(cond = NULL) num("alpha", "Significance level, α", 0.05, TIP$alpha, 0, 0.5, 0.01, cond = cond)
inp_power <- function(cond = NULL) num("power", "Power, 1 − β", 0.80, TIP$power, 0.5, 0.9999, 0.01, cond = cond)
inp_conf <- function(cond = NULL) num("conf", "Confidence level", 0.95, TIP$conf, 0.5, 0.999, 0.01, cond = cond)
inp_pop <- function() num("population", "Population size, N (optional)", NA, TIP$population, 1, step = 1)

X_CHOICES <- c("Binomial (binary X)" = "binomial", "Normal (continuous X)" = "normal",
               "Lognormal (skewed, positive X)" = "lognormal", "Poisson (count X)" = "poisson",
               "Uniform" = "uniform", "Exponential" = "exponential")
x_inputs <- function(default) {
  nl <- "input.x_dist == 'normal' || input.x_dist == 'lognormal'"
  list(sel("x_dist", "Distribution of the predictor X", X_CHOICES, default, TIP$x_dist),
       num("x_pi", "Proportion with X = 1, π", 0.5, TIP$x_pi, 0, 1, 0.05, cond = "input.x_dist == 'binomial'"),
       num("x_mu", "Mean of X, μ", 0, TIP$x_mu, step = 0.1, cond = nl),
       num("x_sd", "SD of X, σ", 1, TIP$x_sd, 0, NA, 0.1, cond = nl),
       num("x_lambda", "Mean count of X, λ", 1, TIP$x_lambda, 0, NA, 0.1, cond = "input.x_dist == 'poisson'"),
       num("x_a", "Minimum of X, a", 0, TIP$x_ab, step = 0.1, cond = "input.x_dist == 'uniform'"),
       num("x_b", "Maximum of X, b", 1, TIP$x_ab, step = 0.1, cond = "input.x_dist == 'uniform'"),
       num("x_rate", "Rate of X, λ (1 ÷ mean)", 1, TIP$x_rate, 0, NA, 0.1, cond = "input.x_dist == 'exponential'"))
}
xpar <- function(v) switch(v$x_dist, binomial = v$x_pi, normal = c(v$x_mu, v$x_sd),
                           lognormal = c(v$x_mu, v$x_sd), poisson = v$x_lambda,
                           uniform = c(v$x_a, v$x_b), exponential = v$x_rate)

TEST_CHOICE <- function(t_label, w_label) sel("test", "Planned test", stats::setNames(c("t", "wilcoxon"), c(t_label, w_label)), "t",
  "Choose the parametric t test when the outcome is roughly normal (or the groups are large). Choose the nonparametric alternative for ordinal or clearly non-normal data; its sample size is the t-test value adjusted by the asymptotic relative efficiency (A.R.E.).")
PARENT <- function() sel("parent", "Parent distribution", c("min ARE (most conservative)" = "min_are", "Normal" = "normal", "Laplace" = "laplace", "Logistic" = "logistic", "Uniform" = "uniform"),
                         "min_are", TIP$parent, cond = "input.test == 'wilcoxon'")

# Effect sizes are entered as (partial) η² or R²; the calculation functions take Cohen's f and f².
ratio_of <- function(x, name) {
  if (!nz(x) || x <= 0 || x >= 1) stop(name, " must lie between 0 and 1 (both excluded).", call. = FALSE)
  x / (1 - x)
}
eta_of <- function(f) as.numeric(f)^2 / (1 + as.numeric(f)^2)
inp_eta2 <- function(label) num("eta2", label, 0.0588,
  "The share of variance explained by the effect, as articles report it: 'η² = .06', 'ηp² = .10', 'partial η² = .10'. Small .01, medium .06, large .14 (Cohen, 1988). The default .0588 is exactly Cohen's f = 0.25 (medium), G*Power's default. Have another statistic? Use <b>Determine ⇒</b>. <br><i>G*Power field: Effect size f = √[η²/(1 − η²)]</i>", 0, 0.99, 0.01)

# Determine methods shared by several ANOVA calculators ------------------------
det_f <- function(set = NULL) det("f", "Cohen's f",
  list(num("d_f", "Cohen's f", 0.25, "If a study or a G*Power protocol reports f.", 0, NA, 0.05)),
  function(v) {
    e <- eta_of(v$d_f)
    list(value = e, set = set, show = show_es("η²", e, "η² = f²/(1 + f²)"))
  })
det_F <- function(set_df = NULL) det("F", "F statistic: F(df₁, df₂)",
  list(num("d_F", "F", 4.56, "The F value of the effect, e.g. 'F(2, 87) = 4.56'.", 0, step = 0.01),
       num("d_df1", "df₁ (numerator)", 2, "The first number in F(df₁, df₂).", 1, step = 1),
       num("d_df2", "df₂ (denominator / error)", 87, "The second number in F(df₁, df₂).", 1, step = 1)),
  function(v) {
    f <- es_f(F = v$d_F, df1 = v$d_df1, df2 = v$d_df2)
    list(value = attr(f, "eta2"), set = if (!is.null(set_df)) set_df(v),
         show = show_es("ηp²", attr(f, "eta2"), sprintf("ηp² = F·df₁/(F·df₁ + df₂); Cohen's f = %s", r4(f))))
  })
det_var <- function() det("var", "From variances (G*Power: From variances)",
  list(num("d_ve", "Variance explained by the effect, σ²ₘ (or SS of the effect)", 0.85546, "G*Power's 'Variance explained by special effect': the variance of the group means for the effect, or simply the effect's sum of squares from an ANOVA table.", 0, step = 0.01),
       num("d_err", "Error (within-group) variance, σ² (or SS error)", 1.71296, "G*Power's 'Error variance' / 'Variance within groups': the common within-group variance (MSE), or the error (residual) sum of squares when you used SS above.", 0, step = 0.01)),
  function(v) {
    f <- es_f(var_effect = v$d_ve, var_error = v$d_err)
    list(value = attr(f, "eta2"), show = show_es("ηp²", attr(f, "eta2"), sprintf("ηp² = σ²ₘ/(σ²ₘ + σ²); Cohen's f = %s", r4(f))))
  },
  help = "In an ANOVA table, the ratio SS<sub>effect</sub>/SS<sub>error</sub> equals σ²ₘ/σ², so you can type the two sums of squares (e.g. from SPSS 'Tests of Between-Subjects Effects': the effect row and the Error row).")
det_means <- function(set_groups = TRUE) det("means", "Group means and SDs (G*Power: Effect size from means)",
  list(area("d_means", "One group per line: mean, SD, n", "10, 5, 30\n12, 5, 30\n15, 5, 30",
            "Type or paste one row per group. SD and n are optional when you give a common SD below; with equal n you may leave n out.", 5),
       num("d_sd", "Common SD within groups (optional)", NA, "G*Power's 'SD σ within each group'. Leave empty to pool the SDs in the table, weighted by n − 1.", 0, step = 0.1)),
  function(v) {
    m <- parse_table(v$d_means)
    means <- m[, 1]
    sdv <- if (nz(v$d_sd)) v$d_sd else if (ncol(m) >= 2) m[, 2] else stop("Give the SDs in the table or a common SD.", call. = FALSE)
    n <- if (ncol(m) >= 3) m[, 3] else NULL
    f <- es_f(means = means, sd = sdv, n = n)
    list(value = attr(f, "eta2"), set = if (set_groups) list(groups = length(means)),
         show = show_es("η²", attr(f, "eta2"), sprintf("%d groups; Cohen's f = SD of the means ÷ within-group SD = %s; η² = f²/(1 + f²)", length(means), r4(f))))
  })

# Calculators -------------------------------------------------------------------
CR <- "Correlation & regression"
MN <- "Means"
AN <- "ANOVA"
CT <- "Categorical"
SV <- "Surveys"
EP <- "Clinical & epi"

specs <- list(

  # 1 ---------------------------------------------------------------------------
  corr = list(
    id = "corr", menu = CR, nav = "Correlation (Pearson, Spearman, Kendall)",
    title = "Correlation: Pearson's <i>r</i>, Spearman's <i>ρ</i>ₛ, Kendall's <i>τ</i>",
    gpower = "G*Power: Exact › Correlation: Bivariate normal model",
    aka = "Pearson product-moment correlation, Pearson's r, bivariate correlation, Spearman's rank-order correlation (rho), Kendall's tau-b, correlation matrix.",
    when = "Use to test whether two variables are associated, H₀: ρ = ρ₀ (usually 0). The exact bivariate normal model is the G*Power test meant for an ordinary Pearson correlation (not the 'Pearson: dependent/independent' tests, which compare two correlations).",
    inputs = list(
      inp_tails(),
      sel("method", "Correlation coefficient you will report",
          stats::setNames(c("pearson", "spearman", "kendall"),
                          c("Pearson's r (exact, G*Power)", "Spearman's ρₛ", "Kendall's τ")), "pearson",
          "<b>Pearson</b> for two continuous, roughly normal variables: identical to G*Power. <b>Spearman</b> or <b>Kendall</b> for ranks, ordinal (e.g. Likert) or non-normal data: G*Power has no rank-correlation procedure, so the sample size uses the Fisher-z variances of Bonett and Wright (2000), which are larger than Pearson's."),
      num("rho", "Expected correlation under H₁, ρ (r from previous studies)", 0.3,
          "The correlation you expect in the population: the r (or ρₛ, τ) reported by similar studies, e.g. 'r(98) = .32, p < .01' → 0.32. Small .10, medium .30, large .50 (Cohen, 1988). Negative correlations are entered with the minus sign. <br><i>G*Power field: Correlation ρ H1</i>", -0.99, 0.99, 0.05),
      inp_alpha(), inp_power(),
      num("rho0", "Correlation under H₀, ρ₀", 0,
          "The null value. Keep <b>0</b> to test whether there is any correlation. Use another value only to test a difference from a known correlation (e.g. ρ₀ = .60 from an earlier validation). <br><i>G*Power field: Correlation ρ H0</i>", -0.99, 0.99, 0.05)),
    es_id = "rho", es_type = "r", es_step = 0.1, es_max = 0.95,
    calc = function(v) ss_correlation(rho = v$rho, rho0 = v$rho0, alpha = v$alpha, power = v$power,
                                      tails = tails_of(v), method = v$method),
    determine = list(
      det("r2", "Coefficient of determination r² (G*Power)",
          list(num("d_r2", "r² (or R² of a simple regression with one predictor)", 0.09, "e.g. 'R² = .09' from a regression with a single predictor, or 'r² = .09'.", 0, 0.99, 0.01)),
          function(v) { r <- es_r(r2 = v$d_r2); list(value = r, show = show_es("ρ", r, "ρ = √r². For a negative relationship, add the minus sign in the main window.")) }),
      det("t", "t statistic of the correlation or of a simple regression slope",
          list(num("d_t", "t", 2.5, "e.g. 't(48) = 2.50'.", step = 0.01),
               num("d_df", "df (N − 2)", 48, "Degrees of freedom: the number in parentheses, or N − 2.", 1, step = 1)),
          function(v) { r <- es_r(t = v$d_t, df = v$d_df); list(value = r, show = show_es("ρ", r, "r = t/√(t² + df)")) }),
      det("spearman", "Spearman's ρₛ → Pearson's r",
          list(num("d_rs", "Spearman's ρₛ", 0.3, "Use only if you will analyse with Pearson's r. If you will use Spearman's ρₛ yourself, enter ρₛ directly in the main window and choose Spearman above.", -0.99, 0.99, 0.01)),
          function(v) { r <- es_r(spearman = v$d_rs); list(value = r, show = show_es("ρ", r, "r = 2 sin(π ρₛ / 6), assuming bivariate normality (Kruskal, 1958)")) }),
      det("kendall", "Kendall's τ → Pearson's r",
          list(num("d_tau", "Kendall's τ", 0.2, "Kendall's tau-b reported by a previous study.", -0.99, 0.99, 0.01)),
          function(v) { r <- es_r(kendall = v$d_tau); list(value = r, show = show_es("ρ", r, "r = sin(π τ / 2), assuming bivariate normality (Kruskal, 1958)")) }),
      det("beta", "Standardized β of a simple regression (one predictor)",
          list(num("d_beta", "Standardized coefficient β", 0.3, "With a single predictor, the standardized slope β equals Pearson's r. Do not use a β from a multiple regression.", -0.99, 0.99, 0.01)),
          function(v) list(value = v$d_beta, show = show_es("ρ", v$d_beta, "In a simple regression, β = r.")))),
    guide = guide(
      called = "Pearson correlation, Pearson's <i>r</i>, product-moment correlation, bivariate correlation, Spearman's rank-order correlation (<i>ρ</i>, rho, <i>r</i>ₛ), Kendall's tau-b (<i>τ</i>), correlation matrix, 'association between X and Y'.",
      look = c(paste(ex("r = .32"), "or", ex("r(98) = .32, p = .001"), "— the 98 in parentheses is df = N − 2."),
               paste(ex("rs = .28"), ex("ρ = .28"), ex("rho = .28"), "(Spearman) or", ex("τ = .19"), "(Kendall)."),
               "A correlation table (e.g. 'Table 2. Means, standard deviations and intercorrelations'): use the cell where your two variables meet.",
               paste("A simple regression with one predictor:", ex("R² = .10"), "→ r = √.10 = .32; or standardized", ex("β = .30"), "= r.")),
      map = list(c("Expected correlation ρ H₁", "r (or ρₛ, τ) between the same two variables in the most similar previous study; with several studies, a (sample-size-weighted) average, ideally from a meta-analysis."),
                 c("Correlation ρ H₀", "0, unless you test a difference from a known value."),
                 c("Tail(s)", "Two-tailed, unless a direction was pre-registered."),
                 c("α and power", ".05 and .80 (or what your institution requires).")),
      missing = c("Use <b>Determine ⇒</b> to convert r², a t statistic, Spearman's ρₛ, Kendall's τ or a simple-regression β.",
                  "No previous study? Use a benchmark: small .10, medium .30, large .50 (Cohen, 1988); or .10, .20, .30 as small, medium and large (Funder & Ozer, 2019; Gignac & Szodorai, 2016).",
                  "Published correlations are often inflated by publication bias; a slightly smaller expected ρ protects against an underpowered study."))
  ),

  # 2 ---------------------------------------------------------------------------
  linreg = list(
    id = "linreg", menu = CR, nav = "Linear regression (simple and multiple)",
    title = "Simple and multiple linear regression: overall model (R² ≠ 0)",
    gpower = "G*Power: F tests › Linear multiple regression: Fixed model, R² deviation from zero",
    aka = "Multiple regression, multiple linear regression, simple linear regression, OLS regression, 'the model explained X% of the variance', the overall (omnibus) F test of the model.",
    when = "Use to test whether a set of predictors together explains variance in a continuous outcome, H₀: R² = 0. To test one predictor or a block of predictors added in a later step, use <b>Hierarchical regression / single predictor (ΔR²)</b>.",
    inputs = list(
      num("R2", "Effect size, R² of the model (multiple R²)", 0.13,
          "The share of the outcome's variance explained by all predictors together, from previous studies (R² or, less inflated, adjusted R²). Small .02, medium .13, large .26 (Cohen, 1988); .13 corresponds to G*Power's default f² = .15. Use <b>Determine ⇒</b> for an overall F test, a correlation table or Cohen's f². <br><i>G*Power field: Effect size f² = R²/(1 − R²)</i>", 0, 0.99, 0.01),
      inp_alpha(), inp_power(),
      num("predictors", "Number of predictors, k", 5,
          "Count every term in the final model: predictors, control variables/covariates, each dummy variable of a categorical predictor (a 3-category variable = 2 dummies) and each interaction term. <br><i>G*Power field: Number of predictors</i>", 1, step = 1)),
    es_id = "R2", es_type = "R2", es_step = 0.01, es_max = 0.5,
    calc = function(v) ss_regression(f2 = ratio_of(v$R2, "R²"), predictors = v$predictors, alpha = v$alpha, power = v$power),
    determine = list(
      det("f2", "Cohen's f²",
          list(num("d_f2", "Cohen's f²", 0.15, "If a study or a G*Power protocol reports f².", 0, NA, 0.01)),
          function(v) { r <- v$d_f2 / (1 + v$d_f2); list(value = r, show = show_es("R²", r, "R² = f²/(1 + f²)")) }),
      det("F", "Overall model F test: F(df₁, df₂)",
          list(num("d_F", "F", 16.2, "The model F, e.g. 'F(4, 195) = 16.20, p < .001'.", 0, step = 0.01),
               num("d_df1", "df₁ (number of predictors)", 4, "First number in F(df₁, df₂).", 1, step = 1),
               num("d_df2", "df₂ (N − k − 1)", 195, "Second number in F(df₁, df₂).", 1, step = 1)),
          function(v) { f <- es_f2(F = v$d_F, df1 = v$d_df1, df2 = v$d_df2); list(value = attr(f, "R2"), show = show_es("R²", attr(f, "R2"), sprintf("R² = F·df₁/(F·df₁ + df₂); Cohen's f² = %s", r4(f)))) }),
      det("cor", "Correlation table (G*Power: From predictor correlations)",
          list(area("d_ryx", "Correlations of each predictor with the outcome, r(Y, Xᵢ)", "0.30, 0.25, 0.20",
                    "Separated by commas or spaces, in the same order as the matrix below.", 2),
               area("d_rxx", "Correlations among the predictors (lower triangle with 1s on the diagonal, or the full matrix)", "1\n0.20 1\n0.10 0.30 1",
                    "One row per line. Copy it from the study's correlation table.", 4)),
          function(v) {
            ryx <- parse_nums(v$d_ryx)
            rxx <- parse_table(v$d_rxx, square = TRUE)
            if (nrow(rxx) != length(ryx) || ncol(rxx) != length(ryx)) stop("The matrix must have one row and column per predictor.", call. = FALSE)
            f <- es_f2(r_yx = ryx, R_xx = rxx)
            list(value = attr(f, "R2"), set = list(predictors = length(ryx)),
                 show = show_es("R²", attr(f, "R2"), sprintf("R² = r′R⁻¹r with %d predictors (also sent to the main window); Cohen's f² = %s", length(ryx), r4(f))))
          })),
    guide = guide(
      called = "Multiple (linear) regression, simple linear regression, standard or simultaneous regression, OLS regression; 'the predictors explained 25% of the variance'.",
      look = c(paste(ex("R² = .25"), "and", ex("adjusted R² = .23"), "for the whole model."),
               paste("The overall test", ex("F(4, 195) = 16.20, p < .001"), "— 4 = number of predictors, 195 = N − k − 1."),
               paste(ex("f² = .33"), "if the authors report Cohen's f² instead (Determine ⇒)."),
               "A correlation table of the predictors and the outcome (Determine ⇒ From predictor correlations).",
               paste("Coefficients such as", ex("β = .31"), "or", ex("B = 0.42, SE = 0.10"), "describe single predictors; they are not the model effect size.")),
      map = list(c("Effect size R²", "R² (preferably adjusted R²) of a model with similar predictors."),
                 c("Number of predictors", "All terms of <i>your</i> planned model, including covariates, dummies and interactions."),
                 c("α and power", ".05 and .80.")),
      missing = c("Use Determine ⇒ with the overall F test or with a correlation table.",
                  "Benchmarks: R² = .02 small, .13 medium, .26 large (Cohen, 1988).",
                  "Rules of thumb such as N ≥ 50 + 8k (Green, 1991) are on the <b>Rules of thumb</b> page; report the larger N."))
  ),

  # 3 ---------------------------------------------------------------------------
  linreg_inc = list(
    id = "linreg_inc", menu = CR, nav = "Hierarchical regression / single predictor (ΔR²)",
    title = "Hierarchical regression (R² change) and the test of individual predictors",
    gpower = "G*Power: F tests › Linear multiple regression: Fixed model, R² increase",
    aka = "Hierarchical multiple regression, R² change (ΔR²), incremental validity, 'Step 2 added…', moderation (interaction term) analysis, the t test of a single regression coefficient in a multiple regression.",
    when = "Use to test whether q predictors (a block added in a later step, an interaction term, or one predictor) explain variance <b>over and above</b> the others, H₀: ΔR² = 0. With q = 1 this is the (two-tailed) test of one regression coefficient.",
    inputs = list(
      num("f2", "Effect size, Cohen's f² (from ΔR² of previous studies)", 0.15,
          "f² = ΔR²/(1 − R²full), or partial R²/(1 − partial R²). For one predictor, f² = t²/df of its coefficient. Small .02, medium .15, large .35 (Cohen, 1988). <br><i>G*Power field: Effect size f²</i>", 0, NA, 0.01),
      inp_alpha(), inp_power(),
      num("tested", "Number of tested predictors, q", 1,
          "The predictors whose added contribution you test: the size of the block added in the step of interest, 1 for a single predictor or an interaction term. <br><i>G*Power field: Number of tested predictors</i>", 1, step = 1),
      num("predictors", "Total number of predictors, p (including the tested ones)", 5,
          "All predictors of the full model: earlier steps, covariates and the tested block. <br><i>G*Power field: Total number of predictors</i>", 1, step = 1)),
    es_id = "f2", es_type = "f2", es_step = 0.01, es_max = 0.6,
    calc = function(v) {
      if (nz(v$tested) && nz(v$predictors) && v$tested > v$predictors) stop("Tested predictors cannot exceed the total number of predictors.", call. = FALSE)
      ss_regression(f2 = v$f2, predictors = v$predictors, tested = v$tested, alpha = v$alpha, power = v$power)
    },
    determine = list(
      det("dR2", "ΔR² and R² of the full model",
          list(num("d_dR2", "R² change, ΔR²", 0.05, "e.g. 'ΔR² = .05, F change(4, 80) = 2.86' for the step of interest.", 0, 0.99, 0.01),
               num("d_R2full", "R² of the full model (final step)", 0.30, "R² after the block was added.", 0, 0.99, 0.01)),
          function(v) { f <- es_f2(delta_R2 = v$d_dR2, R2_full = v$d_R2full); list(value = f, show = show_es("f²", f, "f² = ΔR²/(1 − R²full)")) }),
      det("pR2", "Partial R² (G*Power: Direct)",
          list(num("d_pR2", "Partial R² of the tested block", 0.0667, "Proportion of the variance left unexplained by the other predictors that the block explains.", 0, 0.99, 0.01)),
          function(v) { f <- es_f2(R2 = v$d_pR2); list(value = f, show = show_es("f²", f, "f² = partial R²/(1 − partial R²)")) }),
      det("Fch", "F change: F(df₁, df₂)",
          list(num("d_F", "F change", 2.86, "The F of the R² change.", 0, step = 0.01),
               num("d_df1", "df₁ (tested predictors)", 4, "First df of the F change.", 1, step = 1),
               num("d_df2", "df₂ (N − p − 1)", 80, "Second df of the F change.", 1, step = 1)),
          function(v) { f <- es_f2(F = v$d_F, df1 = v$d_df1, df2 = v$d_df2); list(value = f, set = list(tested = v$d_df1), show = show_es("f²", f, "f² = F·df₁/df₂ (tested predictors set to df₁)")) }),
      det("t1", "t of a single regression coefficient",
          list(num("d_t", "t of the coefficient", 2.4, "From the coefficient table: B, SE, t, p.", step = 0.01),
               num("d_df", "Residual df (N − p − 1)", 120, "Residual degrees of freedom of that model.", 1, step = 1)),
          function(v) { f <- v$d_t^2 / v$d_df; list(value = f, set = list(tested = 1), show = show_es("f²", f, "f² = t²/df (tested predictors set to 1)")) }),
      det("vars", "From variances (G*Power: From variances)",
          list(num("d_vs", "Variance explained by the tested block, VS (e.g. ΔR²)", 0.05, "G*Power's 'Variance explained by special effect'.", 0, step = 0.01),
               num("d_ve", "Residual variance, VE (e.g. 1 − R²full)", 0.70, "G*Power's 'Residual variance'.", 0, step = 0.01)),
          function(v) { f <- v$d_vs / v$d_ve; list(value = f, show = show_es("f²", f, "f² = VS/VE")) })),
    guide = guide(
      called = "Hierarchical regression, sequential regression, R² change, incremental validity, moderation/interaction analysis, 'controlling for…, X still predicted Y'.",
      look = c(paste(ex("ΔR² = .05, F change(4, 80) = 2.86, p = .029"), "for the step that adds the predictors of interest."),
               paste("The coefficient table of the final model:", ex("B = 0.35, SE = 0.15, t = 2.40, p = .018"), "(use t with the residual df)."),
               paste("A squared semipartial correlation", ex("sr² = .04"), "= ΔR² for one predictor.")),
      map = list(c("Effect size f²", "ΔR²/(1 − R²full) of the step of interest, or t²/df for one coefficient."),
                 c("Number of tested predictors", "Size of the block you test (1 for a single predictor or interaction)."),
                 c("Total number of predictors", "All predictors in your final model.")),
      missing = c("Benchmarks: f² = .02 small, .15 medium, .35 large (Cohen, 1988). Increments are usually small; f² = .02–.05 is realistic for added predictors.",
                  "For a moderation (interaction) term, effects are typically small; plan for f² ≈ .01–.02."))
  ),

  # 4 ---------------------------------------------------------------------------
  logistic = list(
    id = "logistic", menu = CR, nav = "Logistic regression",
    title = "Binary logistic regression (the predictor of interest)",
    gpower = "G*Power: z tests › Logistic regression",
    aka = "Binary logistic regression, multivariable logistic regression; results reported as odds ratios (OR), adjusted odds ratios (AOR) or Exp(B).",
    when = "Use to test whether a predictor X is associated with a yes/no outcome (disease, pass/fail), H₀: OR = 1, optionally adjusting for other covariates. Here X is <b>binary</b> by default (the usual case); change it below for a continuous X.",
    inputs = c(list(
      inp_tails(),
      num("or", "Odds ratio, OR (Exp(B) from previous studies)", 1.5,
          "Odds of the outcome when X = 1 (exposed) divided by the odds when X = 0 (reference). For a continuous X, per one-unit increase (per SD when X is standardized). From articles: 'OR = 2.1 (95% CI 1.3–3.4)', 'AOR', 'Exp(B)'. Not reported? Use <b>Determine ⇒</b>. <br><i>G*Power field: Odds ratio</i>", 0, NA, 0.05),
      num("p0", "Baseline probability, Pr(Y = 1 | X = 1) under H₀", 0.2,
          "The probability of the outcome when X has no effect: for a binary X, the outcome rate in the <b>reference (unexposed, X = 0) group</b>; for a standardized continuous X, the overall outcome rate. Look for the prevalence or incidence of the outcome among the unexposed in a similar study, or a population figure. <br><i>G*Power field: Pr(Y=1|X=1) H0</i>", 0, 1, 0.01),
      inp_alpha(), inp_power(),
      num("r2", "R² of X with the other covariates (R² other X)", 0, TIP$r2_other, 0, 0.99, 0.05)),
      x_inputs("binomial"),
      list(sel("method", "Procedure", c("Demidenko (2007), var. corrected (default)" = "demidenko_vc",
                                        "Demidenko (2007)" = "demidenko",
                                        "Hsieh et al. (1998)" = "hsieh"), "demidenko_vc",
               "Keep the G*Power default, Demidenko (2007) with variance correction, which matched simulations best. Hsieh et al. (1998) only applies to a binary or standard-normal X; other choices let you reproduce published calculations. <br><i>G*Power: Options</i>"))),
    es_id = "or", es_type = "or", es_step = 0.1, es_max = 8.5,
    calc = function(v) ss_logistic(or = v$or, prob_h0 = v$p0, alpha = v$alpha, power = v$power,
                                   tails = tails_of(v), r2_other = v$r2, x_dist = v$x_dist,
                                   x_par = xpar(v), method = v$method),
    determine = list(
      det("probs", "Two probabilities: Pr(Y = 1 | X = 1) under H₁ and H₀ (G*Power)",
          list(num("d_p1", "Pr(Y = 1 | X = 1) H₁: outcome rate among the exposed (X = 1)", 0.3, "e.g. 30% of smokers had the outcome → 0.30.", 0.001, 0.999, 0.01),
               num("d_p0", "Pr(Y = 1 | X = 1) H₀: outcome rate among the reference group (X = 0)", 0.2, "e.g. 20% of non-smokers → 0.20. Also sent to the main window as the baseline probability.", 0.001, 0.999, 0.01)),
          function(v) { o <- es_or(p0 = v$d_p0, p1 = v$d_p1); list(value = o, set = list(p0 = v$d_p0), show = show_es("OR", o, "OR = [p₁/(1 − p₁)] ÷ [p₀/(1 − p₀)]")) },
          help = "These two 'probabilities' are simply the percentages with the outcome in the two groups of a previous study (e.g. a cross-tabulation 'n (%)'), or your expected rates."),
      det("tab", "A 2 × 2 table of counts (exposure × outcome)",
          list(num("d_a", "Exposed WITH the outcome (a)", 30, "Cell counts from a cross-tabulation in a previous study.", 0, step = 1),
               num("d_b", "Exposed WITHOUT the outcome (b)", 70, NULL, 0, step = 1),
               num("d_c", "Unexposed WITH the outcome (c)", 20, NULL, 0, step = 1),
               num("d_d", "Unexposed WITHOUT the outcome (d)", 80, NULL, 0, step = 1)),
          function(v) {
            need_pos(v$d_a, v$d_b, v$d_c, v$d_d)
            p1 <- v$d_a / (v$d_a + v$d_b)
            p0 <- v$d_c / (v$d_c + v$d_d)
            pi <- (v$d_a + v$d_b) / (v$d_a + v$d_b + v$d_c + v$d_d)
            o <- es_or(p0 = p0, p1 = p1)
            list(value = o, set = list(p0 = round(p0, 4), x_dist = "binomial", x_pi = round(pi, 4)),
                 show = show_es("OR", o, sprintf("OR = ad/bc; outcome rates %s (exposed) vs %s (unexposed); %s exposed. Baseline probability, X distribution = Binomial and π are also sent.", r4(p1), r4(p0), r4(pi))))
          }),
      det("rr", "Risk ratio (RR) and baseline risk",
          list(num("d_rr", "Risk ratio, RR (or prevalence ratio)", 1.5, "From cohort or cross-sectional studies reporting RR or PR.", 0.01, step = 0.05),
               num("d_base", "Risk in the reference group", 0.2, "Outcome rate among the unexposed.", 0.001, 0.999, 0.01)),
          function(v) { o <- es_or(p0 = v$d_base, rr = v$d_rr); list(value = o, set = list(p0 = v$d_base), show = show_es("OR", o, "OR = RR(1 − p₀)/(1 − RR·p₀) (Zhang & Yu, 1998)")) }),
      det("b", "Logistic coefficient B (log-odds)",
          list(num("d_b", "B", 0.405, "Unstandardized coefficient from a logistic regression table.", step = 0.01)),
          function(v) { o <- es_or(b = v$d_b); list(value = o, show = show_es("OR", o, "OR = exp(B)")) }),
      det("perunit", "OR per unit of a continuous X → OR per SD",
          list(num("d_or1", "OR per one-unit increase of X", 1.05, "e.g. per year of age.", 0.01, step = 0.01),
               num("d_sdx", "SD of X", 10, "SD of the predictor in the study population.", 0.0001, step = 0.1)),
          function(v) { o <- v$d_or1^v$d_sdx; list(value = o, set = list(x_dist = "normal", x_mu = 0, x_sd = 1), show = show_es("OR per SD", o, "OR per SD = OR per unit ^ SD; X distribution set to Normal (μ = 0, σ = 1)")) })),
    guide = guide(
      called = "Binary logistic regression, multivariable or multiple logistic regression, logit model. Results appear as odds ratios (OR), adjusted odds ratios (AOR, aOR) or Exp(B).",
      look = c(paste(ex("OR = 2.15, 95% CI [1.32, 3.51]"), ",", ex("AOR = 1.84"), ", or", ex("Exp(B) = 1.84"), "in a coefficient table (also", ex("B = 0.61, SE = 0.22, Wald = 7.7"), ")."),
               "A cross-tabulation of the outcome by the exposure with n (%): gives both probabilities directly.",
               paste("The outcome rate in the reference group — the row marked", ex("1.00 (Ref.)"), "— or a national prevalence.")),
      map = list(c("Odds ratio", "OR (or AOR) of the same predictor and outcome in a similar population."),
                 c("Pr(Y = 1 | X = 1) H₀", "Outcome proportion among the <b>unexposed/reference</b> group (binary X), or the overall outcome rate (standardized continuous X)."),
                 c("Pr(Y = 1 | X = 1) H₁", "Outcome proportion among the <b>exposed</b> group. Only needed in Determine ⇒; the app computes the OR."),
                 c("R² other X", "0 without other predictors. With covariates: 1 − 1/VIF of X, or r² with one covariate; 0.1–0.3 is a cautious guess for moderately related covariates."),
                 c("X distribution", "Binomial for a yes/no predictor; π = expected proportion with X = 1. Normal (μ 0, σ 1) for a standardized continuous predictor.")),
      missing = c("<b>Can Pr(Y=1|X=1) H₁ and H₀ be found in studies?</b> Yes — they are the percentages with the outcome in the exposed and unexposed groups (e.g. '30% of smokers vs 20% of non-smokers had hypertension'). If a study gives only the OR, enter that OR with a baseline rate from its reference group, a national survey or a pilot.",
                  "Benchmarks for OR: 1.68 small, 3.47 medium, 6.71 large (Chen et al., 2010; for a 1% baseline rate).",
                  "The events-per-variable rule (EPV ≥ 10) is on the <b>Rules of thumb</b> page; report the larger N."))
  ),

  # 5 ---------------------------------------------------------------------------
  poisson = list(
    id = "poisson", menu = CR, nav = "Poisson regression",
    title = "Poisson regression (counts and rates)",
    gpower = "G*Power: z tests › Poisson regression",
    aka = "Poisson regression, count regression, log-linear model for rates; results reported as incidence rate ratios (IRR), rate ratios (RR) or Exp(B). Negative binomial regression is planned with the same inputs as a starting point.",
    when = "Use to test whether a predictor X changes the rate of events (counts per person, per year, per area), H₀: rate ratio = 1. If you are unsure about the other fields, keep them at their defaults and set the rate ratio, the base rate and the X distribution.",
    inputs = c(list(
      inp_tails(),
      num("rr", "Rate ratio, Exp(β₁) (IRR from previous studies)", 1.3,
          "How much the event rate is multiplied when X increases by one unit (exposed vs unexposed for a binary X). 1.3 = 30% higher; 0.8 = 20% lower. From articles: 'IRR = 1.30 (95% CI 1.10–1.54)', 'RR', 'Exp(B)'. <br><i>G*Power field: Exp(β1)</i>", 0, NA, 0.05),
      inp_alpha(), inp_power(),
      num("base", "Base rate, exp(β₀): events per unit of exposure under H₀", 0.85,
          "Mean number of events per participant per unit of exposure in the reference group (X = 0), e.g. 0.85 infections per swimmer per season, or 12 per 1,000 person-years = 0.012 per person-year. <br><i>G*Power field: Base rate exp(β0)</i>", 0, NA, 0.05),
      num("exposure", "Mean exposure time", 1,
          "Average follow-up per participant, in the same unit as the base rate (e.g. 1 season, 2 years). <br><i>G*Power field: Mean exposure</i>", 0, NA, 0.1),
      num("r2", "R² of X with the other covariates (R² other X)", 0, TIP$r2_other, 0, 0.99, 0.05)),
      x_inputs("normal"),
      list(sel("method", "Procedure", c("Demidenko (2007), var. corrected (default)" = "demidenko_vc",
                                        "Demidenko (2007)" = "demidenko",
                                        "Signorini (1991)" = "signorini"), "demidenko_vc",
               "G*Power recommends Demidenko (2007) with variance correction; Signorini (1991) is included only to check published results. <br><i>G*Power: Options</i>"))),
    es_id = "rr",
    calc = function(v) ss_poisson(rate_ratio = v$rr, base_rate = v$base, exposure = v$exposure, alpha = v$alpha,
                                  power = v$power, tails = tails_of(v), r2_other = v$r2, x_dist = v$x_dist,
                                  x_par = xpar(v), method = v$method),
    determine = list(
      det("rates", "Two event rates (exposed and unexposed)",
          list(num("d_r1", "Rate in the exposed group (X = 1)", 1.1, "Events per person per unit of time (or per 1,000 person-years, as long as both rates use the same unit).", 0, step = 0.01),
               num("d_r0", "Rate in the reference group (X = 0)", 0.85, "Also sent to the main window as the base rate.", 0.0001, step = 0.01)),
          function(v) { rr <- v$d_r1 / v$d_r0; list(value = rr, set = list(base = v$d_r0), show = show_es("Exp(β₁)", rr, "IRR = rate₁/rate₀")) }),
      det("counts", "Event counts and person-time per group",
          list(num("d_e1", "Events in the exposed group", 55, NULL, 0, step = 1),
               num("d_t1", "Person-time of the exposed group", 50, "Total follow-up, e.g. person-years.", 0.0001, step = 1),
               num("d_e0", "Events in the reference group", 42, NULL, 0, step = 1),
               num("d_t0", "Person-time of the reference group", 50, NULL, 0.0001, step = 1)),
          function(v) { r1 <- v$d_e1 / v$d_t1; r0 <- v$d_e0 / v$d_t0; rr <- r1 / r0; list(value = rr, set = list(base = signif(r0, 5)), show = show_es("Exp(β₁)", rr, sprintf("rates %s and %s per unit of person-time; base rate sent", r4(r1), r4(r0)))) }),
      det("b", "Poisson coefficient B",
          list(num("d_b", "B", 0.262, "Unstandardized coefficient of X.", step = 0.01)),
          function(v) { rr <- exp(v$d_b); list(value = rr, show = show_es("Exp(β₁)", rr, "IRR = exp(B)")) }),
      det("perunit", "IRR per unit of a continuous X → per SD",
          list(num("d_irr1", "IRR per one-unit increase of X", 1.02, NULL, 0.01, step = 0.01),
               num("d_sdx", "SD of X", 10, NULL, 0.0001, step = 0.1)),
          function(v) { rr <- v$d_irr1^v$d_sdx; list(value = rr, set = list(x_dist = "normal", x_mu = 0, x_sd = 1), show = show_es("Exp(β₁) per SD", rr, "IRR per SD = IRR per unit ^ SD; X set to Normal (0, 1)")) })),
    guide = guide(
      called = "Poisson regression, negative binomial regression, count models; incidence rate ratio (IRR), rate ratio.",
      look = c(paste(ex("IRR = 1.45 (95% CI 1.12–1.88)"), "or", ex("Exp(B) = 1.45"), "."),
               paste("Rates in the reference group:", ex("12.3 per 1,000 person-years"), "or", ex("mean number of visits = 0.85 (SD 1.20)"), "."),
               "Follow-up time ('median follow-up 2.1 years') for the mean exposure."),
      map = list(c("Exp(β₁)", "The IRR of the predictor in a similar study (exposed vs unexposed)."),
                 c("Base rate exp(β₀)", "Event rate per participant per time unit in the reference group."),
                 c("Mean exposure", "Your planned follow-up per participant in that time unit (1 if the base rate is already per follow-up period)."),
                 c("R² other X", "0 without covariates; otherwise 1 − 1/VIF of X."),
                 c("X distribution", "Binomial for a yes/no predictor (π = proportion exposed); Normal (μ 0, σ 1) for a standardized continuous predictor — G*Power's default.")),
      missing = c("Not sure? Keep the defaults and change only the rate ratio, the base rate and the X distribution (Binomial for a yes/no predictor).",
                  "Overdispersed counts (variance much larger than the mean) need more participants than Poisson regression suggests; inflate N, e.g. by the expected variance-to-mean ratio."))
  ),

  # 6 ---------------------------------------------------------------------------
  rules = list(
    id = "rules", menu = CR, nav = "Rules of thumb (regression)",
    title = "Rules of thumb for regression sample sizes",
    gpower = "Not in G*Power — Green (1991); Peduzzi et al. (1996)",
    aka = "'At least 10 events per variable', 'N ≥ 50 + 8k', 'subjects per variable'.",
    when = "Rough checks often requested by reviewers. Compute the power analysis too (Linear or Logistic regression) and report the larger N.",
    inputs = list(
      sel("type", "Rule", c("Green (1991), linear regression" = "green", "Events per variable, logistic" = "epv"), "green",
          "<b>Green (1991)</b>: N ≥ 50 + 8k to test the overall model and N ≥ 104 + k to test individual predictors (medium effects). <b>Events per variable</b>: at least EPV events of the rarer outcome category per predictor."),
      num("predictors", "Number of predictors, k", 5, "Count all model terms, including dummies and interactions.", 1, step = 1),
      num("prevalence", "Expected proportion with the outcome", 0.2, "Proportion in the rarer outcome category (e.g. 20% with the disease).", 0, 1, 0.01, cond = "input.type == 'epv'"),
      num("epv", "Events per variable (EPV)", 10, "10 is the classic rule (Peduzzi et al., 1996); 20 is more conservative.", 1, step = 1, cond = "input.type == 'epv'")),
    calc = function(v) ss_rule_of_thumb(predictors = v$predictors, type = v$type, prevalence = v$prevalence, epv = v$epv),
    plots = c("No plot" = "none"),
    guide = guide(
      called = "'Sample size followed the rule of at least 10 events per predictor', 'N > 50 + 8m (Tabachnick & Fidell)'.",
      look = c("Expected outcome prevalence from previous studies or national statistics."),
      map = list(c("Number of predictors", "All candidate predictors in the model."),
                 c("Expected proportion", "Proportion of the rarer outcome category.")),
      missing = c("For clinical prediction models, newer criteria (e.g. the approach of Riley et al., 2020, BMJ) are preferred over EPV."))
  ),

  # 7 ---------------------------------------------------------------------------
  ttest_ind = list(
    id = "ttest_ind", menu = MN, nav = "Independent-samples t test / Mann–Whitney U",
    title = "Two independent groups: independent-samples <i>t</i> test (and Mann–Whitney <i>U</i>)",
    gpower = "G*Power: t tests › Means: Difference between two independent means (two groups); Means: Wilcoxon-Mann-Whitney test (two groups)",
    aka = "Independent-samples t test, Student's t test, Welch's t test, two-sample t test; nonparametric: Mann–Whitney U test, Wilcoxon rank-sum test.",
    when = "Use to compare the means (or distributions) of a continuous outcome between two separate groups (e.g. intervention vs control, male vs female).",
    inputs = list(
      TEST_CHOICE("Independent-samples t test", "Mann–Whitney U (Wilcoxon rank-sum)"), PARENT(),
      inp_tails(),
      num("d", "Effect size, Cohen's d", 0.5,
          "d = (M₁ − M₂) ÷ pooled SD: the difference between the group means in SD units. Small 0.2, medium 0.5, large 0.8 (Cohen, 1988); very small 0.01, very large 1.2, huge 2.0 (Sawilowsky, 2009). Hedges' g can be used as d. Not reported? <b>Determine ⇒</b> computes d from means and SDs, SE or CI, or t. <br><i>G*Power field: Effect size d</i>", 0, NA, 0.05),
      inp_alpha(), inp_power(),
      num("ratio", "Allocation ratio, N₂/N₁", 1,
          "1 = equal groups (most efficient). 2 = twice as many in group 2 as in group 1 (e.g. two controls per case). <br><i>G*Power field: Allocation ratio N2/N1</i>", 0, NA, 1)),
    es_id = "d", es_type = "d", es_step = 0.1, es_max = 2.5,
    calc = function(v) ss_ttest_ind(d = v$d, ratio = v$ratio, alpha = v$alpha, power = v$power, tails = tails_of(v),
                                    test = v$test, parent = v$parent),
    determine = list(
      det("eq", "Means and SDs, equal group sizes (n₁ = n₂) — G*Power",
          list(num("d_m1", "Mean, group 1", 24.1, NULL, step = 0.1), num("d_m2", "Mean, group 2", 21.3, NULL, step = 0.1),
               num("d_sd1", "SD, group 1", 5.2, NULL, 0, step = 0.1), num("d_sd2", "SD, group 2", 6.0, NULL, 0, step = 0.1)),
          function(v) { d <- es_d(m1 = v$d_m1, m2 = v$d_m2, sd1 = v$d_sd1, sd2 = v$d_sd2); list(value = d, show = show_es("d", d, sprintf("d = |M₁ − M₂| ÷ √[(SD₁² + SD₂²)/2] = %s ÷ %s", r4(abs(v$d_m1 - v$d_m2)), r4(attr(d, "sd_pooled"))))) },
          help = "G*Power's 'n1 = n2' option: the two SDs are averaged as √[(SD₁² + SD₂²)/2]. Use it when the study's groups were about the same size."),
      det("neq", "Means, SDs and group sizes (n₁ ≠ n₂) — pooled SD",
          list(num("d_m1", "Mean, group 1", 24.1, NULL, step = 0.1), num("d_sd1", "SD, group 1", 5.2, NULL, 0, step = 0.1), num("d_n1", "n, group 1", 40, NULL, 2, step = 1),
               num("d_m2", "Mean, group 2", 21.3, NULL, step = 0.1), num("d_sd2", "SD, group 2", 6.0, NULL, 0, step = 0.1), num("d_n2", "n, group 2", 65, NULL, 2, step = 1)),
          function(v) { d <- es_d(m1 = v$d_m1, m2 = v$d_m2, sd1 = v$d_sd1, sd2 = v$d_sd2, n1 = v$d_n1, n2 = v$d_n2); list(value = d, show = show_es("d", d, sprintf("Pooled SD = √{[(n₁ − 1)SD₁² + (n₂ − 1)SD₂²]/(n₁ + n₂ − 2)} = <b>%s</b>. This pooled SD is what G*Power's 'n1 ≠ n2' option calls <i>SD σ within each group</i>.", r4(attr(d, "sd_pooled"))))) },
          help = "G*Power's 'n1 ≠ n2' option asks for a single 'SD σ within each group': that is the <b>pooled SD</b>, which this method computes for you from the two SDs and group sizes reported in the study."),
      det("se", "Means with SE or 95% CI instead of SD",
          list(sel("d_kind", "The study reports", c("Standard errors (SE, SEM)" = "se", "95% confidence intervals of each mean" = "ci"), "se", "Cochrane Handbook: SD = SE × √n; SD = √n × (upper − lower)/(2 × t₀.₉₇₅,ₙ₋₁)."),
               num("d_m1", "Mean, group 1", 24.1, NULL, step = 0.1), num("d_n1", "n, group 1", 40, NULL, 2, step = 1),
               num("d_s1", "SE, group 1", 0.82, NULL, 0, step = 0.01, cond = "input.d_kind == 'se'"),
               num("d_l1", "Lower 95% limit, group 1", 22.4, NULL, step = 0.1, cond = "input.d_kind == 'ci'"),
               num("d_u1", "Upper 95% limit, group 1", 25.8, NULL, step = 0.1, cond = "input.d_kind == 'ci'"),
               num("d_m2", "Mean, group 2", 21.3, NULL, step = 0.1), num("d_n2", "n, group 2", 40, NULL, 2, step = 1),
               num("d_s2", "SE, group 2", 0.95, NULL, 0, step = 0.01, cond = "input.d_kind == 'se'"),
               num("d_l2", "Lower 95% limit, group 2", 19.4, NULL, step = 0.1, cond = "input.d_kind == 'ci'"),
               num("d_u2", "Upper 95% limit, group 2", 23.2, NULL, step = 0.1, cond = "input.d_kind == 'ci'")),
          function(v) {
            s1 <- if (v$d_kind == "se") sd_from(v$d_n1, se = v$d_s1) else sd_from(v$d_n1, lower = v$d_l1, upper = v$d_u1)
            s2 <- if (v$d_kind == "se") sd_from(v$d_n2, se = v$d_s2) else sd_from(v$d_n2, lower = v$d_l2, upper = v$d_u2)
            d <- es_d(m1 = v$d_m1, m2 = v$d_m2, sd1 = s1, sd2 = s2, n1 = v$d_n1, n2 = v$d_n2)
            list(value = d, show = show_es("d", d, sprintf("Recovered SDs %s and %s; pooled SD %s", r4(s1), r4(s2), r4(attr(d, "sd_pooled")))))
          }),
      det("t", "Independent-samples t and group sizes",
          list(num("d_t", "t", 2.45, "e.g. 't(58) = 2.45, p = .017'.", step = 0.01), num("d_n1", "n, group 1", 30, NULL, 2, step = 1), num("d_n2", "n, group 2", 30, NULL, 2, step = 1)),
          function(v) { d <- es_d(t = v$d_t, n1 = v$d_n1, n2 = v$d_n2); list(value = d, show = show_es("d", d, "d = t √(1/n₁ + 1/n₂)")) }),
      det("mwu", "Mann–Whitney z (or r) → d",
          list(num("d_z", "z of the Mann–Whitney / Wilcoxon test", 2.1, "Many studies report 'U = 312, z = 2.10, p = .036'.", step = 0.01),
               num("d_N", "Total N of that study", 80, NULL, 3, step = 1)),
          function(v) { r <- abs(v$d_z) / sqrt(v$d_N); d <- 2 * r / sqrt(1 - r^2); list(value = d, show = show_es("d", d, sprintf("r = z/√N = %s; d = 2r/√(1 − r²)", r4(r)))) })),
    guide = guide(
      called = "Independent-samples t test, Student's or Welch's t test, two-sample t test; Mann–Whitney U test or Wilcoxon rank-sum test (nonparametric).",
      look = c(paste("Group means and SDs:", ex("M = 24.1, SD = 5.2"), "or", ex("24.1 ± 5.2"), "(check whether ± is SD or SE)."),
               paste("The test:", ex("t(58) = 2.45, p = .017"), ", effect sizes", ex("d = 0.63"), "or", ex("g = 0.62"), "."),
               paste("Standard errors", ex("SE = 0.82"), "/", ex("SEM"), "or", ex("95% CI [22.4, 25.8]"), "— convert to SD (Determine ⇒)."),
               paste("Nonparametric results:", ex("U = 312, z = 2.10"), "→ r = z/√N.")),
      map = list(c("Effect size d", "Cohen's d (or Hedges' g) from a similar comparison, or computed from the means and SDs."),
                 c("Allocation ratio", "Your planned group sizes: 1 for equal groups."),
                 c("Planned test / Parent distribution", "Mann–Whitney for ordinal or skewed outcomes; parent min ARE when the distribution is unknown.")),
      missing = c("<b>Why does G*Power's 'n1 ≠ n2' option ask for only one SD?</b> Because the t test assumes one common SD in both populations. That common value is the <b>pooled SD</b>, which you get from the study's two SDs and group sizes (Determine ⇒ Means, SDs and group sizes).",
                  "Medians and IQRs only: SD ≈ IQR/1.35 for roughly normal data (Cochrane Handbook); means are better than medians.",
                  "Benchmarks: d = 0.2 small, 0.5 medium, 0.8 large (Cohen, 1988), extended with 0.01 very small, 1.2 very large and 2.0 huge (Sawilowsky, 2009)."))
  ),

  # 8 ---------------------------------------------------------------------------
  ttest_paired = list(
    id = "ttest_paired", menu = MN, nav = "Paired-samples t test / Wilcoxon signed-rank",
    title = "Two related measurements: paired-samples <i>t</i> test (and Wilcoxon signed-rank)",
    gpower = "G*Power: t tests › Means: Difference between two dependent means (matched pairs); Means: Wilcoxon signed-rank test (matched pairs)",
    aka = "Paired-samples t test, dependent t test, repeated-measures t test, pre-test/post-test comparison, matched pairs; nonparametric: Wilcoxon signed-rank test.",
    when = "Use when the same participants are measured twice (before and after) or pairs are matched, and you compare the two means.",
    inputs = list(
      TEST_CHOICE("Paired-samples t test", "Wilcoxon signed-rank test"), PARENT(),
      inp_tails(),
      num("dz", "Effect size, Cohen's dz", 0.5,
          "dz = mean of the differences ÷ SD of the differences (it is not the d of independent groups). Small 0.2, medium 0.5, large 0.8. From the paired t: dz = t/√n. Use <b>Determine ⇒</b> with change scores, pre/post means and SDs, or the paired t. <br><i>G*Power field: Effect size dz</i>", 0, NA, 0.05),
      inp_alpha(), inp_power()),
    es_id = "dz", es_type = "dz", es_step = 0.1, es_max = 2.5,
    calc = function(v) ss_ttest_paired(dz = v$dz, alpha = v$alpha, power = v$power, tails = tails_of(v), test = v$test, parent = v$parent),
    determine = list(
      det("diff", "Mean and SD of the differences — G*Power 'From differences'",
          list(num("d_md", "Mean of the differences (change score)", 2.1, "e.g. 'mean change = 2.1 (SD = 4.2)', 'mean difference', 'Δ'.", step = 0.1),
               num("d_sdd", "SD of the differences", 4.2, "SD of the individual change scores (not of each measurement).", 0, step = 0.1)),
          function(v) { d <- es_dz(mean_diff = v$d_md, sd_diff = v$d_sdd); list(value = d, show = show_es("dz", d, "dz = mean difference ÷ SD of the differences")) },
          help = "Use when the study reports the change scores (post − pre). If it only reports the paired t, use the paired-t method; SD of the differences = mean difference × √n ÷ t."),
      det("group", "Pre and post means, SDs and their correlation — G*Power 'From group parameters'",
          list(num("d_m1", "Mean, measurement 1 (pre)", 10, NULL, step = 0.1), num("d_m2", "Mean, measurement 2 (post)", 12, NULL, step = 0.1),
               num("d_sd1", "SD, measurement 1", 4, NULL, 0, step = 0.1), num("d_sd2", "SD, measurement 2", 4, NULL, 0, step = 0.1),
               num("d_r", "Correlation between the measurements, r", 0.5, "The pre–post correlation. Rarely reported: use test–retest reliability, a correlation table, the estimate from a paired t (method below), or 0.5 as a stated assumption. It cannot be ignored.", -0.99, 0.99, 0.05)),
          function(v) { d <- es_dz(m1 = v$d_m1, m2 = v$d_m2, sd1 = v$d_sd1, sd2 = v$d_sd2, r = v$d_r); list(value = d, show = show_es("dz", d, sprintf("SD of differences = √(SD₁² + SD₂² − 2r·SD₁·SD₂) = %s", r4(attr(d, "sd_diff"))))) }),
      det("t", "Paired t and number of pairs",
          list(num("d_t", "Paired t", 3.1, "e.g. 't(29) = 3.10'.", step = 0.01), num("d_n", "Number of pairs, n", 30, "df + 1.", 2, step = 1)),
          function(v) { d <- es_dz(t = v$d_t, n = v$d_n); list(value = d, show = show_es("dz", d, "dz = t/√n")) }),
      det("rfromt", "Estimate the pre–post correlation from a paired t",
          list(num("d_m1", "Mean pre", 10, NULL, step = 0.1), num("d_m2", "Mean post", 12, NULL, step = 0.1),
               num("d_sd1", "SD pre", 4, NULL, 0, step = 0.1), num("d_sd2", "SD post", 4, NULL, 0, step = 0.1),
               num("d_t", "Paired t", 3.1, NULL, step = 0.01), num("d_n", "Number of pairs", 30, NULL, 2, step = 1)),
          function(v) {
            sdd <- abs(v$d_m2 - v$d_m1) * sqrt(v$d_n) / abs(v$d_t)
            r <- (v$d_sd1^2 + v$d_sd2^2 - sdd^2) / (2 * v$d_sd1 * v$d_sd2)
            d <- es_dz(t = v$d_t, n = v$d_n)
            list(value = d, show = show_es("dz", d, sprintf("dz = t/√n. The implied pre–post correlation is <b>r = %s</b> (SD of differences %s) — useful for repeated-measures ANOVA.", r4(r), r4(sdd))))
          })),
    guide = guide(
      called = "Paired-samples t test, dependent-samples t test, pre-test/post-test comparison, matched pairs; Wilcoxon signed-rank test (nonparametric).",
      look = c(paste("Change scores:", ex("mean change = 2.1 (SD = 4.2)"), "or", ex("mean difference = 2.1, 95% CI [0.6, 3.6]"), "."),
               paste("The test:", ex("t(29) = 3.10, p = .004"), "→ dz = t/√n."),
               paste("Pre and post", ex("M (SD)"), "per measurement, plus, rarely, their correlation", ex("r = .62"), ".")),
      map = list(c("Effect size dz", "From change scores or the paired t. From pre/post means and SDs you also need the correlation r."),
                 c("Tail(s), α, power", "Two-tailed, .05, .80.")),
      missing = c("<b>'From differences' only asks for the mean and SD of the difference.</b> Yes, both can be computed from studies: the mean difference = post mean − pre mean, and the SD of the differences = mean difference × √n ÷ t when a paired t is reported.",
                  "<b>Why not separate means and SDs?</b> The paired test analyses the differences, whose SD depends on how strongly the two measurements correlate: SD<sub>diff</sub> = √(SD₁² + SD₂² − 2r·SD₁·SD₂). That is why 'From group parameters' needs the correlation.",
                  "<b>Can the 0.5 'Correlation between groups' be ignored?</b> No. With SDs of 1 and a 0.4 difference, r = 0 gives dz = 0.28, r = .5 gives 0.40 and r = .8 gives 0.63 — very different sample sizes. Use a reported or estimated r; if none exists, 0.5 is a common, moderate assumption that you should state in the manuscript."))
  ),

  # 9 ---------------------------------------------------------------------------
  ttest_one = list(
    id = "ttest_one", menu = MN, nav = "One-sample t test",
    title = "One sample against a known value: one-sample <i>t</i> test",
    gpower = "G*Power: t tests › Means: Difference from constant (one sample case)",
    aka = "One-sample t test, single-sample t test, 'compared with the national norm/standard'; nonparametric: one-sample Wilcoxon signed-rank test.",
    when = "Use to compare a sample mean with a fixed value (a norm, a standard, a cut-off).",
    inputs = list(
      TEST_CHOICE("One-sample t test", "One-sample Wilcoxon signed-rank test"), PARENT(),
      inp_tails(),
      num("d", "Effect size, Cohen's d", 0.5, "d = |μ − μ₀| ÷ σ: the distance between the expected mean and the test value in SD units. Small 0.2, medium 0.5, large 0.8. <br><i>G*Power field: Effect size d</i>", 0, NA, 0.05),
      inp_alpha(), inp_power()),
    es_id = "d", es_type = "d", es_step = 0.1, es_max = 2.5,
    calc = function(v) ss_ttest_one(d = v$d, alpha = v$alpha, power = v$power, tails = tails_of(v), test = v$test, parent = v$parent),
    determine = list(
      det("means", "Expected mean, test value and SD (G*Power)",
          list(num("d_m", "Expected mean, μ (H₁)", 15, NULL, step = 0.1), num("d_mu0", "Test value, μ₀ (H₀)", 10, "The norm or standard you compare with.", step = 0.1),
               num("d_sd", "SD, σ", 8, NULL, 0, step = 0.1)),
          function(v) { d <- es_dz(m1 = v$d_m, sd1 = v$d_sd, mu0 = v$d_mu0); list(value = d, show = show_es("d", d, "d = |μ − μ₀| ÷ σ")) }),
      det("t", "One-sample t and n",
          list(num("d_t", "t", 2.2, NULL, step = 0.01), num("d_n", "n", 40, NULL, 2, step = 1)),
          function(v) { d <- es_dz(t = v$d_t, n = v$d_n); list(value = d, show = show_es("d", d, "d = t/√n")) })),
    guide = guide(
      called = "One-sample t test; 'compared with the population norm', 'against the cut-off score'.",
      look = c(paste(ex("M = 15.2, SD = 8.1"), "of a similar sample and the reference value (norm, standard)."),
               paste(ex("t(39) = 2.20"), "→ d = t/√n.")),
      map = list(c("Effect size d", "(expected mean − test value) ÷ SD.")),
      missing = c("Benchmarks: d = 0.2 small, 0.5 medium, 0.8 large."))
  ),

  # 10 --------------------------------------------------------------------------
  anova1 = list(
    id = "anova1", menu = AN, nav = "One-way ANOVA",
    title = "One-way ANOVA (three or more independent groups)",
    gpower = "G*Power: F tests › ANOVA: Fixed effects, omnibus, one-way",
    aka = "One-way ANOVA, single-factor between-subjects ANOVA, 'F test comparing the k groups'; nonparametric: Kruskal–Wallis test (a common approximation divides this N by 0.864).",
    when = "Use to test whether the means of k independent groups differ, H₀: μ₁ = μ₂ = … = μₖ. G*Power assumes equal group sizes, so N is a multiple of k.",
    inputs = list(
      inp_eta2("Effect size, η² (eta-squared)"),
      inp_alpha(), inp_power(),
      num("groups", "Number of groups, k", 5, "Number of groups compared (levels of the factor). <br><i>G*Power field: Number of groups</i>", 2, step = 1)),
    es_id = "eta2", es_type = "eta2", es_step = 0.001, es_max = 0.6,
    calc = function(v) ss_anova_oneway(f = sqrt(ratio_of(v$eta2, "η²")), groups = v$groups, alpha = v$alpha, power = v$power),
    determine = list(det_means(), det_F(function(v) list(groups = v$d_df1 + 1)), det_var(), det_f()),
    guide = guide(
      called = "One-way ANOVA, analysis of variance comparing groups, between-subjects ANOVA; Kruskal–Wallis test (nonparametric).",
      look = c(paste(ex("F(2, 87) = 4.56, p = .013, η² = .095"), "— or", ex("ηp² = .10"), ",", ex("partial η² = .10"), ",", ex("ω² = .07"), "."),
               "A table of group means and SDs ('Table 2. Descriptive statistics by group').",
               "The ANOVA table: between-groups and within-groups (error) sums of squares."),
      map = list(c("Effect size η²", "η² as reported (in a one-way ANOVA η² = partial η²), or from F or the group means and SDs (Determine ⇒)."),
                 c("Number of groups", "Your planned number of groups.")),
      missing = c("Sample η² overestimates the population value; ω² or a slightly smaller η² is a safer choice.",
                  "Benchmarks: η² = .01 small, .06 medium, .14 large (Cohen, 1988)."))
  ),

  # 11 --------------------------------------------------------------------------
  anova_fact = list(
    id = "anova_fact", menu = AN, nav = "Factorial (two-way) ANOVA / ANCOVA",
    title = "Factorial ANOVA (main effects and interactions), ANCOVA and planned contrasts",
    gpower = "G*Power: F tests › ANOVA: Fixed effects, special, main effects and interactions (with covariates: ANCOVA: Fixed effects, main effects and interactions)",
    aka = "Two-way ANOVA, three-way ANOVA, 2 × 2 (or 2 × 3) factorial ANOVA, between-subjects factorial design, 'main effect of A', 'A × B interaction'; ANCOVA when covariates are adjusted for; planned contrasts.",
    when = "Use to power one effect of a factorial design (a main effect or an interaction), or an ANCOVA. Compute each effect of interest separately and keep the largest N (add each to the study plan).",
    inputs = list(
      inp_eta2("Effect size, partial η² (of the effect tested)"),
      inp_alpha(), inp_power(),
      num("df_num", "Numerator df of the effect", 1,
          "Degrees of freedom of the effect tested. Main effect of a factor with a levels: <b>a − 1</b>. Interaction A × B: <b>(a − 1)(b − 1)</b>; A × B × C: (a − 1)(b − 1)(c − 1). A planned contrast: 1. Example, 2 × 3 design: A has 1 df, B 2 df, A × B 2 df. The design helper in Determine ⇒ computes it. <br><i>G*Power field: Numerator df</i>", 1, step = 1),
      num("groups", "Number of groups (cells)", 4, "Total number of cells = a × b (× c). A 2 × 2 design has 4 groups, a 2 × 3 design 6. <br><i>G*Power field: Number of groups</i>", 1, step = 1),
      num("covariates", "Number of covariates (ANCOVA)", 0, "0 for ANOVA. For an ANCOVA, the number of continuous covariates adjusted for; each uses one error df. <br><i>G*Power (ANCOVA) field: Number of covariates</i>", 0, step = 1),
      txt("effect", "Effect being tested (for the manuscript text)", "", "Optional, e.g. 'the A × B interaction' or 'the main effect of teaching method'.", placeholder = "e.g. the A × B interaction")),
    es_id = "eta2", es_type = "eta2", es_step = 0.001, es_max = 0.6,
    calc = function(v) ss_anova_factorial(f = sqrt(ratio_of(v$eta2, "Partial η²")), df_num = v$df_num, groups = v$groups, covariates = v$covariates,
                                          alpha = v$alpha, power = v$power, effect = v$effect),
    determine = list(
      det_F(function(v) list(df_num = v$d_df1)), det_var(), det_f(),
      det("design", "Design helper: numerator df and number of groups from factor levels",
          list(num("d_a", "Levels of factor A", 2, NULL, 2, step = 1), num("d_b", "Levels of factor B (1 if none)", 3, NULL, 1, step = 1),
               num("d_c", "Levels of factor C (1 if none)", 1, NULL, 1, step = 1),
               sel("d_eff", "Effect to power",
                   stats::setNames(c("A", "B", "C", "AB", "AC", "BC", "ABC"),
                                   c("Main effect A", "Main effect B", "Main effect C", "Interaction A × B",
                                     "Interaction A × C", "Interaction B × C", "Interaction A × B × C")), "AB")),
          function(v) {
            lv <- c(A = v$d_a, B = v$d_b, C = v$d_c)
            fac <- strsplit(v$d_eff, "")[[1]]
            if (any(lv[fac] < 2)) stop("A factor in this effect has fewer than 2 levels.", call. = FALSE)
            dfn <- prod(lv[fac] - 1)
            g <- prod(lv)
            list(value = NULL, set = list(df_num = dfn, groups = g),
                 show = sprintf("<div class='ss-det-val'>Numerator df = <b>%d</b>, number of groups = <b>%d</b></div><div class='small'>df = product of (levels − 1) of the factors in the effect; groups = %s. The effect size is not changed.</div>",
                                dfn, g, paste(lv[lv > 1], collapse = " × ")))
          })),
    guide = guide(
      called = "<b>Factorial ANOVA</b>, two-way ANOVA, three-way ANOVA, 2 × 2 ANOVA, 'main effects and interaction'; <b>ANCOVA</b> when adjusting for covariates. G*Power's 'special, main effects and interactions' is this test.",
      look = c(paste("One F per effect:", ex("F(1, 96) = 6.20, p = .015, ηp² = .061"), "for A, B and A × B."),
               "SPSS 'Tests of Between-Subjects Effects': columns Type III Sum of Squares, df, Mean Square, F, Sig., Partial Eta Squared; the Error row gives the error variance.",
               "Cell means and SDs for each combination of the factors."),
      map = list(c("Effect size partial η²", "partial η² of the same effect in a similar design, or from its F (Determine ⇒)."),
                 c("Numerator df", "a − 1 for a main effect; (a − 1)(b − 1) for an interaction."),
                 c("Number of groups", "a × b (× c) cells."),
                 c("Variance explained / error variance (Determine)", "SS of the effect and SS error from the ANOVA table (their ratio is what matters).")),
      missing = c("Interactions are usually smaller than main effects; powering the interaction (often partial η² = .01–.04) is the cautious choice.",
                  "G*Power does not round N to a multiple of the number of groups here; the <b>Study plan</b> rounds the final N up to equal cell sizes."))
  ),

  # 12-14 -----------------------------------------------------------------------
  rm_within = NULL, rm_between = NULL, rm_inter = NULL
)

rm_spec <- function(effect, id, nav, title, gpower, aka, when, groups) {
  inputs <- list(
    sel("es_spec", "Effect size specification",
        stats::setNames(c("spss", "cohen", "gpower"),
                        c("As in SPSS: partial η² as articles report it",
                          "As in Cohen (1988): partial η², λ from N (G*Power's recommendation)",
                          "As in G*Power 3.0 (correlation entered separately)")), "spss",
        "<b>As in SPSS</b>: use for a partial η² reported in a repeated-measures ANOVA (SPSS, jamovi, JASP); it already contains the correlation among the measures, so ρ is not used (Lakens, 2013). <b>As in Cohen (1988)</b> (marked 'recommended' in G*Power): also takes the partial η² as reported, but λ = f²·N instead of f² × error df. For between effects, or with two measurements, N is about the same as As in SPSS (8 vs 9 in Lakens's example); for within and interaction effects with three or more measurements N is larger, because the error df grow with m − 1 and N does not. <b>As in G*Power 3.0</b> (G*Power's own default): the effect is defined from the means and the SD of the scores, f = SD of the means ÷ SD of the scores and η² = f²/(1 + f²), with the correlation entered separately. Entering an SPSS partial η² there understates N. <br><i>G*Power: Options › Effect size specification</i>"),
    inp_eta2("Effect size, partial η²"),
    inp_alpha(), inp_power(),
    num("groups", "Number of groups, k", groups, "Number of independent groups (between-subjects levels). 1 for a design where everyone receives every condition. <br><i>G*Power field: Number of groups</i>", if (effect == "within") 1 else 2, step = 1),
    num("measurements", "Number of measurements, m", 2, "Number of repeated measurements per participant (time points or conditions). <br><i>G*Power field: Number of measurements</i>", 2, step = 1),
    num("rho", "Correlation among repeated measures, ρ", 0.5, "Average correlation between the repeated measurements. Higher ρ means fewer participants for within and interaction effects but more for between effects. Rarely reported: use test–retest reliability, a correlation table, or the estimate from a paired t (Determine ⇒); 0.5 is a common moderate assumption. <br><i>G*Power field: Corr among rep measures</i>", -0.99, 0.99, 0.05, cond = "input.es_spec == 'gpower'"))
  if (effect != "between") inputs <- c(inputs, list(
    num("epsilon", "Nonsphericity correction, ε", 1, "1 = sphericity holds (G*Power default). With Greenhouse–Geisser ε from a similar study (e.g. ε = .78) the calculation becomes more conservative. The lowest allowed value is 1/(m − 1). <br><i>G*Power field: Nonsphericity correction ε</i>", 0, 1, 0.05)))
  mean_help <- switch(effect,
    within = "One line: the mean at each measurement (time point), separated by commas; plus the common SD of the scores.",
    between = "One line: the mean of each group (averaged over the measurements), separated by commas; plus the common SD.",
    interaction = "One line per group, one column per measurement: the cell means. Plus the common SD of the scores.")
  list(
    id = id, menu = AN, nav = nav, title = title, gpower = gpower, aka = aka, when = when,
    inputs = inputs, es_id = "eta2", es_type = "eta2", es_step = 0.001, es_max = 0.6,
    calc = function(v) ss_anova_rm(f = sqrt(ratio_of(v$eta2, "Partial η²")), groups = v$groups, measurements = v$measurements, rho = v$rho,
                                   epsilon = if (effect == "between") 1 else v$epsilon, effect = effect,
                                   es_spec = v$es_spec, alpha = v$alpha, power = v$power),
    determine = list(
      det_F(function(v) list(es_spec = function(cur) if (identical(cur, "cohen")) cur else "spss")), det_f(list(es_spec = "gpower")),
      det("means", "Means and SD (G*Power 3.0 definition)",
          list(area("d_means", "Means", switch(effect, within = "10, 12, 13", between = "10, 12", interaction = "10, 12, 13\n10, 10.5, 11"), mean_help, 3),
               num("d_sd", "Common SD of the scores", 5, "SD within each measurement (pooled).", 0, step = 0.1)),
          function(v) {
            m <- parse_table(v$d_means)
            f <- if (effect == "interaction") {
              if (nrow(m) < 2 || ncol(m) < 2) stop("Give at least 2 rows (groups) and 2 columns (measurements).", call. = FALSE)
              res <- m - outer(rowMeans(m), rep(1, ncol(m))) - outer(rep(1, nrow(m)), colMeans(m)) + mean(m)
              sqrt(mean(res^2)) / v$d_sd
            } else {
              x <- as.vector(m)
              sqrt(mean((x - mean(x))^2)) / v$d_sd
            }
            set <- switch(effect, within = list(measurements = length(m)), between = list(groups = length(m)),
                          interaction = list(groups = nrow(m), measurements = ncol(m)))
            list(value = eta_of(f), set = c(set, list(es_spec = "gpower")),
                 show = show_es("η²", eta_of(f), sprintf("Cohen's f = SD of the (interaction-residual) means ÷ SD of the scores = %s; η² = f²/(1 + f²); specification set to G*Power 3.0", r4(f))))
          }),
      det("spss", "Convert an SPSS partial η² to G*Power's f (Lakens, 2013)",
          list(num("d_eta2", "Partial η² reported by SPSS", 0.15, NULL, 0, 0.99, 0.01),
               num("d_N", "N of that study", 30, NULL, 2, step = 1), num("d_k", "Groups in that study", groups, NULL, 1, step = 1),
               num("d_m", "Measurements in that study", 3, NULL, 2, step = 1),
               num("d_rho", "Correlation among its repeated measures", 0.5, NULL, -0.99, 0.99, 0.05)),
          function(v) {
            f2s <- v$d_eta2 / (1 - v$d_eta2)
            f2 <- f2s * (v$d_N - v$d_k) / v$d_N * (v$d_m - 1) / v$d_m * (1 - v$d_rho)
            list(value = f2 / (1 + f2), set = list(es_spec = "gpower"),
                 show = show_es("η²", f2 / (1 + f2), sprintf("f²(G*Power) = f²(SPSS) × (N − k)/N × (m − 1)/m × (1 − ρ) (Erdfelder, in Lakens, 2013) = %s; η² = f²/(1 + f²); specification set to G*Power 3.0", r4(f2))))
          }),
      det("rho", "Estimate the correlation among measures from a paired t",
          list(num("d_m1", "Mean at time 1", 10, NULL, step = 0.1), num("d_m2", "Mean at time 2", 12, NULL, step = 0.1),
               num("d_sd1", "SD at time 1", 4, NULL, 0, step = 0.1), num("d_sd2", "SD at time 2", 4, NULL, 0, step = 0.1),
               num("d_t", "Paired t", 3.1, NULL, step = 0.01), num("d_n", "Number of pairs", 30, NULL, 2, step = 1)),
          function(v) {
            sdd <- abs(v$d_m2 - v$d_m1) * sqrt(v$d_n) / abs(v$d_t)
            r <- (v$d_sd1^2 + v$d_sd2^2 - sdd^2) / (2 * v$d_sd1 * v$d_sd2)
            if (r <= -1 || r >= 1) stop("These values imply an impossible correlation; check them.", call. = FALSE)
            list(value = NULL, set = list(rho = round(r, 3)),
                 show = sprintf("<div class='ss-det-val'>ρ = <b>%s</b></div><div class='small'>r = (SD₁² + SD₂² − SD²diff)/(2·SD₁·SD₂), SD of differences = %s. Only the correlation is sent (the G*Power 3.0 specification uses it); η² is unchanged.</div>", r4(r), r4(sdd)))
          })),
    guide = guide(
      called = aka,
      look = c(paste(ex("F(2, 58) = 5.30, p = .008, ηp² = .15"), "for the effect; with sphericity corrections",
                     ex("F(1.56, 45.2) = 5.30, ε = .78 (Greenhouse–Geisser)"), "."),
               "'Mauchly's test of sphericity' and the Greenhouse–Geisser or Huynh–Feldt ε.",
               "Means and SDs at each time point (by group); correlations between time points (rarely given)."),
      map = list(c("Effect size partial η²", "partial η² of the same effect, or from its F or the means and SD (Determine ⇒)."),
                 c("Number of groups", "Between-subjects groups (1 if none)."),
                 c("Number of measurements", "Time points or conditions per participant."),
                 c("Corr among rep measures", "Correlation between repeated measurements (0.5 if unknown; state it)."),
                 c("Nonsphericity correction ε", "1, or a Greenhouse–Geisser ε from a similar study.")),
      missing = c("<b>SPSS partial η² and G*Power's effect size are not the same for repeated measures.</b> SPSS's ηp² already includes the correlation among measures. Keep <b>As in SPSS</b> (the default here) or <b>As in Cohen (1988)</b>, or convert it with Determine ⇒ (Lakens, 2013). Plugging an SPSS ηp² into the G*Power 3.0 option with ρ = .5 overstates the effect and understates N.",
                  "As in G*Power, groups are of equal size, so N is a multiple of the number of groups.")))
}
specs$rm_within <- rm_spec("within", "rm_within", "Repeated-measures ANOVA (within-subjects)",
  "Repeated-measures ANOVA: within-subjects effect (time or condition)",
  "G*Power: F tests › ANOVA: Repeated measures, within factors",
  "One-way repeated-measures ANOVA, within-subjects ANOVA, 'effect of time' (pre, post, follow-up), the within-subjects effect of a mixed ANOVA; nonparametric: Friedman test.",
  "Use when the same participants are measured three or more times (or two, as an alternative to the paired t test), H₀: no change across measurements.", 1)
specs$rm_between <- rm_spec("between", "rm_between", "Mixed ANOVA: between-subjects effect",
  "Mixed ANOVA: between-subjects (group) effect, averaged over the measurements",
  "G*Power: F tests › ANOVA: Repeated measures, between factors",
  "Main effect of group in a mixed (split-plot) ANOVA, 'groups differed overall'.",
  "Use when groups are compared on the average of repeated measurements.", 2)
specs$rm_inter <- rm_spec("interaction", "rm_inter", "Mixed ANOVA: group × time interaction",
  "Mixed ANOVA: within-between (group × time) interaction",
  "G*Power: F tests › ANOVA: Repeated measures, within-between interaction",
  "Mixed ANOVA, split-plot ANOVA, two-way repeated-measures ANOVA with a between-subjects factor; the 'group × time interaction' that tests whether an intervention changed outcomes more than the control.",
  "The usual test of intervention studies with pre/post (and follow-up) measurements in two or more groups.", 2)

specs <- c(specs, list(
  # 15 --------------------------------------------------------------------------
  chisq = list(
    id = "chisq", menu = CT, nav = "Chi-square test (independence, goodness of fit)",
    title = "Chi-square tests: test of independence (contingency table) and goodness of fit",
    gpower = "G*Power: χ² tests › Goodness-of-fit tests: Contingency tables",
    aka = "Chi-square test of independence or association, Pearson's χ² test, cross-tabulation, 2 × 2 table, chi-square goodness-of-fit test; Fisher's exact test for small samples.",
    when = "Use to test whether two categorical variables are associated (r × c table) or whether observed category proportions differ from expected ones (goodness of fit).",
    inputs = list(
      num("w", "Effect size, Cohen's w", 0.3, "Small .10, medium .30, large .50 (Cohen, 1988). For a 2 × 2 table w = φ; otherwise w = Cramér's V × √(min(r, c) − 1). Use <b>Determine ⇒</b> with a cross-tab, χ² and N, Cramér's V or expected proportions. <br><i>G*Power field: Effect size w</i>", 0, NA, 0.05),
      inp_alpha(), inp_power(),
      num("df", "Degrees of freedom, df", 5, "Test of independence: <b>df = (rows − 1)(columns − 1)</b> — 2 × 2 → 1, 2 × 3 → 2, 3 × 3 → 4, 3 × 4 → 6. Goodness of fit with k categories: <b>df = k − 1</b>. <br><i>G*Power field: Df</i>", 1, step = 1)),
    es_id = "w", es_type = "w", es_step = 0.1, es_max = 1,
    calc = function(v) ss_chisq(w = v$w, df = v$df, alpha = v$alpha, power = v$power),
    determine = list(
      det("tab", "Cross-tabulation of counts or percentages (test of independence)",
          list(area("d_tab", "Table, one row per line", "30 20\n15 35", "Counts (or percentages) of a previous study's cross-tab: rows = categories of one variable, columns = the other.", 4)),
          function(v) {
            m <- parse_table(v$d_tab)
            if (nrow(m) < 2 || ncol(m) < 2) stop("Give at least a 2 × 2 table.", call. = FALSE)
            w <- es_w(table = m)
            list(value = w, set = list(df = attr(w, "df")),
                 show = show_es("w", w, sprintf("%d × %d table; df = %d (also sent). Expected cells under H₀ = row share × column share.", nrow(m), ncol(m), attr(w, "df"))))
          }),
      det("cells", "Proportions per cell under H₀ and H₁ (G*Power's cell table)",
          list(area("d_p0", "p(H₀): proportions under the null, one per cell", "0.25, 0.25, 0.25, 0.25", "Goodness of fit: the expected proportions (e.g. equal 1/k, or known population shares).", 2),
               area("d_p1", "p(H₁): proportions you expect, one per cell", "0.40, 0.20, 0.20, 0.20", "Your expected (alternative) proportions, e.g. from a previous survey. Both lists are rescaled to sum to 1.", 2)),
          function(v) {
            p0 <- parse_nums(v$d_p0)
            p1 <- parse_nums(v$d_p1)
            w <- es_w(p0 = p0, p1 = p1)
            list(value = w, set = list(df = attr(w, "df")),
                 show = show_es("w", w, sprintf("Number of cells = %d; w = √Σ(p₁ − p₀)²/p₀; df = cells − 1 = %d (also sent; for an r × c table use (r − 1)(c − 1) instead)", length(p0), attr(w, "df"))))
          },
          help = "<b>Number of cells</b> = number of categories (goodness of fit), or rows × columns for a contingency table. For a table, list all cells: p(H₀) of a cell = its row proportion × column proportion; p(H₁) = cell count ÷ N in the previous study. The cross-tab method above does this automatically."),
      det("chi", "χ² statistic and N",
          list(num("d_chi", "χ²", 8.4, "e.g. 'χ²(2, N = 150) = 8.40'.", 0, step = 0.1), num("d_n", "N of that study", 150, NULL, 1, step = 1)),
          function(v) { w <- es_w(chisq = v$d_chi, n = v$d_n); list(value = w, show = show_es("w", w, "w = √(χ²/N)")) }),
      det("V", "Cramér's V (or φ for a 2 × 2 table)",
          list(num("d_V", "Cramér's V (or φ)", 0.24, NULL, 0, 1, 0.01),
               num("d_k", "Smaller table dimension, min(rows, columns)", 2, "2 for any table with two rows or two columns.", 2, step = 1)),
          function(v) { w <- es_w(V = v$d_V, k = v$d_k); list(value = w, show = show_es("w", w, "w = V × √(min(r, c) − 1)")) })),
    guide = guide(
      called = "Chi-square test of independence or association, Pearson's χ², cross-tabulation, contingency table analysis, 2 × 2 table, chi-square goodness-of-fit test.",
      look = c(paste(ex("χ²(2, N = 150) = 8.42, p = .015"), "→ w = √(χ²/N)."),
               paste(ex("Cramér's V = .24"), "or", ex("φ = .21"), "."),
               "Cross-tabs with n (%) per cell.", "Odds ratios from 2 × 2 tables (use the logistic or case-control calculators)."),
      map = list(c("Effect size w", "From a similar cross-tab, χ² and N, Cramér's V or φ."),
                 c("Df", "(rows − 1)(columns − 1) of <i>your</i> table; k − 1 for goodness of fit.")),
      missing = c("Benchmarks: w = .10 small, .30 medium, .50 large (Cohen, 1988).",
                  "Expected cell counts below 5 call for Fisher's exact test; the χ²-based N is then approximate."))
  ),

  mcnemar = list(
    id = "mcnemar", menu = CT, nav = "McNemar test (paired yes/no outcome)",
    title = "Paired proportions: McNemar test",
    gpower = "G*Power: Exact › Proportions: Inequality, two dependent groups (McNemar)",
    aka = "McNemar test, McNemar's chi-square test, test of paired (dependent, correlated) proportions, matched-pairs analysis of a yes/no outcome, matched odds ratio of a 1:1 matched case-control study.",
    when = "Use when a yes/no outcome is measured twice in the same participants (before and after, or under two conditions) or once in each member of a matched pair.",
    inputs = list(
      inp_tails(),
      num("or", "Odds ratio of the discordant pairs, OR = π₁₂/π₂₁", 2,
          "Only the pairs whose two outcomes differ count. π₁₂ = share of pairs with a yes under the treatment (or after) and a no under the standard condition (or before); π₂₁ = the reverse. OR = π₁₂/π₂₁; 1 = no effect. In a matched case-control study: pairs with only the case exposed ÷ pairs with only the control exposed. Use <b>Determine ⇒</b> with a paired 2 × 2 table. <br><i>G*Power field: Odds ratio</i>", 0, NA, 0.1),
      num("p_disc", "Proportion of discordant pairs, π_D", 0.3,
          "Share of all pairs whose two outcomes differ: π₁₂ + π₂₁. More discordant pairs means fewer pairs are needed. <br><i>G*Power field: Prop discordant pairs</i>", 0, 1, 0.05),
      inp_alpha(), inp_power(),
      sel("balance", "Alpha balancing (two-tailed test)",
          stats::setNames(c("equal", "minor"), c("α/2 in each tail (G*Power default)", "α/2 in the minor tail, the rest in the major tail")), "equal",
          "The exact test cannot use α exactly. G*Power's default gives α/2 to each tail. The alternative (O'Brien's choice) gives α/2 to the tail away from the effect and the rest of α to the other tail: a little more power. <br><i>G*Power: Options › Alpha balancing</i>",
          cond = "input.tails == '2'")),
    es_id = "or",
    calc = function(v) ss_mcnemar(or = v$or, p_disc = v$p_disc, alpha = v$alpha, power = v$power, tails = tails_of(v), balance = v$balance),
    determine = list(
      det("tab", "Paired 2 × 2 table (counts or proportions)",
          list(area("d_tab", "Table: treatment (or after) in rows, standard (or before) in columns; yes first", "54 8\n32 6",
                    "Row 1: yes under the treatment, then yes/no under the standard condition. Row 2: no under the treatment. Counts or proportions of a previous study.", 2)),
          function(v) {
            m <- parse_table(v$d_tab)
            if (!identical(dim(m), c(2L, 2L)) || any(m < 0)) stop("Give a 2 × 2 table of non-negative counts or proportions.", call. = FALSE)
            if (m[1, 2] <= 0 || m[2, 1] <= 0) stop("Both kinds of discordant pairs (the off-diagonal cells) must be above 0.", call. = FALSE)
            pd <- (m[1, 2] + m[2, 1]) / sum(m)
            o <- m[1, 2] / m[2, 1]
            list(value = o, set = list(p_disc = signif(pd, 6)),
                 show = show_es("OR", o, sprintf("OR = π₁₂/π₂₁ = %s/%s; proportion of discordant pairs π_D = %s (also sent).", r4(m[1, 2]), r4(m[2, 1]), r4(pd))))
          }),
      det("props", "The two discordant proportions π₁₂ and π₂₁",
          list(num("d_p12", "π₁₂: yes under the treatment, no under the standard", 0.2, NULL, 0, 1, 0.01),
               num("d_p21", "π₂₁: no under the treatment, yes under the standard", 0.1, NULL, 0, 1, 0.01)),
          function(v) {
            need_pos(v$d_p12, v$d_p21)
            if (v$d_p12 <= 0 || v$d_p21 <= 0 || v$d_p12 + v$d_p21 >= 1) stop("Both proportions must be above 0 and sum to less than 1.", call. = FALSE)
            o <- v$d_p12 / v$d_p21
            list(value = o, set = list(p_disc = v$d_p12 + v$d_p21),
                 show = show_es("OR", o, sprintf("OR = π₁₂/π₂₁; π_D = π₁₂ + π₂₁ = %s (also sent).", r4(v$d_p12 + v$d_p21))))
          })),
    plots = c("Power curve" = "power", "Sample size by effect size" = "effect"),
    guide = guide(
      called = "McNemar test, McNemar's χ², test of dependent or correlated proportions, matched pairs with a binary outcome; matched (conditional) odds ratio in 1:1 matched case-control studies.",
      look = c(paste("A paired 2 × 2 table, or the numbers who changed:", ex("12 improved, 4 worsened, 84 unchanged"), "."),
               paste("Matched case-control studies: the pairs with only the case exposed and with only the control exposed, or the", ex("matched OR (95% CI)"), "."),
               "Before and after percentages alone are not enough: the test uses the discordant pairs."),
      map = list(c("Odds ratio OR", "Pairs that changed from no to yes (or treatment-yes, standard-no) ÷ pairs that changed the other way."),
                 c("Proportion of discordant pairs", "All pairs that changed ÷ all pairs."),
                 c("Tail(s), α, power", "Two-tailed, .05, .80.")),
      missing = c("<b>Only the before and after proportions are reported?</b> They fix the difference π₁₂ − π₂₁ = p(after) − p(before), but not π_D, which depends on how strongly the two measurements agree; π_D is at least |p(after) − p(before)|. Take π_D from similar studies, or compute N for a few plausible values and use the largest.",
                  "N is the number of <b>pairs</b>: participants measured twice, or matched pairs (twice as many participants)."))
  ),

  # 16 --------------------------------------------------------------------------
  prop = list(
    id = "prop", menu = SV, nav = "Proportion / prevalence (Cochran)",
    title = "Estimating a proportion or prevalence (Cochran's formula, finite population correction)",
    gpower = "Not in G*Power — Cochran (1977); Lwanga & Lemeshow (1991)",
    aka = "Survey sample size, descriptive cross-sectional study, prevalence study, 'margin of error ±5% at 95% confidence'.",
    when = "Use for descriptive surveys whose aim is to <b>estimate</b> a percentage (prevalence, proportion who agree) with a given precision, not to test a hypothesis.",
    inputs = list(
      num("p", "Expected proportion, p", 0.5, "Expected share with the characteristic, e.g. prevalence from an earlier survey. <b>0.5</b> gives the largest, safest sample when unknown.", 0, 1, 0.05),
      sel("rel", "Precision type", stats::setNames(c("abs", "rel"), c("Absolute (± percentage points)", "Relative (fraction of p)")), "abs",
          "Absolute: ±0.05 means the estimate lies within 5 percentage points. Relative: ±0.20 means within 20% of p (e.g. 2% ± 0.4%), recommended when p is below about 10% (Lwanga & Lemeshow, 1991)."),
      num("margin", "Margin of error, e (or relative precision, ε)", 0.05, "Half-width of the confidence interval. 0.05 (±5 points) is common; ±3 points for national surveys; 0.10–0.20 relative precision for rare conditions.", 0, 1, 0.01),
      inp_conf(), inp_pop()),
    calc = function(v) ss_proportion(p = v$p, margin = v$margin, conf = v$conf, population = opt(v$population), relative = v$rel == "rel"),
    plots = c("Sample size by margin of error" = "curve"),
    guide = guide(
      called = "Sample size for a prevalence or cross-sectional survey, 'computed using Cochran's formula', 'with a 5% margin of error and 95% confidence'.",
      look = c("Prevalence or proportion from a previous survey in a similar population, or national statistics.", "The study population size if it is small and known."),
      map = list(c("Expected proportion", "Prevalence from previous studies; 0.5 if unknown."),
                 c("Margin of error", "±0.05 typical; relative precision for rare conditions."),
                 c("Population size", "Only for a small, known population (finite population correction).")),
      extra = "<h5>When does the finite population correction apply?</h5><ul><li><b>Yes</b>: precision-based formulas for proportions and means (this page and <i>Mean (Cochran)</i>) when the population is small and known; it matters once the sample is more than about 5% of the population.</li><li><b>Already included</b>: Slovin's/Yamane's and Krejcie–Morgan's formulas contain the population size.</li><li><b>Not used</b>: hypothesis-test (power) calculations such as t tests, ANOVA, regression or χ² — power refers to the process that generates the data, not a finite list of people.</li></ul>")
  ),

  mean = list(
    id = "mean", menu = SV, nav = "Mean (Cochran)",
    title = "Estimating a mean (Cochran's formula, finite population correction)",
    gpower = "Not in G*Power — Cochran (1977)",
    aka = "Sample size to estimate an average (income, score, weight) with a given margin of error.",
    when = "Use for descriptive studies whose aim is to estimate a mean with a given precision.",
    inputs = list(
      num("sd", "Expected standard deviation, σ", 10, "From a previous study or a pilot. A rough estimate: SD ≈ range ÷ 4.", 0, NA, 0.5),
      num("margin", "Margin of error, e (in the outcome's units)", 2, "Half-width of the confidence interval, e.g. ±2 points.", 0, NA, 0.1),
      inp_conf(), inp_pop()),
    calc = function(v) ss_mean(sd = v$sd, margin = v$margin, conf = v$conf, population = opt(v$population)),
    plots = c("Sample size by margin of error" = "curve"),
    guide = guide(called = "'Sample size to estimate the mean … with a precision of ±e'.",
                  look = c(paste(ex("M = 52.3, SD = 10.4"), "of the same measure in a similar population.")),
                  map = list(c("Expected SD", "SD from previous studies or a pilot; range ÷ 4 as a rough guide."),
                             c("Margin of error", "The precision you need, in the outcome's units.")))
  ),

  slovin = list(
    id = "slovin", menu = SV, nav = "Slovin's / Yamane's formula",
    title = "Slovin's (Yamane's) formula",
    gpower = "Not in G*Power — Yamane (1967)",
    aka = "Slovin's formula, Yamane's formula, n = N/(1 + Ne²).",
    when = "Widely used in theses for surveys of a known, finite population. It equals Cochran's formula for a proportion with p = .5, about 95% confidence and a finite population correction — so it only suits <b>estimating a proportion</b>, not testing hypotheses (Tejada & Punzalan, 2012).",
    inputs = list(num("population", "Population size, N", 1000, "Size of the whole study population (e.g. all enrolled students).", 1, step = 1),
                  num("margin", "Margin of error, e", 0.05, "0.05 is common; 0.10 for small populations or pilot work.", 0, 0.5, 0.01)),
    calc = function(v) ss_slovin(population = v$population, margin = v$margin),
    plots = c("Sample size by population size" = "curve"),
    guide = guide(called = "'The sample size was computed using Slovin's formula'.",
                  look = c("The size of your sampling frame (registry, enrolment list)."),
                  map = list(c("Population size", "Number of people in the sampling frame."), c("Margin of error", "0.05 typical.")),
                  missing = c("Prefer Cochran's formula with the finite population correction: it states p, the confidence level and the margin explicitly (Tejada & Punzalan, 2012).",
                              "For hypothesis tests (comparisons, correlations, regressions), use the power-analysis calculators instead."))
  ),

  krejcie = list(
    id = "krejcie", menu = SV, nav = "Krejcie & Morgan (1970)",
    title = "Krejcie and Morgan's (1970) formula and table",
    gpower = "Not in G*Power — Krejcie & Morgan (1970)",
    aka = "'Krejcie and Morgan table', 'the sample size was determined from the table of Krejcie and Morgan (1970)'.",
    when = "The formula behind the familiar table for a finite population (P = .5, d = .05, χ² = 3.841).",
    inputs = list(num("population", "Population size, N", 1000, NULL, 1, step = 1),
                  num("margin", "Degree of accuracy, d", 0.05, "Margin of error as a proportion; .05 in the original table.", 0, 0.5, 0.05),
                  num("p", "Population proportion, P", 0.5, ".5 (the original table's value) maximises the sample size.", 0, 1, 0.01),
                  inp_conf()),
    calc = function(v) ss_krejcie_morgan(population = v$population, margin = v$margin, p = v$p, conf = v$conf),
    plots = c("Sample size by population size" = "curve"),
    guide = guide(called = "Krejcie and Morgan table/formula.",
                  look = c("Population size of the sampling frame."),
                  map = list(c("Population size", "Number of people in the sampling frame."), c("d, P, confidence", "Keep .05, .5 and .95 to reproduce the table.")))
  ),

  # 20 --------------------------------------------------------------------------
  diag = list(
    id = "diag", menu = EP, nav = "Diagnostic accuracy (sensitivity, specificity, AUC)",
    title = "Diagnostic accuracy: sensitivity and specificity or AUC",
    gpower = "Not in G*Power — Buderer (1996); Hajian-Tilaki (2014)",
    aka = "Diagnostic accuracy study, validation of a screening test, sensitivity and specificity estimation, ROC analysis (STARD).",
    when = "Use to estimate a test's sensitivity and specificity, or the area under its ROC curve (AUC), with a chosen confidence-interval width, or to show that its AUC exceeds a null value. For <b>rare diseases</b>, a prevalence-based (prospective) sample becomes huge: recruit cases and non-cases separately (case-control design).",
    inputs = list(
      sel("measure", "What to calculate",
          stats::setNames(c("sesp", "auc", "auc_test"),
                          c("Estimate sensitivity and specificity (Buderer, 1996)", "Estimate the area under the ROC curve, AUC (Hajian-Tilaki, 2014)",
                            "Test the AUC against a null value, AUC₀ (Hajian-Tilaki, 2014)")), "sesp",
          "<b>Sensitivity and specificity</b>: for a test with a positive/negative result. <b>AUC</b>: for a test with a continuous or ordinal result (a score, a biomarker level), summarised by the area under its ROC curve; the variance comes from the binormal model (Hajian-Tilaki, 2014). <b>Estimate</b> sizes the study for a confidence interval of a chosen width; <b>Test</b> sizes it to show, with the chosen power, that the AUC differs from AUC₀."),
      sel("design", "Recruitment design", c("Prospective (uses prevalence)" = "prospective", "Case-control (separate recruitment)" = "case-control"), "prospective",
          "<b>Prospective</b>: everyone eligible is tested, so the number of diseased depends on the prevalence (Buderer, 1996). <b>Case-control</b>: known cases and non-cases are recruited separately — needed for rare diseases (Hajian-Tilaki, 2014)."),
      num("sens", "Expected sensitivity, Se", 0.90, "Proportion of diseased people the test detects, from previous validation studies (e.g. 'sensitivity 90% (95% CI 84–94%)').", 0.01, 0.999, 0.01, cond = "input.measure == 'sesp'"),
      num("spec", "Expected specificity, Sp", 0.85, "Proportion of non-diseased people the test correctly rules out.", 0.01, 0.999, 0.01, cond = "input.measure == 'sesp'"),
      num("auc", "Expected AUC", 0.80, "Area under the ROC curve expected for the test, from earlier studies (e.g. 'AUC 0.80, 95% CI 0.74–0.86'). 0.5 is chance; 1 is perfect discrimination. The case-control design recruits equal numbers of diseased and non-diseased participants.", 0.01, 0.99, 0.01, cond = "input.measure != 'sesp'"),
      num("auc0", "Null value, AUC₀", 0.70, "The AUC the test has to beat: that of the test in current use, or the lowest accuracy that would be useful. AUC₀ = 0.5 only shows that the test discriminates better than chance, which is rarely enough.", 0.01, 0.99, 0.01, cond = "input.measure == 'auc_test'"),
      num("prev", "Prevalence of the disease, P", 0.20, "Proportion with the disease in the population that will be tested (from epidemiological data).", 0, 1, 0.01, cond = "input.design == 'prospective'"),
      num("prec", "Precision, W (half-width of the 95% CI)", 0.05, "±0.05 is a common precision; ±0.10 may do for pilot or feasibility studies. Smaller W needs more participants.", 0, 0.25, 0.01, cond = "input.measure != 'auc_test'"),
      inp_conf("input.measure != 'auc_test'"),
      inp_alpha("input.measure == 'auc_test'"), inp_power("input.measure == 'auc_test'")),
    calc = function(v) ss_diagnostic(sens = v$sens, spec = v$spec, prevalence = v$prev, precision = v$prec, conf = v$conf, design = v$design,
                                      auc = if (v$measure != "sesp") v$auc, auc0 = if (v$measure == "auc_test") v$auc0,
                                      alpha = v$alpha, power = v$power),
    plots = stats::setNames(c("curve", "power", "dist", "heatmap"),
                            c("Sample size by prevalence", "Power curve (AUC test)", "Distributions (AUC test)",
                              "Se × Sp heatmap (Se and Sp only)")),
    extra = function(r, v) {
      if (v$measure != "sesp") return(NULL)
      sens_txt <- if (v$sens < 0.75) "relatively low: a notable share of true cases may be missed (false negatives); consider whether this is clinically acceptable." else
        if (v$sens <= 0.85) "within the typical acceptable range (75–85%) for many screening tests." else
          "high, which minimises missed cases; check that the paired specificity remains acceptable."
      spec_txt <- if (v$spec < 0.80) "on the lower side: more false positives are expected, leading to unnecessary follow-up." else
        if (v$spec <= 0.95) "within the desirable range (80–95%) for most diagnostic contexts." else
          "very high, so false positives are rare; check that sensitivity is not compromised."
      div(class = "ss-note mt-2", tags$b("Interpretation. "), sprintf("Sensitivity %s%% is %s Specificity %s%% is %s",
                                                                    round(100 * v$sens, 1), sens_txt, round(100 * v$spec, 1), spec_txt))
    },
    guide = guide(called = "Diagnostic accuracy study, validation of a screening/diagnostic test against a reference standard (STARD).",
                  look = c(paste(ex("sensitivity 90% (95% CI 84–94)"), ",", ex("specificity 85%"), "from earlier validation studies or meta-analyses."),
                           "2 × 2 tables of test result by disease status: Se = TP/(TP + FN), Sp = TN/(TN + FP).",
                           "Prevalence in the target population from surveys or registries.",
                           paste("For a continuous or ordinal test,", ex("AUC 0.80 (95% CI 0.74–0.86)"), "from ROC analyses of the same test.")),
                  map = list(c("Expected Se, Sp", "From similar validation studies."), c("Expected AUC", "From ROC analyses of the same test in a similar population."),
                             c("Null value AUC₀", "AUC of the test in current use, or the lowest AUC that would change practice (AUC test only)."), c("Prevalence", "Target population (prospective design only)."),
                             c("Precision W", "±0.05 common; ±0.10 for pilots.")),
                  missing = c("For rare diseases, use the case-control design here, or see <b>Rare diseases & events</b>."))
  ),

  casecontrol = list(
    id = "casecontrol", menu = EP, nav = "Case-control study (odds ratio)",
    title = "Unmatched case-control study",
    gpower = "Not in G*Power — Fleiss et al. (2003); Kelsey et al. (1996) (as in OpenEpi)",
    aka = "Case-control study, unmatched case-control design; the standard design for rare diseases.",
    when = "Use to compare the proportion exposed among cases and controls and detect an odds ratio.",
    inputs = list(
      num("or", "Odds ratio to detect, OR", 2, "Smallest OR worth detecting, from previous studies (AOR, OR).", 0, NA, 0.05),
      num("p0", "Proportion of controls exposed, p₀", 0.30, "Exposure prevalence in the source population (controls) from surveys or previous studies.", 0, 1, 0.1),
      num("ratio", "Controls per case, r", 1, "1:1 is common; up to 4 controls per case improves power when cases are scarce.", 0, 10, 1),
      num("alpha", "Significance level, α (two-sided)", 0.05, TIP$alpha, 0, 0.5, 0.05), inp_power(),
      sel("method", "Formula", c("Fleiss, continuity corrected" = "fleiss_cc", "Fleiss" = "fleiss", "Kelsey" = "kelsey"), "fleiss_cc",
          "The three formulas reported by OpenEpi. Fleiss with continuity correction gives the largest, most conservative N.")),
    es_id = "or", es_type = "or", es_step = 0.1, es_max = 8.5,
    calc = function(v) ss_case_control(or = v$or, p0 = v$p0, ratio = v$ratio, alpha = v$alpha, power = v$power, method = v$method),
    determine = list(
      det("props", "Proportions exposed among cases and controls",
          list(num("d_p1", "Proportion of cases exposed", 0.46, NULL, 0.001, 0.999, 0.01), num("d_p0", "Proportion of controls exposed", 0.30, "Also sent as p₀.", 0.001, 0.999, 0.01)),
          function(v) { o <- es_or(p0 = v$d_p0, p1 = v$d_p1); list(value = o, set = list(p0 = v$d_p0), show = show_es("OR", o, "OR = [p₁/(1 − p₁)] ÷ [p₀/(1 − p₀)]")) })),
    plots = c("Power curve" = "power", "Sample size by effect size" = "effect"),
    guide = guide(called = "Case-control study.", look = c(paste("Exposure among cases and controls, n (%), and the", ex("OR (95% CI)"), ".")),
                  map = list(c("OR", "Smallest important odds ratio."), c("p₀", "Exposure among controls (population)."), c("Controls per case", "Your design.")),
                  missing = c("Benchmarks: OR 1.68 small, 3.47 medium, 6.71 large (Chen et al., 2010)."))
  ),

  cohort = list(
    id = "cohort", menu = EP, nav = "Cohort study / two proportions (risk ratio)",
    title = "Cohort study or trial comparing two proportions",
    gpower = "Not in G*Power — Fleiss et al. (2003)",
    aka = "Prospective cohort study, randomized trial with a binary outcome, comparison of two proportions (risks, rates of success).",
    when = "Use to compare the risk of a yes/no outcome between exposed and unexposed (or treated and control) groups.",
    inputs = list(
      num("p0", "Risk in the unexposed (control) group, p₀", 0.10, "Outcome proportion in the reference group.", 0, 1, 0.1),
      num("rr", "Risk ratio to detect, RR", 2, "Risk in the exposed ÷ risk in the unexposed. RR × p₀ must stay below 1.", 0, NA, 0.1),
      num("ratio", "Unexposed per exposed, r", 1, "1 for equal groups.", 0, 10, 0.5),
      num("alpha", "Significance level, α (two-sided)", 0.05, TIP$alpha, 0, 0.5, 0.05), inp_power(),
      sel("method", "Formula", c("Fleiss, continuity corrected" = "fleiss_cc", "Fleiss" = "fleiss", "Kelsey" = "kelsey"), "fleiss_cc", NULL)),
    es_id = "rr",
    calc = function(v) ss_cohort(rr = v$rr, p0 = v$p0, ratio = v$ratio, alpha = v$alpha, power = v$power, method = v$method),
    determine = list(
      det("risks", "Two risks (exposed and unexposed)",
          list(num("d_p1", "Risk in the exposed group", 0.20, NULL, 0.001, 0.999, 0.01), num("d_p0", "Risk in the unexposed group", 0.10, "Also sent as p₀.", 0.001, 0.999, 0.01)),
          function(v) list(value = v$d_p1 / v$d_p0, set = list(p0 = v$d_p0), show = show_es("RR", v$d_p1 / v$d_p0, "RR = p₁/p₀")))),
    plots = c("Power curve" = "power", "Sample size by effect size" = "effect"),
    guide = guide(called = "Cohort study, randomized trial with a binary outcome.", look = c(paste("Incidence or risk by group and", ex("RR (95% CI)"), ".")),
                  map = list(c("p₀", "Risk in the unexposed/control group."), c("RR", "Smallest important risk ratio.")))
  ),

  rare = list(
    id = "rare", menu = EP, nav = "Rare diseases & events",
    title = "Rare diseases and events: detecting at least one case (rule of three)",
    gpower = "Not in G*Power — Hanley & Lippman-Hand (1983); Cannon & Roe (1982)",
    aka = "'Rule of three', 'zero events', surveillance for freedom from disease, detection of rare adverse events.",
    when = "Use to plan how many people to examine to observe at least one case of a rare condition, or to be able to state an upper limit when no case is found. For other rare-disease designs, see the notes below.",
    inputs = list(
      num("p", "Expected prevalence or event rate, p", 0.001, "e.g. 0.001 = 1 in 1,000.", 0, 0.5, 0.001),
      num("conf", "Probability of detecting at least one case", 0.95, "Usually 0.95.", 0.5, 0.999, 0.01),
      inp_pop()),
    calc = function(v) ss_rare_event(p = v$p, conf = v$conf, population = opt(v$population)),
    plots = c("Sample size by prevalence" = "curve"),
    guide = guide(called = "Rule of three, zero-numerator problem, surveillance sample size.",
                  look = c("Incidence or prevalence from registries, surveillance reports or case series."),
                  map = list(c("Expected prevalence", "Rate of the condition in your population."), c("Population size", "Only for a small, known population.")),
                  missing = c("<b>Rule of three</b>: if no event occurs among n people, the upper 95% confidence limit of the rate is about 3/n.",
                              "<b>Estimating the prevalence of a rare disease</b>: use <i>Proportion / prevalence</i> with relative precision (e.g. ±20% of p).",
                              "<b>Risk factors of a rare disease</b>: use the <i>Case-control study</i> calculator.",
                              "<b>Diagnostic accuracy for a rare disease</b>: use the case-control design of <i>Diagnostic accuracy</i>."))
  )
))

# Home and guide pages -----------------------------------------------------------
find_rows <- list(
  c("'r = .32', 'correlation between…', Spearman's rho", "corr"),
  c("'R² = .25', 'multiple regression', 'F(4, 195)'", "linreg"),
  c("'ΔR²', 'hierarchical regression', 'moderation', one predictor's t", "linreg_inc"),
  c("'OR', 'AOR', 'Exp(B)', binary outcome", "logistic"),
  c("'IRR', counts, rates per person-year", "poisson"),
  c("two groups, 't(58) = 2.45', 'd = 0.6', Mann–Whitney", "ttest_ind"),
  c("pre-test/post-test, 'paired t', Wilcoxon signed-rank", "ttest_paired"),
  c("three or more groups, 'F(2, 87)', 'η²'", "anova1"),
  c("2 × 2 design, 'interaction', ANCOVA", "anova_fact"),
  c("repeated measurements, 'time effect'", "rm_within"),
  c("intervention vs control measured over time, 'group × time'", "rm_inter"),
  c("cross-tabulation, 'χ²(2) = 8.4', Cramér's V", "chisq"),
  c("yes/no outcome before and after, 'McNemar', matched pairs", "mcnemar"),
  c("survey, prevalence, 'margin of error ±5%'", "prop"),
  c("'Slovin's formula', known population", "slovin"),
  c("sensitivity and specificity, ROC curve, 'AUC'", "diag"),
  c("case-control, rare disease, odds ratio", "casecontrol"),
  c("rare event, 'zero cases', surveillance", "rare"))
go <- function(id, label) tags$a(href = "#", class = "ss-go", onclick = sprintf("ssGo('%s'); return false;", id), label)

home_page <- tagList(
  div(class = "ss-head",
      h2("Sample size calculations, the way journals report them"),
      p(class = "ss-when", "Every calculator reproduces G*Power 3.1 (or the standard published formula), keeps all of G*Power's input and output parameters, and explains in plain language where to find each value in a published study. Defaults: two-tailed tests, α = .05, power = .80; everything else follows G*Power.")),
  layout_columns(col_widths = breakpoints(sm = 12, lg = c(7, 5)),
    card(card_header("Find your calculator"),
         card_body(tags$table(class = "table table-sm ss-map",
                              tags$thead(tags$tr(tags$th("If the article (or your plan) says…"), tags$th("Open"))),
                              tags$tbody(lapply(find_rows, function(r) tags$tr(tags$td(HTML(r[1])), tags$td(go(r[2], HTML(specs[[r[2]]]$nav))))))))),
    card(card_header("How to use"),
         card_body(tags$ol(
           tags$li("Open the calculator for your planned analysis (menus above). Hover over any ", span(class = "ss-info", "i"), " for help."),
           tags$li("Enter the effect size from previous studies. Click ", tags$b("Determine ⇒"), " to compute it from means and SDs, t, F, χ², R², tables and more."),
           tags$li("Read the required sample size, plots and formulas. Copy the manuscript text, or press ", tags$b("Add to study plan"), "."),
           tags$li("With several analyses, add each one: the ", go("plan", "Study plan"), " keeps the largest N and applies the design effect, attrition and stratified allocation."),
           tags$li("See the ", go("guide", "Guide"), " for effect size benchmarks, symbols and conversions.")),
           p(class = "small text-muted", "Independent software: not affiliated with or endorsed by the authors of G*Power."))))
)

bench_tab <- data.frame(
  index = c("d, dz, g", "r, ρ", "r (alternative)", "f", "η², ηp²", "f²", "R²", "w, φ", "OR", "h"),
  vs = c("0.01", "—", ".05", "0.005", "—", "—", "—", "—", "—", "—"),
  s = c("0.20", ".10", ".10", "0.10", ".01", "0.02", ".02", "0.10", "1.68", "0.20"),
  m = c("0.50", ".30", ".20", "0.25", ".06", "0.15", ".13", "0.30", "3.47", "0.50"),
  l = c("0.80", ".50", ".30", "0.40", ".14", "0.35", ".26", "0.50", "6.71", "0.80"),
  vl = c("1.20", "—", ".40", "0.60", ".265", "—", "—", "—", "—", "—"),
  h = c("2.00", "—", "—", "1.00", ".50", "—", "—", "—", "—", "—"),
  src = c("Cohen (1988); Sawilowsky (2009)", "Cohen (1988)", "Funder & Ozer (2019)", "Cohen (1988); Sawilowsky's d as f = d/2", "Cohen (1988); Sawilowsky converted",
          "Cohen (1988)", "Cohen (1988)", "Cohen (1988)", "Chen et al. (2010)", "Cohen (1988)"))

glossary <- list(
  c("N, n", "Total sample size; size of a group"), c("M, x̄, μ", "Mean (sample, population)"), c("SD, s, σ", "Standard deviation"),
  c("SE, SEM", "Standard error of the mean = SD/√n"), c("CI", "Confidence interval, e.g. 95% CI [1.2, 3.4]"),
  c("df", "Degrees of freedom, the numbers in t(df), F(df₁, df₂), χ²(df)"), c("t, F, χ²", "Test statistics"),
  c("p", "p value (the probability, not the effect size)"), c("α", "Significance level"), c("β, 1 − β", "Type II error rate; power"),
  c("r, ρ (rho), rₛ, τ (tau)", "Correlations: Pearson, population/Spearman, Spearman, Kendall"),
  c("R², adj. R², ΔR²", "Variance explained by a regression model; adjusted; change between steps"),
  c("β (in regression tables)", "Standardized regression coefficient (not the type II error)"), c("B, b", "Unstandardized regression coefficient"),
  c("η², ηp², ω²", "Eta-squared, partial eta-squared, omega-squared (ANOVA effect sizes)"),
  c("d, g, dz", "Cohen's d, Hedges' g, d for paired data"), c("f, f²", "Cohen's f (ANOVA), f² (regression)"), c("w, φ, V", "Chi-square effect sizes: Cohen's w, phi, Cramér's V"),
  c("OR, AOR, Exp(B)", "Odds ratio, adjusted OR, exponentiated logistic coefficient"), c("RR, IRR, PR", "Risk ratio, incidence rate ratio, prevalence ratio"),
  c("Se, Sp", "Sensitivity, specificity"), c("ICC", "Intraclass/intracluster correlation"), c("ε", "Sphericity correction (Greenhouse–Geisser, Huynh–Feldt)"))

fx <- function(tex) paste0("\\(\\displaystyle ", tex, "\\)")
fx_table <- function(rows) tags$table(class = "table table-sm ss-map ss-fx",
  tags$thead(tags$tr(tags$th("You have"), tags$th("Formula"))),
  tags$tbody(lapply(rows, function(r) if (length(r) == 1) tags$tr(class = "ss-fx-group", tags$td(colspan = 2, r)) else
    tags$tr(tags$td(r[1]), tags$td(HTML(fx(r[2])))))))
sym_table <- function(rows) tagList(
  h6(class = "ss-ftitle", "Symbols"),
  tags$table(class = "table table-sm ss-sym", tags$tbody(lapply(rows, function(r)
    tags$tr(tags$td(class = "ss-sym-s", HTML(paste0("\\(", r[1], "\\)"))), tags$td(r[2]))))))

# Ordered like the menus: correlation, regression, means, ANOVA, chi-square,
# odds ratios, then the SD helpers used by several of them.
conversions <- list(
  "Correlation",
  c("r from a t statistic (correlation or simple regression)", "r = \\frac{t}{\\sqrt{t^{2} + df}}"),
  c("r from the coefficient of determination", "r = \\sqrt{r^{2}}"),
  c("Pearson r from Spearman's ρₛ", "r = 2\\sin\\left(\\frac{\\pi\\rho_s}{6}\\right)"),
  c("Pearson r from Kendall's τ", "r = \\sin\\left(\\frac{\\pi\\tau}{2}\\right)"),
  c("r from a Mann–Whitney or Wilcoxon z", "r = \\frac{z}{\\sqrt{N}}"),
  "Regression",
  c("f² from R² (or adjusted R²)", "f^{2} = \\frac{R^{2}}{1 - R^{2}}"),
  c("f² from the model F test", "f^{2} = \\frac{F\\,df_1}{df_2}"),
  c("f² from an R² change", "f^{2} = \\frac{\\Delta R^{2}}{1 - R^{2}_{full}}"),
  c("f² from the t of one coefficient", "f^{2} = \\frac{t^{2}}{df}"),
  "Means",
  c("d from two means and SDs (equal n)", "d = \\frac{|M_1 - M_2|}{\\sqrt{(SD_1^{2} + SD_2^{2})/2}}"),
  c("Pooled SD (unequal n)", "SD_{pooled} = \\sqrt{\\frac{(n_1 - 1)SD_1^{2} + (n_2 - 1)SD_2^{2}}{n_1 + n_2 - 2}}"),
  c("d from an independent-samples t", "d = t\\sqrt{\\frac{1}{n_1} + \\frac{1}{n_2}}"),
  c("d from r", "d = \\frac{2r}{\\sqrt{1 - r^{2}}}"),
  c("dz from a paired t", "d_z = \\frac{t}{\\sqrt{n}}"),
  c("dz from pre/post means, SDs and their correlation", "d_z = \\frac{|M_1 - M_2|}{\\sqrt{SD_1^{2} + SD_2^{2} - 2r\\,SD_1 SD_2}}"),
  "ANOVA",
  c("f from η² or partial η²", "f = \\sqrt{\\frac{\\eta^{2}}{1 - \\eta^{2}}}"),
  c("Partial η² from F", "\\eta_p^{2} = \\frac{F\\,df_1}{F\\,df_1 + df_2}"),
  c("SPSS partial η² to G*Power's f (repeated measures)", "f^{2}_{G*Power} = \\frac{\\eta_p^{2}}{1 - \\eta_p^{2}}\\cdot\\frac{N - k}{N}\\cdot\\frac{m - 1}{m}\\cdot(1 - \\rho)"),
  "Chi-square",
  c("w from χ² and N", "w = \\sqrt{\\frac{\\chi^{2}}{N}}"),
  c("w from Cramér's V (φ for a 2 × 2 table)", "w = V\\sqrt{\\min(r_t, c_t) - 1}"),
  c("w from cell proportions", "w = \\sqrt{\\sum_i \\frac{(p_{1i} - p_{0i})^{2}}{p_{0i}}}"),
  "Odds ratios",
  c("OR from two proportions", "OR = \\frac{p_1/(1 - p_1)}{p_0/(1 - p_0)}"),
  c("OR from a risk ratio", "OR = \\frac{RR\\,(1 - p_0)}{1 - RR\\,p_0}"),
  c("OR from a logistic coefficient", "OR = e^{B}"),
  "Standard deviations",
  c("SD from a standard error", "SD = SE\\sqrt{n}"),
  c("SD from a 95% CI of a mean", "SD = \\frac{\\sqrt{n}\\,(U - L)}{2\\,t_{0.975,\\,n-1}}"),
  c("SD from an interquartile range (roughly normal data)", "SD \\approx \\frac{IQR}{1.35}"))

conv_symbols <- list(
  c("r", "Pearson correlation"), c("r_t, c_t", "number of rows and columns of the table"),
  c("t", "t statistic"), c("df, df_1, df_2", "degrees of freedom (numerator df₁, denominator df₂)"),
  c("\\rho_s", "Spearman's rank correlation"), c("\\tau", "Kendall's tau"),
  c("z", "z statistic of a rank test"), c("N", "total sample size"), c("n, n_1, n_2", "sample size (of each group, or number of pairs)"),
  c("R^{2}, \\Delta R^{2}, R^{2}_{full}", "variance explained; its change between steps; R² of the full model"),
  c("F", "F statistic"), c("f, f^{2}", "Cohen's f and f²"), c("d, d_z", "Cohen's d and dz"),
  c("M_1, M_2", "means of the two groups or measurements"), c("SD_1, SD_2, SD_{pooled}", "standard deviations; pooled SD"),
  c("\\eta^{2}, \\eta_p^{2}", "eta-squared and partial eta-squared"),
  c("k", "number of groups"), c("m", "number of repeated measurements"), c("\\rho", "correlation among the repeated measurements"),
  c("\\chi^{2}", "chi-square statistic"), c("w", "Cohen's w"), c("V", "Cramér's V"),
  c("p_{0i}, p_{1i}", "proportion of cell i under H₀ and under H₁"),
  c("p_0, p_1", "outcome proportions in the reference and comparison groups"),
  c("OR, RR", "odds ratio, risk ratio"), c("B", "logistic regression coefficient"),
  c("SE", "standard error of the mean"), c("L, U", "lower and upper confidence limits"),
  c("t_{0.975,\\,n-1}", "97.5th percentile of the t distribution with n − 1 df"), c("IQR", "interquartile range"))

simple_table <- function(head, rows) tags$table(class = "table table-sm ss-map",
  tags$thead(tags$tr(lapply(head, tags$th))), tags$tbody(lapply(rows, function(r) tags$tr(lapply(r, function(z) tags$td(HTML(z)))))))
disp <- function(tex) div(class = "ss-math", HTML(paste0("$$", tex, "$$")))

guide_page <- tagList(
  h2("Guide"),
  h4("Defaults"),
  p("Two-tailed tests, α = .05 and power (1 − β) = .80. ANOVA effects are entered as η² or partial η² (default .0588, i.e. f = 0.25) and linear regression as R² (default .13), as articles report them. Other defaults follow G*Power 3.1 (for example f² = 0.15, w = 0.3, d = 0.5, ρ = 0.3), except that the logistic-regression predictor is binary (Binomial) by default because that is the usual case, and repeated-measures ANOVA reads partial η² as in SPSS. As in G*Power, one-way and repeated-measures ANOVA assume equal group sizes, so N is a multiple of the number of groups, and unequal two-group designs round each group up after finding the smallest total N for the allocation ratio."),
  h4("Effect size benchmarks"),
  p("Labels in the app: a value within 1% of a benchmark (2.5% for η² and R², whose benchmarks are rounded) takes its name; a value between two benchmarks is reported as, e.g., 'small-to-medium' or 'medium-to-large'. Benchmarks are rough conventions: prefer effect sizes from studies like yours, and field-specific empirical guidelines where available (e.g. Gignac & Szodorai, 2016; Lovakov & Agadullina, 2021)."),
  simple_table(c("Index", "Very small", "Small", "Medium", "Large", "Very large", "Huge", "Source"),
               lapply(seq_len(nrow(bench_tab)), function(i) unlist(bench_tab[i, ]))),
  h4("Symbols you will meet in articles"),
  simple_table(c("Symbol", "Meaning"), glossary),
  h4("Converting reported statistics"),
  p("Grouped in the order of the menus. Every calculator's Determine ⇒ window applies these for you."),
  fx_table(conversions),
  sym_table(conv_symbols),
  h4("Several analyses in one study"),
  p("Calculate the sample size for every planned analysis and add each one to the study plan. The study needs the largest of them: that sample size also gives the other analyses at least the planned power, whereas choosing a smaller one would leave the most demanding analysis underpowered."),
  h4("Finite population correction"),
  p(HTML("Applies to precision-based estimates of a proportion or a mean when the population is small and known (<i>Proportion</i> and <i>Mean</i> calculators). First compute the infinite-population size, then correct it:")),
  disp("n_0 = \\frac{z^{2}\\,p(1-p)}{e^{2}} \\;\\text{(proportion)}, \\qquad n_0 = \\frac{z^{2}\\,\\sigma^{2}}{e^{2}} \\;\\text{(mean)}"),
  disp("n = \\frac{n_0}{1 + \\frac{n_0 - 1}{N}}"),
  p(HTML("Slovin's formula, n = N/(1 + Ne²), and Krejcie and Morgan's formula already contain N, so they are not corrected again. Power calculations for hypothesis tests are not corrected either.")),
  sym_table(list(c("n_0", "sample size for a very large (infinite) population"), c("n", "corrected sample size"),
                 c("N", "population size"), c("z", "standard normal quantile for the confidence level (1.96 for 95%)"),
                 c("p", "expected proportion"), c("\\sigma", "expected standard deviation"), c("e", "margin of error"))),
  h4("Attrition, multi-center designs and strata"),
  p("The adjustments of the study plan are applied in this order:"),
  tags$ol(
    tags$li("Design effect for clustering within centers or clusters (multi-center designs):",
            disp("DEFF = 1 + \\left[(CV^{2} + 1)\\,m - 1\\right]\\rho_{ICC}, \\qquad N_{DEFF} = N \\times DEFF"),
            p(class = "small", "With a fixed number of centers k, the required number per center is"),
            disp("m = \\frac{N(1 - \\rho_{ICC})}{k - N(1 + CV^{2})\\rho_{ICC}}")),
    tags$li("Attrition, dropout or non-response:", disp("N_{adj} = \\frac{N}{1 - d}")),
    tags$li("Proportional allocation to strata, with an optional minimum per stratum. A stratum with fewer members than its allocation is sampled in full (census):",
            disp("n_h = \\min\\left(N_h,\\; \\max\\left(\\left\\lceil N \\times W_h \\right\\rceil,\\; n_{min}\\right)\\right), \\qquad W_h = \\frac{N_h}{\\sum_h N_h}"),
            p(class = "small", "With Neyman (optimum) allocation (Cochran, 1977), W", tags$sub("h"), " is replaced by the stratum's share of the products W", tags$sub("h"), "S", tags$sub("h"), ", and a stratum sampled in full passes its surplus to the others:"),
            disp("n_h = \\left\\lceil N \\times \\frac{W_h S_h}{\\sum_h W_h S_h} \\right\\rceil"))),
  p("Rounding up and the minimum can make the final total larger than the previous step; that is expected."),
  sym_table(list(c("N", "sample size entering the step"), c("DEFF", "design effect"), c("CV", "coefficient of variation of the center (cluster) sizes"),
                 c("m", "average number of participants per center or cluster"), c("\\rho_{ICC}", "intracluster correlation coefficient"),
                 c("k", "number of centers or clusters"), c("N_{adj}", "sample size after the attrition adjustment"),
                 c("d", "expected attrition rate"), c("n_h", "sample size of stratum h"), c("W_h", "share of stratum h"),
                 c("N_h", "population size of stratum h"), c("n_{min}", "minimum sample size per stratum"),
                 c("S_h", "standard deviation of the outcome in stratum h"))),
  h4("Citing"),
  p(HTML(paste0("This is sampsizer version ", utils::packageVersion("sampsizer"), ". Cite this tool and the method papers listed in each calculator's <i>References</i> tab. This is independent software, not affiliated with or endorsed by the authors of G*Power; its results were checked against the worked examples of the G*Power 3.1 manual and published G*Power output."))),
  h4("References"),
  ref_list(c(ss_references(),
    "Gignac, G. E., & Szodorai, E. T. (2016). Effect size guidelines for individual differences researchers. Personality and Individual Differences, 102, 74–78. https://doi.org/10.1016/j.paid.2016.06.069",
    "Kruskal, W. H. (1958). Ordinal measures of association. Journal of the American Statistical Association, 53(284), 814–861. https://doi.org/10.1080/01621459.1958.10501481",
    "Lovakov, A., & Agadullina, E. R. (2021). Empirically derived guidelines for effect size interpretation in social psychology. European Journal of Social Psychology, 51(3), 485–504. https://doi.org/10.1002/ejsp.2752",
    "Zhang, J., & Yu, K. F. (1998). What's the relative risk? A method of correcting the odds ratio in cohort studies of common outcomes. JAMA, 280(19), 1690–1691. https://doi.org/10.1001/jama.280.19.1690"))
)

# Styles and scripts ---------------------------------------------------------------
CSS <- "
:root { --ss-ink:#191919; --ss-ink2:#5f6368; --ss-line:#e7e7e7; --ss-wash:#f5f8fc; }
body { background:#fafafa; }
.ss-page { max-width: 1320px; margin: 0 auto; padding: 0.5rem 0.25rem 2rem; }
.ss-brand { font-weight: 650; letter-spacing: .01em; }
.navbar .nav-link { padding-left: .55rem !important; padding-right: .55rem !important; }
.ss-head h2 { font-size: 1.45rem; font-weight: 650; margin: .6rem 0 .25rem; }
.ss-gpower { display:inline-block; font-size:.8rem; color:#1b64be; background:#eef4fc; border-radius:.35rem; padding:.15rem .5rem; margin-bottom:.4rem; }
.ss-aka, .ss-when { color: var(--ss-ink2); margin-bottom: .35rem; max-width: 72rem; }
.card-header { font-weight: 600; }
.ss-info { display:inline-flex; align-items:center; justify-content:center; width:1.05em; height:1.05em; margin-left:.35em;
  border-radius:50%; border:1.5px solid #1b64be; color:#1b64be; font:italic 700 .72em Georgia, serif; cursor:help; vertical-align:.1em; }
.ss-info:focus { outline: 2px solid #1b64be; outline-offset: 2px; }
.ss-nowrap { white-space: nowrap; }
.tooltip-inner { max-width: 340px; text-align: left; }
.tooltip-inner code { white-space: normal; color: inherit; background: rgba(255,255,255,.16); padding: 0 .2em; border-radius: .2em; }
.ss-es-head { display:flex; justify-content:space-between; align-items:flex-end; gap:.5rem; margin-bottom:.35rem; }
.ss-es-head .control-label { margin-bottom: 0; }
.ss-det-btn { white-space:nowrap; padding:.1rem .55rem; }
.ss-note { background: var(--ss-wash); border-left: 3px solid #9dc8f7; padding:.45rem .7rem; font-size:.86rem; margin-bottom:.75rem; border-radius:.25rem; }
.ss-hero { margin-bottom:.6rem; }
.ss-hero-lab { color: var(--ss-ink2); font-size:.85rem; }
.ss-hero-num { font-size: 3rem; font-weight: 650; line-height:1.05; color: var(--ss-ink); }
.ss-hero-sub { color: var(--ss-ink2); font-size:.85rem; }
.ss-out th { font-weight: 500; color: var(--ss-ink2); }
.ss-out td { font-variant-numeric: tabular-nums; }
.ss-out tr.ss-key th, .ss-out tr.ss-key td { font-weight: 700; color: var(--ss-ink); }
.ss-steps th, .ss-alloc th { white-space: nowrap; color: var(--ss-ink2); font-weight: 600; }
.ss-steps td:first-child { min-width: 11rem; }
.ss-num { width: 1%; white-space: nowrap; text-align: right; padding-right: .9rem !important; }
.ss-alloc tfoot th { color: var(--ss-ink); border-top: 2px solid var(--ss-line); }
.ss-es { border-top:1px solid var(--ss-line); padding-top:.6rem; margin-top:.4rem; }
.ss-es-list { margin:.3rem 0 .2rem; padding-left:1.1rem; }
.ss-es-label { font-weight:650; }
.ss-slider { margin-top:.4rem; }
.ss-ruler { position:relative; height:62px; margin: 1.5rem .8rem .3rem; }
.ss-ruler-track { position:absolute; left:0; right:0; top:10px; height:4px; border-radius:2px; background:linear-gradient(90deg,#cce3fd,#1757ac); }
.ss-tick { position:absolute; top:4px; width:2px; height:16px; background:#666; transform:translateX(-1px); }
.ss-tick-lab { position:absolute; top:18px; left:50%; transform:translateX(-50%); font-size:.68rem; color:#666; text-align:center; white-space:nowrap; line-height:1.1; }
.ss-range { position:absolute; left:-9px; width:calc(100% + 18px); top:2px; height:20px; margin:0; background:transparent; -webkit-appearance:none; appearance:none; cursor:pointer; z-index:2; }
.ss-range::-webkit-slider-runnable-track { background:transparent; height:20px; }
.ss-range::-moz-range-track { background:transparent; }
.ss-range::-webkit-slider-thumb { -webkit-appearance:none; width:18px; height:18px; border-radius:50%; background:#f47230; border:2px solid #fff; box-shadow:0 0 0 1px #f47230; margin-top:1px; }
.ss-range::-moz-range-thumb { width:15px; height:15px; border-radius:50%; background:#f47230; border:2px solid #fff; box-shadow:0 0 0 1px #f47230; }
.ss-range:focus-visible { outline:none; }
.ss-range:focus-visible::-webkit-slider-thumb { box-shadow:0 0 0 3px #1b64be; }
.ss-range-val { position:absolute; top:-17px; transform:translateX(-50%); font-size:.75rem; font-weight:700; color:#191919; white-space:nowrap; pointer-events:none; }
.ss-hover { min-height: 1.7em; font-size:.85rem; color:var(--ss-ink2); margin-top:.25rem; }
.ss-hover.recalculating { opacity: 1 !important; }
.ss-math { overflow-x:auto; }
.ss-ftitle { font-weight:650; margin-top:.75rem; }
.ss-sym td { padding:.15rem .6rem; vertical-align: middle; }
.ss-sym-s { white-space:nowrap; width:1%; }
.ss-fx td { vertical-align: middle; }
.ss-fx tr.ss-fx-group td { font-weight:650; background:var(--ss-wash); }
.ss-hidden { position:absolute; left:-9999px; width:1px; height:1px; opacity:0; }
.ss-ms-view { border:1px solid var(--ss-line); border-radius:.4rem; padding:.75rem 1rem; background:#fff; max-height: 640px; overflow-y:auto; }
.ss-ms-view h3 { font-size:1.1rem; font-weight:650; }
.ss-ms-view h4 { font-size:1rem; font-weight:650; margin-top:1.1rem; }
.ss-ms-view p { line-height:1.55; }
.ms-tab { font-size:.85rem; margin-bottom:.75rem; }
.ms-tab td { padding:.05rem .9rem .05rem 0; }
.ms-tab th { padding-top:.4rem; color:var(--ss-ink2); font-weight:600; }
.ms-sym li { margin-bottom:.15rem; }
.ss-refs a, .ms-refs a { color: inherit; text-decoration: underline; }
.ss-refs li, .ms-refs li { margin-bottom:.35rem; font-size:.88rem; }
.ss-guide h5 { font-size:1rem; font-weight:650; margin-top:1rem; }
.ss-guide h4 { font-size:1.1rem; font-weight:650; margin-top:1.4rem; }
.ss-map td:first-child { width: 34%; font-weight:500; }
code.ex { color:#1b4f8a; background:#eef4fc; padding:.05rem .3rem; border-radius:.25rem; white-space:nowrap; }
.ss-det-res { margin-top:.6rem; background: var(--ss-wash); border-radius:.4rem; padding:.6rem .75rem; }
.ss-det-val { font-size:1.15rem; }
.ss-det-grid { display:grid; grid-template-columns: repeat(auto-fill, minmax(250px, 1fr)); column-gap: 1rem; }
.ss-det-grid > div:has(textarea), .ss-det-grid > div:has(select) { grid-column: 1 / -1; }
.modal-backdrop { --bs-backdrop-opacity: 1; background-color: rgba(20, 24, 31, .30); backdrop-filter: blur(4px); -webkit-backdrop-filter: blur(4px); }
.ss-modal .modal-content { border-radius: .7rem; }
.ss-go { font-weight:600; }
@media (max-width: 576px) { .ss-hero-num { font-size: 2.4rem; } }
"

JS <- "
function ssGo(id) {
  Shiny.setInputValue('go_to', id, {priority: 'event'});
  setTimeout(function () {
    document.querySelectorAll('.navbar .dropdown-menu.show, .navbar .dropdown-toggle.show').forEach(function (e) { e.classList.remove('show'); });
    window.scrollTo(0, 0);
  }, 250);
}
function ssFlash(btn, msg) {
  var t = btn.dataset.label || (btn.dataset.label = btn.textContent);
  btn.textContent = msg; clearTimeout(btn.ssTimer);
  btn.ssTimer = setTimeout(function () { btn.textContent = t; }, 1600);
}
/* Clipboard write. The copy-event route runs synchronously inside the click, so it also works in IDE
   viewer panes (RStudio, Positron, VS Code) and other frames that block the async Clipboard API;
   that API is only the fallback. */
function ssClip(html, text) {
  var ok = false, sel = document.getSelection(), keep = [];
  for (var i = 0; i < sel.rangeCount; i++) keep.push(sel.getRangeAt(i));
  var tmp = document.createElement('span');
  tmp.textContent = text || ' ';
  tmp.style.cssText = 'position:fixed;top:0;left:-9999px;white-space:pre;user-select:text;-webkit-user-select:text';
  document.body.appendChild(tmp);
  var onCopy = function (e) {
    e.preventDefault(); e.stopImmediatePropagation();
    e.clipboardData.setData('text/plain', text);
    if (html) e.clipboardData.setData('text/html', html);
    ok = true;
  };
  document.addEventListener('copy', onCopy, true);
  try {
    var r = document.createRange(); r.selectNodeContents(tmp);
    sel.removeAllRanges(); sel.addRange(r); document.execCommand('copy');
  } catch (err) {}
  document.removeEventListener('copy', onCopy, true);
  document.body.removeChild(tmp);
  sel.removeAllRanges(); keep.forEach(function (k) { sel.addRange(k); });
  if (ok) return Promise.resolve();
  if (!navigator.clipboard) return Promise.reject(new Error('no clipboard'));
  if (html && window.ClipboardItem) return navigator.clipboard.write([new ClipboardItem({
    'text/html': new Blob([html], {type: 'text/html'}), 'text/plain': new Blob([text], {type: 'text/plain'})})]);
  return navigator.clipboard.writeText(text);
}
/* Word: the rendered section with each formula as MathML, which Word turns into an editable equation. */
function ssWordHtml(el) {
  var mml = Array.prototype.map.call(el.querySelectorAll('script[type^=\"math/tex\"]'), function (s) {
    try { return MathJax.Hub.getJaxFor(s).root.toMathML(''); } catch (e) { return null; }
  });
  var clone = el.cloneNode(true);
  clone.querySelectorAll('.MathJax_Preview, .MathJax, .MathJax_Display, .MathJax_CHTML, .mjx-chtml, .MathJax_SVG, .MathJax_SVG_Display, .MJX_Assistive_MathML').forEach(function (e) { e.remove(); });
  clone.querySelectorAll('script[type^=\"math/tex\"]').forEach(function (s, i) {
    var w = document.createElement(s.type.indexOf('mode=display') > -1 ? 'p' : 'span');
    if (mml[i]) w.innerHTML = mml[i]; else w.textContent = s.textContent;
    s.parentNode.replaceChild(w, s);
  });
  return clone.innerHTML;
}
/* Google Docs keeps pictures and sub/superscript formatting but no equations: each displayed formula
   becomes a PNG of the browser's own MathML rendering; inline symbols and Unicode scripts become text. */
function ssMathPng(mml) {
  return new Promise(function (resolve, reject) {
    var box = document.createElement('div'), hold = document.createElement('div');
    box.style.cssText = 'display:inline-block;padding:3px;font-size:16px;color:#000;background:#fff;white-space:nowrap';
    box.innerHTML = mml;
    hold.style.cssText = 'position:absolute;left:-9999px;top:0;width:3000px';
    hold.appendChild(box); document.body.appendChild(hold);
    var r = box.getBoundingClientRect(), w = Math.ceil(r.width) + 4, h = Math.ceil(r.height) + 4;
    var xml = new XMLSerializer().serializeToString(box);
    document.body.removeChild(hold);
    var img = new Image();
    img.onload = function () {
      try {
        var c = document.createElement('canvas'); c.width = 3 * w; c.height = 3 * h;
        var g = c.getContext('2d'); g.fillStyle = '#fff'; g.fillRect(0, 0, c.width, c.height);
        g.drawImage(img, 0, 0, c.width, c.height);
        resolve({src: c.toDataURL('image/png'), w: w, h: h});
      } catch (e) { reject(e); }
    };
    img.onerror = reject;
    var q = String.fromCharCode(34);
    img.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(
      '<svg xmlns=' + q + 'http://www.w3.org/2000/svg' + q + ' width=' + q + 3 * w + q + ' height=' + q + 3 * h + q +
      ' viewBox=' + q + '0 0 ' + w + ' ' + h + q + '><foreignObject width=' + q + w + q + ' height=' + q + h + q + '>' +
      xml + '</foreignObject></svg>');
  });
}
function ssMmlText(n) {
  var k = Array.prototype.slice.call(n.children), t = n.localName;
  if (!k.length) {
    var s = n.textContent.trim().replace(/&/g, '&amp;').replace(/</g, '&lt;');
    return t === 'mi' && s.length === 1 ? '<i>' + s + '</i>' : t === 'mspace' ? ' ' : s;
  }
  var p = k.map(ssMmlText);
  if (t === 'msub') return p[0] + '<sub>' + p[1] + '</sub>';
  if (t === 'msup') return p[0] + '<sup>' + p[1] + '</sup>';
  if (t === 'msubsup') return p[0] + '<sub>' + p[1] + '</sub><sup>' + p[2] + '</sup>';
  if (t === 'mover') return p[0] + (k[1].textContent.trim() === '^' ? '̂' : '̄');
  if (t === 'mfrac') return p[0] + '/' + p[1];
  return p.join('');
}
function ssScripts(root) {
  var low = '₀₁₂₃₄₅₆₇₈₉₋ₕᵢₛ', high = '⁰¹²³⁴⁵⁶⁷⁸⁹⁻', lowTo = '0123456789−his', highTo = '0123456789−';
  var rx = new RegExp('([' + low + ']+|[' + high + ']+)');
  var walk = document.createTreeWalker(root, NodeFilter.SHOW_TEXT), nodes = [], n;
  while ((n = walk.nextNode())) nodes.push(n);
  nodes.forEach(function (node) {
    var parts = node.nodeValue.split(rx);
    if (parts.length < 2) return;
    var frag = document.createDocumentFragment();
    parts.forEach(function (s, i) {
      if (i % 2 === 0) return frag.appendChild(document.createTextNode(s));
      var sb = low.indexOf(s[0]) > -1, from = sb ? low : high, to = sb ? lowTo : highTo;
      var el = document.createElement(sb ? 'sub' : 'sup');
      el.textContent = s.split('').map(function (c) { return to[from.indexOf(c)]; }).join('');
      frag.appendChild(el);
    });
    node.parentNode.replaceChild(frag, node);
  });
}
function ssDocsBuild(view) {
  if (view.ssDocs) return Promise.resolve(view.ssDocs);
  var box = document.createElement('div');
  box.innerHTML = ssWordHtml(view);
  var wanted = view.querySelectorAll('script[type^=math]').length;
  if (box.querySelectorAll('math').length < wanted || (!wanted && view.querySelector('.ms-math, .ms-sym')))
    return Promise.reject(new Error('formulas not typeset'));
  ssScripts(box);
  var jobs = [];
  Array.prototype.forEach.call(box.querySelectorAll('math'), function (m) {
    var holder = m.parentNode;
    if (!m.closest('.ms-math')) {
      var s = document.createElement('span'); s.innerHTML = ssMmlText(m); holder.replaceChild(s, m); return;
    }
    jobs.push(ssMathPng(m.outerHTML).then(function (png) {
      var img = document.createElement('img');
      img.src = png.src; img.width = png.w; img.height = png.h; img.alt = 'formula';
      holder.replaceChild(img, m);
    }));
  });
  return Promise.all(jobs).then(function () { return (view.ssDocs = box.innerHTML); },
                                function (e) { view.ssBroken = true; throw e; });
}
/* The pictures are made as soon as a manuscript view is typeset: the copy itself must run inside the
   click, because IDE viewers block copying after any wait. */
function ssDocsPrepare() {
  Array.prototype.forEach.call(document.querySelectorAll('.ss-ms-view'), function (v) {
    if (v.ssDocs || v.ssBusy || v.ssBroken) return;
    v.ssBusy = true;
    var done = function () { v.ssBusy = false; };
    ssDocsBuild(v).then(done, done);
  });
}
$(function () {
  var timer;
  new MutationObserver(function () { clearTimeout(timer); timer = setTimeout(ssDocsPrepare, 250); })
    .observe(document.body, {childList: true, subtree: true});
});
$(document).on('click', '.ss-copy', function () {
  var btn = this, d = btn.dataset, el = document.getElementById(d.target);
  if (!el) return;
  var plain = d.plain ? document.getElementById(d.plain) : null;
  var text = plain ? plain.value : (el.value !== undefined ? el.value : el.innerText);
  function put(html, msg) {
    ssClip(html, text).then(function () { ssFlash(btn, msg || 'Copied'); },
                            function () { ssFlash(btn, 'Copy blocked by the browser'); });
  }
  if (d.kind !== 'docs') return put(d.kind === 'word' ? ssWordHtml(el) : null);
  if (el.ssDocs) return put(el.ssDocs);
  put(document.getElementById(d.target + '_docs').value, 'Copied (formulas as text)');
});
/* Determine pop-ups: moved to the document body so they sit above everything; the server closes them after a transfer. */
$(document).on('show.bs.modal', '.ss-modal', function () { if (this.parentElement !== document.body) document.body.appendChild(this); });
$(function () {
  Shiny.addCustomMessageHandler('ss_modal', function (m) {
    var el = document.getElementById(m.id);
    if (!el || !window.bootstrap) return;
    var mod = bootstrap.Modal.getOrCreateInstance(el);
    if (m.action === 'hide') mod.hide(); else mod.show();
  });
});
/* Effect size slider <-> effect size input. */
function ssSliderLabel(s) {
  var lo = parseFloat(s.min), hi = parseFloat(s.max), v = parseFloat(s.value);
  var lab = s.parentNode.querySelector('.ss-range-val');
  if (!lab || !isFinite(v)) return;
  lab.style.left = (100 * (v - lo) / (hi - lo)) + '%';
  lab.textContent = s.getAttribute('data-shown') || v;
}
$(document).on('input', '.ss-range', function () {
  var t = document.getElementById(this.getAttribute('data-target'));
  if (!t) return;
  var v = parseFloat(this.value), cur = parseFloat(t.value);
  if (this.getAttribute('data-ratio') === '1' && cur > 0 && cur < 1) v = 1 / v;
  else if (cur < 0) v = -v;
  t.value = +v.toFixed(4);
  this.removeAttribute('data-shown');
  $(t).trigger('change');
  ssSliderLabel(this);
});
$(document).on('input change', 'input[type=number]', function () {
  var s = document.querySelector('.ss-range[data-target=\"' + this.id + '\"]');
  if (!s) return;
  var v = Math.abs(parseFloat(this.value));
  if (!isFinite(v)) return;
  if (s.getAttribute('data-ratio') === '1' && v > 0 && v < 1) v = 1 / v;
  s.value = v;
  s.setAttribute('data-shown', +Math.abs(parseFloat(this.value)).toFixed(4));
  ssSliderLabel(s);
});
$(document).on('shiny:connected', function () { document.querySelectorAll('.ss-range').forEach(ssSliderLabel); });
/* MathJax cannot measure formulas in hidden tabs: re-render a tab when it is shown. */
$(document).on('shown.bs.tab', function (e) {
  var sel = e.target.getAttribute('data-bs-target') || e.target.getAttribute('href');
  var t = sel && sel.charAt(0) === '#' ? document.querySelector(sel) : null;
  if (t && window.MathJax && MathJax.Hub) MathJax.Hub.Queue(['Rerender', MathJax.Hub, t]);
});
"
