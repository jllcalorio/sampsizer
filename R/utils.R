# Internal helpers shared by all calculators. Only print.ssc() is exported.
# Note: string literals in R/ use \uXXXX escapes so the code stays ASCII (CRAN).
# Never look up a non-ASCII argument name: R translates those to the native encoding, so in a
# C (non-UTF-8) locale c("\u03b1" = 1) is named "<U+03B1>". Strings passed as values are safe.

# Validate a single number; `lo`/`hi` are open bounds when *_open = TRUE.
.chk <- function(x, name, lo = -Inf, hi = Inf, lo_open = FALSE,
                 hi_open = FALSE, int = FALSE) {
  ok <- is.numeric(x) && length(x) == 1L && is.finite(x) &&
    (if (lo_open) x > lo else x >= lo) &&
    (if (hi_open) x < hi else x <= hi) &&
    (!int || abs(x - round(x)) < 1e-9)
  if (!ok) {
    rng <- paste0(if (lo_open) "(" else "[", lo, ", ", hi,
                  if (hi_open) ")" else "]")
    stop(sprintf("`%s` must be a single %s in %s.", name,
                 if (int) "whole number" else "number", rng), call. = FALSE)
  }
  invisible(x)
}

# Is an optional argument given? NULL and a single NA (the app's empty field) mean "not given".
.given <- function(x) !is.null(x) && !(length(x) == 1L && is.na(x))

.chk_ap <- function(alpha, power) {
  .chk(alpha, "alpha", 0, 1, TRUE, TRUE)
  .chk(power, "power", 0, 1, TRUE, TRUE)
  if (power <= alpha) stop("`power` must be larger than `alpha`.", call. = FALSE)
}

.chk_tails <- function(tails) {
  if (!(is.numeric(tails) && length(tails) == 1L && tails %in% c(1, 2)))
    stop("`tails` must be 1 (one-tailed) or 2 (two-tailed).", call. = FALSE)
}

# Smallest integer n >= lo with f(n) >= target, for f nondecreasing in n.
# `start` is a guess (e.g. a normal approximation) that saves evaluations.
.min_n <- function(f, target, lo, start = lo, max_n = 1e7) {
  ok <- function(n) isTRUE(f(n) >= target)
  start <- min(max(lo, ceiling(start)), max_n)
  if (ok(start)) {
    hi <- start
    step <- 1
    repeat {
      if (hi <= lo) return(lo)
      cand <- max(lo, hi - step)
      if (!ok(cand)) {
        lo <- cand
        break
      }
      hi <- cand
      step <- 2 * step
    }
  } else {
    lo <- start
    step <- 1
    repeat {
      cand <- lo + step
      if (cand > max_n)
        stop("The required sample size exceeds ", .n_fmt(max_n),
             ". Check the effect size (it may be too small).", call. = FALSE)
      if (ok(cand)) {
        hi <- cand
        break
      }
      lo <- cand
      step <- 2 * step
    }
  }
  while (hi - lo > 1) {
    mid <- (lo + hi) %/% 2
    if (ok(mid)) hi <- mid else lo <- mid
  }
  hi
}

# Power of F tests whose noncentrality is not pwr's (R-squared increase,
# factorial ANOVA, repeated measures). NA, not a warning, when df are invalid.
.pow_f <- function(lambda, df1, df2, alpha) {
  if (!all(is.finite(c(df1, df2))) || df1 <= 0 || df2 <= 0) return(NA_real_)
  stats::pf(stats::qf(1 - alpha, df1, df2), df1, df2, lambda, lower.tail = FALSE)
}

# Evaluate a pwr::pwr.*() power call; NA when pwr rejects the arguments (e.g. a
# group smaller than 2 while plotting small sample sizes).
.pwr <- function(expr) suppressWarnings(tryCatch(expr$power, error = function(e) NA_real_))

.alt <- function(tails) if (tails == 2) "two.sided" else "greater"

# z test whose statistic is N(m1, s1) under H1 and N(0, 1) under H0.
.pow_z <- function(m1, s1, alpha, tails) {
  if (tails == 2) {
    z <- stats::qnorm(1 - alpha / 2)
    stats::pnorm((z - m1) / s1, lower.tail = FALSE) + stats::pnorm((-z - m1) / s1)
  } else {
    z <- stats::qnorm(1 - alpha)
    ifelse(m1 >= 0, stats::pnorm((z - m1) / s1, lower.tail = FALSE),
           stats::pnorm((-z - m1) / s1))
  }
}

.tail_lab <- function(tails) if (tails == 2) "Two" else "One"

# Turns "<U+03B1>" in the names of `l` back into the character (see the note at the top).
# simplified: one repair for the labels of all calculators; R still warns "unable to translate"
# when it installs or loads them in a C locale, which only labels passed as values would avoid.
.uni_names <- function(l) {
  rx <- gregexpr("<U\\+[0-9A-F]{4}>", names(l))
  regmatches(names(l), rx) <- lapply(regmatches(names(l), rx), function(u)
    intToUtf8(strtoi(substr(u, 4, 7), 16L), multiple = TRUE))
  l
}

# Constructor for the result object returned by every ss_*() function.
.ssc <- function(test, name, inputs, outputs, n, power = NA_real_, es = NULL,
                 groups = NULL, method = NULL, formula = NULL, sentence = NULL,
                 refs = NULL, power_fun = NULL, dist = NULL, curve = NULL,
                 target = NA_real_, precision = FALSE, es_axis = NULL, plot_fun = NULL,
                 symbols = NULL, note = NULL) {
  structure(list(
    test = test, name = name, method = method, inputs = .uni_names(inputs),
    outputs = .uni_names(outputs), n = n, power = power, es = es, groups = groups,
    formula = formula, sentence = sentence,
    refs = unique(c(refs, .cited(c(sentence, formula$text, method, note)))),
    power_fun = power_fun, dist = dist, curve = curve, target = target,
    precision = precision,
    es_axis = if (is.null(es_axis) && !is.null(es)) .axis(es$symbol, es$value) else es_axis,
    plot_fun = plot_fun, symbols = symbols, note = note
  ), class = "ssc")
}

# Effect-size axis for plots: the metric power_fun(n, es) takes. `ratio` effects
# (OR, RR, IRR) are scaled on the log scale around the null value 1.
.axis <- function(symbol, value, ratio = FALSE, lim = c(0, Inf), null = if (ratio) 1 else 0) {
  list(symbol = symbol, value = value, ratio = ratio, lim = lim, null = null)
}

.fmt <- function(x, digits = 7) {
  if (is.character(x)) return(x)
  if (is.logical(x)) return(if (isTRUE(x)) "Yes" else "No")
  if (length(x) != 1L || is.na(x)) return(paste(format(x), collapse = ", "))
  if (abs(x - round(x)) < 1e-10 && abs(x) < 1e15)
    return(format(round(x), big.mark = ",", scientific = FALSE))
  format(signif(x, digits), scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
}

# APA-style number: no leading zero for quantities bounded by 1.
.apa <- function(x, digits = 2, lead0 = TRUE) {
  s <- formatC(x, digits = digits, format = "f")
  if (!lead0) s <- sub("^(-?)0\\.", "\\1.", s)
  s
}

.n_fmt <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)

#' Print a sample size calculation
#'
#' Prints a G*Power-style protocol: the input parameters, the output
#' parameters, and the effect size interpretation.
#'
#' @param x An object of class `ssc`, returned by any `ss_*()` function.
#' @param ... Ignored.
#' @return `x`, invisibly.
#' @export
print.ssc <- function(x, ...) {
  cat(x$test, "\n", sep = "")
  if (!is.null(x$method)) cat("Method: ", x$method, "\n", sep = "")
  block <- function(title, l) {
    cat("\n", title, "\n", sep = "")
    lab <- names(l)
    w <- max(nchar(lab, type = "width"))
    for (i in seq_along(l))
      cat("  ", lab[i], strrep(" ", w - nchar(lab[i], type = "width")),
          "  ", .fmt(l[[i]]), "\n", sep = "")
  }
  block("Input parameters", x$inputs)
  block("Output parameters", x$outputs)
  if (!is.null(x$es) && !is.null(x$es$type)) {
    lab <- interpret_es(x$es$value, x$es$type)
    if (nrow(lab))
      cat("\nEffect size ", x$es$symbol, " = ", .fmt(x$es$value, 4), ": ",
          paste0(lab$label, " (", lab$source, ")", collapse = "; "), "\n",
          sep = "")
  }
  if (!is.null(x$note)) cat("\n", paste(strwrap(paste("Note:", x$note), 0.9 * getOption("width")), collapse = "\n"), "\n", sep = "")
  invisible(x)
}

#' Power and minimum detectable effect at a given sample size
#'
#' Post hoc and sensitivity analyses (G*Power's "post hoc" and "sensitivity"
#' types of power analysis) for a power-based calculation. `ss_power()` gives
#' the power of the test at other total sample sizes, for the effect size of
#' `x`. `ss_sensitivity()` gives the smallest effect size that reaches `power`
#' at each total sample size: the minimum detectable effect.
#'
#' Both use the calculation's own power function, with every other input of
#' `x` (alpha, tails, allocation ratio, number of groups, and so on)
#' unchanged; the groups follow the allocation ratio of `x`, with fractional
#' group sizes as in the a priori search. The effect size is on the scale of
#' the x axis of `plot(x, "effect")`, given by `x$es_axis$symbol`: Cohen's d,
#' (partial) eta-squared for analysis of variance, R-squared or f-squared for
#' linear regression, the correlation, w, or the odds, risk or rate ratio. The
#' search moves away from the null value in the direction of the effect of
#' `x`: an odds ratio below 1 gives a minimum detectable odds ratio below 1.
#'
#' @param x An `ssc` object from a power-based `ss_*()` function (not one of
#'   the precision-based formulas).
#' @param n Total sample size(s): whole numbers.
#' @param power Desired power (default: the target power of `x`).
#' @return `ss_power()`: the power at each `n`, `NA` where the test is not
#'   defined (for example, too few observations per group).
#'   `ss_sensitivity()`: the minimum detectable effect at each `n`, `NA` where
#'   no effect size in the allowed range reaches `power`.
#' @examples
#' x <- ss_ttest_ind(d = 0.5)
#' ss_power(x, n = c(64, 100, 128))
#' ss_sensitivity(x, n = c(64, 100, 128))
#' ss_sensitivity(ss_case_control(or = 2, p0 = 0.3), n = 300)
#' @export
ss_power <- function(x, n) {
  pf <- .pf_at(x, n)
  vapply(n, function(m) pf(m), 0)
}

#' @rdname ss_power
#' @export
ss_sensitivity <- function(x, n, power = x$target) {
  pf <- .pf_at(x, n)
  .chk(power, "power", 0, 1, TRUE, TRUE)
  ax <- x$es_axis
  d0 <- if (ax$ratio) log(ax$value) else ax$value - ax$null
  edge <- if (d0 > 0) ax$lim[2] else ax$lim[1]
  far <- abs(if (ax$ratio) log(edge) else edge - ax$null)
  t_max <- if (is.finite(far)) far * (1 - 1e-9) else if (ax$ratio) log(1e4) else 1e4
  es <- function(t) if (ax$ratio) exp(sign(d0) * t) else ax$null + sign(d0) * t
  vapply(n, function(m) {
    g <- function(t) {
      p <- pf(m, es(t))
      if (is.finite(p)) p - power else -1
    }
    # bracket the first crossing from the null: power need not keep rising (the Wald tests
    # of logistic and Poisson regression lose power at extreme effects), so start below both
    # the assumed effect and its sqrt(N / n) rescaling and step upward.
    # simplified: a 1.25-fold step could skip a window of enough power narrower than that;
    # the Wald tests' windows are far wider
    t <- min(abs(d0) * min(1, sqrt(x$n / m)), t_max) / 2
    if (g(t) >= 0) {
      repeat {
        if (t < abs(d0) * 1e-9) stop("`power` must be larger than alpha.", call. = FALSE)
        if (g(t / 2) < 0) break
        t <- t / 2
      }
      lo <- t / 2
    } else {
      repeat {
        if (t >= t_max) return(NA_real_)
        lo <- t
        t <- min(1.25 * t, t_max)
        if (g(t) >= 0) break
      }
    }
    es(stats::uniroot(g, c(lo, t), tol = 1e-10 * t)$root)
  }, 0)
}

.pf_at <- function(x, n) {
  if (!inherits(x, "ssc")) stop("`x` must be a calculation returned by an ss_*() function.", call. = FALSE)
  if (is.null(x$power_fun)) stop("`x` is a precision-based calculation: it has no power function.", call. = FALSE)
  if (!(is.numeric(n) && length(n) && all(is.finite(n) & n >= 1 & abs(n - round(n)) < 1e-9)))
    stop("`n` must be whole numbers of at least 1.", call. = FALSE)
  .safe(x$power_fun)
}

# Running text as LaTeX: escape LaTeX's special characters, then write the Unicode symbols of
# sampsizer's text as inline math, so the output compiles with pdfLaTeX as well as XeLaTeX.
# simplified: maps the symbols sampsizer writes (tests/test-gpower.R checks that its LaTeX is
# ASCII); any other non-ASCII character is left for LaTeX's UTF-8 input to handle.
.tex_text <- function(s) {
  s <- gsub("\\", "\003", s, fixed = TRUE)
  s <- gsub("([{}$&%#_])", "\\\\\\1", s)
  s <- gsub("^", "\\textasciicircum{}", s, fixed = TRUE)
  s <- gsub("~", "\\textasciitilde{}", s, fixed = TRUE)
  s <- gsub("\003", "\\textbackslash{}", s, fixed = TRUE)
  s <- gsub("\u2014", "---", gsub("\u2013", "--", s, fixed = TRUE), fixed = TRUE)
  # \002 marks a switch into or out of math; adjacent pieces of math are merged at the end
  s <- gsub("([A-Za-z])\u0302", "\002\\\\hat{\\1}\002", s, perl = TRUE)
  s <- gsub("([A-Za-z])\u0304", "\002\\\\bar{\\1}\002", s, perl = TRUE)
  digits <- as.character(0:9)
  scripts <- list(
    `_` = c(stats::setNames(digits, intToUtf8(0x2080:0x2089, multiple = TRUE)),
            stats::setNames(c("-", "h", "i", "s"), c("\u208b", "\u2095", "\u1d62", "\u209b"))),
    `^` = c(stats::setNames(digits, intToUtf8(c(0x2070, 0xb9, 0xb2, 0xb3, 0x2074:0x2079), multiple = TRUE)),
            stats::setNames("-", "\u207b")))
  for (op in names(scripts)) {
    map <- scripts[[op]]
    # a run of sub- or superscripts becomes one group (two would be a TeX "double subscript"
    # error); a standalone letter before it joins the math, so R-squared reads $R^{2}$
    rx <- gregexpr(paste0("(?:(?<![A-Za-z])[A-Za-z])?[", paste(names(map), collapse = ""), "]+"), s, perl = TRUE)
    regmatches(s, rx) <- lapply(regmatches(s, rx), function(v) vapply(v, function(t) {
      ch <- strsplit(t, "")[[1]]
      paste0("\002", if (ch[1] %in% names(map)) "" else ch[1], op, "{",
             paste(map[ch[ch %in% names(map)]], collapse = ""), "}\002")
    }, "", USE.NAMES = FALSE))
  }
  sym <- c("\u03b1", "\\alpha", "\u03b2", "\\beta", "\u03b4", "\\delta", "\u03b5", "\\varepsilon",
           "\u03b7", "\\eta", "\u03bb", "\\lambda", "\u03bc", "\\mu", "\u03c0", "\\pi", "\u03c1", "\\rho",
           "\u03c3", "\\sigma", "\u03a3", "\\Sigma", "\u03a6", "\\Phi", "\u03c4", "\\tau", "\u03c7", "\\chi",
           "\u2212", "-", "\u00b1", "\\pm", "\u00d7", "\\times", "\u00b7", "\\cdot", "\u221a", "\\surd",
           "\u2248", "\\approx", "\u2264", "\\leq", "\u2265", "\\geq", "\u2308", "\\lceil",
           "\u2309", "\\rceil", "\u2032", "'", "\u00bd", "\\frac{1}{2}")
  sym <- stats::setNames(sym[c(FALSE, TRUE)], sym[c(TRUE, FALSE)])
  # a Greek letter with a combining hat or bar (beta-hat) takes the accent on the letter's command
  acc <- c(hat = "\u0302", bar = "\u0304")
  for (g in names(sym)) for (k in names(acc))
    s <- gsub(paste0(g, acc[[k]]), paste0("\002\\", k, "{", sym[[g]], "}\002"), s, fixed = TRUE)
  for (i in seq_along(sym)) s <- gsub(names(sym)[i], paste0("\002", sym[[i]], " \002"), s, fixed = TRUE)
  gsub("\002", "$", gsub("\002\002", "", s, fixed = TRUE), fixed = TRUE)
}

# A reference as LaTeX: the text through .tex_text(), its URLs in \url{} (url or hyperref package).
.tex_ref <- function(s) vapply(s, function(r) {
  rx <- gregexpr("https?://[^ ]+[^ .,;)]", r)
  paste0(.tex_text(regmatches(r, rx, invert = TRUE)[[1]]),
         c(paste0("\\url{", regmatches(r, rx)[[1]], "}"), ""), collapse = "")
}, "", USE.NAMES = FALSE)
