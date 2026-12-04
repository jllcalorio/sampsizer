# Base-graphics plots for ssc and ssc_plan objects ------------------------------
# Plot text is ASCII or plotmath so every graphics device (pdf, png, svg) can
# render it on every platform.

.pal <- c(s1 = "#257de0", s2 = "#f47230", s3 = "#00b894", ink = "#191919",
          ink2 = "#666666", grid = "#e7e7e7", axis = "#c2c2c2", bench = "#b8b8b8")
.seq_ramp <- c("#cce3fd", "#9dc8f7", "#6aabf1", "#338ced", "#2370cd", "#1757ac", "#0e3d7e")

.wash <- function(col, a = 0.18) grDevices::adjustcolor(col, alpha.f = a)

# Plain-ASCII version of a label.
.asc <- function(s) {
  from <- c("\u2013", "\u2014", "\u2212", "\u00d7", "\u00b7", "\u2192", "\u2265", "\u2264", "\u2260", "\u00b2", "\u2080", "\u2081", "\u2082", "\u209b", "\u2095",
            "\u03b1", "\u03b2", "\u03b4", "\u03b5", "\u03b7", "\u03bb", "\u03bc", "\u03c0", "\u03c1", "\u03c3", "\u03c4", "\u03c7", "\u0394", "\u2032", "\u2019")
  to <- c("-", "-", "-", "x", "|", "->", ">=", "<=", "!=", "^2", "0", "1", "2", "s", "h",
          "alpha", "beta", "delta", "epsilon", "eta", "lambda", "mu", "pi", "rho", "sigma",
          "tau", "chi", "Delta", "'", "'")
  for (i in seq_along(from)) s <- gsub(from[i], to[i], s, fixed = TRUE)
  iconv(s, "UTF-8", "ASCII", sub = "?")
}

# plotmath expression for an effect-size symbol.
.sym_expr <- function(s) {
  switch(s, "\u03c1" = quote(rho), "\u03c1\u209b" = quote(rho[s]), "\u03c4" = quote(tau),
         "exp(\u03b2\u2081)" = quote(exp(beta[1])), "\u03b7\u00b2" = quote(eta^2), "partial \u03b7\u00b2" = quote(eta[p]^2), "R\u00b2" = quote(R^2), "f\u00b2" = quote(f^2), dz = quote(d[z]),
         "Cohen's q" = "q", .asc(s))
}

.lab_num <- function(v) {
  if (all(abs(v - round(v)) < 1e-9)) format(round(v), big.mark = ",", trim = TRUE, scientific = FALSE) else
    format(signif(v, 3), trim = TRUE, drop0trailing = TRUE)
}

.canvas <- function(xlim, ylim, main = NULL, sub = NULL, xlab = "", ylab = "",
                    log = "", ypct = FALSE) {
  graphics::par(mar = c(4.3, 5, if (is.null(main)) 1.2 else 3.6, 1.4),
                mgp = c(2.7, 0.55, 0), tcl = -0.2, las = 1,
                col.axis = .pal[["ink2"]], col.lab = .pal[["ink2"]],
                cex.axis = 0.85, cex.lab = 0.95)
  graphics::plot.new()
  graphics::plot.window(xlim, ylim, log = log)
  yt <- graphics::axTicks(2)
  xt <- graphics::axTicks(1)
  graphics::abline(h = yt, col = .pal[["grid"]], lwd = 1)
  graphics::axis(1, at = xt, labels = .lab_num(xt), col = .pal[["axis"]],
                 col.ticks = .pal[["axis"]], lwd = 1)
  graphics::axis(2, at = yt, labels = if (ypct) paste0(round(100 * yt), "%") else .lab_num(yt), lwd = 0)
  graphics::title(xlab = xlab, ylab = ylab)
  if (!is.null(main)) graphics::mtext(main, side = 3, line = 2.1, adj = 0, cex = 1.05,
                                      col = .pal[["ink"]], font = 2)
  if (!is.null(sub)) graphics::mtext(sub, side = 3, line = 0.8, adj = 0, cex = 0.82,
                                     col = .pal[["ink2"]])
}

.dot <- function(x, y, col = .pal[["s1"]]) {
  graphics::points(x, y, pch = 21, bg = col, col = "white", cex = 1.6, lwd = 2)
}

.legend <- function(pos, labs, cols, lty = 1, lwd = 2) {
  graphics::legend(pos, legend = labs, col = cols, lty = lty, lwd = lwd, cex = 0.85,
                   bty = "o", box.col = NA, bg = grDevices::adjustcolor("white", 0.85),
                   text.col = .pal[["ink2"]], inset = c(0.01, 0.02), seg.len = 1.6, xpd = TRUE)
}

.safe <- function(f) function(...) suppressWarnings(tryCatch(f(...), error = function(e) NA_real_))

`%||%` <- function(a, b) if (is.null(a)) b else a

# Benchmark effect sizes on the power_fun's own scale (or NULL).
.bench_on_axis <- function(x) {
  ax <- x$es_axis
  if (is.null(x$es$type) || is.null(ax) || !identical(ax$symbol, x$es$symbol)) return(NULL)
  if (!isTRUE(all.equal(abs(ax$value), abs(x$es$value)))) return(NULL)
  cut <- .bench[[x$es$type]][[1]]$cut
  cut <- cut[intersect(c("small", "medium", "large"), names(cut))]
  if (ax$ratio && ax$value < 1) cut <- 1 / cut
  if (!ax$ratio && ax$value < ax$null) cut <- -cut
  cut[cut > ax$lim[1] & cut < ax$lim[2]]
}

.es_range <- function(ax) {
  v <- ax$value
  r <- if (ax$ratio) sort(exp(log(v) * c(1 / 3, 3))) else sort(ax$null + (v - ax$null) * c(1 / 3, 3))
  eps <- 1e-3 * max(1, abs(diff(r)))
  c(max(r[1], ax$lim[1] + eps), min(r[2], ax$lim[2] - eps))
}

#' Plot a sample size calculation
#'
#' * `"power"`: power as a function of the total sample size, for the chosen
#'   effect size and, in gray, Cohen's small, medium and large benchmarks
#'   (like G*Power's X-Y plot).
#' * `"effect"`: required sample size as a function of the effect size.
#' * `"dist"`: the H0 and H1 sampling distributions with the critical value,
#'   alpha (H0 tail) and beta (H1 below the critical value), as in the G*Power
#'   main window.
#' * `"curve"`: for precision-based formulas, the sample size against the
#'   margin of error, population size or prevalence.
#' * `"heatmap"`: for [ss_diagnostic()], the sample size over a grid of
#'   sensitivity and specificity values.
#'
#' @param x An `ssc` object.
#' @param type Plot type (see Details); the default depends on `x`.
#' @param restore Restore the graphics parameters on exit (default). Use
#'   `FALSE` to keep the plot's coordinate system, for example for hover
#'   events in an interactive Shiny plot.
#' @param ... Ignored.
#' @return `x`, invisibly. Called for its side effect (a plot).
#' @examples
#' x <- ss_ttest_ind(d = 0.5)
#' plot(x)
#' plot(x, "dist")
#' plot(ss_proportion(population = 2000))
#' @export
plot.ssc <- function(x, type = NULL, restore = TRUE, ...) {
  if (is.null(type)) type <- if (!is.null(x$power_fun)) "power" else if (!is.null(x$curve)) "curve" else "none"
  type <- match.arg(type, c("power", "effect", "dist", "curve", "heatmap", "none"))
  if (restore) {
    op <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(op))
  }
  switch(type,
         power = .plot_power(x), effect = .plot_effect(x), dist = .plot_dist(x),
         curve = .plot_curve(x), heatmap = .plot_heatmap(x),
         none = {
           graphics::plot.new()
           graphics::text(0.5, 0.5, "No plot for this calculation.", col = .pal[["ink2"]])
         })
  invisible(x)
}

.plot_power <- function(x) {
  if (is.null(x$power_fun)) stop("This calculation has no power function.", call. = FALSE)
  pf <- .safe(if (!is.null(x$plot_fun)) x$plot_fun else x$power_fun)
  n0 <- x$n
  ns <- unique(round(seq(max(3, ceiling(n0 / 12)), max(2.2 * n0, n0 + 20), length.out = 70)))
  main_y <- vapply(ns, function(n) pf(n), 0)
  b <- .bench_on_axis(x)
  b <- b[abs(b - x$es_axis$value) > 0.01 * abs(x$es_axis$value)]
  bench_y <- lapply(b, function(e) vapply(ns, function(n) pf(n, e), 0))
  ok <- is.finite(main_y)
  .canvas(range(ns), c(0, 1), main = "Power by total sample size",
          sub = .asc(sprintf("%s | target power %s", x$name, format(x$target))),
          xlab = "Total sample size (N)", ylab = quote("Power" ~ (1 - beta)), ypct = TRUE)
  for (i in seq_along(bench_y)) {
    yy <- bench_y[[i]]
    if (!any(is.finite(yy))) next
    graphics::lines(ns[is.finite(yy)], yy[is.finite(yy)], col = .pal[["bench"]], lwd = 1.5)
    j <- which(is.finite(yy) & yy >= x$target)[1]
    if (is.na(j)) {
      j <- max(which(is.finite(yy)))
      graphics::text(ns[j], yy[j], names(b)[i], pos = 3, cex = 0.72, col = .pal[["ink2"]], offset = 0.3)
    } else {
      graphics::text(ns[j], yy[j], names(b)[i], pos = 2, cex = 0.72, col = .pal[["ink2"]], offset = 0.4)
    }
  }
  graphics::abline(h = x$target, col = .pal[["ink2"]], lty = 2, lwd = 1)
  graphics::lines(ns[ok], main_y[ok], col = .pal[["s1"]], lwd = 2.5)
  .dot(n0, x$power)
  graphics::text(n0, x$power - 0.07, sprintf("N = %s (power %.3f)", .n_fmt(n0), x$power), pos = 4,
                 cex = 0.8, col = .pal[["ink"]], offset = 0.7)
  me <- bquote("Yours:" ~ .(.sym_expr(x$es_axis$symbol)) == .(.lab_num(x$es_axis$value)))
  if (length(bench_y)) {
    .legend("right", as.expression(list(me, "Cohen's benchmarks", "Target power")),
            c(.pal[["s1"]], .pal[["bench"]], .pal[["ink2"]]), lty = c(1, 1, 2), lwd = c(2.5, 1.5, 1))
  } else {
    .legend("right", as.expression(list(me, "Target power")), c(.pal[["s1"]], .pal[["ink2"]]),
            lty = c(1, 2), lwd = c(2.5, 1))
  }
}

.plot_effect <- function(x) {
  if (is.null(x$power_fun)) stop("This calculation has no power function.", call. = FALSE)
  pf <- .safe(if (!is.null(x$plot_fun)) x$plot_fun else x$power_fun)
  ax <- x$es_axis
  r <- .es_range(ax)
  es <- if (ax$ratio) exp(seq(log(r[1]), log(r[2]), length.out = 24)) else seq(r[1], r[2], length.out = 24)
  es <- es[abs(es - ax$null) > 1e-6]
  scale <- function(e) if (ax$ratio) log(e) else e - ax$null
  ns <- vapply(es, function(e) {
    st <- x$n * (scale(ax$value) / scale(e))^2
    suppressWarnings(tryCatch(.min_n(function(n) pf(n, e), x$target, lo = 2, start = st, max_n = 1e6),
                              error = function(err) NA_real_))
  }, 0)
  ok <- is.finite(ns)
  sym <- .sym_expr(ax$symbol)
  .canvas(range(es), c(0, max(ns[ok], x$n) * 1.08), main = "Required sample size by effect size",
          sub = .asc(sprintf("%s | power %s", x$name, format(x$target))),
          xlab = bquote("Effect size" ~ .(sym)), ylab = "Total sample size (N)",
          log = if (ax$ratio) "x" else "")
  graphics::lines(es[ok], ns[ok], col = .pal[["s1"]], lwd = 2.5)
  .dot(ax$value, x$n)
  graphics::text(ax$value, x$n + 0.07 * max(ns[ok], x$n), bquote(.(sym) == .(.lab_num(ax$value)) * ", N = " * .(.n_fmt(x$n))),
                 pos = 4, cex = 0.8, col = .pal[["ink"]], offset = 0.7)
}

# Density of the sample correlation for plotting (quadrature over chi-square).
.dcor <- function(r, rho, n) {
  df <- n - 2
  tt <- r * sqrt(df / (1 - r^2))
  jac <- sqrt(df) / (1 - r^2)^1.5
  if (rho == 0) return(stats::dt(tt, df) * jac)
  v <- stats::qchisq((seq_len(200) - 0.5) / 200, n - 1)
  th <- rho / sqrt(1 - rho^2)
  vapply(seq_along(r), function(i) mean(suppressWarnings(stats::dt(tt[i], df, th * sqrt(v)))) * jac[i], 0)
}

.plot_dist <- function(x) {
  d <- x$dist
  if (is.null(d)) stop("This calculation has no sampling distribution to plot.", call. = FALSE)
  two <- isTRUE(d$tails == 2)
  if (d$family == "t") {
    xs <- seq(min(-d$crit - 1.5, d$ncp - 4), max(d$crit + 1.5, d$ncp + 4), length.out = 400)
    h0 <- stats::dt(xs, d$df)
    h1 <- suppressWarnings(stats::dt(xs, d$df, d$ncp))
    crit <- if (two) c(-d$crit, d$crit) else d$crit
    lab <- "t"
  } else if (d$family %in% c("F", "chisq")) {
    q <- if (d$family == "F") stats::qf(0.999, d$df1, d$df2, d$ncp) else stats::qchisq(0.999, d$df, d$ncp)
    xs <- seq(1e-3, max(q, d$crit * 1.6), length.out = 400)
    if (d$family == "F") {
      h0 <- stats::df(xs, d$df1, d$df2)
      h1 <- stats::df(xs, d$df1, d$df2, d$ncp)
    } else {
      h0 <- stats::dchisq(xs, d$df)
      h1 <- stats::dchisq(xs, d$df, d$ncp)
    }
    crit <- d$crit
    two <- FALSE
    lab <- if (d$family == "F") "F" else quote(chi^2)
  } else if (d$family == "z") {
    s1 <- d$s1 %||% 1
    xs <- seq(min(-4, d$m1 - 4 * s1), max(4, d$m1 + 4 * s1), length.out = 400)
    h0 <- stats::dnorm(xs)
    h1 <- stats::dnorm(xs, d$m1, s1)
    crit <- if (two) c(-d$crit, d$crit) else sign(d$m1 + 1e-12) * d$crit
    lab <- "z"
  } else {
    se <- 1 / sqrt(max(d$n - 3, 1))
    ctr <- c(d$rho0, d$rho)
    xs <- seq(max(-0.999, tanh(atanh(min(ctr)) - 4.5 * se)),
              min(0.999, tanh(atanh(max(ctr)) + 4.5 * se)), length.out = 300)
    h0 <- .dcor(xs, d$rho0, d$n)
    h1 <- .dcor(xs, d$rho, d$n)
    crit <- d$crit
    lab <- "r"
  }
  h0[!is.finite(h0)] <- NA
  h1[!is.finite(h1)] <- NA
  keep <- xs > min(crit) / 3 | d$family %in% c("t", "z", "r")
  ymax <- 1.15 * max(c(h1, h0[keep]), na.rm = TRUE)
  crit_txt <- paste(formatC(crit, digits = 4, format = "fg"), collapse = " and ")
  .canvas(range(xs), c(0, ymax), main = "Sampling distributions under H0 and H1",
          sub = bquote(.(.asc(x$name)) * " | critical " * .(lab) * " = " * .(crit_txt)),
          xlab = bquote("Test statistic" ~ .(lab)), ylab = "Density")
  shade <- function(sel, h, col) {
    sel <- sel & !is.na(h)
    if (!any(sel)) return(invisible())
    runs <- split(which(sel), cumsum(c(1, diff(which(sel)) != 1)))
    for (r in runs) graphics::polygon(c(xs[r[1]], xs[r], xs[r[length(r)]]), c(0, h[r], 0),
                                      col = .wash(col, 0.28), border = NA)
  }
  rej <- if (length(crit) == 2) xs <= crit[1] | xs >= crit[2] else if (crit[1] >= 0) xs >= crit else xs <= crit
  if (identical(lab, "r") && length(crit) == 1 && d$rho < d$rho0) rej <- xs <= crit
  shade(!rej, h1, .pal[["s2"]])
  shade(rej, h0, .pal[["s1"]])
  graphics::lines(xs, h0, col = .pal[["s1"]], lwd = 2.2)
  graphics::lines(xs, h1, col = .pal[["s2"]], lwd = 2.2)
  graphics::abline(v = crit, col = .pal[["ink2"]], lwd = 1)
  graphics::legend("topright", legend = c(expression(H[0] ~ "distribution"), expression(H[1] ~ "distribution"),
                                          expression(alpha * ": rejecting a true " * H[0]),
                                          expression(beta * ": missing a true effect")),
                   col = c(.pal[["s1"]], .pal[["s2"]], .wash(.pal[["s1"]], 0.45), .wash(.pal[["s2"]], 0.45)),
                   lty = c(1, 1, NA, NA), lwd = c(2.2, 2.2, NA, NA), pch = c(NA, NA, 15, 15),
                   pt.cex = 2, cex = 0.85, text.col = .pal[["ink2"]], bty = "o", box.col = NA,
                   bg = grDevices::adjustcolor("white", 0.85), inset = c(0.01, 0.02), seg.len = 1.6)
}

.plot_curve <- function(x) {
  cv <- x$curve
  if (is.null(cv)) stop("This calculation has no curve to plot.", call. = FALSE)
  lg <- isTRUE(cv$log)
  xs <- if (lg) exp(seq(log(cv$range[1]), log(cv$range[2]), length.out = 120)) else
    seq(cv$range[1], cv$range[2], length.out = 120)
  ys <- vapply(xs, function(v) as.numeric(cv$fun(v)), 0)
  xl <- .asc(cv$xlab)
  .canvas(range(xs), c(0, max(ys, x$n, na.rm = TRUE) * 1.08), main = "Sample size curve",
          sub = .asc(x$name), xlab = xl, ylab = "Sample size (n)", log = if (lg) "x" else "")
  graphics::lines(xs, ys, col = .pal[["s1"]], lwd = 2.5)
  .dot(cv$x, x$n)
  up <- utils::tail(ys, 1) > ys[1]
  graphics::text(cv$x, x$n + (if (up) -0.07 else 0.07) * max(ys, x$n, na.rm = TRUE),
                 sprintf("%s = %s, n = %s", xl, .lab_num(cv$x), .n_fmt(x$n)), pos = 4,
                 cex = 0.8, col = .pal[["ink"]], offset = 0.7)
}

.plot_heatmap <- function(x) {
  g <- x$curve$grid
  if (is.null(g)) stop("Only available for ss_diagnostic().", call. = FALSE)
  se <- seq(0.60, 0.95, 0.05)
  sp <- seq(0.60, 0.95, 0.05)
  m <- outer(se, sp, Vectorize(g))
  br <- unique(stats::quantile(m, seq(0, 1, length.out = length(.seq_ramp) + 1)))
  if (length(br) < 2) br <- c(m[1] - 0.5, m[1] + 0.5)
  col <- .seq_ramp[seq_len(length(br) - 1)]
  graphics::par(mar = c(4.3, 5, 3.6, 1.4), mgp = c(2.7, 0.55, 0), las = 1, tcl = -0.2,
                col.axis = .pal[["ink2"]], col.lab = .pal[["ink2"]], cex.axis = 0.85)
  graphics::image(sp, se, t(m), breaks = br, col = col, axes = FALSE, xlab = "Expected specificity",
                  ylab = "Expected sensitivity")
  graphics::axis(1, at = sp, labels = paste0(round(100 * sp), "%"), lwd = 0)
  graphics::axis(2, at = se, labels = paste0(round(100 * se), "%"), lwd = 0)
  graphics::abline(v = sp[-1] - 0.025, h = se[-1] - 0.025, col = "white", lwd = 2)
  dark <- m >= br[ceiling(length(br) / 2)]
  for (i in seq_along(se)) graphics::text(sp, se[i], .n_fmt(m[i, ]), cex = 0.72,
                                          col = ifelse(dark[i, ], "white", .pal[["ink"]]))
  s_in <- min(0.95, max(0.60, round(x$inputs[["Expected sensitivity Se"]] / 0.05) * 0.05))
  p_in <- min(0.95, max(0.60, round(x$inputs[["Expected specificity Sp"]] / 0.05) * 0.05))
  graphics::rect(p_in - 0.025, s_in - 0.025, p_in + 0.025, s_in + 0.025, border = .pal[["s2"]], lwd = 3)
  graphics::mtext("Total sample size by sensitivity and specificity", side = 3, line = 2.1, adj = 0,
                  cex = 1.05, col = .pal[["ink"]], font = 2)
  graphics::mtext(.asc(sprintf("Outlined: your inputs (nearest grid cell) | %s", x$inputs[["Design"]])),
                  side = 3, line = 0.8, adj = 0, cex = 0.82, col = .pal[["ink2"]])
}

#' Plot a study plan
#'
#' * `"analyses"`: the sample size required by each planned analysis; the
#'   governing (largest) one is highlighted.
#' * `"steps"`: the sample size after each adjustment.
#' * `"strata"`: the allocation per stratum.
#'
#' @param x An `ssc_plan` object.
#' @param type `"analyses"`, `"steps"` or `"strata"`.
#' @param restore Restore the graphics parameters on exit (default). Use
#'   `FALSE` to keep the plot's coordinate system, for example for hover
#'   events in an interactive Shiny plot.
#' @param ... Ignored.
#' @return `x`, invisibly.
#' @examples
#' p <- ss_plan(ss_anova_oneway(), ss_regression(), attrition = 0.1)
#' plot(p)
#' plot(p, "steps")
#' @export
plot.ssc_plan <- function(x, type = c("analyses", "steps", "strata"), restore = TRUE, ...) {
  type <- match.arg(type)
  if (restore) {
    op <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(op))
  }
  if (type == "strata" && is.null(x$allocation)) type <- "steps"
  if (type == "analyses") {
    v <- x$required
    labs <- .calc_labels(x)
    cols <- ifelse(seq_along(v) == x$governing, .pal[["s1"]], .pal[["bench"]])
    main <- "Required sample size by planned analysis"
    sub <- if (length(v) > 1) "Highlighted: the largest requirement, which governs the study"
  } else if (type == "steps") {
    v <- x$steps$n
    labs <- x$steps$step
    cols <- rep(.pal[["s1"]], length(v))
    main <- "Sample size after each adjustment"
    sub <- sprintf("Final N = %s", .n_fmt(x$n))
  } else {
    a <- x$allocation
    v <- a$n
    labs <- a$stratum
    cols <- ifelse(grepl("minimum|census", a$note), .pal[["s2"]], .pal[["s1"]])
    main <- "Allocation by stratum"
    sub <- "Proportional allocation after all other adjustments"
  }
  wrap <- vapply(.asc(labs), function(s) paste(strwrap(s, 34), collapse = "\n"), "")
  width <- max(nchar(unlist(strsplit(wrap, "\n"))))
  left <- max(8, 0.55 * width)
  # simplified: wraps on an average glyph width of 0.5 em, which fits the sans fonts of R's devices;
  # an unusually wide font could still overrun the right edge.
  note <- if (type == "strata" && any(grepl("minimum|census", x$allocation$note)))
    strwrap(paste("Note: orange bars are strata raised to the minimum per stratum, or sampled in full",
                  "(census) because the stratum has fewer members than its allocation."),
            floor((graphics::par("fin")[1] - 0.3) / (0.36 * graphics::par("ps") / 72)))
  graphics::par(mar = c(3.2 + 0.95 * length(note), left, 3.6, 4), mgp = c(2, 0.5, 0), las = 1,
                col.axis = .pal[["ink2"]], cex.axis = 0.82)
  k <- length(v)
  # bar i spans (1.04 i - 0.4, 1.04 i): a 0.64 gap (space x width) before each 0.4-wide bar
  y <- graphics::barplot(rev(v), horiz = TRUE, names.arg = rev(wrap), col = rev(cols), border = NA,
                         space = 1.6, width = 0.4, xlim = c(0, max(v) * 1.18), axes = FALSE,
                         ylim = c(0, 1.04 * k + 0.64))
  graphics::abline(v = graphics::axTicks(1), col = .pal[["grid"]], lwd = 1)
  graphics::barplot(rev(v), horiz = TRUE, col = rev(cols), border = NA, space = 1.6, width = 0.4,
                    add = TRUE, axes = FALSE, names.arg = rep("", k))
  graphics::axis(1, lwd = 0, labels = .lab_num(graphics::axTicks(1)), at = graphics::axTicks(1))
  graphics::text(rev(v), y, .n_fmt(rev(v)), pos = 4, cex = 0.8, col = .pal[["ink"]], xpd = TRUE)
  # titles and note start at the figure's left edge, so long category labels cannot push them off the right
  x0 <- graphics::grconvertX(0.02, "nfc", "user")
  graphics::mtext(main, side = 3, line = 2.1, adj = 0, at = x0, cex = 1.05, col = .pal[["ink"]], font = 2)
  graphics::mtext(sub, side = 3, line = 0.8, adj = 0, at = x0, cex = 0.82, col = .pal[["ink2"]])
  for (i in seq_along(note))
    graphics::mtext(note[i], side = 1, line = 2.3 + 0.95 * (i - 1), adj = 0, at = x0, cex = 0.72,
                    col = .pal[["ink2"]])
  invisible(x)
}
