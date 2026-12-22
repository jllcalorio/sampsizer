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
    format(signif(v, 3), trim = TRUE, drop0trailing = TRUE, scientific = FALSE)
}

# Ticks for a log axis spanning less than a decade, where R's own ticks can leave the low end
# unlabelled: steps of 1-1.25-1.5-2-2.5-3-4-5-6-8, or pretty() on a very narrow range.
.log_ticks <- function(lim) {
  nice <- outer(c(1, 1.25, 1.5, 2, 2.5, 3, 4, 5, 6, 8), 10^(floor(log10(lim[1])) + 0:1))
  t <- nice[nice >= lim[1] & nice <= lim[2]]
  if (length(t) >= 3) return(t)
  p <- pretty(lim)
  p[p >= lim[1] & p <= lim[2]]
}

# `key`: list(labs, col, lty, lwd, pch), drawn as a legend in a band of its own between the
# subtitle and the plot region, so it never covers the data; one row when it fits the width.
.canvas <- function(xlim, ylim, main = NULL, sub = NULL, xlab = "", ylab = "",
                    log = "", ypct = FALSE, key = NULL) {
  band <- 0
  if (!is.null(key)) {
    n <- length(key$labs)
    # each item's width: symbol, text and the gap to the next item
    w <- graphics::strwidth(key$labs, "inches", 0.82) + 5.5 * graphics::strwidth("0", "inches", 0.82)
    rows <- if (sum(w) <= graphics::par("fin")[1] - 5.4 * graphics::par("csi")) 1 else 2
    band <- 0.3 + 1.1 * rows
  }
  top <- (if (is.null(main)) 1.2 else 3.6) + band
  graphics::par(mar = c(4.3, 5, top, 1.4), mgp = c(2.7, 0.55, 0), tcl = -0.2, las = 1,
                col.axis = .pal[["ink2"]], col.lab = .pal[["ink2"]],
                cex.axis = 0.85, cex.lab = 0.95)
  graphics::plot.new()
  graphics::plot.window(xlim, ylim, log = log, yaxs = "i")
  yt <- graphics::axTicks(2)
  ylabs <- if (ypct) paste0(round(100 * yt), "%") else .lab_num(yt)
  # wide tick labels (e.g. "25,000") push the axis title out so the two never overlap
  wl <- max(graphics::strwidth(ylabs, "inches", 0.85)) / graphics::par("csi")
  if (wl > 1.55) graphics::par(mar = c(4.3, wl + 3.1, top, 1.4), mgp = c(wl + 1.15, 0.55, 0))
  xt <- if (grepl("x", log) && xlim[2] / xlim[1] < 10) .log_ticks(xlim) else graphics::axTicks(1)
  graphics::abline(h = yt, col = .pal[["grid"]], lwd = 1)
  graphics::abline(h = ylim[1], col = .pal[["axis"]], lwd = 1)
  graphics::axis(1, at = xt, labels = .lab_num(xt), lwd = 0, lwd.ticks = 1, col.ticks = .pal[["axis"]])
  graphics::axis(2, at = yt, labels = ylabs, lwd = 0)
  graphics::title(xlab = xlab, ylab = ylab)
  if (!is.null(main)) graphics::mtext(main, side = 3, line = 2.1 + band, adj = 0, cex = 1.05,
                                      col = .pal[["ink"]], font = 2)
  if (!is.null(sub)) graphics::mtext(sub, side = 3, line = 0.8 + band, adj = 0, cex = 0.82,
                                     col = .pal[["ink2"]])
  if (is.null(key)) return(invisible())
  # one legend() per item, filled by column like legend(ncol) but with each column only as wide as
  # its longest item (R >= 4.2 could pass text.width = NA instead)
  cl <-(seq_len(n) - 1) %/% rows + 1
  rw <- (seq_len(n) - 1) %% rows + 1
  left <- graphics::grconvertX(0, "npc", "inches") + c(0, cumsum(tapply(w, cl, max)))[cl]
  base <- graphics::grconvertY(1, "npc", "inches") + (rows - rw) * 0.85 * graphics::par("csi")
  for (i in seq_len(n))
    graphics::legend(graphics::grconvertX(left[i], "inches", "user"), graphics::grconvertY(base[i], "inches", "user"),
                     legend = key$labs[i], col = key$col[i], lty = key$lty[i], lwd = key$lwd[i], pch = key$pch[i],
                     pt.cex = 2, cex = 0.82, bty = "n", text.col = .pal[["ink2"]], seg.len = 1.6,
                     x.intersp = 0.6, xjust = 0, yjust = 0, xpd = TRUE)
}

.dot <- function(x, y, col = .pal[["s1"]]) {
  graphics::points(x, y, pch = 21, bg = col, col = "white", cex = 1.6, lwd = 2)
}

# Writes `lab` beside the point (x0, y0) in the first of `corners` ("ur" = up and right, "lr",
# "ul", "ll"), tried close to the point and then further up or down, whose text box stays inside
# the plot region and clears the lines `xs`, `ys` (NA between lines) and the boxes in `avoid`.
# Returns the box used (inches) invisibly. When no box is clear it writes nothing and returns
# NULL, or with `force` uses the first box inside the region.
.label_at <- function(x0, y0, lab, xs, ys, corners, avoid = list(), force = TRUE, gap = 0.1,
                      cex = 0.8, col = .pal[["ink"]]) {
  ix <- function(v) graphics::grconvertX(v, "user", "inches")
  iy <- function(v) graphics::grconvertY(v, "user", "inches")
  px <- ix(xs)
  py <- iy(ys)
  i <- which(is.finite(px[-length(px)] + py[-length(py)] + px[-1] + py[-1]))
  f <- seq(0, 1, length.out = 10)   # points along each segment, so a steep one cannot slip past a box
  sx <- c(outer(px[i], 1 - f) + outer(px[i + 1], f))
  sy <- c(outer(py[i], 1 - f) + outer(py[i + 1], f))
  rx <- graphics::grconvertX(0:1, "npc", "inches")
  ry <- graphics::grconvertY(0:1, "npc", "inches")
  w <- graphics::strwidth(lab, "inches", cex)
  h <- graphics::strheight(lab, "inches", cex)
  p <- c(ix(x0), iy(y0))
  pad <- 0.03
  boxes <- list()
  for (lift in c(0, 0.25, 0.6)) for (k in corners) {
    l <- if (substr(k, 2, 2) == "r") p[1] + gap else p[1] - gap - w
    b <- if (substr(k, 1, 1) == "u") p[2] + gap + lift else p[2] - gap - lift - h
    boxes[[length(boxes) + 1]] <- c(l, l + w, b, b + h)
  }
  inside <- vapply(boxes, function(b) b[1] >= rx[1] && b[2] <= rx[2] && b[3] >= ry[1] && b[4] <= ry[2], TRUE)
  clear <- vapply(boxes, function(b)
    !any(sx > b[1] - pad & sx < b[2] + pad & sy > b[3] - pad & sy < b[4] + pad) &&
      !any(vapply(avoid, function(a) length(a) == 4 && a[1] < b[2] && b[1] < a[2] && a[3] < b[4] && b[3] < a[4], TRUE)),
    TRUE)
  use <- which(inside & clear)[1]
  if (is.na(use)) {
    if (!force) return(invisible(NULL))
    use <- which(inside)[1]
    if (is.na(use)) use <- 1
  }
  b <- boxes[[use]]
  graphics::text(graphics::grconvertX(b[1], "inches", "user"), graphics::grconvertY(b[3], "inches", "user"),
                 lab, adj = c(0, 0), cex = cex, col = col, xpd = TRUE)
  invisible(b)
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

#' Plot a sample size calculation
#'
#' * `"power"`: power as a function of the total sample size, for the assumed
#'   effect size and, in gray, the small, medium and large benchmarks (Cohen,
#'   1988; Chen et al., 2010, for odds ratios), like G*Power's X-Y plot. A
#'   benchmark that already reaches the target power at the smallest sample
#'   size shown is left out.
#' * `"effect"`: required sample size as a function of the effect size, from
#'   half to three times the assumed distance from the null value.
#' * `"dist"`: the H0 and H1 sampling distributions with the critical value,
#'   alpha (H0 tail) and beta (H1 below the critical value), as in the G*Power
#'   main window.
#' * `"curve"`: for precision-based formulas, the sample size against the
#'   margin of error, population size or prevalence.
#' * `"heatmap"`: for [ss_diagnostic()] without `auc`, the sample size over a
#'   grid of sensitivity and specificity values.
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
  # check before par(), which opens a graphics device
  miss <- switch(type, power = , effect = is.null(x$power_fun), dist = is.null(x$dist), curve = is.null(x$curve),
                 heatmap = is.null(x$curve$grid), none = FALSE)
  if (miss) stop(switch(type, power = , effect = "This calculation has no power function.",
                        dist = "This calculation has no sampling distribution to plot.",
                        curve = "This calculation has no curve to plot.", heatmap = "Only available for the sensitivity and specificity calculation of ss_diagnostic()."),
                 call. = FALSE)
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
  pf <- .safe(if (!is.null(x$plot_fun)) x$plot_fun else x$power_fun)
  n0 <- x$n
  ns <- unique(round(seq(max(3, ceiling(n0 / 12)), max(2.2 * n0, n0 + 20), length.out = 80)))
  main_y <- vapply(ns, function(n) pf(n), 0)
  b <- .bench_on_axis(x)
  # a benchmark within 1% of the assumed effect (2.5% for the rounded eta-squared and R-squared
  # benchmarks, as in interpret_es()) would hide under its line
  tol <- if (isTRUE(x$es$type %in% c("eta2", "R2"))) 0.025 else 0.01
  b <- b[abs(b - x$es_axis$value) > tol * abs(x$es_axis$value)]
  bench_y <- lapply(b, function(e) vapply(ns, function(n) pf(n, e), 0))
  # a benchmark with the target power already at the smallest N shown is a flat line along the top
  low <- vapply(bench_y, function(y) isTRUE(y[is.finite(y)][1] < x$target), TRUE)
  b <- b[low]
  bench_y <- bench_y[low]
  me <- bquote("Assumed" ~ .(.sym_expr(x$es_axis$symbol)) == .(.lab_num(x$es_axis$value)))
  key <- if (length(b)) {
    list(labs = as.expression(list(me, sprintf("Benchmarks (%s)", .bench[[x$es$type]][[1]]$source), "Target power")),
         col = .pal[c("s1", "bench", "ink2")], lty = c(1, 1, 2), lwd = c(2.5, 1.5, 1), pch = NA)
  } else {
    list(labs = as.expression(list(me, "Target power")), col = .pal[c("s1", "ink2")], lty = c(1, 2),
         lwd = c(2.5, 1), pch = NA)
  }
  .canvas(range(ns), c(0, 1.04), main = "Power by total sample size",
          sub = .asc(sprintf("%s | target power %s", x$name, format(x$target))),
          xlab = "Total sample size (N)", ylab = quote("Power" ~ (1 - beta)), ypct = TRUE, key = key)
  for (yy in bench_y) graphics::lines(ns, yy, col = .pal[["bench"]], lwd = 1.5)
  graphics::abline(h = x$target, col = .pal[["ink2"]], lty = 2, lwd = 1)
  ok <- is.finite(main_y)
  graphics::lines(ns[ok], main_y[ok], col = .pal[["s1"]], lwd = 2.5)
  .dot(n0, x$power)
  # the labels keep clear of every curve and of the target line
  xs <- c(ns, unlist(lapply(bench_y, function(y) c(NA, ns))), NA, range(ns))
  ys <- c(main_y, unlist(lapply(bench_y, function(y) c(NA, y))), NA, x$target, x$target)
  used <- list(.label_at(n0, x$power, sprintf("N = %s (power %.3f)", .n_fmt(n0), x$power), xs, ys,
                         c("lr", "ul", "ur", "ll")))
  for (i in seq_along(b)) {
    yy <- bench_y[[i]]
    j <- which(is.finite(yy) & yy >= x$target)[1]
    if (is.na(j)) {
      j <- max(which(is.finite(yy)))
      at <- c(ns[j], yy[j])   # never reaches the target: the end of the line
    } else {
      at <- c(if (j > 1 && is.finite(yy[j - 1])) stats::approx(yy[j - 1:0], ns[j - 1:0], x$target)$y else ns[j],
              x$target)
    }
    used[[i + 1]] <- .label_at(at[1], at[2], names(b)[i], xs, ys, c("ul", "lr", "ll"), avoid = used,
                               force = FALSE, gap = 0.05, cex = 0.72, col = .pal[["ink2"]])
  }
}

.plot_effect <- function(x) {
  pf <- .safe(if (!is.null(x$plot_fun)) x$plot_fun else x$power_fun)
  ax <- x$es_axis
  dist <- function(e) if (ax$ratio) log(e) else e - ax$null
  # half to three times the assumed distance from the null, evenly spaced on the log of that
  # distance (N changes by a similar factor between neighbours) and through the assumed value itself
  f <- exp(c(seq(log(0.5), 0, length.out = 18), seq(0, log(3), length.out = 24)[-1]))
  es <- if (ax$ratio) exp(dist(ax$value) * f) else ax$null + dist(ax$value) * f
  ns <- vapply(seq_along(es), function(i) {
    e <- es[i]
    if (f[i] == 1) return(as.numeric(x$n))   # the calculation's own N, with its rounding to equal groups
    if (!(e > ax$lim[1] && e < ax$lim[2])) return(NA_real_)
    suppressWarnings(tryCatch(.min_n(function(n) pf(n, e), x$target, lo = 2, start = x$n / f[i]^2, max_n = 1e6),
                              error = function(err) NA_real_))
  }, 0)
  k <- .n_equal(list(groups = x$groups))
  ns <- k * ceiling(ns / k)   # whole equal groups, as in the calculation itself
  ok <- is.finite(ns)
  if (sum(ok) < 2) stop("No required sample sizes could be computed around this effect size.", call. = FALSE)
  sym <- .sym_expr(ax$symbol)
  .canvas(range(es[ok]), c(0, 1.08 * max(ns[ok])), main = "Required sample size by effect size",
          sub = .asc(sprintf("%s | power %s", x$name, format(x$target))),
          xlab = bquote("Effect size" ~ .(sym)), ylab = "Total sample size (N)",
          log = if (ax$ratio) "x" else "")
  graphics::lines(es[ok], ns[ok], col = .pal[["s1"]], lwd = 2.5)
  .dot(ax$value, x$n)
  .label_at(ax$value, x$n, bquote(.(sym) == .(.lab_num(ax$value)) * ", N = " * .(.n_fmt(x$n))),
            es[ok], ns[ok], c("ur", "ll", "lr", "ul"))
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
  rej <- if (length(crit) == 2) xs <= crit[1] | xs >= crit[2] else if (crit[1] >= 0) xs >= crit else xs <= crit
  if (identical(lab, "r") && length(crit) == 1 && d$rho < d$rho0) rej <- xs <= crit
  keep <- xs > min(crit) / 3 | d$family %in% c("t", "z", "r")
  ymax <- 1.06 * max(c(h1, h0[keep]), na.rm = TRUE)
  f4 <- function(v) trimws(formatC(v, digits = 4, format = "fg"))
  rule <- if (length(crit) == 2) {
    if (isTRUE(all.equal(crit[1], -crit[2]))) bquote("|" * .(lab) * "|" > .(f4(crit[2]))) else
      bquote(.(lab) < .(f4(crit[1])) ~ "or" ~ .(lab) > .(f4(crit[2])))
  } else if (isTRUE(rej[length(rej)])) bquote(.(lab) > .(f4(crit))) else bquote(.(lab) < .(f4(crit)))
  key <- list(labs = expression(H[0] ~ "distribution", H[1] ~ "distribution",
                                alpha * ": rejecting a true " * H[0], beta * ": missing a true effect"),
              col = c(.pal[["s1"]], .pal[["s2"]], .wash(.pal[["s1"]], 0.45), .wash(.pal[["s2"]], 0.45)),
              lty = c(1, 1, NA, NA), lwd = c(2.2, 2.2, NA, NA), pch = c(NA, NA, 15, 15))
  .canvas(range(xs), c(0, ymax), main = quote(bold("Sampling distributions under" ~ H[0] ~ "and" ~ H[1])),
          sub = bquote(.(.asc(x$name)) * " | reject " * H[0] * " if " * .(rule)),
          xlab = bquote("Test statistic" ~ .(lab)), ylab = "Density", key = key)
  shade <- function(sel, h, col) {
    sel <- sel & !is.na(h)
    if (!any(sel)) return(invisible())
    runs <- split(which(sel), cumsum(c(1, diff(which(sel)) != 1)))
    for (r in runs) graphics::polygon(c(xs[r[1]], xs[r], xs[r[length(r)]]), c(0, h[r], 0),
                                      col = .wash(col, 0.28), border = NA)
  }
  shade(!rej, h1, .pal[["s2"]])
  shade(rej, h0, .pal[["s1"]])
  graphics::lines(xs, h0, col = .pal[["s1"]], lwd = 2.2)
  graphics::lines(xs, h1, col = .pal[["s2"]], lwd = 2.2)
  graphics::abline(v = crit, col = .pal[["ink2"]], lwd = 1)
}

.plot_curve <- function(x) {
  cv <- x$curve
  lg <- isTRUE(cv$log)
  xs <- if (lg) exp(seq(log(cv$range[1]), log(cv$range[2]), length.out = 120)) else
    seq(cv$range[1], cv$range[2], length.out = 120)
  ys <- vapply(xs, function(v) as.numeric(cv$fun(v)), 0)
  # the curve's xlab is a name and a symbol, e.g. "Margin of error e"
  nm <- sub(" [^ ]+$", "", .asc(cv$xlab))
  sym <- as.name(sub(".* ", "", .asc(cv$xlab)))
  .canvas(range(xs), c(0, 1.08 * max(ys, x$n, na.rm = TRUE)), main = paste("Required sample size by", tolower(nm)),
          sub = .asc(x$name), xlab = bquote(.(nm) ~ .(sym)), ylab = "Sample size (n)", log = if (lg) "x" else "")
  graphics::lines(xs, ys, col = .pal[["s1"]], lwd = 2.5)
  .dot(cv$x, x$n)
  .label_at(cv$x, x$n, bquote(.(sym) == .(.lab_num(cv$x)) * ", n = " * .(.n_fmt(x$n))), xs, ys,
            if (isTRUE(utils::tail(ys, 1) > ys[1])) c("lr", "ul", "ur", "ll") else c("ur", "ll", "lr", "ul"))
}

.plot_heatmap <- function(x) {
  g <- x$curve$grid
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
  # white numbers only on the three darkest blues; dark ones contrast more with the lighter cells
  shade <- matrix(findInterval(m, br, rightmost.closed = TRUE, all.inside = TRUE), nrow(m))
  for (i in seq_along(se)) graphics::text(sp, se[i], .n_fmt(m[i, ]), cex = 0.72,
                                          col = ifelse(shade[i, ] >= 5, "white", .pal[["ink"]]))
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
#' * `"strata"`: the allocation per stratum; strata raised to the minimum per
#'   stratum, or sampled in full, are highlighted and labelled.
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
    vlab <- .n_fmt(v)
    main <- "Required sample size by planned analysis"
    sub <- if (length(v) > 1) "Highlighted: the largest requirement, which governs the study"
  } else if (type == "steps") {
    v <- x$steps$n
    labs <- x$steps$step
    cols <- rep(.pal[["s1"]], length(v))
    vlab <- .n_fmt(v)
    main <- "Sample size after each adjustment"
    sub <- sprintf("Final N = %s", .n_fmt(x$n))
  } else {
    a <- x$allocation
    v <- a$n
    labs <- a$stratum
    why <- ifelse(grepl("census", a$note), "whole stratum", ifelse(grepl("minimum", a$note), "raised to the minimum", ""))
    cols <- ifelse(nzchar(why), .pal[["s2"]], .pal[["s1"]])
    vlab <- paste0(.n_fmt(v), ifelse(nzchar(why), paste0(" (", why, ")"), ""))
    main <- "Allocation by stratum"
    sub <- paste(if (is.null(a$neyman)) "Proportional" else "Neyman", "allocation after all other adjustments")
  }
  # a long label breaks before its parenthesis first, then wraps at 34 characters
  wrap <- vapply(.asc(labs), function(s) {
    if (nchar(s) > 34) s <- sub(" (", "\n(", s, fixed = TRUE)
    paste(unlist(lapply(strsplit(s, "\n", fixed = TRUE)[[1]], strwrap, 34)), collapse = "\n")
  }, "")
  left <- max(8, max(graphics::strwidth(wrap, "inches", 0.82)) / graphics::par("csi") + 1.5)
  graphics::par(mar = c(3.2, left, 3.6, 4), mgp = c(2, 0.5, 0), las = 1,
                col.axis = .pal[["ink2"]], cex.axis = 0.82)
  # x limit that leaves room for each value label to the right of its bar
  pin <- graphics::par("pin")[1]
  room <- pin + 0.8 * graphics::par("mai")[4] - graphics::strwidth(vlab, "inches", 0.8) - 0.1
  xmax <- max(1.18 * max(v), v * pin / pmax(room, 0.25 * pin))
  k <- length(v)
  # bar i spans (1.04 i - 0.4, 1.04 i): a 0.64 gap (space x width) before each 0.4-wide bar
  y <- graphics::barplot(rev(v), horiz = TRUE, names.arg = rev(wrap), col = rev(cols), border = NA,
                         space = 1.6, width = 0.4, xlim = c(0, xmax), axes = FALSE,
                         ylim = c(0, 1.04 * k + 0.64))
  graphics::abline(v = graphics::axTicks(1), col = .pal[["grid"]], lwd = 1)
  graphics::barplot(rev(v), horiz = TRUE, col = rev(cols), border = NA, space = 1.6, width = 0.4,
                    add = TRUE, axes = FALSE, names.arg = rep("", k))
  graphics::axis(1, lwd = 0, labels = .lab_num(graphics::axTicks(1)), at = graphics::axTicks(1))
  graphics::text(rev(v), y, rev(vlab), pos = 4, cex = 0.8, col = .pal[["ink"]], xpd = TRUE)
  # titles start at the figure's left edge, so long category labels cannot push them off the right
  x0 <- graphics::grconvertX(0.02, "nfc", "user")
  graphics::mtext(main, side = 3, line = 2.1, adj = 0, at = x0, cex = 1.05, col = .pal[["ink"]], font = 2)
  graphics::mtext(sub, side = 3, line = 0.8, adj = 0, at = x0, cex = 0.82, col = .pal[["ink2"]])
  invisible(x)
}
