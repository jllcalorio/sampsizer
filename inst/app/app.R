# sampsizer Shiny app. Launch with sampsizer::run_app().
# app.R holds the machinery; specs.R holds the content of every calculator.

library(shiny)
library(bslib)
library(sampsizer)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Input specifications (used in specs.R) -----------------------------------------
# Choices with a non-ASCII label need setNames(values, labels): R translates argument names to the
# native encoding, so in a C locale c("Kendall's τ" = "kendall") is named "Kendall's <U+03C4>".
num <- function(id, label, value, tip = NULL, min = NA, max = NA, step = 0.01, cond = NULL)
  list(type = "num", id = id, label = label, value = value, tip = tip, min = min,
       max = max, step = step, cond = cond)
sel <- function(id, label, choices, selected = choices[[1]], tip = NULL, cond = NULL)
  list(type = "sel", id = id, label = label, choices = choices, selected = selected,
       tip = tip, cond = cond)
area <- function(id, label, value, tip = NULL, rows = 4, cond = NULL)
  list(type = "area", id = id, label = label, value = value, tip = tip, rows = rows, cond = cond)
txt <- function(id, label, value = "", tip = NULL, cond = NULL, placeholder = NULL)
  list(type = "txt", id = id, label = label, value = value, tip = tip, cond = cond,
       placeholder = placeholder)
note <- function(html, cond = NULL) list(type = "note", html = html, cond = cond)
det <- function(key, label, inputs, calc, help = NULL)
  list(key = key, label = label, inputs = inputs, calc = calc, help = help)

# Parsing helpers for pasted tables ---------------------------------------------
parse_nums <- function(s) {
  s <- trimws(s %||% "")
  if (!nzchar(s)) return(numeric())
  x <- suppressWarnings(as.numeric(strsplit(s, "[,;[:space:]]+")[[1]]))
  if (anyNA(x)) stop("Only numbers can be entered (use '.' for decimals).", call. = FALSE)
  x
}
parse_table <- function(s, square = FALSE) {
  rows <- strsplit(trimws(s %||% ""), "\r?\n")[[1]]
  rows <- rows[nzchar(trimws(rows))]
  if (!length(rows)) stop("The table is empty.", call. = FALSE)
  lst <- lapply(rows, parse_nums)
  len <- lengths(lst)
  if (all(len == len[1])) return(do.call(rbind, lst))
  if (square && identical(as.integer(len), seq_along(len))) {
    k <- length(len)
    m <- diag(k)
    for (i in seq_len(k)) m[i, seq_len(i)] <- lst[[i]]
    m[upper.tri(m)] <- t(m)[upper.tri(m)]
    return(m)
  }
  stop("Every row must have the same number of values.", call. = FALSE)
}
parse_strata <- function(s, with_sd = FALSE) {
  rows <- strsplit(trimws(s %||% ""), "\r?\n")[[1]]
  rows <- trimws(rows[nzchar(trimws(rows))])
  if (!length(rows)) stop("Enter at least one stratum.", call. = FALSE)
  sds <- NULL
  if (with_sd) {   # Neyman allocation: the last column is the SD
    sds <- suppressWarnings(as.numeric(trimws(sub("^.*[,;\t]", "", rows))))
    rows <- trimws(sub("[,;\t][^,;\t]*$", "", rows))
    if (anyNA(sds) || any(sds <= 0) || !all(grepl("[,;\t]", rows)))
      stop("For Neyman allocation each stratum line needs a name, a positive number and a positive SD, e.g. 'Grade 7, 300, 12'.", call. = FALSE)
  }
  val <- suppressWarnings(as.numeric(sub("%$", "", trimws(sub("^.*[,;\t]", "", rows)))))
  nm <- trimws(sub("[,;\t][^,;\t]*$", "", rows))
  if (anyNA(val) || any(val <= 0))
    stop("Each stratum line needs a name and a positive number, e.g. 'Grade 7, 300'.", call. = FALSE)
  nm[!nzchar(nm) | nm == rows] <- paste("Stratum", which(!nzchar(nm) | nm == rows))
  list(values = stats::setNames(val, nm), sd = sds)
}
nz <- function(x) !is.null(x) && length(x) == 1 && !is.na(x)
opt <- function(x) if (nz(x)) x else NULL

fmt_val <- function(x) {
  if (is.character(x)) return(x)
  if (length(x) != 1 || is.na(x)) return("—")
  if (abs(x - round(x)) < 1e-9 && abs(x) < 1e12) return(format(round(x), big.mark = ",", scientific = FALSE))
  format(signif(x, 7), scientific = FALSE, trim = TRUE)
}

# UI helpers ----------------------------------------------------------------------
info <- function(tip) {
  if (is.null(tip)) return(NULL)
  tooltip(tags$span(class = "ss-info", tabindex = "0", role = "button",
                    `aria-label` = "What is this?", "i"),
          HTML(tip), placement = "right")
}
# The last word and the (i) stay together so the icon never wraps onto a line alone.
lab <- function(label, tip = NULL) {
  if (is.null(tip)) return(tags$span(HTML(label)))
  cut <- regexpr("[^ ]+$", label)
  if (grepl("<", label, fixed = TRUE) || cut <= 1) return(tags$span(HTML(label), info(tip)))
  tags$span(HTML(substr(label, 1, cut - 1)),
            tags$span(class = "ss-nowrap", HTML(regmatches(label, cut)), info(tip)))
}
# HTML number inputs step from their `min`; a min that is not a multiple of the
# step makes the arrows produce values such as 0.0501, so such a min is dropped
# (the calculation functions validate the range anyway).
step_min <- function(min, step) {
  if (is.na(min) || abs(min / step - round(min / step)) > 1e-8) NA else min
}

render_input <- function(s, ns, det_modal = NULL, es_id = NULL) {
  if (s$type == "note") {
    el <- div(class = "ss-note", HTML(s$html))
  } else {
    is_es <- !is.null(det_modal) && identical(s$id, es_id)
    l <- if (is_es) NULL else lab(s$label, s$tip)
    el <- switch(s$type,
      num = numericInput(ns(s$id), l, s$value, min = step_min(s$min, s$step), max = s$max,
                         step = s$step, width = "100%"),
      sel = selectInput(ns(s$id), l, s$choices, s$selected, width = "100%"),
      area = textAreaInput(ns(s$id), l, s$value, rows = s$rows, resize = "vertical", width = "100%"),
      txt = textInput(ns(s$id), l, s$value, placeholder = s$placeholder, width = "100%"))
    if (is_es) {
      el <- div(class = "ss-es-field",
                div(class = "ss-es-head",
                    tags$label(`for` = ns(s$id), class = "control-label", lab(s$label, s$tip)),
                    tags$button(type = "button", class = "btn btn-sm btn-outline-primary ss-det-btn",
                                `data-bs-toggle` = "modal", `data-bs-target` = paste0("#", det_modal),
                                title = "Compute the effect size from statistics reported in a study",
                                HTML("Determine &rArr;"))),
                el)
    }
  }
  if (!is.null(s$cond)) conditionalPanel(s$cond, ns = ns, el) else el
}
input_ids <- function(inputs) unlist(lapply(inputs, function(s) if (s$type != "note") s$id))
collect <- function(inputs, input, prefix = "") {
  ids <- input_ids(inputs)
  stats::setNames(lapply(ids, function(i) input[[paste0(prefix, i)]]), ids)
}
# Determine methods may reuse field names, so their inputs get a per-method prefix.
det_prefix <- function(m) paste0(m$key, "__")
det_inputs <- function(m) {
  ids <- input_ids(m$inputs)
  lapply(m$inputs, function(s) {
    if (s$type != "note") s$id <- paste0(det_prefix(m), s$id)
    for (i in ids) if (!is.null(s$cond))
      s$cond <- gsub(paste0("input\\.", i, "\\b"), paste0("input.", det_prefix(m), i), s$cond, perl = TRUE)
    s
  })
}
cap1 <- function(s) paste0(toupper(substr(s, 1, 1)), substring(s, 2))
# kind: "text" copies the target's text; "html" copies a hidden HTML source; "word" copies the
# rendered target with its formulas as MathML. `plain` names the plain-text twin for HTML copies.
copy_btn <- function(target, label, kind = "text", plain = NULL, title = NULL) {
  tags$button(type = "button", class = "btn btn-sm btn-outline-primary ss-copy", title = title,
              `data-target` = target, `data-kind` = kind, `data-plain` = plain, label)
}
hidden_src <- function(id, value) tags$textarea(id = id, class = "ss-hidden", readonly = NA, tabindex = "-1",
                                                `aria-hidden` = "true", value)
linkify <- function(s) {
  s <- htmltools::htmlEscape(s)
  gsub("(https?://[^ ]+[^ .,;)])", "<a href=\"\\1\" target=\"_blank\" rel=\"noopener\">\\1</a>", s)
}
ref_list <- function(refs) tags$ol(class = "ss-refs", lapply(refs, function(r) tags$li(HTML(linkify(r)))))

# Manuscript view with three copies. Word gets the rendered section with the formulas as MathML,
# which Word turns into editable equations. Google Docs cannot import equations, so it gets the
# formulas as pictures and sub/superscripts as text formatting (Unicode text if the browser cannot). `ms(...)` passes its arguments on to manuscript_text().
ms_view <- function(id, ms, extra = NULL) {
  plain <- paste0(id, "_plain")
  tagList(
    div(class = "d-flex gap-2 flex-wrap mb-2 align-items-center",
        copy_btn(id, "Copy for Word", "word", plain,
                 "Paste into Word: headings, tables and references keep their format, and the formulas become editable Word equations."),
        copy_btn(id, "Copy for Google Docs", "docs", plain,
                 "Paste into Google Docs: headings, tables and references keep their format. Google Docs cannot import equations, so the formulas are pasted as pictures."),
        copy_btn(paste0(id, "_latex"), "Copy for LaTeX", "text", NULL,
                 "LaTeX source of this section. Needs \\usepackage{amsmath} and \\usepackage{url} (or hyperref)."),
        extra),
    hidden_src(plain, ms(format = "text")),
    hidden_src(paste0(id, "_docs"), ms(format = "html", math = "unicode")),
    hidden_src(paste0(id, "_latex"), ms(format = "latex")),
    withMathJax(div(id = id, class = "ss-ms-view", HTML(ms(format = "html")))))
}

# Formulas with a glossary of their symbols (per calculation or plan).
formula_view <- function(fo, id) {
  tagList(
    div(class = "d-flex justify-content-end mb-1",
        copy_btn(id, "Copy for LaTeX", title = "The formulas and their symbols as LaTeX source. Needs \\usepackage{amsmath}.")),
    hidden_src(id, fo$latex),
    withMathJax(tagList(
      lapply(fo$blocks, function(b) tagList(
        if (length(fo$blocks) > 1) h6(class = "ss-ftitle", b$title),
        lapply(b$tex, function(t) div(class = "ss-math", HTML(paste0("$$", t, "$$")))))),
      if (nrow(fo$symbols)) tagList(
        h6(class = "ss-ftitle mt-3", "Symbols"),
        tags$table(class = "table table-sm ss-sym", tags$tbody(lapply(seq_len(nrow(fo$symbols)), function(i)
          tags$tr(tags$td(class = "ss-sym-s", HTML(paste0("\\(", fo$symbols$tex[i], "\\)"))),
                  tags$td(fo$symbols$meaning[i])))))))))
}

es_block <- function(r) {
  es <- r$es
  if (is.null(es)) return(NULL)
  if (is.null(es$type)) {
    return(div(class = "ss-es", tags$b("Effect size: "), HTML(es$symbol), " = ", fmt_val(es$value),
               div(class = "text-muted small", "No conventional small/medium/large benchmarks exist for this effect size.")))
  }
  it <- interpret_es(es$value, es$type)
  if (!nrow(it)) return(NULL)
  div(class = "ss-es",
      div(tags$b("Effect size: "), HTML(es$symbol), " = ", fmt_val(signif(es$value, 4)),
          # the value to type into G*Power, which takes f (ANOVA) or f-squared (regression)
          switch(es$type, eta2 = sprintf(" (G*Power's effect size f = %s)", fmt_val(signif(sqrt(es$value / (1 - es$value)), 4))),
                 R2 = sprintf(" (G*Power's effect size f² = %s)", fmt_val(signif(es$value / (1 - es$value), 4))))),
      tags$ul(class = "ss-es-list", lapply(seq_len(nrow(it)), function(i)
        tags$li(span(class = "ss-es-label", cap1(it$label[i])), " — ", it$source[i],
                info(paste("Benchmarks:", it$benchmarks[i]))))))
}

# A slider on the benchmark scale that moves the effect size input (client side).
es_slider <- function(spec, ns) {
  if (is.null(spec$es_type)) return(NULL)
  cuts <- attr(interpret_es(1, spec$es_type), "cuts")[[1]]
  lo <- if (identical(spec$es_type, "or")) 1 else 0
  hi <- spec$es_max
  cuts <- cuts[cuts > lo & cuts < hi]
  pct <- 100 * (cuts - lo) / (hi - lo)
  show <- c(TRUE, diff(pct) > 7)
  v0 <- abs(Filter(function(s) identical(s$id, spec$es_id), spec$inputs)[[1]]$value)
  div(class = "ss-slider",
      div(class = "small text-muted", "Drag along the benchmark scale to change the effect size:"),
      div(class = "ss-ruler",
          div(class = "ss-ruler-track"),
          lapply(seq_along(cuts), function(i) div(
            class = "ss-tick", style = sprintf("left:%.2f%%", pct[i]), title = paste(names(cuts)[i], cuts[i]),
            if (show[i]) span(class = "ss-tick-lab", names(cuts)[i], tags$br(), format(cuts[i])))),
          tags$input(type = "range", class = "ss-range", min = lo, max = hi, step = spec$es_step,
                     value = min(max(v0, lo), hi), `data-target` = ns(spec$es_id),
                     `data-ratio` = if (lo == 1) "1" else "0", `aria-label` = "Effect size slider"),
          span(class = "ss-range-val")))
}

hero <- function(r) {
  sub <- if (is.finite(r$power %||% NA)) sprintf("actual power %.4f", r$power) else r$method
  div(class = "ss-hero",
      div(class = "ss-hero-lab", "Required sample size"),
      div(class = "ss-hero-num", format(r$n, big.mark = ",")),
      div(class = "ss-hero-sub", sub, if (length(r$groups) > 1)
        paste0(" · ", paste(names(r$groups), format(r$groups, big.mark = ","), sep = ": ", collapse = " · "))))
}

# Calculator module ---------------------------------------------------------------
plot_choices <- function(spec) {
  spec$plots %||% stats::setNames(c("power", "effect", "dist"),
                                  c("Power curve", "Sample size by effect size", "Distributions (H₀ vs H₁)"))
}

det_modal_ui <- function(spec, ns) {
  id <- ns("det_modal")
  keys <- vapply(spec$determine, `[[`, "", "key")
  div(class = "modal fade ss-modal", id = id, tabindex = "-1", `aria-labelledby` = paste0(id, "_title"),
      `aria-hidden` = "true", `data-bs-backdrop` = "static",
      div(class = "modal-dialog modal-lg modal-dialog-centered modal-dialog-scrollable",
          div(class = "modal-content",
              div(class = "modal-header",
                  h5(class = "modal-title", id = paste0(id, "_title"), "Determine effect size"),
                  tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "modal", `aria-label` = "Close")),
              div(class = "modal-body",
                  p(class = "small text-muted", HTML(paste0(spec$nav, ": compute the effect size from what a previous study reports, then send it to the main window."))),
                  selectInput(ns("det_method"), "Compute from", stats::setNames(keys, vapply(spec$determine, `[[`, "", "label")),
                              width = "100%"),
                  lapply(spec$determine, function(m) conditionalPanel(
                    sprintf("input.det_method == '%s'", m$key), ns = ns,
                    if (!is.null(m$help)) div(class = "ss-note", HTML(m$help)),
                    div(class = "ss-det-grid", lapply(det_inputs(m), render_input, ns = ns)))),
                  uiOutput(ns("det_result"))),
              div(class = "modal-footer",
                  tags$button(type = "button", class = "btn btn-outline-secondary", `data-bs-dismiss` = "modal", "Cancel"),
                  actionButton(ns("det_go"), "Calculate and transfer to main window", class = "btn-primary")))))
}

calc_ui <- function(spec) {
  ns <- NS(spec$id)
  has_det <- length(spec$determine) > 0
  modal_id <- if (has_det) ns("det_modal")
  div(class = "ss-page",
      div(class = "ss-head",
          h2(HTML(spec$title)),
          div(class = "ss-gpower", HTML(spec$gpower)),
          p(class = "ss-aka", tags$b("Also called in articles: "), HTML(spec$aka)),
          p(class = "ss-when", HTML(spec$when))),
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(5, 7)),
        card(card_header(class = "d-flex justify-content-between align-items-center",
                         span("Input parameters"),
                         actionButton(ns("reset"), "Reset to defaults", class = "btn-sm btn-outline-secondary",
                                      title = "Restore every field of this calculator to its default")),
             card_body(lapply(spec$inputs, render_input, ns = ns, det_modal = modal_id, es_id = spec$es_id))),
        card(card_header(class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
                         span("Output parameters"),
                         div(class = "d-flex gap-2",
                             textInput(ns("label"), NULL, placeholder = "Label (optional), e.g. H1"),
                             actionButton(ns("add"), "Add to study plan", class = "btn-sm btn-primary"))),
             card_body(uiOutput(ns("hero")), uiOutput(ns("out")), uiOutput(ns("es")), es_slider(spec, ns),
                       uiOutput(ns("extra")),
                       if ("power" %in% plot_choices(spec)) div(
                         class = "mt-3 pt-2 border-top",
                         div(class = "d-flex align-items-center gap-2 flex-wrap",
                             tags$label(`for` = ns("fixed_n"), class = "mb-0", lab("Sample size fixed in advance? N =", TIP$fixed_n)),
                             div(style = "width:9em", numericInput(ns("fixed_n"), NULL, NA, min = 1, step = 1, width = "100%"))),
                         uiOutput(ns("fixed_out")))))
      ),
      navset_card_underline(
        nav_panel("Plots",
                  radioButtons(ns("ptype"), NULL, plot_choices(spec), inline = TRUE),
                  plotOutput(ns("plot"), height = "430px",
                             hover = hoverOpts(ns("hover"), delay = 80, delayType = "throttle")),
                  uiOutput(ns("hover_txt"), class = "ss-hover")),
        nav_panel("Where to find the values", div(class = "ss-guide", spec$guide)),
        nav_panel("Formula", uiOutput(ns("formula"))),
        nav_panel("Manuscript text", uiOutput(ns("ms"))),
        nav_panel("References", uiOutput(ns("refs")))
      ),
      if (has_det) det_modal_ui(spec, ns))
}

update_any <- function(inputs, session, id, value) {
  s <- Filter(function(z) identical(z$id, id), inputs)
  if (!length(s)) return(invisible())
  switch(s[[1]]$type,
         sel = updateSelectInput(session, id, selected = as.character(value)),
         area = updateTextAreaInput(session, id, value = value),
         txt = updateTextInput(session, id, value = value),
         updateNumericInput(session, id, value = value))
}

calc_server <- function(spec, plan) moduleServer(spec$id, function(input, output, session) {
  vals <- debounce(reactive(collect(spec$inputs, input)), 350)
  res <- reactive({
    v <- vals()
    validate(need(all(!vapply(v, is.null, TRUE)), "Loading…"))
    tryCatch(spec$calc(v), error = function(e) validate(need(FALSE, paste("Please check the inputs:", conditionMessage(e)))))
  })
  output$hero <- renderUI(hero(res()))
  output$out <- renderUI({
    o <- res()$outputs
    tags$table(class = "table table-sm ss-out", tags$tbody(lapply(names(o), function(nm)
      tags$tr(class = if (grepl("Total sample size|^Sample size$", nm)) "ss-key",
              tags$th(HTML(nm)), tags$td(fmt_val(o[[nm]]))))))
  })
  output$es <- renderUI(es_block(res()))
  output$extra <- renderUI(tagList(if (!is.null(res()$note)) div(class = "ss-note mt-2", tags$b("Note. "), res()$note),
                                    if (!is.null(spec$extra)) spec$extra(res(), vals())))
  output$fixed_out <- renderUI({
    n <- input$fixed_n
    r <- res()
    if (!nz(n)) return(NULL)
    if (is.null(r$power_fun)) return(div(class = "small text-muted", "Power applies to tests only; this calculation is precision-based."))
    if (n < 1 || n != round(n)) return(div(class = "small text-muted", "Enter a whole number of participants."))
    pw <- ss_power(r, n)
    es <- tryCatch(ss_sensitivity(r, n), error = function(e) NA_real_)
    sym <- r$es_axis$symbol
    f <- if (identical(r$es$type, "eta2") && is.finite(es)) sprintf(" (Cohen's f = %s)", fmt_val(signif(sqrt(es / (1 - es)), 4))) else ""
    div(class = "small mt-1",
        if (is.finite(pw)) HTML(sprintf("Power at N = %s: <b>%s</b>.", format(n, big.mark = ","), sprintf("%.3f", pw))) else
          span(class = "text-muted", "Too few participants for this design."),
        if (is.finite(pw)) HTML(if (is.finite(es)) sprintf(" Smallest effect detectable with power %s: <b>%s = %s</b>%s.",
                                                           format(r$target), sym, fmt_val(signif(es, 4)), f) else
          sprintf(" No effect size reaches power %s with this N.", format(r$target))))
  })
  output$plot <- renderPlot({
    r <- res()
    tryCatch(plot(r, input$ptype, restore = FALSE), error = function(e) {
      plot.new()
      text(0.5, 0.5, paste("This plot is not available here:", conditionMessage(e)), col = "#666666")
    })
  }, res = 110)
  output$hover_txt <- renderUI({
    r <- res()
    if (!identical(input$ptype, "power") || is.null(r$power_fun)) return(NULL)
    h <- input$hover
    if (is.null(h)) return(span(class = "text-muted", "Point at the curve to read the power at any sample size."))
    n <- round(h$x)
    p <- suppressWarnings(tryCatch((r$plot_fun %||% r$power_fun)(n), error = function(e) NA))
    if (!is.finite(p)) return(span(class = "text-muted", "Too few participants for this design."))
    span(sprintf("At N = %s, power = %.3f", format(n, big.mark = ","), p))
  })
  output$formula <- renderUI({
    r <- res()
    tagList(formula_view(ss_formulas(r), session$ns("formula_tex")),
            p(class = "mt-3 small text-muted", r$formula$text))
  })
  output$ms <- renderUI({
    r <- res()
    ms_view(session$ns("ms_doc"), function(...) manuscript_text(r, ...),
            span(class = "small text-muted", "For several analyses, attrition, design effect or strata, use Add to study plan."))
  })
  output$refs <- renderUI(ref_list(ss_references(res()$refs)))
  observeEvent(input$add, {
    r <- res()
    p <- plan()
    p[[length(p) + 1]] <- list(calc = r, label = trimws(input$label %||% ""))
    plan(p)
    showNotification(sprintf("Added to the study plan: %s (N = %s). Planned analyses: %d.",
                             r$name, format(r$n, big.mark = ","), length(p)), type = "message")
  })
  observeEvent(input$reset, {
    for (s in spec$inputs) if (s$type != "note") update_any(spec$inputs, session, s$id, if (s$type == "sel") s$selected else s$value)
    for (m in spec$determine) {
      pi <- det_inputs(m)
      for (s in pi) if (s$type != "note") update_any(pi, session, s$id, if (s$type == "sel") s$selected else s$value)
    }
    updateTextInput(session, "label", value = "")
    updateNumericInput(session, "fixed_n", value = NA)
    updateRadioButtons(session, "ptype", selected = plot_choices(spec)[[1]])
    showNotification("Inputs reset to their defaults.", type = "message")
  })
  if (length(spec$determine)) {
    keys <- vapply(spec$determine, `[[`, "", "key")
    det_val <- reactive({
      m <- spec$determine[[match(input$det_method %||% keys[1], keys)]]
      v <- collect(m$inputs, input, det_prefix(m))
      if (any(vapply(v, is.null, TRUE))) return(list(error = "Loading…"))
      tryCatch(m$calc(v), error = function(e) list(error = conditionMessage(e)))
    })
    output$det_result <- renderUI({
      r <- det_val()
      if (!is.null(r$error)) return(div(class = "alert alert-warning py-2 small mt-2", r$error))
      div(class = "ss-det-res", HTML(r$show))
    })
    outputOptions(output, "det_result", suspendWhenHidden = FALSE)
    observeEvent(input$det_go, {
      r <- det_val()
      if (!is.null(r$error)) return(showNotification(r$error, type = "error"))
      if (!is.null(r$value)) update_any(spec$inputs, session, spec$es_id, signif(r$value, 6))
      for (nm in names(r$set)) update_any(spec$inputs, session, nm, if (is.function(r$set[[nm]])) r$set[[nm]](input[[nm]]) else r$set[[nm]])
      session$sendCustomMessage("ss_modal", list(id = session$ns("det_modal"), action = "hide"))
      showNotification("Transferred to the main window.", type = "message")
    })
  }
})

# Study plan page -----------------------------------------------------------------
plan_ui <- function() {
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(5, 7)),
    div(
      card(card_header("1 · Planned analyses"),
           card_body(p(class = "small text-muted", HTML(TIP$plan_intro)),
                     uiOutput("plan_list"),
                     div(class = "d-flex gap-2",
                         actionButton("plan_remove", "Remove selected", class = "btn-sm btn-outline-secondary"),
                         actionButton("plan_clear", "Clear all", class = "btn-sm btn-outline-danger")))),
      card(card_header("2 · Adjustments (applied in this order)"),
           card_body(
             checkboxInput("use_deff", lab("Multi-center or cluster design (design effect)", TIP$deff), width = "100%"),
             conditionalPanel("input.use_deff",
               numericInput("icc", lab("Intracluster correlation coefficient, ICC (ρ)", TIP$icc), 0.05, 0, 0.99, 0.01, width = "100%"),
               radioButtons("deff_mode", NULL, c("I know the average number per center / cluster (m)" = "size",
                                                "The number of centers / clusters is fixed (k)" = "number"), width = "100%"),
               conditionalPanel("input.deff_mode == 'size'",
                                numericInput("m", lab("Average participants per center / cluster, m", TIP$m), 20, 1, step = 1, width = "100%")),
               conditionalPanel("input.deff_mode == 'number'",
                                numericInput("k", lab("Number of centers / clusters, k", TIP$k), 10, 2, step = 1, width = "100%")),
               numericInput("cv", lab("Coefficient of variation of center sizes, CV", TIP$cv), 0, 0, 5, 0.05, width = "100%")),
             checkboxInput("use_attr", lab("Attrition, dropout or non-response", TIP$attr), width = "100%"),
             conditionalPanel("input.use_attr", numericInput("attr", "Expected attrition rate (%)", 10, 0, 95, 1, width = "100%")),
             checkboxInput("use_strata", lab("Stratified allocation (proportional or Neyman)", TIP$strata), width = "100%"),
             conditionalPanel("input.use_strata",
               radioButtons("strata_type", NULL, c("Population size of each stratum" = "sizes",
                                                  "Percentage or proportion of each stratum" = "props"), inline = TRUE, width = "100%"),
               textAreaInput("strata", lab("Strata, one per line: name, value", TIP$strata_tbl),
                             "Grade 7, 300\nGrade 8, 280\nGrade 9, 250\nGrade 10, 30", rows = 5, width = "100%"),
               checkboxInput("neyman", lab("Neyman (optimum) allocation: add each stratum's SD as a third column", TIP$neyman), width = "100%"),
               numericInput("min_stratum", lab("Minimum per stratum (optional)", TIP$min_stratum), NA, 0, step = 1, width = "100%"))
           ))
    ),
    div(
      card(card_header("3 · Target sample size"),
           card_body(uiOutput("plan_hero"), uiOutput("plan_steps"), uiOutput("plan_alloc"),
                     navset_underline(
                       nav_panel("By analysis", plotOutput("plan_plot1", height = "auto")),
                       nav_panel("Adjustment steps", plotOutput("plan_plot2", height = "auto")),
                       nav_panel("Strata", plotOutput("plan_plot3", height = "auto"))))),
      card(card_header("4 · Manuscript text: Sample size calculation"),
           card_body(checkboxGroupInput("ms_parts", NULL, c("Calculation details" = "details", "Formulas" = "formulas",
                                                          "References" = "references"),
                                        selected = c("details", "formulas", "references"), inline = TRUE, width = "100%"),
                     uiOutput("plan_ms")))
    )
  )
}

plan_server <- function(input, output, session, plan) {
  obj <- reactive({
    p <- plan()
    validate(need(length(p) > 0, "No analyses yet. Open a calculator, set its inputs and press 'Add to study plan'. Add one entry per planned analysis (e.g. one-way ANOVA and multiple regression)."))
    labels <- vapply(p, function(z) z$label, "")
    strata <- if (isTRUE(input$use_strata)) tryCatch(parse_strata(input$strata, isTRUE(input$neyman)),
                                                     error = function(e) validate(need(FALSE, conditionMessage(e))))
    deff <- isTRUE(input$use_deff)
    tryCatch(ss_plan(lapply(p, `[[`, "calc"),
                     icc = if (deff) input$icc,
                     cluster_size = if (deff && input$deff_mode == "size") input$m,
                     n_clusters = if (deff && input$deff_mode == "number") input$k,
                     cv = if (deff && nz(input$cv)) input$cv else 0,
                     attrition = if (isTRUE(input$use_attr) && nz(input$attr)) input$attr / 100,
                     strata = strata$values, strata_sd = strata$sd, strata_type = input$strata_type %||% "sizes",
                     min_stratum = opt(input$min_stratum),
                     labels = if (any(nzchar(labels))) labels),
             error = function(e) validate(need(FALSE, conditionMessage(e))))
  })
  output$plan_list <- renderUI({
    p <- plan()
    if (!length(p)) return(div(class = "text-muted", "Nothing added yet."))
    ns <- vapply(p, function(z) z$calc$n, 0)
    gov <- which.max(ns)
    checkboxGroupInput("plan_sel", NULL, width = "100%", choiceValues = as.character(seq_along(p)),
                       choiceNames = lapply(seq_along(p), function(i) span(
                         if (nzchar(p[[i]]$label)) tags$b(p[[i]]$label, ": "), p[[i]]$calc$name,
                         " — ", tags$b(paste0("N = ", format(ns[i], big.mark = ","))),
                         if (i == gov && length(p) > 1) span(class = "badge text-bg-primary ms-1", "largest"))))
  })
  observeEvent(input$plan_remove, {
    i <- as.integer(input$plan_sel)
    if (length(i)) plan(plan()[-i])
  })
  observeEvent(input$plan_clear, plan(list()))
  output$plan_hero <- renderUI({
    x <- obj()
    div(class = "ss-hero",
        div(class = "ss-hero-lab", "Target sample size"),
        div(class = "ss-hero-num", format(x$n, big.mark = ",")),
        div(class = "ss-hero-sub", paste0(if (length(x$calcs) > 1) "governed by: ", x$calcs[[x$governing]]$name)))
  })
  output$plan_steps <- renderUI({
    st <- obj()$steps
    tags$table(class = "table table-sm ss-out ss-steps",
               tags$thead(tags$tr(tags$th("Step"), tags$th(class = "ss-num", "N"), tags$th("How"))),
               tags$tbody(lapply(seq_len(nrow(st)), function(i)
                 tags$tr(tags$td(st$step[i]), tags$td(class = "ss-num", tags$b(format(st$n[i], big.mark = ","))),
                         tags$td(class = "small", st$detail[i])))))
  })
  output$plan_alloc <- renderUI({
    a <- obj()$allocation
    if (is.null(a)) return(NULL)
    ney <- !is.null(a$neyman)
    tagList(h6(if (ney) "Allocation by stratum (Neyman)" else "Allocation by stratum"),
            tags$table(class = "table table-sm ss-out ss-alloc",
                       tags$thead(tags$tr(tags$th("Stratum"), tags$th(class = "ss-num", "Share"), tags$th(class = "ss-num", "Proportional"),
                                          if (ney) tags$th(class = "ss-num", "Neyman"), tags$th(class = "ss-num", "n"), tags$th("Note"))),
                       tags$tbody(lapply(seq_len(nrow(a)), function(i) tags$tr(
                         tags$td(a$stratum[i]), tags$td(class = "ss-num", sprintf("%.1f%%", 100 * a$share[i])),
                         tags$td(class = "ss-num", sprintf("%.1f", a$proportional[i])), if (ney) tags$td(class = "ss-num", sprintf("%.1f", a$neyman[i])),
                         tags$td(class = "ss-num", tags$b(format(a$n[i], big.mark = ","))),
                         tags$td(class = "small", a$note[i])))),
                       tags$tfoot(tags$tr(tags$th("Total"), tags$th(class = "ss-num", sprintf("%.1f%%", 100 * sum(a$share))),
                                          tags$th(class = "ss-num", sprintf("%.1f", sum(a$proportional))),
                                          if (ney) tags$th(class = "ss-num", sprintf("%.1f", sum(a$neyman))),
                                          tags$th(class = "ss-num", format(sum(a$n), big.mark = ",")), tags$th("")))))
  })
  # bar charts grow with their number of bars, so two-line labels never crowd each other
  bars_h <- function(k) max(260, 180 + 46 * k)
  output$plan_plot1 <- renderPlot(plot(obj(), "analyses"), res = 110, height = function() bars_h(length(obj()$calcs)))
  output$plan_plot2 <- renderPlot(plot(obj(), "steps"), res = 110, height = function() bars_h(nrow(obj()$steps)))
  output$plan_plot3 <- renderPlot(plot(obj(), "strata"), res = 110, height = function() {
    x <- obj()
    bars_h(if (is.null(x$allocation)) nrow(x$steps) else nrow(x$allocation))
  })
  ms <- function(...) manuscript_text(obj(), details = "details" %in% input$ms_parts,
                                      formulas = "formulas" %in% input$ms_parts,
                                      references = "references" %in% input$ms_parts, ...)
  output$plan_ms <- renderUI(ms_view("plan_ms_doc", ms,
                                     downloadButton("plan_dl", "Download .txt", class = "btn-sm btn-outline-primary")))
  output$plan_dl <- downloadHandler(filename = function() "sample-size-calculation.txt",
                                    content = function(file) writeLines(enc2utf8(ms(format = "text")), file, useBytes = TRUE))
}

# Not source("specs.R"): that re-encodes the file to the native encoding, which fails in a C
# (non-UTF-8) locale. From an unopened connection it is read as UTF-8 in every locale.
specs_file <- file("specs.R", encoding = "UTF-8")
source(specs_file, local = TRUE, encoding = "UTF-8")
close(specs_file)

# Layout --------------------------------------------------------------------------
menu_of <- function(m) Filter(function(s) identical(s$menu, m), specs)
menus <- unique(vapply(specs, `[[`, "", "menu"))

calc_menus <- lapply(menus, function(m) do.call(nav_menu, c(list(m), unname(lapply(menu_of(m), function(s)
  nav_panel(title = HTML(s$nav), value = s$id, calc_ui(s)))))))
ui <- do.call(page_navbar, c(
  list(id = "nav", title = span(class = "ss-brand", "Sample Size Calculator"),
       theme = getShinyOption("sampsizer.theme", bs_theme(version = 5, primary = "#1b64be")),
       window_title = "Sample Size Calculator (sampsizer)",
       header = tags$head(tags$style(HTML(CSS)), tags$script(HTML(JS))),
       nav_panel("Home", value = "home", div(class = "ss-page", home_page))),
  calc_menus,
  list(nav_panel("Study plan", value = "plan", div(class = "ss-page", plan_ui())),
       nav_panel("Guide", value = "guide", div(class = "ss-page ss-guide", withMathJax(guide_page))),
       nav_spacer())
))

server <- function(input, output, session) {
  plan <- reactiveVal(list())
  for (s in specs) calc_server(s, plan)
  plan_server(input, output, session, plan)
  observeEvent(input$go_to, nav_select("nav", input$go_to))
}

shinyApp(ui, server)
