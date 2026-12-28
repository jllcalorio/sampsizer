# Posit Connect Cloud entry point: it runs app.R from the repo root and installs only the
# packages in renv.lock, never this repo's own package. So install sampsizer from this
# checkout at startup and serve the app bundled in it.
# simplified: reinstalls on every cold start (pure R, a few seconds); pinning sampsizer in
# renv.lock would avoid that, but Connect Cloud rejected it and it needs re-pinning per push.
lib <- file.path(tempdir(), "lib")
dir.create(lib, showWarnings = FALSE)
install.packages(".", repos = NULL, type = "source", lib = lib, quiet = TRUE)
.libPaths(c(lib, .libPaths()))
shiny::shinyOptions(sampsizer.theme = sampsizer:::.app_theme())
shiny::shinyAppDir(system.file("app", package = "sampsizer"))
