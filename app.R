# Posit Connect Cloud entry point: it runs app.R from the repo root.
# Serves the app bundled in the installed sampsizer, which renv.lock pins to a GitHub commit.
# After pushing package changes, refresh the pin and push renv.lock:
#   renv::record("jllcalorio/sampsizer")
shiny::shinyOptions(sampsizer.theme = sampsizer:::.app_theme())
shiny::shinyAppDir(system.file("app", package = "sampsizer"))
