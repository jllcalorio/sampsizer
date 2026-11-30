# Convert non-ASCII characters in R code (not comments) to \uXXXX escapes, so a
# package's R/ files pass the CRAN "non-ASCII characters in R code" check.
# Usage (from the package root): Rscript dev/ascii_escape.R .
pkg <- commandArgs(TRUE)[1]
esc <- function(line) {
  # \u escapes are not allowed inside backticks: use "quoted" argument names.
  line <- gsub("`([^`]*(\\\\u[0-9a-fA-F]{4}|[^\\x01-\\x7f])[^`]*)`", "\"\\1\"", line, perl = TRUE)
  cp <- utf8ToInt(line)
  if (is.na(cp[1]) || all(cp < 128)) return(line)
  paste(vapply(cp, function(c) if (c < 128) intToUtf8(c) else sprintf("\\u%04x", c), ""),
        collapse = "")
}
for (f in list.files(file.path(pkg, "R"), "[.]R$", full.names = TRUE)) {
  x <- readLines(f, encoding = "UTF-8", warn = FALSE)
  code <- !grepl("^\\s*#", x)
  y <- x
  y[code] <- vapply(x[code], esc, "", USE.NAMES = FALSE)
  if (!identical(x, y)) {
    writeLines(enc2utf8(y), f, useBytes = TRUE)
    cat("escaped:", basename(f), sum(x != y), "line(s)\n")
  }
}
bad <- unlist(lapply(list.files(file.path(pkg, "R"), "[.]R$", full.names = TRUE), function(f) {
  x <- readLines(f, encoding = "UTF-8", warn = FALSE)
  i <- which(!grepl("^\\s*#", x) & vapply(x, function(l) any(utf8ToInt(l) > 127), TRUE))
  if (length(i)) paste0(basename(f), ":", i)
}))
if (length(bad)) stop("non-ASCII code remains: ", paste(bad, collapse = ", "))
cat("R/ code is ASCII\n")
