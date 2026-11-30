## Submission

This is a new release.

## R CMD check results

0 errors | 0 warnings | 1 note

* checking CRAN incoming feasibility ... NOTE
  Maintainer: 'John Lennon Calorio <jllcalorio@gmail.com>'
  New submission

## Test environments

* local Windows 11 x64, R 4.5.2: `R CMD check --as-cran`

## Notes for the reviewer

* 'G*Power' is quoted as a software name. The package reproduces its
  published algorithms; tests compare results with the worked examples of the
  'G*Power' 3.1 manual.
* The Shiny application in `inst/app` is launched with `run_app()`; examples
  that start it are wrapped in `if (interactive())`.
