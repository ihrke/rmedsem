# Creates the reference results for test-regression.R. Run from the package
# root with rmedsem 1.1.1 installed:
#   Rscript tests/testthat/_ref/make_refs.R
library(rmedsem)
stopifnot(packageVersion("rmedsem") == "1.1.1")
source("tests/testthat/helper-regression.R")
for (name in names(regression_cases)) {
  case <- regression_cases[[name]]
  if (!all(vapply(case$pkg, requireNamespace, logical(1), quietly = TRUE))) next
  message("reference: ", name)
  saveRDS(unclass(regression_run(case)),
          file.path("tests/testthat/_ref", paste0(name, ".rds")))
}
