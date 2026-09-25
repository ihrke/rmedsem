# Compares the results with those of rmedsem 1.1.1 (tests/testthat/_ref/).
# Deterministic quantities must agree to 1e-10. Quantities based on
# Monte-Carlo samples, and bootstrap p-values and intervals of cSEM (which
# were taken from cSEM's own tables in 1.1.1), must agree within a tolerance.

ref_path <- function(name) test_path("_ref", paste0(name, ".rds"))

# numbers agree to `tol` (relative); p-values below 0.001 count as equal
expect_close <- function(new, ref, tol, label) {
  new <- unlist(new)
  ref <- unlist(ref)
  expect_setequal(names(new), names(ref))
  for (n in names(ref)) {
    if (grepl("pval|pvpos|pvneg", n) && isTRUE(ref[[n]] < 0.001 && new[[n]] < 0.001))
      next
    expect_equal(new[[n]], ref[[n]], tolerance = tol, label = sprintf("%s$%s", label, n))
  }
}

# which parts of the result are simulation-based in the new or old version
stochastic <- list(
  lavaan_std = c("montc", "total.effect"),
  lavaan_unstd = c("montc", "total.effect"),
  lavaan_latent = c("montc", "total.effect"),
  csem = c("boot", "total.effect"),
  plssem = character(0),
  plssem_mcpls = c("montc", "total.effect"),
  blavaan_et = character(0),
  blavaan_hdi = character(0),
  modsem_simple = c("montc", "total.effect"),
  modsem_medmod = c("montc", "total.effect"),
  modsem_modmed = c("montc", "total.effect", "moderation")
)

for (name in names(regression_cases)) {
  test_that(sprintf("regression: %s gives the results of rmedsem 1.1.1", name), {
    skip_on_cran()
    case <- regression_cases[[name]]
    for (p in case$pkg) skip_if_not_installed(p)
    ref <- readRDS(ref_path(name))
    new <- unclass(regression_run(case))

    for (el in c("package", "standardized", "vars", "ci.level", "est.methods"))
      expect_identical(new[[el]], ref[[el]], label = el)
    expect_equal(new$nobs, ref$nobs)

    for (el in setdiff(ref$est.methods, stochastic[[name]]))
      expect_equal(new[[el]], ref[[el]], tolerance = 1e-10, label = el)
    expect_equal(new$direct.effect, ref$direct.effect, tolerance = 1e-10)
    expect_equal(new$effect.size, ref$effect.size, tolerance = 1e-10)
    if (!is.null(ref$med.data)) {
      expect_equal(new$med.data, ref$med.data, tolerance = 1e-10)
      expect_identical(new$med.approach, ref$med.approach)
    }

    # the point estimate of the total effect is deterministic, except for
    # the Monte-Carlo mean used by lavaan and modsem in 1.1.1
    total_tol <- if ("total.effect" %in% stochastic[[name]]) 0.05 else 1e-10
    expect_close(new$total.effect, ref$total.effect, total_tol, "total.effect")
    for (el in intersect(ref$est.methods, stochastic[[name]]))
      expect_close(new[[el]], ref[[el]], 0.05, el)

    if (isTRUE(ref$moderation$has.moderator)) {
      expect_identical(new$moderation$moderator, ref$moderation$moderator)
      # paths not in the model had p-value 0 in 1.1.1, now NA
      ref_coefs <- lapply(ref$moderation$coefs, \(e) {
        if (e$coef == 0 && e$se == 0) e$pval <- NA_real_
        e
      })
      expect_equal(new$moderation$coefs, ref_coefs, tolerance = 1e-10)
      for (el in c("indirect.effect", "total.effect")) {
        expect_equal(new$moderation[[el]]$coef, ref$moderation[[el]]$coef,
                     tolerance = 1e-10)
        expect_close(new$moderation[[el]][c("se", "pval", "lower", "upper")],
                     ref$moderation[[el]][c("se", "pval", "lower", "upper")],
                     0.1, el)
      }
    }
  })
}
