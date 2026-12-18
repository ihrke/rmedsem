# RIT, RID and the effect plot

competitive_fit <- function() {
  set.seed(3)
  n <- 500
  x <- rnorm(n)
  m <- 0.5 * x + rnorm(n)
  y <- 0.4 * m - 0.7 * x + rnorm(n)
  lavaan::sem("m ~ x\n y ~ m + x", data = data.frame(x, m, y))
}

test_that("RIT is signed and not interpreted for competitive mediation", {
  out <- rmedsem(competitive_fit(), "x", "m", "y")
  ind <- out[[out$zlc.method]][["coef"]]
  dir <- out$direct.effect[["coef"]]
  expect_lt(sign(ind) * sign(dir), 0)
  expect_equal(out$effect.size$RIT$es, ind / (ind + dir), tolerance = 1e-12)
  expect_lt(out$effect.size$RIT$es, 0)
  expect_match(effect_size_problem(out, "RIT"), "opposite signs")
  expect_warning(RIT(out), "opposite signs")
  expect_false(any(grepl("Meaning that about", capture.output(print(out)))))
})

test_that("the rule for small total effects does not depend on the units", {
  model <- "read ~ math\n science ~ read + math"
  d <- rmedsem::hsbdemo
  d100 <- transform(d, science = science * 100)
  d001 <- transform(d, science = science / 100)
  # lavaan warns about the very different variances
  fit <- function(dd) withCallingHandlers(
    lavaan::sem(model, data = dd),
    warning = \(w) if (grepl("observed variances", conditionMessage(w)))
      invokeRestart("muffleWarning"))
  outs <- lapply(list(d, d100, d001), \(dd)
    rmedsem(fit(dd), "math", "read", "science", standardized = FALSE))
  totals <- vapply(outs, \(o) o$effect.size$RIT$tot_eff, numeric(1))
  expect_gt(max(totals) / min(totals), 1000)
  # the decision is based on the standardized total effect, the same for all
  std <- vapply(outs, \(o) o$effect.size$RIT$tot_eff_std, numeric(1))
  expect_equal(std, rep(std[1], 3), tolerance = 1e-8)
  ok <- vapply(outs, \(o) is.null(effect_size_problem(o, "RIT")), logical(1))
  expect_identical(ok, rep(ok[1], 3))
  # the standardized total equals the one of the standardized analysis
  std.out <- rmedsem(lavaan::sem(model, data = d), "math", "read", "science")
  expect_equal(std[1], std.out$effect.size$RIT$tot_eff, tolerance = 1e-8)
})

test_that("zero denominators give NA, not Inf or NaN", {
  es <- effect_sizes(c("RIT", "RID"), ind = 0.2, dir = -0.2, ups = NULL,
                     level = 0.95, hdi = FALSE, tot.std = 0)
  expect_true(is.na(es$RIT$es))
  es <- effect_sizes(c("RIT", "RID"), ind = 0.2, dir = 0, ups = NULL,
                     level = 0.95, hdi = FALSE, tot.std = 0.2)
  expect_true(is.na(es$RID$es))
  expect_equal(es$RIT$es, 1)
  out <- rmedsem(lavaan::sem("read ~ math\n science ~ read + math",
                             data = rmedsem::hsbdemo), "math", "read", "science")
  out$effect.size <- effect_sizes(c("RIT", "RID"), ind = 0.2, dir = -0.2, ups = NULL,
                                  level = 0.95, hdi = FALSE, tot.std = 0)
  expect_identical(effect_size_problem(out, "RIT"), "the total effect is zero")
})

test_that("the effect plot shows the reported effects with their signs", {
  out <- rmedsem(competitive_fit(), "x", "m", "y")
  p <- plot(out, type = "effect")
  d <- p$data
  expect_equal(d$value[d$eff == "indirect"], out[[out$zlc.method]][["coef"]])
  expect_equal(d$value[d$eff == "direct"], out$direct.effect[["coef"]])
  expect_equal(d$value[d$eff == "total"], out$total.effect[["coef"]])
  expect_lt(d$value[d$eff == "direct"], 0)
  expect_match(p$labels$caption, "not interpreted: .*opposite signs")
  # the caption reports RIT only if it can be interpreted
  ok <- rmedsem(lavaan::sem("read ~ math\n science ~ read + math",
                            data = rmedsem::hsbdemo), "math", "read", "science")
  expect_match(plot(ok, type = "effect")$labels$caption,
               sprintf("%.1f%% of the total effect", 100 * ok$effect.size$RIT$es))
})
