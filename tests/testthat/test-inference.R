# --- Helpers ---
toy_est <- function() {
  V <- matrix(c(0.0025, 0.0005, 0,
                0.0005, 0.0036, -0.001,
                0,      -0.001, 0.0049), 3, 3,
              dimnames = list(c("a", "b", "c"), c("a", "b", "c")))
  list(coef = c(a = 0.5, b = 0.4, c = 0.2), se = sqrt(diag(V)),
       pvalue = c(a = 0.001, b = 0.001, c = 0.01), vcov = V, standardized = TRUE)
}

hsb_fit <- function(...)
  lavaan::sem("read ~ math\nscience ~ read + math", data = rmedsem::hsbdemo, ...)


# --- Effects ---

test_that("built-in effects and their gradients", {
  eff <- med_effects()
  theta <- c(a = 0.5, b = 0.4, c = 0.2, a3 = 0.1, b3 = -0.2, c3 = 0.05)
  expect_equal(eff$indirect$fun(theta), 0.2)
  expect_equal(eff$total$fun(theta), 0.4)
  expect_equal(eff$index$fun(theta), 0.5 * -0.2 + 0.1 * 0.4 + 0.1 * -0.2)
  expect_equal(eff$total.moderation$fun(theta), eff$index$fun(theta) + 0.05)
  # analytic gradients agree with numerical ones
  for (e in eff) {
    numeric <- med_effect(e$name, function(p) e$fun(unlist(p)))
    expect_equal(effect_gradient(e, theta), effect_gradient(numeric, theta),
                 tolerance = 1e-6, label = e$name)
  }
  # effects are vectorized over draws
  draws <- rbind(theta, theta * 2)
  expect_equal(eff$indirect$fun(draws), c(0.2, 0.8))
})

test_that("med_effect() checks its arguments", {
  expect_error(med_effect(1, identity), "'name'")
  expect_error(med_effect("x", 1), "'fun'")
  expect_error(med_effect("x", identity, gradient = 1), "'gradient'")
  expect_output(print(med_effects()$indirect), "Effect 'indirect'")
})


# --- Test functions ---

test_that("Sobel and delta tests follow their formulas", {
  est <- toy_est()
  ind <- med_effects()$indirect
  sobel <- med_test_sobel(ind, est)
  delta <- med_test_delta(ind, est)
  expect_named(sobel, c("coef", "se", "zval", "pval", "lower", "upper"))
  expect_equal(sobel[["coef"]], 0.2)
  expect_equal(sobel[["se"]], sqrt(0.4^2 * 0.0025 + 0.5^2 * 0.0036))
  expect_equal(delta[["se"]], sqrt(0.4^2 * 0.0025 + 0.5^2 * 0.0036 + 2 * 0.4 * 0.5 * 0.0005))
  expect_equal(delta[["pval"]], 2 * pnorm(-0.2 / delta[["se"]]))
  expect_equal(delta[["upper"]] - delta[["coef"]], qnorm(0.975) * delta[["se"]])
  expect_equal(unname(med_test_delta(ind, est, level = 0.9)[c("lower", "upper")]),
               0.2 + c(-1, 1) * qnorm(0.95) * delta[["se"]])
})

test_that("Monte-Carlo test is reproducible and close to the delta method", {
  est <- toy_est()
  ind <- med_effects()$indirect
  set.seed(1)
  mc1 <- med_test_montecarlo(ind, est, R = 20000)
  set.seed(1)
  mc2 <- med_test_montecarlo(ind, est, R = 20000)
  expect_identical(mc1, mc2)
  expect_equal(mc1[["coef"]], 0.2)
  expect_equal(mc1[["se"]], med_test_delta(ind, est)[["se"]], tolerance = 0.03)
  expect_error(med_test_montecarlo(ind, est, R = 0), "'R'")
})

test_that("bootstrap and posterior tests use the draws", {
  est <- toy_est()
  ind <- med_effects()$indirect
  set.seed(1)
  draws <- mvtnorm::rmvnorm(500, est$coef, est$vcov)
  colnames(draws) <- names(est$coef)
  expect_error(med_test_bootstrap(ind, est, NULL), "requires bootstrap draws")
  expect_error(med_test_bootstrap(ind, est, draws), "requires bootstrap draws")

  attr(draws, "type") <- "bootstrap"
  boot <- med_test_bootstrap(ind, est, draws)
  samples <- draws[, "a"] * draws[, "b"]
  expect_equal(boot[["coef"]], 0.2)
  expect_equal(boot[["se"]], sd(samples))
  expect_equal(unname(boot[c("lower", "upper")]), unname(quantile(samples, c(0.025, 0.975))))
  expect_error(med_test_posterior(ind, est, draws), "requires posterior draws")

  attr(draws, "type") <- "posterior"
  post <- med_test_posterior(ind, est, draws)
  expect_named(post, c("coef", "se", "zval", "pval", "pvpos", "pvneg", "ERpos", "ERneg",
                       "lower", "upper"))
  expect_equal(post[["coef"]], mean(samples))
  expect_equal(post[["pvpos"]], mean(samples > 0))
  expect_equal(post[["pval"]], min(mean(samples > 0), mean(samples < 0)))
  skip_if_not_installed("HDInterval")
  hdi <- med_test_posterior(ind, est, draws, hdi = TRUE)
  expect_equal(unname(hdi[c("lower", "upper")]),
               unname(HDInterval::hdi(samples, credMass = 0.95)[c("lower", "upper")]))
})


# --- Method selection in rmedsem() ---

test_that("inference selects the methods for the indirect effect", {
  mod <- hsb_fit()
  out <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                 inference = c("delta", "montecarlo"), approach = "zlc")
  expect_equal(out$est.methods, c("delta", "montc"))
  expect_equal(out$zlc.method, "montc")
  expect_null(out$sobel)

  out <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                 inference = c("sobel", "delta"))
  expect_equal(out$zlc.method, "delta")
  expect_null(out$mcreps)
  expect_output(print(out), "Test of the indirect effect: Delta,")
})

test_that("invalid inference arguments give informative errors", {
  mod <- hsb_fit()
  run <- function(...) rmedsem(mod, indep = "math", med = "read", dep = "science", ...)
  expect_error(run(inference = "foo"), "built-in methods")
  expect_error(run(inference = list(function(...) 1)), "must be named")
  expect_error(run(inference = c("delta", "montc"), approach = "bk"), "requires the Sobel test")
  expect_error(run(inference = "boot", approach = "zlc"), "requires bootstrap draws")
  expect_error(run(inference = "bayes", approach = "zlc"), "requires posterior draws")
  expect_error(run(inference = list("sobel", sobel = med_test_delta)), "different names")
  expect_error(run(inference = list("sobel", vars = med_test_delta)), "reserved")
  expect_error(run(inference = list("sobel", bad = function(...) c(coef = 1))),
               "must return a named numeric vector")
})

test_that("a user-defined test function can be used", {
  # quasi-Bayesian test: Monte-Carlo samples summarized like a posterior
  med_test_qb <- function(effect, est, draws, level, R = 2000, ...) {
    theta <- mvtnorm::rmvnorm(R, est$coef, est$vcov)
    colnames(theta) <- names(est$coef)
    samples <- effect$fun(theta)
    ci <- quantile(samples, c((1 - level) / 2, 1 - (1 - level) / 2))
    c(coef = mean(samples), se = sd(samples),
      pval = min(1, 2 * min(mean(samples > 0), mean(samples < 0))),
      lower = ci[[1]], upper = ci[[2]])
  }
  mod <- hsb_fit()
  set.seed(1)
  out <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                 inference = list("sobel", "delta", qb = med_test_qb))
  expect_equal(out$est.methods, c("sobel", "delta", "qb"))
  expect_equal(out$zlc.method, "qb")
  expect_named(out$qb, c("coef", "se", "zval", "pval", "lower", "upper"))
  expect_true(is.na(out$qb[["zval"]]))
  expect_equal(out$qb[["se"]], out$delta[["se"]], tolerance = 0.05)
  # the total effect is tested with the same method
  expect_equal(out$total.effect[["coef"]], sum(coef(out)[c("indirect", "direct")]),
               tolerance = 0.01)

  output <- capture.output(print(out))
  expect_true(any(grepl("Test of the indirect effect: qb,", output)))
  expect_equal(coef(out)[["indirect"]], out$qb[["coef"]])
  expect_equal(summary(out)$effects$method[1:3], c("sobel", "delta", "qb"))
  expect_s3_class(plot(out), "ggplot")
})


# --- lavaan with bootstrap ---

test_that("lavaan: bootstrap fits use the bootstrap test", {
  mod <- suppressWarnings(hsb_fit(se = "bootstrap", bootstrap = 100, iseed = 1))
  out <- rmedsem(mod, indep = "math", med = "read", dep = "science")
  expect_equal(out$est.methods, c("sobel", "delta", "boot"))
  expect_equal(out$zlc.method, "boot")
  expect_equal(out$nboot, 100)

  # standardized bootstrap samples of lavaan
  std <- suppressWarnings(lavaan::standardizedsolution(mod))
  B <- attr(std, "boot_std")
  row <- function(l, r) which(std$lhs == l & std$op == "~" & std$rhs == r)
  ind <- B[, row("read", "math")] * B[, row("science", "read")]
  expect_equal(out$boot[["se"]], sd(ind))
  expect_equal(unname(out$boot[c("lower", "upper")]), unname(quantile(ind, c(0.025, 0.975))))
  expect_equal(out$sobel[["coef"]], std$est.std[row("read", "math")] *
                 std$est.std[row("science", "read")])

  # unstandardized bootstrap samples
  outu <- rmedsem(mod, indep = "math", med = "read", dep = "science", standardized = FALSE)
  Bu <- lavaan::lavInspect(mod, "boot")
  pt <- lavaan::parTable(mod)
  free <- function(l, r) pt$free[pt$lhs == l & pt$op == "~" & pt$rhs == r]
  indu <- Bu[, free("read", "math")] * Bu[, free("science", "read")]
  expect_equal(outu$boot[["se"]], sd(indu))

  # Monte-Carlo can still be requested
  outmc <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                   inference = c("sobel", "delta", "montc"))
  expect_equal(outmc$zlc.method, "montc")
})


# --- significance decision: interval at level 1 - p.threshold ---

# a skewed product distribution: the normal-approximation p-value of the
# resampling methods is > 0.05, but the percentile interval excludes zero
skewed_fit <- function(...) {
  set.seed(2)
  x <- rnorm(100)
  m <- 0.28 * x + rnorm(100)
  y <- 0.28 * m + 0.10 * x + rnorm(100)
  lavaan::sem("m ~ x; y ~ m + x", data = data.frame(x, m, y), ...)
}

test_that("ZLC uses the percentile interval of Monte-Carlo, not the normal p-value", {
  set.seed(1)
  out <- rmedsem(skewed_fit(), "x", "m", "y", mcreps = 20000)
  expect_gt(out$montc[["pval"]], 0.05)
  expect_gt(out$montc[["lower"]], 0)
  expect_true(out$significant[["montc"]])
  expect_identical(out$classification$zlc, "indirect-only")
  # Sobel and delta: the decision is the same as p < p.threshold
  for (m in c("sobel", "delta"))
    expect_identical(out$significant[[m]], out[[m]][["pval"]] < 0.05)
})

test_that("ZLC uses the percentile interval of the bootstrap", {
  skip_on_cran()
  fit <- skewed_fit(se = "bootstrap", bootstrap = 500, iseed = 1)
  out <- rmedsem(fit, "x", "m", "y")
  expect_gt(out$boot[["pval"]], 0.05)
  expect_gt(out$boot[["lower"]], 0)
  expect_true(out$significant[["boot"]])
  expect_identical(out$classification$zlc, "indirect-only")
})

test_that("the decision uses the level 1 - p.threshold, not ci.two.tailed", {
  set.seed(1)
  out <- rmedsem(skewed_fit(), "x", "m", "y", mcreps = 20000,
                 p.threshold = 0.01, ci.two.tailed = 0.9)
  # 90% interval excludes 0, but the 99% interval does not
  expect_gt(out$montc[["lower"]], 0)
  expect_false(out$significant[["montc"]])
  expect_identical(out$classification$zlc, "no-effect")
})

test_that("the decision agrees with the printed interval", {
  set.seed(1)
  out <- rmedsem(skewed_fit(), "x", "m", "y")
  for (m in out$est.methods)
    expect_identical(out$significant[[m]],
                     out[[m]][["lower"]] > 0 || out[[m]][["upper"]] < 0)
})

test_that("user-defined methods are decided by their interval", {
  never <- function(effect, est, draws, level, ...)
    c(coef = 1, se = 1, pval = 0.001, lower = -1, upper = 1)
  out <- rmedsem(skewed_fit(), "x", "m", "y", approach = "zlc",
                 inference = list("sobel", never = never))
  expect_false(out$significant[["never"]])
  expect_identical(out$classification$zlc, "no-effect")
})


# --- Monte-Carlo draws are shared by all effects of one analysis ---

test_that("all Monte-Carlo results of one analysis use the same draws", {
  fit <- skewed_fit()
  set.seed(5)
  out <- rmedsem(fit, "x", "m", "y", mcreps = 2000)
  est <- path_estimates(fit, mediation_paths(med_structure(fit), "x", "m", "y", NULL),
                        TRUE)
  set.seed(5)
  theta <- montecarlo_draws(est, 2000)
  eff <- med_effects()
  expect_equal(out$montc, med_test_montecarlo(eff$indirect, est, level = 0.95,
                                              theta = theta))
  expect_equal(out$total.effect,
               med_test_montecarlo(eff$total, est, level = 0.95,
                                   theta = theta)[c("coef", "se", "zval", "pval", "lower", "upper")])
})

test_that("med_test_montecarlo() checks theta", {
  est <- list(coef = c(a = 0.5, b = 0.4), vcov = diag(2) * 0.01)
  expect_error(med_test_montecarlo(med_effects()$indirect, est, theta = 1:3),
               "'theta' must be a matrix")
})


# --- checks of the extension API ---

test_that("user-defined methods cannot use reserved or built-in names", {
  fit <- lavaan::sem("read ~ math\n science ~ read + math", data = rmedsem::hsbdemo)
  f <- function(effect, est, draws, level, ...) med_test_delta(effect, est, draws, level)
  for (nm in c("ci.level", "zlc.method", "med.data", "prior", "significant")) {
    inf <- list("sobel")
    inf[[nm]] <- f
    expect_error(rmedsem(fit, "math", "read", "science", inference = inf), "reserved")
  }
  for (nm in c("bayes", "boot", "montecarlo")) {
    inf <- list("sobel")
    inf[[nm]] <- f
    expect_error(rmedsem(fit, "math", "read", "science", inference = inf),
                 "names of built-in methods")
  }
})

test_that("the reserved names cover all elements of the result", {
  fit <- lavaan::sem("read ~ math\n science ~ read + math", data = rmedsem::hsbdemo,
                     se = "bootstrap", bootstrap = 50, iseed = 1)
  out <- rmedsem(fit, "math", "read", "science")
  expect_true(all(setdiff(names(out), out$est.methods) %in% result_fields))
  set.seed(1)
  n <- 300
  x <- rnorm(n)
  w <- rnorm(n)
  m <- 0.5 * x + 0.3 * x * w + rnorm(n)
  y <- 0.4 * m + rnorm(n)
  mfit <- lavaan::sem("m ~ x + w + xw\n y ~ m + x", data = data.frame(x, w, m, y, xw = x * w))
  out <- rmedsem(mfit, "x", "m", "y", moderator = "w")
  expect_true(all(setdiff(names(out), out$est.methods) %in% result_fields))
})

test_that("malformed gradients give an error", {
  est <- list(coef = c(a = 1, b = 2), vcov = diag(2))
  unnamed <- med_effect("product", \(p) p$a * p$b, \(p) c(p$b, p$a))
  expect_error(med_test_delta(unnamed, est), "named numeric vector")
  misspelled <- med_effect("product", \(p) p$a * p$b, \(p) c(a = p$b, bb = p$a))
  expect_error(med_test_delta(misspelled, est), "unknown element\\(s\\) 'bb'")
  # a correct gradient gives the analytic delta SE
  good <- med_effect("product", \(p) p$a * p$b, \(p) c(a = p$b, b = p$a))
  expect_equal(med_test_delta(good, est)[["se"]], sqrt(5))
})

test_that("the exported test functions check their arguments", {
  ind <- med_effects()$indirect
  est <- list(coef = c(a = 1, b = 2), vcov = diag(2))
  for (f in list(med_test_sobel, med_test_delta, med_test_montecarlo))
    expect_error(f(ind, est, level = -0.9), "'level' must be")
  expect_error(med_test_delta(ind, list(coef = c(1, 2), vcov = diag(2))), "named numeric")
  expect_error(med_test_delta(ind, list(coef = c(a = 1, b = 2), vcov = diag(3))),
               "2 x 2 matrix")
  draws <- structure(matrix(1, 10, 1, dimnames = list(NULL, "a")), type = "bootstrap")
  expect_error(med_test_bootstrap(ind, est, draws), "one named column per path")
  fit <- lavaan::sem("read ~ math\n science ~ read + math", data = rmedsem::hsbdemo)
  expect_error(rmedsem(fit, "math", "read", "science", mcreps = 1), "'mcreps'")
})

test_that("the primary method does not depend on the order of 'inference'", {
  fit <- hsb_fit()
  set.seed(1)
  a <- rmedsem(fit, "math", "read", "science", inference = c("montc", "delta", "sobel"))
  set.seed(1)
  b <- rmedsem(fit, "math", "read", "science", inference = c("sobel", "montc", "delta"))
  expect_equal(a$zlc.method, "montc")
  expect_equal(b$zlc.method, "montc")
  expect_equal(a$total.effect, b$total.effect)
  expect_equal(a$classification, b$classification)
  # the last user-defined method is the default
  qb <- function(effect, est, draws, level, ...) med_test_delta(effect, est, draws, level)
  out <- rmedsem(fit, "math", "read", "science", inference = list(qb = qb, "sobel", "montc"))
  expect_equal(out$zlc.method, "qb")
})

test_that("'primary' selects the method", {
  fit <- hsb_fit()
  out <- rmedsem(fit, "math", "read", "science", primary = "delta")
  expect_equal(out$zlc.method, "delta")
  expect_match(paste(capture.output(print(out)), collapse = "\n"),
               "Test of the indirect effect: Delta,")
  # aliases of built-in methods
  expect_equal(rmedsem(fit, "math", "read", "science", primary = "montecarlo")$zlc.method,
               "montc")
  expect_error(rmedsem(fit, "math", "read", "science", primary = "boot"),
               "'primary' must be one of the methods")
  expect_error(rmedsem(fit, "math", "read", "science", primary = c("sobel", "delta")))
})

test_that("the total effect is never tested with the Sobel test", {
  # reference: lavaan's delta-method SE of the standardized total effect
  ref <- lavaan::sem("read ~ a*math\n science ~ b*read + c*math\n tot := a*b + c",
                     data = rmedsem::hsbdemo)
  ss <- lavaan::standardizedSolution(ref)
  ss <- ss[ss$label == "tot", ]
  out <- rmedsem(hsb_fit(), "math", "read", "science", inference = "sobel")
  expect_equal(out$zlc.method, "sobel")
  expect_equal(out$effect.method, "delta")
  expect_equal(out$total.effect[["coef"]], ss$est.std, tolerance = 1e-8)
  expect_equal(out$total.effect[["se"]], ss$se, tolerance = 1e-6)
})

test_that("method properties: framework and interval", {
  fit <- hsb_fit()
  out <- rmedsem(fit, "math", "read", "science")
  expect_equal(out$intervals, c(sobel = "normal", delta = "normal", montc = "percentile"))
  # a user-defined method with a percentile interval gets the note
  qb <- function(effect, est, draws, level, ...) med_test_montecarlo(effect, est, draws, level)
  attr(qb, "interval") <- "percentile"
  out <- rmedsem(fit, "math", "read", "science", inference = list("sobel", "delta", qb = qb))
  expect_match(paste(capture.output(print(out)), collapse = " "),
               "Note: for qb, the CI is a percentile interval.", fixed = TRUE)
  # no classification if the primary method is Bayesian
  attr(qb, "framework") <- "bayesian"
  out <- rmedsem(fit, "math", "read", "science", inference = list("sobel", qb = qb))
  expect_null(out$classification$zlc)
  expect_null(out$classification$bk)
  # ... but there is if another primary method is chosen
  out <- rmedsem(fit, "math", "read", "science", inference = list("sobel", qb = qb),
                 primary = "sobel")
  expect_false(is.null(out$classification$zlc))
  # malformed attributes
  attr(qb, "framework") <- "x"
  expect_error(rmedsem(fit, "math", "read", "science", inference = list(qb = qb),
                       approach = "zlc"), "'framework'")
  attr(qb, "framework") <- NULL
  attr(qb, "interval") <- 1
  expect_error(rmedsem(fit, "math", "read", "science", inference = list(qb = qb),
                       approach = "zlc"), "'interval'")
})

test_that("a user-defined random test is decided by the reported interval", {
  fit <- lavaan::sem("read ~ math\n science ~ read + math",
                     data = rmedsem::hsbdemo[1:91, ])
  run <- function(...)
    rmedsem(fit, "math", "read", "science", approach = "zlc", effect.size = NULL,
            inference = list(own = med_test_montecarlo), ...)
  # the lower limit is close to zero: with new draws, the decision changes
  for (seed in c(1:10, 40)) {
    out <- run(seed = seed)
    expect_identical(out$significant[["own"]], out$own[["lower"]] > 0)
    # other levels: the same draws for the reported interval and the decision
    out90 <- run(seed = seed, ci.two.tailed = 0.9)
    expect_identical(out90$significant, out$significant)
    expect_gt(out90$own[["lower"]], out$own[["lower"]])
    expect_identical(out90$own[["se"]], out$own[["se"]])
  }
})

test_that("the signs in the ZLC approach are those of the reported estimates", {
  fit <- lavaan::sem("read ~ math\n science ~ read + math", data = rmedsem::hsbdemo)
  neg <- function(effect, est, draws, level, ...)
    c(coef = -0.1, se = 0.02, pval = 0.001, lower = -0.2, upper = -0.05)
  out <- rmedsem(fit, "math", "read", "science", approach = "zlc",
                 inference = list(neg = neg))
  expect_identical(out$classification$zlc, "competitive")
})

test_that("invalid results of user-defined tests give an error", {
  fit <- lavaan::sem("read ~ math\n science ~ read + math", data = rmedsem::hsbdemo)
  ok <- c(coef = 0.1, se = 0.1, pval = 0.1, lower = -0.1, upper = 0.3)
  run <- function(...) {
    r <- replace(ok, names(c(...)), c(...))
    rmedsem(fit, "math", "read", "science", approach = "zlc",
            inference = list(own = function(effect, est, draws, level, ...) r))
  }
  expect_no_error(run())
  expect_no_error(run(se = NA, pval = NA))
  # a percentile interval can exclude the estimate
  expect_no_error(run(lower = 0.2))
  expect_error(run(coef = NA), "'coef'")
  expect_error(run(se = -1), "negative standard error")
  expect_error(run(pval = 12), "outside \\[0, 1\\]")
  expect_error(run(lower = 0.5), "'lower' larger than 'upper'")
})

test_that("names that clash with elements of the result or labels are rejected", {
  fit <- lavaan::sem("read ~ math\n science ~ read + math", data = rmedsem::hsbdemo)
  run <- function(nm)
    rmedsem(fit, "math", "read", "science", approach = "zlc",
            inference = stats::setNames(list("delta", med_test_delta), c("", nm)))
  for (nm in c("moderationTest", "nboot2", "mcreps2", "ndraws2"))
    expect_error(run(nm), "reserved")
  expect_error(run("Delta"), "same label")
})

test_that("named numbers can be used as arguments", {
  fit <- lavaan::sem("read ~ math\n science ~ read + math", data = rmedsem::hsbdemo)
  run <- function(...) rmedsem(fit, "math", "read", "science", seed = 1, ...)
  expect_equal(run(ci.two.tailed = c(level = 0.95), p.threshold = c(alpha = 0.05),
                   mcreps = c(n = 5000)),
               run())
  expect_error(run(p.threshold = 1e-17), "too small")
})

test_that("without the Sobel test, only the Zhao, Lynch & Chen approach is the default", {
  fit <- lavaan::sem("read ~ math\nscience ~ read + math", data = rmedsem::hsbdemo)
  out <- rmedsem(fit, "math", "read", "science", inference = "delta")
  expect_identical(out$med.approach, "zlc")
  # also if arguments are dropped
  expect_warning(out <- rmedsem(fit, "math", "read", "science", inference = "delta", foo = 1),
                 "'foo'")
  expect_identical(out$med.approach, "zlc")
  expect_error(rmedsem(fit, "math", "read", "science", approach = c("bk", "zlc"),
                       inference = "delta"), "requires the Sobel test")
})

test_that("test functions align the covariance matrix with the coefficients", {
  ind <- med_effects()$indirect
  est <- list(coef = c(a = 0.5, b = 0.2), vcov = diag(c(a = 0.01, b = 0.09)))
  dimnames(est$vcov) <- list(c("a", "b"), c("a", "b"))
  turned <- list(coef = est$coef, vcov = est$vcov[2:1, 2:1])
  for (test in list(med_test_sobel, med_test_delta)) {
    expect_equal(test(ind, est)[["se"]], sqrt(0.2^2 * 0.01 + 0.5^2 * 0.09))
    expect_equal(test(ind, turned), test(ind, est))
  }
  set.seed(1)
  expect_equal(med_test_montecarlo(ind, turned)[["se"]], 0.153, tolerance = 0.05)
  # names of the model parameters or no names: the order of the coefficients
  for (n in list(NULL, list(c("M~X", "Y~M"), c("M~X", "Y~M")))) {
    other <- est
    dimnames(other$vcov) <- n
    expect_equal(med_test_delta(ind, other), med_test_delta(ind, est))
  }
  dimnames(turned$vcov) <- list(c("a", "c"), c("a", "c"))
  expect_error(med_test_delta(ind, turned), "must be the names of 'est\\$coef'")
})

test_that("effects match the names of the coefficients exactly", {
  ind <- med_effects()$indirect
  expect_error(ind$fun(c(a3 = 2, b = 3)), "Effect 'indirect' has no value.*'a3', 'b'")
  expect_error(ind$fun(cbind(a3 = 1:2, b = 3)), "has no value")
  expect_equal(ind$fun(cbind(a = 1:2, b = 3, a3 = 9)), c(3, 6))
  optional <- med_effect("optional", \(p) if (is.null(p$c3)) p$c else p$c + p$c3)
  expect_equal(optional$fun(c(c = 1)), 1)
  expect_equal(med_effect("with", \(p) with(p, a * b))$fun(c(a = 2, b = 3)), 6)
})

test_that("test functions handle named and extreme levels and single draws", {
  ind <- med_effects()$indirect
  est <- list(coef = c(a = 0.5, b = 0.2), vcov = diag(2) * 0.01)
  expect_identical(med_test_delta(ind, est, level = c(ci = 0.9)),
                   med_test_delta(ind, est, level = 0.9))
  expect_true(all(is.finite(med_test_delta(ind, est, level = 1 - 1e-16))))
  expect_error(med_test_montecarlo(ind, est, theta = cbind(a = 1, b = 1)), "two rows")
  draws <- structure(cbind(a = 1, b = 1), type = "bootstrap")
  expect_error(med_test_bootstrap(ind, est, draws), "two rows")
})
