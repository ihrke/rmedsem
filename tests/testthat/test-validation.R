# Comparisons with results that are computed without rmedsem: from fixed
# numbers, by hand from the output of the estimating package, or by numerical
# integration. These tests are fast and run on CRAN, with one small model per
# estimating package. They compare with the output of the installed version of
# the package, not with stored values.

skewed_est <- function(rho = 0) {
  se <- c(a = 0.10, b = 0.12, c = 0.10)
  R <- diag(3)
  R[1, 2] <- R[2, 1] <- rho
  V <- R * outer(se, se)
  dimnames(V) <- list(names(se), names(se))
  coef <- c(a = 0.40, b = 0.25, c = 0.10)
  list(coef = coef, se = se, pvalue = 2 * pnorm(-abs(coef / se)), vcov = V,
       standardized = TRUE)
}

# quantile of the product of two correlated normal variables by integration
product_quantile <- function(p, est) {
  a <- est$coef[["a"]]; b <- est$coef[["b"]]
  sa <- est$se[["a"]]; sb <- est$se[["b"]]
  rho <- est$vcov["a", "b"] / (sa * sb)
  cdf <- function(q) {
    f <- function(x) {
      z <- (q / x - (b + rho * sb * (x - a) / sa)) / (sb * sqrt(1 - rho^2))
      pnorm(sign(x) * z) * dnorm(x, a, sa)
    }
    integrate(f, a - 8 * sa, 0, rel.tol = 1e-8)$value +
      integrate(f, 0, a + 8 * sa, rel.tol = 1e-8)$value
  }
  uniroot(function(q) cdf(q) - p, c(-1, 2), tol = 1e-9)$root
}

hand_interval <- function(x) unname(quantile(x, c(0.025, 0.975)))

mchoice_paths <- "
  OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
  SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
  MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
  SelfEst  ~ OwnLook
  MentWell ~ OwnLook + SelfEst
"


# --- fixed numbers ---

test_that("Monte-Carlo intervals agree with the exact distribution of a * b", {
  for (rho in c(-0.5, 0, 0.5)) {
    est <- skewed_est(rho)
    set.seed(1)
    mc <- med_test_montecarlo(med_effects()$indirect, est, R = 2e5)
    exact <- c(product_quantile(0.025, est), product_quantile(0.975, est))
    # the standard error of a * b is about 0.06
    expect_lt(max(abs(mc[c("lower", "upper")] - exact)), 0.002)
    # exact variance of the product of two normal variables
    s <- est$vcov
    v <- 0.25^2 * s[1, 1] + 0.4^2 * s[2, 2] + 2 * 0.4 * 0.25 * s[1, 2] +
      s[1, 1] * s[2, 2] + s[1, 2]^2
    expect_equal(mc[["se"]], sqrt(v), tolerance = 0.01)
  }
})

test_that("near the threshold, the decision follows the exact distribution", {
  ind <- med_effects()$indirect
  est <- skewed_est()
  est$coef[["b"]] <- 0.245
  # the exact interval excludes zero, the normal intervals do not
  expect_gt(product_quantile(0.025, est), 0)
  expect_gt(med_test_delta(ind, est)[["pval"]], 0.05)
  decide <- function(test)
    test_decision(test, "x", ind, est, NULL, 0.95, p.threshold = 0.05)$significant
  set.seed(1)
  expect_true(decide(\(...) med_test_montecarlo(..., R = 2e5)))
  expect_false(decide(med_test_delta))
})

test_that("a percentile interval need not contain the point estimate", {
  # biased bootstrap samples: the interval is the percentile interval of the
  # samples, and it is not moved to the estimate
  est <- skewed_est()
  set.seed(1)
  draws <- mvtnorm::rmvnorm(500, est$coef + c(0.5, 0.5, 0), est$vcov)
  colnames(draws) <- names(est$coef)
  attr(draws, "type") <- "bootstrap"
  boot <- med_test_bootstrap(med_effects()$indirect, est, draws)
  expect_equal(boot[["coef"]], 0.4 * 0.25)
  expect_gt(boot[["lower"]], boot[["coef"]])
  expect_equal(unname(boot[c("lower", "upper")]),
               hand_interval(draws[, "a"] * draws[, "b"]))
})

test_that("the same effect gives the same Monte-Carlo result", {
  test <- builtin_test("montc", 500, FALSE)
  est <- skewed_est()
  again <- med_effect("again", \(p) p$b * p$a)
  expect_identical(test(med_effects()$indirect, est, NULL, 0.95),
                   test(again, est, NULL, 0.95))
})


# --- lavaan ---

test_that("lavaan: all effects agree with defined parameters", {
  fit <- lavaan::sem("read ~ a*math\nscience ~ b*read + c*math
                      ind := a*b\ntot := a*b + c", data = rmedsem::hsbdemo)
  for (std in c(FALSE, TRUE)) {
    out <- rmedsem(fit, "math", "read", "science", standardized = std,
                   inference = c("sobel", "delta"), primary = "delta")
    tab <- if (std) lavaan::standardizedSolution(fit) else lavaan::parameterEstimates(fit)
    ref <- function(label)
      unlist(tab[tab$label == label, c(if (std) "est.std" else "est", "se", "ci.lower",
                                       "ci.upper")])
    columns <- c("coef", "se", "lower", "upper")
    expect_equal(unname(out$delta[columns]), unname(ref("ind")), tolerance = 1e-6)
    expect_equal(unname(out$total.effect[columns]), unname(ref("tot")), tolerance = 1e-6)
    expect_equal(unname(out$direct.effect[columns]), unname(ref("c")), tolerance = 1e-6)
  }
})

test_that("lavaan: the bootstrap test agrees with the bootstrap samples", {
  fit <- suppressWarnings(
    lavaan::sem("read ~ math\nscience ~ read + math", data = rmedsem::hsbdemo,
                se = "bootstrap", bootstrap = 50, iseed = 1))
  out <- rmedsem(fit, "math", "read", "science", standardized = FALSE)
  B <- unclass(lavaan::lavInspect(fit, "boot"))
  B <- B[stats::complete.cases(B), ]
  ind <- B[, "read~math"] * B[, "science~read"]
  expect_equal(out$boot[["se"]], sd(ind))
  expect_equal(unname(out$boot[c("lower", "upper")]), hand_interval(ind))
  expect_equal(unname(out$total.effect[c("lower", "upper")]),
               hand_interval(ind + B[, "science~math"]))
})

test_that("moderation effects agree with conditional predictions", {
  # correlated X and W that are not centered
  set.seed(1)
  n <- 400
  w <- rnorm(n, 0.5)
  x <- 1 + 0.6 * w + rnorm(n)
  m <- 0.5 * x + 0.2 * w + 0.3 * x * w + rnorm(n)
  y <- 0.4 * m + 0.1 * x + 0.1 * w + 0.25 * m * w - 0.2 * x * w + rnorm(n)
  d <- data.frame(x, w, m, y, xw = x * w, mw = m * w)
  fit <- lavaan::sem("m ~ x + w + xw\ny ~ m + x + w + mw + xw", data = d)
  out <- rmedsem(fit, "x", "m", "y", moderator = "w",
                 inference = c("sobel", "delta"))

  fm <- lm(m ~ x * w)
  fy <- lm(y ~ m * w + x * w)
  # predicted Y for X = x1, with M as predicted for X = x2
  py <- function(x1, x2, w) {
    m <- predict(fm, data.frame(x = x2, w = w))
    unname(predict(fy, data.frame(x = x1, m = m, w = w)))
  }
  indirect <- function(w) py(0, 1, w) - py(0, 0, w)
  total <- function(w) py(1, 1, w) - py(0, 0, w)
  expect_equal(out$delta[["coef"]], indirect(0), tolerance = 1e-5)
  expect_equal(out$total.effect[["coef"]], total(0), tolerance = 1e-5)
  mo <- out$moderation
  expect_equal(mo$indirect.effect$coef, indirect(1) - indirect(0), tolerance = 1e-5)
  expect_equal(mo$total.effect$coef, total(1) - total(0), tolerance = 1e-5)
  expect_equal(mo$indirect.slope$coef, (indirect(1e-4) - indirect(-1e-4)) / 2e-4,
               tolerance = 1e-5)
})


# --- other estimating packages: a small fit and its own output ---

test_that("cSEM: a small model", {
  skip_if_not_installed("cSEM")
  fit <- cSEM::csem(rmedsem::mchoice, mchoice_paths, .disattenuate = FALSE)
  out <- rmedsem(fit, "OwnLook", "SelfEst", "MentWell", nbootstrap = 20, seed = 1)
  P <- fit$Estimates$Path_estimates
  ind <- P["SelfEst", "OwnLook"] * P["MentWell", "SelfEst"]
  expect_equal(out$boot[["coef"]], ind)
  expect_equal(out$total.effect[["coef"]], ind + P["MentWell", "OwnLook"])
  # the same bootstrap, with cSEM's own indirect effects
  res <- cSEM::resamplecSEMResults(fit, .R = 20, .seed = 1)
  B <- res$Estimates$Estimates_resample$Estimates1$Indirect_effect$Resampled
  B <- B[stats::complete.cases(B), , drop = FALSE]
  expect_equal(out$boot[["se"]], unname(sd(B[, "MentWell ~ OwnLook"])))
  expect_equal(unname(out$boot[c("lower", "upper")]),
               hand_interval(B[, "MentWell ~ OwnLook"]))
})

test_that("plssem: a small model", {
  skip_if_not_installed("plssem")
  fit <- suppressWarnings(plssem::pls(mchoice_paths, rmedsem::mchoice, bootstrap = TRUE,
                                      boot.R = 20, boot.iseed = 1))
  out <- suppressWarnings(rmedsem(fit, "OwnLook", "SelfEst", "MentWell"))
  pt <- as.data.frame(plssem::parameter_estimates(fit))
  est <- function(l, r) pt$est[pt$lhs == l & pt$op == "~" & pt$rhs == r]
  ind <- est("SelfEst", "OwnLook") * est("MentWell", "SelfEst")
  expect_equal(out$boot[["coef"]], ind)
  expect_equal(out$total.effect[["coef"]], ind + est("MentWell", "OwnLook"))
  B <- unclass(plssem::boot(fit))
  B <- B[stats::complete.cases(B), ]
  expect_equal(unname(out$boot[c("lower", "upper")]),
               hand_interval(B[, "SelfEst~OwnLook"] * B[, "MentWell~SelfEst"]))
})

test_that("modsem: a small model with a moderator", {
  skip_if_not_installed("modsem")
  set.seed(1)
  n <- 300
  x <- rnorm(n); w <- 0.4 * x + rnorm(n)
  m <- 0.5 * x + 0.2 * w + 0.3 * x * w + rnorm(n)
  y <- 0.4 * m + 0.1 * x + rnorm(n)
  item <- function(f) f + rnorm(n, sd = 0.4)
  d <- data.frame(x1 = item(x), x2 = item(x), x3 = item(x),
                  w1 = item(w), w2 = item(w), w3 = item(w),
                  m1 = item(m), m2 = item(m), m3 = item(m),
                  y1 = item(y), y2 = item(y), y3 = item(y))
  fit <- modsem::modsem("X =~ x1 + x2 + x3\nW =~ w1 + w2 + w3
                         M =~ m1 + m2 + m3\nY =~ y1 + y2 + y3
                         M ~ X + W + X:W\nY ~ M + X", data = d, method = "dblcent")
  out <- rmedsem(fit, "X", "M", "Y", moderator = "W", inference = c("sobel", "delta"))
  pe <- as.data.frame(modsem::parameter_estimates(fit))
  est <- function(l, r) pe$est[pe$lhs == l & pe$op == "~" & pe$rhs %in% r]
  ind <- est("M", "X") * est("Y", "M")
  expect_equal(out$delta[["coef"]], ind)
  expect_equal(out$total.effect[["coef"]], ind + est("Y", "X"))
  expect_equal(out$moderation$indirect.effect$coef,
               est("M", c("X:W", "XW")) * est("Y", "M"))
})

test_that("blavaan: a small model and its posterior draws", {
  skip_if_not_installed("blavaan")
  suppressMessages(require(blavaan, quietly = TRUE))
  capture.output(suppressWarnings(suppressMessages(
    fit <- bsem("read ~ math\nscience ~ read + math", data = rmedsem::hsbdemo,
                n.chains = 1, burnin = 200, sample = 200, seed = 1,
                bcontrol = list(refresh = 0)))))
  out <- suppressWarnings(rmedsem(fit, "math", "read", "science"))
  B <- as.matrix(do.call(rbind, blavInspect(fit, "mcmc")))
  a <- B[, "read~math"]
  b <- B[, "science~read"]
  c <- B[, "science~math"]
  # standardize each draw by the variances implied by the model
  n <- nrow(rmedsem::hsbdemo)
  vx <- var(rmedsem::hsbdemo$math) * (n - 1) / n
  vy <- (a * b + c)^2 * vx + b^2 * B[, "read~~read"] + B[, "science~~science"]
  ind <- a * b * sqrt(vx / vy)
  tot <- (a * b + c) * sqrt(vx / vy)
  expect_equal(unname(out$bayes[c("coef", "se", "lower", "upper")]),
               c(mean(ind), sd(ind), hand_interval(ind)), tolerance = 1e-6)
  expect_equal(unname(out$total.effect[c("coef", "lower", "upper")]),
               c(mean(tot), hand_interval(tot)), tolerance = 1e-6)
  expect_true(out$posterior)
})


# --- standardized effects with interaction terms of variables that are not centered ---

# standardized coefficients at W = 0 (and X = 0), computed from the regressions
std_at_zero <- function(d) {
  a <- coef(lm(M ~ X * W, d))
  b <- coef(lm(Y ~ M + X * W, d))
  s <- vapply(d, sd, numeric(1))
  c(a = a[["X"]] * s[["X"]] / s[["M"]], b = b[["M"]] * s[["M"]] / s[["Y"]],
    c = b[["X"]] * s[["X"]] / s[["Y"]],
    a3 = a[["X:W"]] * s[["X"]] * s[["W"]] / s[["M"]],
    c3 = b[["X:W"]] * s[["X"]] * s[["W"]] / s[["Y"]])
}

crossover_data <- function(n = 600) {
  set.seed(1)
  X <- rnorm(n, 5, 2)
  W <- rnorm(n, 3, 1.5)
  M <- -0.4 * X + 0.3 * W + 0.25 * X * W + rnorm(n)
  Y <- 0.3 * M + 0.2 * X + 0.1 * W + 0.05 * X * W + rnorm(n)
  data.frame(X, W, M, Y)
}
crossover_model <- "M ~ X + W + X:W\nY ~ M + X + W + X:W"

test_that("standardized effects are those at W = 0, not at the mean of W", {
  d <- crossover_data()
  r <- std_at_zero(d)
  for (mode in c("component", "product")) {
    fit <- lavaan::sem(crossover_model, data = d, std.ov.interaction = mode)
    out <- rmedsem(fit, "X", "M", "Y", moderator = "W", standardized = TRUE, seed = 1)
    expect_equal(coef(out)[["indirect"]], r[["a"]] * r[["b"]], tolerance = 0.01)
    expect_equal(coef(out)[["direct"]], r[["c"]], tolerance = 0.01)
    expect_equal(out$moderation$coefs$moi$coef, r[["a3"]], tolerance = 0.01)
    expect_equal(out$moderation$coefs$doi$coef, r[["c3"]], tolerance = 0.01)
    # same sign and significance as the unstandardized effect
    raw <- rmedsem(fit, "X", "M", "Y", moderator = "W", seed = 1)
    expect_lt(coef(raw)[["indirect"]], 0)
    expect_equal(out$delta[["zval"]], raw$delta[["zval"]], tolerance = 0.02)
    expect_equal(out$moderation$indirect.effect$se / out$moderation$indirect.effect$coef,
                 raw$moderation$indirect.effect$se / raw$moderation$indirect.effect$coef,
                 tolerance = 0.05)
    # Upsilon and the size of the total effect at the same value of W
    expect_equal(raw$effect.size$upsilon$unadjusted, (r[["a"]] * r[["b"]])^2, tolerance = 0.01)
    expect_equal(raw$effect.size$RIT$tot_eff_std, r[["a"]] * r[["b"]] + r[["c"]],
                 tolerance = 0.01)
    expect_warning(def <- rmedsem(fit, "X", "M", "Y", seed = 1), "hold only where 'W' is 0")
    expect_equal(coef(def)[["indirect"]], coef(out)[["indirect"]])
  }
})

test_that("standardized bootstrap samples are those at W = 0", {
  d <- crossover_data(200)
  # lavaan warns about intervals from few bootstrap samples
  fit <- suppressWarnings(lavaan::sem(crossover_model, data = d, se = "bootstrap",
                                      bootstrap = 30, iseed = 1))
  paths <- data.frame(lhs = c("M", "Y", "Y", "M"), rhs = c("X", "M", "X", "X:W"))
  draws <- suppressWarnings(med_draws(fit, paths))
  raw <- suppressWarnings(med_draws(fit, paths, standardized = FALSE))
  # the standardized samples have the signs of the raw samples
  expect_true(all(sign(draws) == sign(raw)))
  est <- suppressWarnings(med_estimates(fit, paths))
  expect_equal(sqrt(diag(est$vcov)), est$coef$se, tolerance = 1e-6)
  expect_equal(colMeans(draws), est$coef$est, tolerance = 0.1)
  out <- suppressWarnings(rmedsem(fit, "X", "M", "Y", moderator = "W", standardized = TRUE))
  expect_equal(unname(out$boot[c("lower", "upper")]), hand_interval(draws[, 1] * draws[, 2]))
})

test_that("blavaan: standardized posterior effects are those at W = 0", {
  skip_on_cran()
  skip_if_not_installed("blavaan")
  require(blavaan)
  d <- crossover_data(200)
  fit <- suppressWarnings(blavaan::bsem(crossover_model, data = d, n.chains = 2,
                                        burnin = 300, sample = 300, seed = 1,
                                        bcontrol = list(refresh = 0)))
  out <- suppressWarnings(rmedsem(fit, "X", "M", "Y", moderator = "W"))
  r <- std_at_zero(d)
  expect_equal(coef(out)[["indirect"]], r[["a"]] * r[["b"]], tolerance = 0.1)
  expect_equal(out$moderation$coefs$moi$coef, r[["a3"]], tolerance = 0.1)
})

test_that("mediated moderation: products with their own scale give a warning", {
  d <- crossover_data(200)
  d$XW <- d$X * d$W
  fit <- lavaan::sem("M ~ X + W + XW\nY ~ M + X + W + XW", data = d)
  # the user asks for X:W, the model has a variable XW
  expect_message(rmedsem(fit, "X:W", "M", "Y", standardized = FALSE),
                 "'XW' is used as the product 'X:W'")
  for (name in c("X:W", "XW")) {
    expect_warning(rmedsem(fit, name, "M", "Y"), "'XW' are not the effects of a change")
    expect_no_warning(rmedsem(fit, name, "M", "Y", standardized = FALSE))
  }
  fit <- lavaan::sem(crossover_model, data = d)
  expect_no_warning(out <- rmedsem(fit, "X:W", "M", "Y"))
  r <- std_at_zero(d)
  expect_equal(coef(out)[["indirect"]], r[["a3"]] * r[["b"]], tolerance = 0.01)
})

test_that("an X * M product variable gives the X:M warning", {
  d <- crossover_data(200)
  d$XM <- d$X * d$M
  fit <- lavaan::sem("M ~ X\nY ~ M + X + XM", data = d)
  w <- capture_warnings(rmedsem(fit, "X", "M", "Y"))
  expect_length(w, 1)
  expect_match(w, "interaction of 'X' and 'M' on 'Y'")
})

test_that("many mediators in sequence do not enumerate all paths", {
  v <- c("X", paste0("M", 1:25), "Y")
  i <- which(lower.tri(diag(length(v))), arr.ind = TRUE)
  p <- data.frame(lhs = v[i[, 1]], rhs = v[i[, 2]])
  expect_lt(system.time(r <- other_routes(p, "X", "M1", "Y"))[["elapsed"]], 5)
  expect_length(r, 100)
  expect_match(format_routes(r), "and more than 95 more")
  # complete if there are few
  r <- other_routes(p[p$lhs %in% v[c(2:4, 27)] & p$rhs %in% v[1:4], ], "X", "M1", "Y")
  expect_length(r, 2^3 - 2)
  expect_null(attr(r, "truncated"))
})

test_that("all tables have z-values, and those of user-defined tests are not replaced", {
  fit <- lavaan::sem(crossover_model, data = crossover_data(200))
  out <- rmedsem(fit, "X", "M", "Y", moderator = "W")
  e <- summary(out)$effects
  expect_equal(e$zval, e$estimate / e$se)
  d <- as.data.frame(out)
  expect_equal(d$zval, d$coef / d$se)

  own <- function(z) function(effect, est, draws, level)
    c(med_test_delta(effect, est, draws, level)[c("coef", "se", "pval", "lower", "upper")],
      if (z) c(zval = 99))
  zval <- function(z) {
    e <- summary(rmedsem(fit, "X", "M", "Y", moderator = "W", approach = "zlc",
                         inference = list(own = own(z))))$effects
    e$zval[e$effect %in% c("indirect", "total", "total.moderation")]
  }
  expect_identical(zval(FALSE), rep(NA_real_, 3))
  expect_identical(zval(TRUE), rep(99, 3))
})

test_that("covariances of standardized interaction effects agree with defined parameters", {
  # random predictors: the standard deviations of X and W are estimated
  d <- crossover_data(200)
  model <- "M ~ a*X + W + a3*X:W\nY ~ b*M + c*X + W + c3*X:W\nind := a3*b\ntot := a3*b + c3"
  for (fixed in c(TRUE, FALSE)) {
    # units of X should not matter
    for (unit in c(1, 1000)) {
      # lavaan warns about the different variances
      fit <- suppressWarnings(
        lavaan::sem(model, data = transform(d, X = X * unit), fixed.x = fixed))
      ref <- lavaan::standardizedSolution(fit)
      ref <- ref$se[ref$op == ":="]
      med <- rmedsem(fit, "X:W", "M", "Y", inference = c("sobel", "delta"), primary = "delta")
      expect_equal(c(med$delta[["se"]], med$total.effect[["se"]]), ref, tolerance = 1e-5)
      mod <- rmedsem(fit, "X", "M", "Y", moderator = "W", standardized = TRUE,
                     inference = c("sobel", "delta"), primary = "delta")$moderation
      expect_equal(c(mod$indirect.effect$se, mod$total.effect$se), ref, tolerance = 1e-5)
    }
  }
})

test_that("results of a model with an X:M interaction carry a note and no RIT", {
  d <- crossover_data(200)
  fit <- lavaan::sem("M ~ X\nY ~ M + X + X:M", data = d)
  expect_warning(out <- rmedsem(fit, "X", "M", "Y", seed = 1), "interaction of 'X' and 'M'")
  # the original warning is gone once the result is saved
  f <- tempfile(fileext = ".rds")
  on.exit(unlink(f))
  saveRDS(out, f)
  out <- readRDS(f)
  expect_identical(out$xm.interaction, "X:M")
  expect_warning(RIT(out), "interaction of X and M")
  expect_error(plot(out, type = "effect"), "interaction of 'X' and 'M'")
  expect_match(plot(out)$labels$caption, "interaction of 'X' and 'M'")
  s <- summary(out)
  expect_match(s$effect.size.problems[["RIT"]], "interaction of X and M")
  expect_output(print(s), "which the effects\\s+ignore")
  expect_output(print(out), "RIT is not reported: the model has an interaction of X and M")
})

test_that("a variable with the name of a product is named in a message", {
  set.seed(1)
  d <- as.data.frame(matrix(rnorm(400), 100, 4, dimnames = list(NULL, c("pre", "test", "pretest", "e"))))
  d$m <- 0.3 * d$pre + 0.3 * d$pretest + d$e
  d$y <- 0.4 * d$m + 0.2 * d$pre + rnorm(100)
  fit <- lavaan::sem("m ~ pre + test + pretest\ny ~ m + pre + test", data = d)
  expect_message(rmedsem(fit, "pre", "m", "y", moderator = "test"),
                 "'pretest' is used as the product 'pre:test'")
  fit <- lavaan::sem(crossover_model, data = crossover_data(200))
  expect_no_message(rmedsem(fit, "X", "M", "Y", moderator = "W"))
})

test_that("RIT is marked if the size of the total effect could not be checked", {
  fit <- lavaan::sem("read ~ math\nscience ~ read + math", data = rmedsem::hsbdemo)
  out <- rmedsem(fit, "math", "read", "science", standardized = FALSE, seed = 1)
  expect_length(summary(out)$effect.size.notes, 0)
  expect_no_warning(RIT(out))
  # as for a model without standardized estimates
  out$effect.size$RIT$tot_eff_std <- NA_real_
  expect_warning(r <- RIT(out), "was not checked")
  expect_equal(r, out$effect.size$RIT$es)
  expect_named(summary(out)$effect.size.notes, "RIT")
  expect_output(print(summary(out)), "was not checked")
  expect_output(print(out), "was not\\s+checked")
  expect_match(gsub("\n", " ", plot(out, type = "effect")$labels$caption), "was not checked")
})
