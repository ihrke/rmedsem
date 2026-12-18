# A minimal backend that implements only the two required extractors. The
# "model" holds fixed estimates of the paths X -> M, M -> Y and X -> Y and,
# optionally, of the moderation paths X:W -> M and X:W -> Y.

mock_fit <- function(moderation = FALSE) {
  paths <- data.frame(lhs = c("M", "Y", "Y"), rhs = c("X", "M", "X"),
                      est = c(0.5, 0.4, 0.2), se = c(0.05, 0.06, 0.07),
                      pvalue = c(0.001, 0.001, 0.01))
  if (moderation)
    paths <- rbind(paths, data.frame(lhs = c("M", "Y", "M", "Y"),
                                     rhs = c("W", "W", "X:W", "X:W"),
                                     est = c(0.1, 0.1, 0.2, -0.1),
                                     se = c(0.05, 0.05, 0.04, 0.05),
                                     pvalue = c(0.05, 0.05, 0.001, 0.05)))
  structure(list(paths = paths), class = "mockfit")
}

.S3method("med_structure", "mockfit", function(mod, ...) {
  list(package = "mockpkg", vars = unique(c(mod$paths$lhs, mod$paths$rhs)),
       paths = mod$paths[, c("lhs", "rhs")])
})

.S3method("med_estimates", "mockfit", function(mod, paths, standardized = TRUE, ...) {
  rows <- match(paste(paths$lhs, paths$rhs), paste(mod$paths$lhs, mod$paths$rhs))
  coef <- mod$paths[rows, ]
  list(coef = coef, vcov = diag(coef$se^2, nrow = nrow(coef)), standardized = TRUE)
})


test_that("mock backend: rmedsem() works with the two required extractors", {
  set.seed(1)
  out <- rmedsem(mock_fit(), indep = "X", med = "M", dep = "Y")
  expect_identical(class(out), "rmedsem")
  expect_equal(out$package, "mockpkg")
  expect_equal(out$est.methods, c("sobel", "delta", "montc"))
  expect_equal(out$sobel[["coef"]], 0.2)
  expect_equal(out$sobel[["se"]], sqrt(0.4^2 * 0.05^2 + 0.5^2 * 0.06^2))
  expect_equal(out$delta[["se"]], out$sobel[["se"]])  # no covariance
  expect_equal(unname(out$direct.effect[c("coef", "se", "pval")]), c(0.2, 0.07, 0.01))
  expect_equal(out$classification, list(bk = "partial", zlc = "complementary"))
  expect_equal(RIT(out), 0.2 / 0.4)
  expect_equal(Upsilon(out, adjusted = FALSE), 0.5^2 * 0.4^2)

  # no nobs() method for the model class
  expect_null(out$nobs)
  expect_error(nobs(out), "not stored")
  output <- capture.output(print(out))
  expect_true(any(grepl("Model estimated with package 'mockpkg'", output)))
  expect_output(print(summary(out)), "Estimated with 'mockpkg' \\(standardized\\)")
})

test_that("mock backend: missing variables and paths are reported", {
  expect_error(rmedsem(mock_fit(), indep = "X", med = "Z", dep = "Y"),
               "Variable 'Z' \\(argument 'med'\\) not found")
  expect_error(rmedsem(mock_fit(), indep = "M", med = "X", dep = "Y"),
               "'X ~ M' \\(X -> M\\)")
})

test_that("mock backend: moderated mediation uses the generic core", {
  set.seed(1)
  out <- rmedsem(mock_fit(moderation = TRUE), indep = "X", med = "M", dep = "Y",
                 moderator = "W")
  m <- out$moderation
  expect_true(m$has.moderator)
  # a3 = 0.2, b3 = 0 (not in the model), c3 = -0.1
  expect_equal(m$coefs$moi$coef, 0.2)
  expect_equal(c(m$coefs$dom$coef, m$coefs$dom$se), c(0, 0))
  expect_true(is.na(m$coefs$dom$pval))
  expect_equal(m$indirect.effect$coef, 0.5 * 0 + 0.2 * 0.4 + 0.2 * 0)
  expect_equal(m$total.effect$coef, 0.2 * 0.4 - 0.1)
  expect_equal(m$indirect.effect$se, 0.4 * 0.04, tolerance = 0.05)
  output <- capture.output(print(out))
  expect_true(any(grepl("X -> M -> Y \\| W", output)))
  expect_false(any(grepl("^ +M -> Y +\\| W", output)))  # absent path not printed

  # mediated moderation: the interaction term (in either order) as X
  out2 <- rmedsem(mock_fit(moderation = TRUE), indep = "W:X", med = "M", dep = "Y")
  expect_equal(out2$vars$indep, "X:W")
  expect_equal(out2$sobel[["coef"]], 0.2 * 0.4)
  expect_equal(out2$direct.effect[["coef"]], -0.1)
  expect_error(rmedsem(mock_fit(), indep = "X", med = "M", dep = "Y", moderator = "W"),
               "Moderator 'W' not found")
})

test_that("mock backend: invalid extractor output is reported", {
  bad <- structure(list(), class = "mockbad")
  .S3method("med_structure", "mockbad", function(mod, ...)
    list(package = "bad", vars = c("X", "M", "Y"),
         paths = data.frame(lhs = c("M", "Y", "Y"), rhs = c("X", "M", "X"))))
  .S3method("med_estimates", "mockbad", function(mod, paths, standardized = TRUE, ...)
    list(coef = data.frame(est = 1)))
  expect_error(rmedsem(bad, indep = "X", med = "M", dep = "Y"),
               "med_estimates\\(\\) must return")
})

test_that("mock backend: estimates that break the contract are reported", {
  # a backend whose med_estimates() result is modified by mod$tweak
  .S3method("med_structure", "mocktweak", function(mod, ...)
    list(package = "tweak", vars = c("X", "M", "Y"), paths = mod$paths[, c("lhs", "rhs")]))
  .S3method("med_estimates", "mocktweak", function(mod, paths, standardized = TRUE, ...) {
    rows <- match(paste(paths$lhs, paths$rhs), paste(mod$paths$lhs, mod$paths$rhs))
    coef <- mod$paths[rows, ]
    mod$tweak(list(coef = coef, vcov = diag(coef$se^2, nrow = nrow(coef)),
                   standardized = TRUE))
  })
  tweaked <- function(tweak)
    structure(list(paths = mock_fit()$paths, tweak = tweak), class = "mocktweak")
  run <- function(tweak, ...)
    rmedsem(tweaked(tweak), indep = "X", med = "M", dep = "Y", ...)

  expect_s3_class(run(identity), "rmedsem")
  expect_error(run(\(e) { e$coef$est[1] <- NA; e }), "not finite")
  expect_error(run(\(e) { e$coef$se[2] <- -0.06; e$vcov[2, 2] <- 0.06^2; e }), "negative")
  expect_error(run(\(e) { e$coef$pvalue[1] <- 1.5; e }), "p-values outside")
  expect_error(run(\(e) { e$vcov[1, 2] <- 0.001; e }), "not symmetric")
  expect_error(run(\(e) { e$vcov[3, 3] <- 2 * e$vcov[3, 3]; e }), "diagonal of 'vcov'")
  expect_error(run(\(e) { e$coef <- e$coef[c(2, 1, 3), ]; e$vcov <- e$vcov[c(2, 1, 3), c(2, 1, 3)]; e }),
               "do not match the requested paths")
  expect_error(run(\(e) { e$standardized <- "yes"; e }), "'standardized'")
  # Upsilon needs standardized estimates
  unstd <- \(e) { e$standardized <- FALSE; e }
  expect_error(run(unstd), "Upsilon requires standardized estimates")
  expect_s3_class(run(unstd, effect.size = c("RIT", "RID")), "rmedsem")
})

test_that("mock backend: fixed paths (standard error zero) give an error", {
  fit <- mock_fit()
  fit$paths$se[3] <- 0
  expect_error(rmedsem(fit, indep = "X", med = "M", dep = "Y"),
               "'Y ~ X' are fixed in the model")
})

test_that("interaction terms: exact names first, ambiguous names give an error", {
  fit_with <- function(rhs_m, rhs_y) {
    fit <- mock_fit()
    fit$paths <- rbind(fit$paths,
      data.frame(lhs = c(rep("M", length(rhs_m)), rep("Y", length(rhs_y))),
                 rhs = c(rhs_m, rhs_y), est = 0.1, se = 0.05, pvalue = 0.05))
    fit
  }
  # X:W preferred over the concatenated XW
  set.seed(1)
  expect_warning(out <- rmedsem(fit_with(c("W", "X:W", "XW"), "W"), indep = "X", med = "M",
                                dep = "Y", moderator = "W", approach = "zlc"),
                 "not taken into account: 'XW'")
  expect_equal(out$moderation$coefs$moi$coef, 0.1)
  # both orders in the same regression: ambiguous
  expect_error(rmedsem(fit_with(c("W", "X:W", "W:X"), "W"), indep = "X", med = "M",
                       dep = "Y", moderator = "W"), "ambiguous")
  expect_error(rmedsem(fit_with(c("W", "XW", "WX"), "W"), indep = "X", med = "M",
                       dep = "Y", moderator = "W"), "ambiguous")
  # each regression is searched separately: W:X for Y, X:W for M
  set.seed(1)
  out <- rmedsem(fit_with(c("W", "X:W"), c("W", "W:X")), indep = "X", med = "M",
                 dep = "Y", moderator = "W", approach = "zlc")
  expect_equal(out$moderation$coefs$moi$coef, 0.1)
  expect_equal(out$moderation$coefs$doi$coef, 0.1)
})

test_that("mock backend: failed bootstrap samples are reported", {
  .S3method("med_structure", "mockboot", function(mod, ...)
    list(package = "mockboot", vars = c("X", "M", "Y"), paths = mod$paths[, c("lhs", "rhs")]))
  .S3method("med_estimates", "mockboot", function(mod, paths, standardized = TRUE, ...)
    list(coef = mod$paths, vcov = diag(mod$paths$se^2), standardized = TRUE))
  .S3method("med_draws", "mockboot", function(mod, paths, standardized = TRUE, ...) {
    set.seed(1)
    d <- sapply(seq_len(3), \(i) rnorm(mod$nok, mod$paths$est[i], mod$paths$se[i]))
    rmedsem:::draws_matrix(rbind(d, matrix(NA, 100 - mod$nok, 3)), "bootstrap")
  })
  fit <- function(nok) structure(list(paths = mock_fit()$paths, nok = nok), class = "mockboot")
  out <- expect_no_warning(rmedsem(fit(95), indep = "X", med = "M", dep = "Y"))
  expect_equal(c(out$nboot, out$nboot.requested), c(95, 100))
  expect_warning(out <- rmedsem(fit(60), indep = "X", med = "M", dep = "Y"),
                 "Only 60 of 100 bootstrap samples \\(60%\\)")
  expect_equal(c(out$nboot, out$nboot.requested), c(60, 100))
})

test_that("smaller argument checks", {
  fit <- mock_fit()
  expect_error(med_estimates(structure(list(), class = "foo"), data.frame()),
               "no med_estimates\\(\\) method for objects of class 'foo'")
  expect_warning(rmedsem(fit, indep = "X", med = "M", dep = "Y", nbootstrap = 50),
                 "'nbootstrap' are not used for models of class 'mockfit'")
  expect_warning(rmedsem(fit, indep = "X", med = "M", dep = "Y", hdi = TRUE),
                 "'hdi' is only used")
  out <- rmedsem(fit, indep = "X", med = "M", dep = "Y")
  expect_error(print(out, digits = 100), "between 1 and 15")
  expect_error(print(out, indent = 1000), "between 0 and 40")
  expect_error(print(summary(out), digits = 16), "between 1 and 15")
})

test_that("'seed' makes simulations reproducible and leaves the RNG state alone", {
  run <- function(...) rmedsem(mock_fit(), indep = "X", med = "M", dep = "Y", ...)
  set.seed(99)
  state <- .Random.seed
  a <- run(seed = 1)
  expect_identical(.Random.seed, state)
  b <- run(seed = 1)
  expect_identical(a$montc, b$montc)
  expect_identical(a$total.effect, b$total.effect)
  expect_false(identical(run(seed = 2)$montc, a$montc))
  expect_equal(a$seed, 1)
  # the same as set.seed() before the call
  set.seed(1)
  expect_identical(run()$montc, a$montc)
  expect_null(run()$seed)
  expect_error(run(seed = -1), "'seed'")
  expect_error(run(seed = "a"), "'seed'")
  # user-defined methods
  f <- function(effect, est, draws, level, ...) med_test_montecarlo(effect, est, draws, level)
  expect_identical(run(inference = list("sobel", f = f), seed = 3)$f,
                   run(inference = list("sobel", f = f), seed = 3)$f)
})

test_that("missing internal elements of other packages give a clear error", {
  x <- list(a = list(b = 1))
  expect_equal(internal_element(x, c("a", "b"), "lavaan"), 1)
  expect_null(internal_element(x, c("a", "z"), "lavaan", optional = TRUE))
  expect_error(internal_element(x, c("a", "z", "y"), "lavaan"),
               "no element 'a\\$z\\$y'.*may not be supported")
})

test_that("mock backend: invalid covariance matrices and draws give an error", {
  e <- list(coef = data.frame(est = c(1, 1), se = c(1, 1), pvalue = c(0.1, 0.1)),
            vcov = matrix(c(1, -1.5, -1.5, 1), 2))
  p <- data.frame(lhs = c("M", "Y"), rhs = c("X", "M"))
  expect_error(check_estimates(e, p), "not positive semidefinite")
  e$vcov <- matrix(1, 2, 2)  # singular: equality constraint
  expect_no_error(check_estimates(e, p))

  .S3method("med_draws", "mockdraws", function(mod, paths, ...) mod$draws)
  run <- function(draws) {
    fit <- mock_fit()
    fit$draws <- structure(draws, type = "bootstrap")
    class(fit) <- c("mockdraws", "mockfit")
    rmedsem(fit, "X", "M", "Y")
  }
  expect_no_error(run(matrix(c(0.4, 0.5, 0.6), 4, 3)))
  expect_error(run(matrix(0.5, 1, 3)), "no usable bootstrap draws")
  expect_error(run(matrix(c(0.4, Inf), 4, 3)), "no usable bootstrap draws")
})

test_that("mock backend: posterior summaries of moderated mediation", {
  fit <- mock_fit(moderation = TRUE)
  class(fit) <- c("mockpost", "mockfit")
  .S3method("med_draws", "mockpost", function(mod, paths, ...) {
    rows <- match(paste(paths$lhs, paths$rhs), paste(mod$paths$lhs, mod$paths$rhs))
    z <- qnorm(ppoints(500))
    d <- sapply(rows, \(r) mod$paths$est[r] + mod$paths$se[r] * z[(seq_along(z) * (2 * r + 1)) %% 500 + 1])
    structure(unname(d), type = "posterior")
  })
  run <- function(...) rmedsem(fit, "X", "M", "Y", moderator = "W", ...)
  out <- suppressWarnings(run())
  d <- med_draws(fit, data.frame(lhs = c("M", "Y"), rhs = c("X:W", "M")))
  p <- mean(d[, 1] * d[, 2] > 0)
  expect_equal(out$moderation$indirect.effect$pvpos, p)
  eff <- summary(out)$effects
  expect_equal(eff$pvpos[eff$effect == "indirect.moderation"], p)
  expect_false(anyNA(eff$pvpos))
  df <- as.data.frame(out)
  expect_equal(df$pvpos[df$effect == "indirect.moderation"], p)
  # M:W is not in the model: no probabilities
  expect_true(is.na(out$moderation$coefs$dom$pval))
  output <- capture.output(print(out))
  expect_match(output[1], "Posterior summary of indirect effect")
  expect_true(any(grepl("W: B = 0.080, SD = .*P\\(>0\\) = 1.000", output)))
  expect_false(any(grepl("p [<=]", output)))

  # user-defined methods: the whole result can be printed and plotted
  post <- function(effect, est, draws, level, ...) med_test_posterior(effect, est, draws, level)
  short <- function(...) post(...)[c("coef", "se", "pval", "lower", "upper")]
  out2 <- suppressWarnings(run(inference = list(short = short, post = post)))
  tab <- capture.output(print(out2))
  expect_true(any(grepl("short +post", tab)))
  row <- function(o) sub(".* ", "", grep("^Indirect effect", o, value = TRUE))
  expect_identical(row(tab), row(output))
  expect_output(print(suppressWarnings(run(inference = list(short = short)))), "Posterior SD")
  expect_no_error(ggplot2::ggplot_build(plot(out2)))
})

test_that("unused arguments are dropped, unnamed ones give an error", {
  fit <- mock_fit()
  class(fit) <- c("mockprep", "mockfit")
  .S3method("med_prepare", "mockprep", function(mod, nbootstrap = 100, ...) {
    mod$paths$est <- mod$paths$est * nbootstrap / 100
    mod
  })
  run <- function(...) rmedsem(fit, "X", "M", "Y", seed = 1, ...)
  expect_warning(out <- run(nboot = 50), "'nboot' are not used")
  expect_equal(out, run())
  expect_warning(out <- run(nboot = 50, nbootstrap = 200), "'nboot' are not used")
  expect_equal(out, run(nbootstrap = 200))
  expect_false(isTRUE(all.equal(run(nbootstrap = 200), run())))
  expect_warning(out <- run(paths = 1), "'paths' are not used")
  expect_equal(out, run())
  expect_error(rmedsem(fit, "X", "M", "Y", "zlc", 0.05, NULL, TRUE, 100, 0.95, NULL, NULL,
                       NULL, FALSE, 1, 99), "must be named")
})

test_that("other paths and feedback loops are found without a column 'zero'", {
  add_path <- function(lhs, rhs) {
    fit <- mock_fit()
    fit$paths <- rbind(fit$paths, data.frame(lhs = lhs, rhs = rhs, est = 0.1, se = 0.05,
                                             pvalue = 0.05))
    fit
  }
  run <- function(fit) rmedsem(fit, indep = "X", med = "M", dep = "Y", seed = 1)
  expect_warning(out <- run(add_path(c("V", "Y"), c("X", "V"))), "X -> V -> Y")
  expect_identical(out$other.routes, "X -> V -> Y")
  expect_warning(run(add_path("Y", "X:M")), "interaction of 'X' and 'M'")
  expect_error(run(add_path("M", "Y")), "feedback loop")
})
