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
