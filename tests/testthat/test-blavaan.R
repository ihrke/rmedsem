# blavaan needs to be on the search path for its internal dispatch
# Fit the model once and reuse across tests (MCMC is slow)
blav_mod <- NULL

setup_blavaan <- function() {
  if (!is.null(blav_mod)) return(blav_mod)

  mod.txt <- "
    ind60 =~ x1 + x2 + x3
    dem60 =~ y1 + y2 + y3 + y4
    dem65 =~ y5 + y6 + y7 + y8
    dem60 ~ ind60
    dem65 ~ ind60 + dem60
  "

  require(blavaan)
  suppressWarnings({
    blav_mod <<- blavaan::bsem(mod.txt, data = lavaan::PoliticalDemocracy,
                               std.lv = TRUE, meanstructure = TRUE,
                               n.chains = 2, save.lvs = TRUE,
                               burnin = 500, sample = 1500, seed = 1,
                               bcontrol = list(refresh = 0))
  })
  # the standardized posterior is computed once for all tests; the regression
  # test and the prior test pass models without it
  blav_mod <<- med_prepare(blav_mod)
  blav_mod
}


test_that("blavaan: basic mediation works", {
  skip_on_cran()
  skip_if_not_installed("blavaan")

  mod <- setup_blavaan()
  out <- rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65")

  expect_s3_class(out, "rmedsem")
  expect_identical(class(out), "rmedsem")
  expect_equal(out$package, "blavaan")
  expect_true(out$standardized)
})

test_that("blavaan: effect sizes are computed", {
  skip_on_cran()
  skip_if_not_installed("blavaan")

  mod <- setup_blavaan()
  out <- rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65",
                 effect.size = c("RIT", "RID"))

  expect_true("RIT" %in% names(out$effect.size))
  expect_true("RID" %in% names(out$effect.size))
  expect_true(is.finite(out$effect.size$RIT$es))
  expect_true(is.finite(out$effect.size$RID$es))
})

test_that("blavaan: Bayesian-specific output fields present", {
  skip_on_cran()
  skip_if_not_installed("blavaan")

  mod <- setup_blavaan()
  out <- rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65")

  # Check Bayesian-specific fields
  expect_true("bayes" %in% names(out))
  expect_true("pvpos" %in% names(out$bayes))
  expect_true("pvneg" %in% names(out$bayes))
  expect_true("ERpos" %in% names(out$bayes))
  expect_true("ERneg" %in% names(out$bayes))
  expect_true("prior" %in% names(out))
})

test_that("blavaan: print table rows match the stored values", {
  skip_on_cran()
  skip_if_not_installed("blavaan")

  mod <- setup_blavaan()
  out <- rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65")
  output <- capture.output(print(out))

  row <- function(lab) trimws(sub(lab, "", output[startsWith(output, lab)], fixed = TRUE))
  expect_equal(as.numeric(row("P(>0)")), unname(out$bayes["pvpos"]), tolerance = 1e-3)
  expect_equal(as.numeric(row("P(<0)")), unname(out$bayes["pvneg"]), tolerance = 1e-3)
  ci <- as.numeric(strsplit(gsub("\\[|\\]", "", row("95% CI")), ",")[[1]])
  expect_equal(ci, unname(out$bayes[c("lower", "upper")]), tolerance = 1e-2)
  expect_false(any(grepl("Baron and Kenny", output)))
  expect_equal(output[length(output)], "")
})

test_that("blavaan: model is checked for variables and paths", {
  skip_on_cran()
  skip_if_not_installed("blavaan")

  mod <- setup_blavaan()
  expect_error(rmedsem(mod, indep = "ind60", med = "foo", dep = "dem65"),
               "Variable 'foo' \\(argument 'med'\\) not found")
  expect_error(rmedsem(mod, indep = "dem60", med = "ind60", dep = "dem65"),
               "'ind60 ~ dem60' \\(X -> M\\)")
})

test_that("blavaan: summary, coef, confint, nobs and as.data.frame work", {
  skip_on_cran()
  skip_if_not_installed("blavaan")

  mod <- setup_blavaan()
  out <- rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65",
                 ci.two.tailed = 0.9)
  s <- summary(out)
  expect_s3_class(s, "summary.rmedsem")
  expect_equal(s$effects$method[1], "bayes")
  expect_null(s$mediation$bk)
  expect_output(print(s), "90% credible interval")
  expect_output(print(s), "Post. SD +P\\(>0\\) +P\\(<0\\)")
  expect_false(any(grepl("z-value", capture.output(print(s)))))
  # the probabilities of the direct effect are those of its posterior draws
  expect_equal(s$effects$pvpos[s$effects$effect == "direct"],
               unname(out$direct.effect[["pvpos"]]))

  expect_equal(coef(out)[["indirect"]], unname(out$bayes["coef"]))
  expect_equal(colnames(confint(out)), c("5 %", "95 %"))
  expect_equal(nobs(out), 75L)

  df <- as.data.frame(out)
  expect_s3_class(df, "data.frame")
  expect_equal(df$method, "bayes")
})

test_that("blavaan: hdi switches between equal-tailed intervals and HDI", {
  skip_on_cran()
  skip_if_not_installed("blavaan")
  skip_if_not_installed("HDInterval")

  mod <- setup_blavaan()
  out_ci  <- rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65")
  out_hdi <- rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65", hdi = TRUE)

  draws <- blavaan::standardizedposterior(mod)
  ind <- draws[, "dem60~ind60"] * draws[, "dem65~dem60"]
  expect_equal(unname(out_ci$bayes[c("lower", "upper")]),
               unname(stats::quantile(ind, c(0.025, 0.975))))
  expect_equal(unname(out_hdi$bayes[c("lower", "upper")]),
               unname(HDInterval::hdi(ind, credMass = 0.95)[c("lower", "upper")]))

  expect_equal(out_ci$ci.type, "CI")
  expect_equal(out_hdi$ci.type, "HDI")
  expect_equal(colnames(confint(out_hdi)), c("lower", "upper"))
  expect_true(any(grepl("^95% HDI ", capture.output(print(out_hdi)))))
  expect_output(print(summary(out_hdi)), "95% HDI")
  expect_error(rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65", hdi = NA),
               "'hdi'")
})

test_that("blavaan: output fits into 80 characters", {
  skip_on_cran()
  skip_if_not_installed("blavaan")

  mod <- setup_blavaan()
  out <- rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65")
  output <- c(capture.output(print(out)), capture.output(print(summary(out))))
  expect_lte(max(nchar(output)), 80)
})

test_that("blavaan: table has no z-value row and readable evidence ratios", {
  skip_on_cran()
  skip_if_not_installed("blavaan")

  mod <- setup_blavaan()
  out <- rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65")
  output <- capture.output(print(out))
  expect_false(any(grepl("^z-value", output)))
  expect_true(any(grepl("^Posterior SD", output)))
  er <- trimws(sub("^ER\\+", "", output[startsWith(output, "ER+")]))
  expect_false(grepl("\\.000$", er))
})


test_that("blavaan: frequentist tests are rejected for posterior draws", {
  skip_on_cran()
  skip_if_not_installed("blavaan")
  mod <- setup_blavaan()
  expect_error(rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65",
                       inference = c("sobel", "delta")),
               "frequentist test\\(s\\) 'sobel', 'delta' cannot be used")
})

test_that("blavaan: user-defined posterior methods are not classified", {
  skip_on_cran()
  skip_if_not_installed("blavaan")
  mod <- setup_blavaan()
  post <- function(effect, est, draws, level, ...)
    med_test_posterior(effect, est, draws, level)
  out <- rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65",
                 inference = list(post = post))
  expect_true(out$posterior)
  expect_null(out$classification$bk)
  expect_null(out$classification$zlc)
})

test_that("blavaan: RID uses the credible interval of the direct effect", {
  skip_on_cran()
  skip_if_not_installed("blavaan")
  out <- rmedsem(setup_blavaan(), indep = "ind60", med = "dem60", dep = "dem65",
                 effect.size = c("RIT", "RID"))
  d <- out$direct.effect
  excludes <- d[["lower"]] > 0 || d[["upper"]] < 0
  expect_identical(is.null(effect_size_problem(out, "RID")), excludes)
  # an interval that includes 0 (whatever the posterior tail probability)
  out$direct.effect[c("lower", "upper", "pval")] <- c(-0.1, 0.3, 0.001)
  expect_match(effect_size_problem(out, "RID"), "95% CI of the direct effect .* includes 0")
  out$direct.effect[c("lower", "upper", "pval")] <- c(0.1, 0.3, 0.2)
  expect_null(effect_size_problem(out, "RID"))
})

test_that("blavaan: convergence warnings for a single short chain", {
  skip_on_cran()
  skip_if_not_installed("blavaan")
  fit <- regression_fit("blavaan")  # one chain, 250 samples
  w <- testthat::capture_warnings(med_check(fit))
  expect_match(w, "single chain", all = FALSE)
  expect_match(w, "effective sample size is below 100", all = FALSE)
  expect_no_warning(med_check(setup_blavaan()))
})

test_that("blavaan: the priors of the paths are reported", {
  skip_on_cran()
  skip_if_not_installed("blavaan")
  m <- "ind60 =~ x1 + x2 + x3
        dem60 =~ y1 + y2 + y3 + y4
        dem65 =~ y5 + y6 + y7 + y8
        dem60 ~ ind60
        dem65 ~ prior('normal(0.5,1)')*ind60 + dem60"
  fit <- suppressWarnings(blavaan::bsem(m, data = lavaan::PoliticalDemocracy, std.lv = TRUE,
                                        n.chains = 1, burnin = 100, sample = 100, seed = 1,
                                        bcontrol = list(refresh = 0)))
  pt <- lavaan::parTable(fit)
  ref <- pt$prior[pt$op == "~"]
  out <- suppressWarnings(rmedsem(fit, "ind60", "dem60", "dem65"))
  expect_equal(unname(out$prior$paths), ref[c(1, 3, 2)])  # a, b, c
  expect_equal(out$prior$paths[["dem65 ~ ind60"]], "normal(0.5,1)")
  output <- capture.output(print(out))
  expect_true(any(grepl("dem65 ~ ind60: normal\\(0.5,1\\)", output)))
  # the same prior for all paths is printed once
  output <- capture.output(print(suppressWarnings(rmedsem(setup_blavaan(), "ind60", "dem60",
                                                          "dem65"))))
  expect_true(any(grepl("^Prior of the paths: normal\\(0,10\\)", output)))
})
