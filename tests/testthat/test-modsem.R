test_that("modsem: basic mediation works", {
  skip_on_cran()
  skip_if_not_installed("modsem")

  m <- "
    OwnLook =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    SelfEst ~ OwnLook
    MentWell ~ OwnLook + SelfEst
  "

  est <- modsem::modsem(m, data = rmedsem::mchoice, method = "lms")
  out <- rmedsem(est, indep = "OwnLook", med = "SelfEst", dep = "MentWell")

  expect_s3_class(out, "rmedsem")
  expect_identical(class(out), "rmedsem")
  expect_equal(out$package, "modsem")
})

test_that("modsem: effect sizes computed", {
  skip_on_cran()
  skip_if_not_installed("modsem")

  m <- "
    OwnLook =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    SelfEst ~ OwnLook
    MentWell ~ OwnLook + SelfEst
  "

  est <- modsem::modsem(m, data = rmedsem::mchoice, method = "lms")
  out <- rmedsem(est, indep = "OwnLook", med = "SelfEst", dep = "MentWell",
                 effect.size = c("RIT", "RID"))

  expect_true("RIT" %in% names(out$effect.size))
  expect_true("RID" %in% names(out$effect.size))
})

test_that("modsem: moderated mediation with moderator", {
  skip_on_cran()
  skip_if_not_installed("modsem")

  m <- "
    OwnLook =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    smv =~ smv_kind + smv_caring + smv_understanding +
      smv_make_laughh + smv_funny + smv_sociable
    SelfEst ~ OwnLook + smv + smv:OwnLook
    MentWell ~ OwnLook + SelfEst + smv + smv:OwnLook
  "

  est <- modsem::modsem(m, data = rmedsem::mchoice, method = "lms")
  out <- rmedsem(est, indep = "OwnLook", med = "SelfEst", dep = "MentWell",
                 moderator = "smv")

  expect_true(out$moderation$has.moderator)
  expect_equal(out$moderation$moderator, "smv")
})

test_that("modsem: print extends default output with moderation block", {
  skip_on_cran()
  skip_if_not_installed("modsem")

  m <- "
    OwnLook =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    smv =~ smv_kind + smv_caring + smv_understanding +
      smv_make_laughh + smv_funny + smv_sociable
    SelfEst ~ OwnLook + smv + smv:OwnLook
    MentWell ~ OwnLook + SelfEst + smv + smv:OwnLook
  "

  est <- modsem::modsem(m, data = rmedsem::mchoice, method = "lms")
  out <- rmedsem(est, indep = "OwnLook", med = "SelfEst", dep = "MentWell",
                 moderator = "smv")

  output <- capture.output(print(out, indent = 5))
  expect_true(any(grepl("Baron and Kenny", output)))
  expect_true(any(grepl("^     STEP 1", output)))   # args passed via NextMethod
  expect_true(any(grepl("Direct moderation effects", output)))
  expect_false(any(grepl("ci = ", output)))
  # arrows point from predictor to outcome
  expect_true(any(grepl("^   OwnLook -> SelfEst +\\| smv", output)))
  expect_false(any(grepl("SelfEst +-> OwnLook", output)))
  ind <- output[which(output == "Indirect moderation effect, IE(1) - IE(0)") + 1]
  expect_match(ind, "OwnLook -> SelfEst -> MentWell \\| smv")
  tot <- output[which(output == "Total moderation effect") + 1]
  expect_match(tot, "OwnLook -> MentWell +\\| smv")

  output_ci <- capture.output(print(out, ci_moderation = TRUE))
  expect_true(any(grepl("95% CI = \\[", output_ci)))
})

test_that("modsem: moderation output fits into 80 characters", {
  skip_on_cran()
  skip_if_not_installed("modsem")

  m <- "
    OwnLook =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    OwnPers =~ smv_kind + smv_caring + smv_understanding +
      smv_make_laughh + smv_funny + smv_sociable
    SelfEst ~ OwnLook + OwnPers + OwnPers:OwnLook
    MentWell ~ OwnLook + SelfEst + OwnPers + OwnPers:OwnLook
  "
  est <- modsem::modsem(m, data = rmedsem::mchoice, method = "lms")
  out1 <- rmedsem(est, indep = "OwnPers:OwnLook", med = "SelfEst", dep = "MentWell")
  out2 <- rmedsem(est, indep = "OwnLook", med = "SelfEst", dep = "MentWell",
                  moderator = "OwnPers")
  output <- c(capture.output(print(out1)), capture.output(print(summary(out1))),
              capture.output(print(out2, ci_moderation = TRUE)))
  expect_lte(max(nchar(output)), 80)
  expect_true(any(grepl("95% CI = \\[", output)))
})


test_that("modsem: product-indicator models work unstandardized", {
  skip_on_cran()
  skip_if_not_installed("modsem")

  m <- "
    OwnLook =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    SelfEst ~ OwnLook
    MentWell ~ OwnLook + SelfEst
  "
  est <- modsem::modsem(m, data = rmedsem::mchoice, method = "dblcent")
  out <- rmedsem(est, indep = "OwnLook", med = "SelfEst", dep = "MentWell",
                 standardized = FALSE)
  pt <- modsem::parameter_estimates(est)
  b <- function(l, r) pt$est[pt$lhs == l & pt$op == "~" & pt$rhs == r]
  expect_false(out$standardized)
  expect_equal(out$sobel[["coef"]], b("SelfEst", "OwnLook") * b("MentWell", "SelfEst"))
})


test_that("modsem: multi-group models are rejected", {
  skip_on_cran()
  skip_if_not_installed("modsem")
  d <- rmedsem::mchoice
  set.seed(1)
  d$grp <- sample(c("g1", "g2"), nrow(d), TRUE)
  for (method in c("dblcent", "lms")) {
    est <- modsem::modsem(mchoice_simple, data = d, method = method, group = "grp")
    expect_error(rmedsem(est, indep = "OwnLook", med = "SelfEst", dep = "MentWell"),
                 "Multi-group models are not supported")
  }
})

test_that("paths that match several rows are rejected", {
  tab <- data.frame(lhs = c("y", "y"), op = "~", rhs = c("x", "x"))
  expect_error(path_rows(tab, data.frame(lhs = "y", rhs = "x")),
               "appear more than once")
})


# --- variance-covariance matrix of the (standardized) paths ---

test_that("modsem product-indicator models give the results of the lavaan model", {
  skip_on_cran()
  skip_if_not_installed("modsem")
  est <- modsem::modsem(mchoice_simple, data = rmedsem::mchoice, method = "dblcent")
  for (std in c(TRUE, FALSE)) {
    a <- rmedsem(est, "OwnLook", "SelfEst", "MentWell", standardized = std,
                 inference = c("sobel", "delta"))
    b <- rmedsem(modsem::extract_lavaan(est), "OwnLook", "SelfEst", "MentWell",
                 standardized = std, inference = c("sobel", "delta"))
    for (m in c("sobel", "delta"))
      expect_equal(a[[m]], b[[m]], tolerance = 1e-10)
    expect_equal(a$total.effect, b$total.effect, tolerance = 1e-10)
  }
})

test_that("modsem LMS: the standardized delta SE uses the joint covariances", {
  skip_on_cran()
  skip_if_not_installed("modsem")
  est <- modsem::modsem(mchoice_simple, data = rmedsem::mchoice, method = "lms")
  out <- rmedsem(est, "OwnLook", "SelfEst", "MentWell", inference = c("sobel", "delta"))
  # independent: covariance of the standardized estimates by modsem's
  # Monte-Carlo standardization (no delta method)
  set.seed(1)
  mc <- modsem:::standardizedSolutionCOEFS(est, monte.carlo = TRUE, mc.reps = 20000)
  nm <- c("SelfEst~OwnLook", "MentWell~SelfEst")
  a <- out$med.data$coefs$moi
  b <- out$med.data$coefs$dom
  g <- c(b, a)
  expect_equal(out$delta[["se"]], sqrt(drop(g %*% mc$vcov[nm, nm] %*% g)), tolerance = 0.03)
})

test_that("modsem LMS: equal labels are rejected for standardized estimates only", {
  skip_on_cran()
  skip_if_not_installed("modsem")
  m <- paste(mchoice_measurement, "SelfEst ~ a*OwnLook\n MentWell ~ OwnLook + a*SelfEst")
  est <- modsem::modsem(m, data = rmedsem::mchoice, method = "lms")
  expect_error(rmedsem(est, "OwnLook", "SelfEst", "MentWell"), "same label")
  # (Upsilon needs standardized estimates)
  out <- rmedsem(est, "OwnLook", "SelfEst", "MentWell", standardized = FALSE,
                 inference = c("sobel", "delta"), effect.size = c("RIT", "RID"))
  # unstandardized: the two paths are one parameter, var(a) = cov(a, a)
  V <- modsem::modsem_vcov(est, type = "all")
  a <- out$med.data$coefs$moi
  expect_equal(out$delta[["se"]], sqrt(4 * a^2 * V["a", "a"]), tolerance = 1e-8)
})

test_that("modsem: fixed paths give a clear error", {
  skip_if_not_installed("modsem")
  m <- "
    OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    SelfEst  ~ 0.3*OwnLook
    MentWell ~ OwnLook + SelfEst"
  for (method in c("lms", "dblcent")) {
    fit <- modsem::modsem(m, data = rmedsem::mchoice, method = method)
    expect_error(rmedsem(fit, "OwnLook", "SelfEst", "MentWell"),
                 "'SelfEst ~ OwnLook' are fixed in the model", label = method)
  }
})

test_that("modsem: non-convergence gives a warning", {
  skip_if_not_installed("modsem")
  fit <- regression_fit("modsem_simple")
  expect_no_warning(med_check(fit))
  fit$convergence <- FALSE
  expect_warning(med_check(fit), "did not converge")
})

test_that("modsem LMS: standardized results do not depend on the equation order", {
  skip_on_cran()
  # fixed in modsem 1.0.25 (modsem issue 205)
  skip_if_not_installed("modsem", "1.0.25")
  measurement <- paste(mchoice_measurement, "
    smv =~ smv_kind + smv_caring + smv_understanding +
      smv_make_laughh + smv_funny + smv_sociable
  ")
  first <- "SelfEst ~ OwnLook + smv + smv:OwnLook\n"
  second <- "MentWell ~ OwnLook + SelfEst + smv + smv:OwnLook\n"
  out <- lapply(c(paste0(measurement, first, second), paste0(measurement, second, first)),
                function(m) {
    fit <- modsem::modsem(m, data = rmedsem::mchoice, method = "lms")
    rmedsem(fit, "smv:OwnLook", "SelfEst", "MentWell", inference = c("sobel", "delta"),
            primary = "delta")
  })
  columns <- c("coef", "se")
  for (el in c("delta", "direct.effect", "total.effect"))
    expect_equal(out[[1]][[el]][columns], out[[2]][[el]][columns], tolerance = 0.01,
                 label = el)
  # corrected estimates given in the modsem issue
  expect_equal(out[[1]]$delta[["coef"]], -0.1362 * 0.5215, tolerance = 0.01)
  expect_equal(out[[1]]$direct.effect[["coef"]], -0.0072, tolerance = 0.02)
})

test_that("modsem: only product-indicator models have the scale of the product", {
  skip_if_not_installed("modsem")
  check <- function(fit)
    check_product_scale(mediation_paths(med_structure(fit), "OwnLook", "SelfEst",
                                        "MentWell", "smv"), med_structure(fit))
  fit <- modsem::modsem(mchoice_interaction, data = rmedsem::mchoice, method = "dblcent")
  expect_warning(check(fit), "'smvOwnLook' are not the effects")
  skip_on_cran()
  expect_no_warning(check(regression_fit("modsem_int")))
})

test_that("modsem: models without standard errors give a clear error", {
  skip_on_cran()
  skip_if_not_installed("modsem")
  fit <- suppressWarnings(suppressMessages(
    modsem::modsem(mchoice_simple, data = rmedsem::mchoice, method = "lms", calc.se = FALSE)))
  expect_error(rmedsem(fit, "OwnLook", "SelfEst", "MentWell"), "calc.se = TRUE")
})
