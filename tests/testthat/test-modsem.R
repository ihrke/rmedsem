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
  ind <- output[which(output == "Indirect moderation effect") + 1]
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
