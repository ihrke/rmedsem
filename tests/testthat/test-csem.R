test_that("cSEM: basic mediation works", {
  skip_on_cran()
  skip_if_not_installed("cSEM")

  model <- "
    Attractive =~ face + sexy
    Appearance =~ body + appear + attract
    Muscle =~ muscle + strength + endur
    Appearance ~ Attractive
    Muscle ~ Appearance + Attractive
  "

  mod <- cSEM::csem(model, .data = na.omit(rmedsem::workout), .disattenuate = TRUE)
  # with disattenuation, many bootstrap samples are inadmissible and dropped by cSEM
  expect_warning(out <- rmedsem(mod, indep = "Attractive", med = "Appearance", dep = "Muscle"),
                 "bootstrap samples .* could be used")
  expect_lt(out$nboot, 0.9 * out$nboot.requested)
  expect_equal(out$nboot.requested, 1000)
  mod <- cSEM::csem(model, .data = na.omit(rmedsem::workout), .disattenuate = FALSE)
  out <- rmedsem(mod, indep = "Attractive", med = "Appearance", dep = "Muscle")

  expect_s3_class(out, "rmedsem")
  expect_identical(class(out), "rmedsem")
  expect_equal(out$package, "cSEM")
  expect_true(out$standardized)
})

test_that("cSEM: indirect effect structure is correct", {
  skip_on_cran()
  skip_if_not_installed("cSEM")

  model <- "
    Attractive =~ face + sexy
    Appearance =~ body + appear + attract
    Muscle =~ muscle + strength + endur
    Appearance ~ Attractive
    Muscle ~ Appearance + Attractive
  "

  mod <- cSEM::csem(model, .data = na.omit(rmedsem::workout), .disattenuate = FALSE)
  out <- rmedsem(mod, indep = "Attractive", med = "Appearance", dep = "Muscle")

  # Sobel and delta should have same coefficient
  expect_equal(out$sobel["coef"], out$delta["coef"])

  # CIs should bracket estimate
  expect_true(out$sobel["lower"] <= out$sobel["coef"])
  expect_true(out$sobel["coef"] <= out$sobel["upper"])
})

test_that("cSEM: effect sizes computed", {
  skip_on_cran()
  skip_if_not_installed("cSEM")

  model <- "
    Attractive =~ face + sexy
    Appearance =~ body + appear + attract
    Muscle =~ muscle + strength + endur
    Appearance ~ Attractive
    Muscle ~ Appearance + Attractive
  "

  mod <- cSEM::csem(model, .data = na.omit(rmedsem::workout), .disattenuate = FALSE)
  out <- rmedsem(mod, indep = "Attractive", med = "Appearance", dep = "Muscle",
                 effect.size = c("RIT", "RID"))

  expect_true("RIT" %in% names(out$effect.size))
  expect_true("RID" %in% names(out$effect.size))
  expect_true(out$effect.size$RIT$es > 0)
  expect_true(out$effect.size$RID$es > 0)
})

test_that("cSEM: uses boot estimation method", {
  skip_on_cran()
  skip_if_not_installed("cSEM")

  model <- "
    Attractive =~ face + sexy
    Appearance =~ body + appear + attract
    Muscle =~ muscle + strength + endur
    Appearance ~ Attractive
    Muscle ~ Appearance + Attractive
  "

  mod <- cSEM::csem(model, .data = na.omit(rmedsem::workout), .disattenuate = FALSE)
  out <- rmedsem(mod, indep = "Attractive", med = "Appearance", dep = "Muscle")

  expect_true("boot" %in% names(out))
  expect_equal(out$est.methods, c("sobel", "delta", "boot"))
})

test_that("cSEM: summary, coef, confint and nobs work", {
  skip_on_cran()
  skip_if_not_installed("cSEM")

  model <- "
    OwnLook =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    SelfEst ~ OwnLook
    MentWell ~ OwnLook + SelfEst
  "
  cs <- cSEM::csem(rmedsem::mchoice, model)
  out <- rmedsem(cs, indep = "OwnLook", med = "SelfEst", dep = "MentWell",
                 nbootstrap = 50)
  s <- summary(out)
  expect_equal(s$zlc.method, "boot")
  expect_equal(nobs(out), nrow(rmedsem::mchoice))
  expect_equal(confint(out)["indirect", ], unname(out$boot[c("lower", "upper")]),
               ignore_attr = TRUE)
})

test_that("cSEM: results are reproducible with set.seed() and seed", {
  skip_on_cran()
  skip_if_not_installed("cSEM")

  model <- "
    OwnLook =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    SelfEst ~ OwnLook
    MentWell ~ OwnLook + SelfEst
  "
  cs <- cSEM::csem(rmedsem::mchoice, model)
  run <- function(...) rmedsem(cs, indep = "OwnLook", med = "SelfEst",
                               dep = "MentWell", nbootstrap = 30, ...)
  set.seed(2025); o1 <- run()
  set.seed(2025); o2 <- run()
  expect_identical(o1$boot, o2$boot)
  expect_identical(o1$direct.effect, o2$direct.effect)

  expect_identical(run(seed = 7)$boot, run(seed = 7)$boot)
  expect_error(run(seed = -1), "'seed'")
})

test_that("cSEM: interaction terms in cSEM's notation (X.W)", {
  skip_on_cran()
  skip_if_not_installed("cSEM")
  model <- "
    OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
    SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    smv =~ smv_kind + smv_caring + smv_understanding
    SelfEst ~ OwnLook + smv + smv.OwnLook
    MentWell ~ OwnLook + SelfEst + smv + smv.OwnLook
  "
  fit <- cSEM::csem(rmedsem::mchoice, model)
  out <- rmedsem(fit, "OwnLook", "SelfEst", "MentWell", moderator = "smv",
                 nbootstrap = 50, seed = 1)
  # reference: cSEM's path estimates
  pe <- cSEM::summarize(fit)$Estimates$Path_estimates
  est <- setNames(pe$Estimate, pe$Name)
  a3 <- est[["SelfEst ~ smv.OwnLook"]]
  c3 <- est[["MentWell ~ smv.OwnLook"]]
  b <- est[["MentWell ~ SelfEst"]]
  m <- out$moderation
  expect_equal(m$coefs$moi$coef, a3)
  expect_equal(m$coefs$doi$coef, c3)
  expect_equal(m$indirect.effect$coef, a3 * b)  # b3 = 0: IE(1) - IE(0) = a3 * b
  expect_equal(m$total.effect$coef, a3 * b + c3)
  # mediated moderation, with the interaction written in both orders
  for (x in c("smv:OwnLook", "OwnLook:smv")) {
    out <- rmedsem(fit, x, "SelfEst", "MentWell", nbootstrap = 50, seed = 1)
    expect_equal(out$boot[["coef"]], a3 * b)
    expect_equal(out$direct.effect[["coef"]], c3)
  }
})

test_that("cSEM: its own arguments are not reported as unused", {
  skip_on_cran()
  skip_if_not_installed("cSEM")
  fit <- cSEM::csem(rmedsem::mchoice, mchoice_simple)
  expect_no_warning(rmedsem(fit, "OwnLook", "SelfEst", "MentWell", nbootstrap = 50, seed = 1))
  expect_warning(out <- rmedsem(fit, "OwnLook", "SelfEst", "MentWell", nboot = 30,
                                nbootstrap = 50, seed = 1),
                 "'nboot' are not used")
  expect_equal(out$nboot.requested, 50)
})

test_that("cSEM: inadmissible solutions give a warning", {
  skip_on_cran()
  skip_if_not_installed("cSEM")
  fit <- cSEM::csem(rmedsem::mchoice, mchoice_simple)
  expect_no_warning(med_check(fit))
  local_mocked_bindings(verify = function(...) c("1" = FALSE, "2" = TRUE), .package = "cSEM")
  expect_warning(med_check(fit), "inadmissible")
})
