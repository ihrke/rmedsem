# --- Helpers ---
fit_hsbdemo <- function() {
  mod.txt <- "
    read ~ math
    science ~ read + math
  "
  lavaan::sem(mod.txt, data = rmedsem::hsbdemo)
}

fit_poldem <- function() {
  mod.txt <- "
    ind60 =~ x1 + x2 + x3
    dem60 =~ y1 + y2 + y3 + y4
    dem65 =~ y5 + y6 + y7 + y8
    dem60 ~ ind60
    dem65 ~ ind60 + dem60
  "
  lavaan::sem(mod.txt, data = lavaan::PoliticalDemocracy)
}


# --- Simple mediation (hsbdemo, observed variables) ---

test_that("lavaan: basic mediation returns correct structure", {
  mod <- fit_hsbdemo()
  out <- rmedsem(mod, indep = "math", med = "read", dep = "science")

  expect_s3_class(out, "rmedsem")
  expect_identical(class(out), "rmedsem")
  expect_equal(out$package, "lavaan")
  expect_equal(out$vars, list(med = "read", indep = "math", dep = "science"))
  expect_true(out$standardized)
})

test_that("lavaan: indirect effect estimates are consistent across methods", {
  mod <- fit_hsbdemo()
  out <- rmedsem(mod, indep = "math", med = "read", dep = "science")

  # All three methods should estimate the same indirect effect coefficient
  expect_equal(out$sobel["coef"], out$delta["coef"])
  expect_equal(out$sobel["coef"], out$montc["coef"], tolerance = 0.01)
})

test_that("lavaan: indirect effect matches product of path coefficients", {
  mod <- fit_hsbdemo()
  out <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                 standardized = TRUE)

  std <- lavaan::standardizedsolution(mod)
  beta_MX  <- std$est.std[std$lhs == "read" & std$rhs == "math" & std$op == "~"]
  beta_YMX <- std$est.std[std$lhs == "science" & std$rhs == "read" & std$op == "~"]
  expected_indirect <- beta_MX * beta_YMX

  expect_equal(unname(out$sobel["coef"]), expected_indirect, tolerance = 1e-6)
})

test_that("lavaan: total effect = indirect + direct", {
  mod <- fit_hsbdemo()
  out <- rmedsem(mod, indep = "math", med = "read", dep = "science")

  indirect <- unname(out$sobel["coef"])
  direct   <- unname(out$direct.effect["coef"])
  total    <- unname(out$total.effect["coef"])

  expect_equal(indirect + direct, total, tolerance = 0.02)
})

test_that("lavaan: RIT and RID are computed and sensible", {
  mod <- fit_hsbdemo()
  out <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                 effect.size = c("RIT", "RID"))

  expect_true("RIT" %in% names(out$effect.size))
  expect_true("RID" %in% names(out$effect.size))

  rit <- out$effect.size$RIT
  rid <- out$effect.size$RID

  # RIT = ind / tot
  expect_equal(rit$es, rit$ind_eff / rit$tot_eff, tolerance = 1e-10)
  # RID = ind / dir
  expect_equal(rid$es, rid$ind_eff / rid$dir_eff, tolerance = 1e-10)
  # ind_eff should be same in both (RID uses absolute values)
  expect_equal(abs(rit$ind_eff), rid$ind_eff)
  # tot = ind + dir
  expect_equal(rit$tot_eff, rit$ind_eff + rid$dir_eff, tolerance = 1e-10)
})

test_that("lavaan: effect.size parameter controls what is computed", {
  mod <- fit_hsbdemo()

  out_rit <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                     effect.size = "RIT")
  expect_true("RIT" %in% names(out_rit$effect.size))
  expect_false("RID" %in% names(out_rit$effect.size))

  out_rid <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                     effect.size = "RID")
  expect_false("RIT" %in% names(out_rid$effect.size))
  expect_true("RID" %in% names(out_rid$effect.size))
})

test_that("lavaan: unstandardized works", {
  mod <- fit_hsbdemo()
  out <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                 standardized = FALSE)

  expect_false(out$standardized)
  expect_s3_class(out, "rmedsem")

  # Unstandardized indirect effect should match product of unstd path coefficients
  pars <- lavaan::parameterEstimates(mod)
  beta_MX  <- pars$est[pars$lhs == "read" & pars$rhs == "math" & pars$op == "~"]
  beta_YMX <- pars$est[pars$lhs == "science" & pars$rhs == "read" & pars$op == "~"]

  expect_equal(unname(out$sobel["coef"]), beta_MX * beta_YMX, tolerance = 1e-6)
})

test_that("lavaan: normal intervals contain the point estimate", {
  mod <- fit_hsbdemo()
  out <- rmedsem(mod, indep = "math", med = "read", dep = "science")

  # not guaranteed for percentile intervals (Monte-Carlo, bootstrap)
  for (method in c("sobel", "delta")) {
    est <- out[[method]]
    expect_true(est["lower"] <= est["coef"])
    expect_true(est["coef"] <= est["upper"])
  }
})


# --- Latent variable model (PoliticalDemocracy) ---

test_that("lavaan: latent variable mediation works", {
  mod <- fit_poldem()
  out <- rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65")

  expect_s3_class(out, "rmedsem")
  expect_equal(out$vars$indep, "ind60")
  expect_equal(out$vars$med, "dem60")
  expect_equal(out$vars$dep, "dem65")
})

test_that("lavaan: latent model RIT/RID computed", {
  mod <- fit_poldem()
  out <- rmedsem(mod, indep = "ind60", med = "dem60", dep = "dem65",
                 effect.size = c("RIT", "RID"))

  expect_true(!is.null(out$effect.size$RIT))
  expect_true(!is.null(out$effect.size$RID))
  expect_true(is.finite(out$effect.size$RIT$es))
  expect_true(is.finite(out$effect.size$RID$es))
})


# --- Approach selection ---

test_that("lavaan: approach parameter controls output", {
  mod <- fit_hsbdemo()

  out_bk <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                    approach = "bk")
  expect_equal(out_bk$med.approach, "bk")

  out_zlc <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                     approach = "zlc")
  expect_equal(out_zlc$med.approach, "zlc")

  out_both <- rmedsem(mod, indep = "math", med = "read", dep = "science",
                      approach = c("bk", "zlc"))
  expect_equal(out_both$med.approach, c("bk", "zlc"))
})


# --- Input validation ---

test_that("lavaan: invalid inputs produce errors", {
  mod <- fit_hsbdemo()

  expect_error(rmedsem(mod, indep = 1, med = "read", dep = "science"))
  expect_error(rmedsem(mod, indep = "math", med = "read", dep = "science",
                       approach = "invalid"))
  expect_error(rmedsem(mod, indep = "math", med = "read", dep = "science",
                       effect.size = "INVALID"))
  expect_error(rmedsem(mod, indep = "math", med = "read", dep = "science",
                       p.threshold = 2))
})


# --- Moderated mediation with a product-indicator model ---

test_that("lavaan: moderated mediation with a product-indicator latent variable", {
  d <- rmedsem::mchoice
  look <- c("smv_attr_face", "smv_attr_body", "smv_sexy")
  pers <- c("smv_kind", "smv_caring", "smv_understanding")
  # matched pairs of mean-centered indicators
  for (i in 1:3)
    d[[paste0("lp", i)]] <- c(scale(d[[look[i]]], scale = FALSE) *
                                scale(d[[pers[i]]], scale = FALSE))
  model <- "
    OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
    OwnPers  =~ smv_kind + smv_caring + smv_understanding
    OwnLookOwnPers =~ lp1 + lp2 + lp3
    SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
    MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
    SelfEst  ~ OwnLook + OwnPers + OwnLookOwnPers
    MentWell ~ OwnLook + SelfEst + OwnPers + OwnLookOwnPers
  "
  mod <- lavaan::sem(model, data = d)
  set.seed(1)
  expect_warning(out <- rmedsem(mod, indep = "OwnLook", med = "SelfEst", dep = "MentWell",
                                moderator = "OwnPers", standardized = TRUE),
                 "Standardized effects of the interaction term")
  m <- out$moderation

  std <- lavaan::standardizedsolution(mod)
  est <- function(l, r) std$est.std[std$lhs == l & std$op == "~" & std$rhs == r]
  a3 <- est("SelfEst", "OwnLookOwnPers")
  b <- est("MentWell", "SelfEst")
  expect_equal(m$coefs$moi$coef, a3)
  expect_equal(m$coefs$doi$coef, est("MentWell", "OwnLookOwnPers"))
  expect_equal(m$indirect.effect$coef, a3 * b)
  # Monte-Carlo SE close to the delta-method SE of a3 * b
  V <- lavaan::lavInspect(mod, "vcov.std.all")
  g <- c(b, a3)
  nm <- c("SelfEst~OwnLookOwnPers", "MentWell~SelfEst")
  se_a3 <- std$se[std$lhs == "SelfEst" & std$rhs == "OwnLookOwnPers"]
  se_b <- std$se[std$lhs == "MentWell" & std$rhs == "SelfEst"]
  S <- V[nm, nm]
  diag(S) <- c(se_a3, se_b)^2
  expect_equal(m$indirect.effect$se, sqrt(drop(g %*% S %*% g)), tolerance = 0.1)

  # unknown moderators are reported
  expect_error(rmedsem(mod, indep = "OwnLook", med = "SelfEst", dep = "MentWell",
                       moderator = "foo"), "Moderator 'foo' not found")
})


# --- other directed paths from X to Y ---

two_mediator_fit <- function()
  lavaan::sem("
    read ~ a * math
    write ~ d * math
    science ~ b * read + c * math + e * write
    ab_c := a*b + c
    total := a*b + c + d*e
  ", data = rmedsem::hsbdemo)

test_that("other paths from X to Y are detected and the total is labelled", {
  fit <- two_mediator_fit()
  expect_warning(out <- rmedsem(fit, "math", "read", "science", standardized = FALSE),
                 "other directed paths from 'math' to 'science'")
  expect_identical(out$other.routes, "math -> write -> science")
  # the reported total is a * b + c (lavaan's defined parameter), not the
  # total effect of math on science
  pe <- lavaan::parameterEstimates(fit)
  expect_equal(out$total.effect[["coef"]], pe$est[pe$lhs == "ab_c"], tolerance = 1e-10)
  expect_false(isTRUE(all.equal(out$total.effect[["coef"]], pe$est[pe$lhs == "total"])))
  # RIT is not interpreted, the effect plot is not available
  expect_match(effect_size_problem(out, "RIT"), "other paths from X to Y")
  expect_output(print(summary(out)), "'Total' is a \\* b \\+ c for 'read' only")
  expect_error(plot(out, type = "effect"), "effect plot is not available")
})

test_that("covariates and paths into X do not count as other paths", {
  d <- transform(rmedsem::hsbdemo, ses2 = as.numeric(factor(ses)))
  fit <- lavaan::sem("math ~ ses2\n read ~ math + ses2\n science ~ read + math + ses2",
                     data = d)
  expect_no_warning(out <- rmedsem(fit, "math", "read", "science"))
  expect_identical(out$other.routes, character(0))
})

test_that("other_routes() finds paths through and around the mediator", {
  p <- data.frame(lhs = c("W", "M", "Y", "Y"), rhs = c("X", "W", "M", "X"))
  expect_identical(other_routes(p, "X", "M", "Y"), "X -> W -> M -> Y")
  # feedback loop between X and M: no other paths
  p <- data.frame(lhs = c("M", "X", "Y", "Y"), rhs = c("X", "M", "M", "X"))
  expect_identical(other_routes(p, "X", "M", "Y"), character(0))
})


# --- equality constraints and fixed paths ---

test_that("equality-constrained paths get the right covariances", {
  fit <- lavaan::sem("read ~ a * math\n science ~ a * read + math\n ind := a*a",
                     data = rmedsem::hsbdemo)
  # unstandardized: same as lavaan's defined parameter
  out <- rmedsem(fit, "math", "read", "science", standardized = FALSE,
                 effect.size = NULL)
  pe <- lavaan::parameterEstimates(fit)
  expect_equal(out$delta[["se"]], pe$se[pe$lhs == "ind"], tolerance = 1e-8)
  # standardized: delta method with the standardized vcov, by position (without
  # the defined parameter, whose standardized value is ambiguous)
  fit <- lavaan::sem("read ~ a * math\n science ~ a * read + math",
                     data = rmedsem::hsbdemo)
  out <- rmedsem(fit, "math", "read", "science")
  ss <- lavaan::standardizedSolution(fit)
  V <- lavaan::lavInspect(fit, "vcov.std.all")[1:3, 1:3]
  g <- c(ss$est.std[2], ss$est.std[1], 0)
  expect_equal(out$delta[["se"]], sqrt(drop(g %*% V %*% g)), tolerance = 1e-10)
})

test_that("the delta SE agrees with lavaan's defined parameter", {
  fit <- lavaan::sem("read ~ a * math\n science ~ b * read + math\n ind := a*b",
                     data = rmedsem::hsbdemo)
  out <- rmedsem(fit, "math", "read", "science", standardized = FALSE)
  pe <- lavaan::parameterEstimates(fit)
  expect_equal(out$delta[["coef"]], pe$est[pe$lhs == "ind"], tolerance = 1e-10)
  expect_equal(out$delta[["se"]], pe$se[pe$lhs == "ind"], tolerance = 1e-8)
})

test_that("fixed paths give a clear error", {
  fit <- lavaan::sem("read ~ math\n science ~ read + 0*math", data = rmedsem::hsbdemo)
  expect_error(rmedsem(fit, "math", "read", "science"),
               "'science ~ math' are fixed in the model")
  # also with a moderator
  set.seed(1)
  d <- data.frame(x = rnorm(200), w = rnorm(200))
  d$m <- 0.5 * d$x + 0.3 * d$x * d$w + rnorm(200)
  d$y <- 0.4 * d$m + 0.2 * d$x + rnorm(200)
  fit <- lavaan::sem("m ~ x + w + 0.3*x:w\n y ~ m + x", data = d)
  expect_error(rmedsem(fit, "x", "m", "y", moderator = "w"), "'m ~ x:w' are fixed")
})

test_that("models without standard errors give an error", {
  fit <- lavaan::sem("read ~ math\n science ~ read + math", data = rmedsem::hsbdemo,
                     se = "none")
  expect_error(rmedsem(fit, "math", "read", "science"), "needs standard errors")
})


# --- moderated mediation: estimands checked against lavaan ---

both_moderated_fit <- function() {
  set.seed(1)
  n <- 800
  x <- rnorm(n)
  w <- rnorm(n)
  m <- 0.5 * x + 0.2 * w + 0.3 * x * w + rnorm(n)
  y <- 0.4 * m + 0.1 * x + 0.1 * w + 0.25 * m * w + rnorm(n)
  d <- data.frame(x, w, m, y, xw = x * w, mw = m * w)
  lavaan::sem("
    m ~ a*x + w + a3*xw
    y ~ b*m + c*x + w + b3*mw
    ie0 := a*b
    ie1 := (a + a3)*(b + b3)
    change := ie1 - ie0
    slope0 := a*b3 + a3*b
  ", data = d)
}

test_that("moderation effects are IE(1) - IE(0) and the slope at W = 0", {
  fit <- both_moderated_fit()
  out <- rmedsem(fit, "x", "m", "y", moderator = "w", inference = c("sobel", "delta"))
  expect_false(out$standardized)
  pe <- lavaan::parameterEstimates(fit)
  def <- function(l) unlist(pe[pe$lhs == l & pe$op == ":=", c("est", "se")])
  expect_equal(unname(unlist(out$moderation$indirect.effect[c("coef", "se")])),
               unname(def("change")), tolerance = 1e-8)
  expect_equal(unname(unlist(out$moderation$indirect.slope[c("coef", "se")])),
               unname(def("slope0")), tolerance = 1e-8)
  expect_equal(out$delta[["coef"]], def("ie0")[["est"]], tolerance = 1e-10)
  output <- capture.output(print(out))
  expect_true(any(grepl("IE\\(1\\) - IE\\(0\\)", output)))
  expect_true(any(grepl("slope at 0", output)))
})

test_that("with one moderated path there is no separate slope", {
  set.seed(2)
  n <- 500
  x <- rnorm(n)
  w <- rnorm(n)
  m <- 0.5 * x + 0.3 * x * w + rnorm(n)
  y <- 0.4 * m + rnorm(n)
  fit <- lavaan::sem("m ~ x + w + xw\n y ~ m + x", data = data.frame(x, w, m, y, xw = x * w))
  out <- rmedsem(fit, "x", "m", "y", moderator = "w", inference = c("sobel", "delta"))
  expect_null(out$moderation$indirect.slope)
})

test_that("standardized moderation effects give a warning", {
  expect_warning(rmedsem(both_moderated_fit(), "x", "m", "y", moderator = "w",
                         standardized = TRUE),
                 "Standardized effects of the interaction term")
})

test_that("X:W has the scale of SD(X) * SD(W), a product variable has not", {
  set.seed(3)
  n <- 500
  x <- rnorm(n, 2, 2)
  w <- 0.5 * x + rnorm(n, 1, 1.5)
  m <- 0.4 * x + 0.3 * w + 0.25 * x * w + rnorm(n, 0, 2)
  y <- 0.5 * m + 0.3 * x + rnorm(n, 0, 2)
  d <- data.frame(x, w, m, y, xw = x * w)
  run <- function(term)
    rmedsem(lavaan::sem(sprintf("m ~ x + w + %s\n y ~ m + x", term), data = d),
            "x", "m", "y", moderator = "w", standardized = TRUE)
  # reference: regression with standardized x and w
  a3 <- coef(lm(scale(m) ~ scale(x) * scale(w)))[[4]]
  expect_no_warning(out <- run("x:w"))
  expect_equal(out$moderation$coefs$moi$coef, a3, tolerance = 0.005)
  expect_warning(out <- run("xw"), "'xw' are not the effects")
  expect_gt(out$moderation$coefs$moi$coef, 1.5 * a3)
  expect_match(plot(out)$labels$subtitle, "Effects at w = 0")
})

test_that("ordered mediators or outcomes give a warning", {
  d <- rmedsem::hsbdemo
  d$sci3 <- cut(d$science, 3, labels = FALSE)
  fit <- lavaan::sem("read ~ math\n sci3 ~ read + math", data = d, ordered = "sci3")
  expect_warning(rmedsem(fit, "math", "read", "sci3"), "'sci3' are ordered")
})


# --- feedback loops, constraints and interactions of X and M ---

test_that("feedback loops after X are rejected, loops through X are not", {
  p <- function(lhs, rhs) data.frame(lhs = c("M", "Y", "Y", lhs), rhs = c("X", "M", "X", rhs))
  expect_error(check_feedback(p("M", "Y"), "X", "Y"), "feedback loop between 'M' and 'Y'")
  expect_error(check_feedback(p(c("W", "M"), c("M", "W")), "X", "Y"), "feedback loop")
  expect_no_error(check_feedback(p(NULL, NULL), "X", "Y"))
  # into X, not affected by X, and without an effect on Y
  expect_no_error(check_feedback(p("X", "M"), "X", "Y"))
  expect_no_error(check_feedback(p(c("W", "V", "M"), c("V", "W", "W")), "X", "Y"))
  expect_no_error(check_feedback(p(c("W", "V", "W"), c("V", "W", "Y")), "X", "Y"))

  set.seed(1)
  e <- matrix(rnorm(500 * 5), ncol = 5)
  d <- data.frame(x = e[, 1], z1 = e[, 2], z2 = e[, 3])
  d$m <- (0.5 * d$x + d$z1 + e[, 4] + 0.4 * (0.3 * d$x + d$z2 + e[, 5])) / (1 - 0.4 * 0.4)
  d$y <- 0.4 * d$m + 0.3 * d$x + d$z2 + e[, 5]
  fit <- lavaan::sem("m ~ x + z1 + y\n y ~ x + z2 + m", data = d)
  expect_error(rmedsem(fit, "x", "m", "y"), "feedback loop")
  # a loop path fixed at zero is no loop
  fit <- lavaan::sem("m ~ x + z1 + 0*y\n y ~ x + z2 + m", data = d)
  expect_no_error(rmedsem(fit, "x", "m", "y"))
})

test_that("paths fixed by a constraint are rejected for both scales", {
  fit <- lavaan::sem("read ~ a * math\n science ~ read + math\n a == 0.5",
                     data = rmedsem::hsbdemo)
  for (std in c(TRUE, FALSE))
    expect_error(rmedsem(fit, "math", "read", "science", standardized = std),
                 "'read ~ math' are fixed")
})

test_that("paths fixed at zero are not other paths from X to Y", {
  fit <- lavaan::sem("read ~ math + write\n science ~ read + math + write\n write ~ 0*math",
                     data = rmedsem::hsbdemo)
  expect_no_warning(out <- rmedsem(fit, "math", "read", "science"))
  expect_length(out$other.routes, 0)
})

test_that("an interaction of X and M gives a warning", {
  d <- as.data.frame(scale(rmedsem::hsbdemo[c("math", "read", "science")]))
  fit <- lavaan::sem("read ~ math\n science ~ read + math + math:read", data = d)
  expect_warning(rmedsem(fit, "math", "read", "science"),
                 "interaction of 'math' and 'read' on 'science'")
})

test_that("ceq.simple = TRUE gives a clear error only with equality constraints", {
  run <- function(model)
    rmedsem(lavaan::sem(model, data = rmedsem::hsbdemo, ceq.simple = TRUE),
            "math", "read", "science")
  expect_error(run("read ~ a*math\n science ~ a*read + math"), "ceq.simple = FALSE")
  expect_no_error(run("read ~ math\n science ~ read + math"))
})

test_that("inadmissible bootstrap samples are counted", {
  expect_warning(fit <- lavaan::sem(mchoice_simple, data = rmedsem::mchoice[1:60, ],
                                    se = "bootstrap", bootstrap = 60, iseed = 1),
                 "nonadmissible")
  n <- length(attr(lavaan::lavInspect(fit, "boot"), "nonadmissible"))
  expect_gt(n, 0)
  for (std in c(TRUE, FALSE)) {
    out <- rmedsem(fit, "OwnLook", "SelfEst", "MentWell", standardized = std)
    expect_equal(out$nboot.inadmissible, n)
  }
  expect_output(print(out), sprintf("bootstrap 60 (%d inadmissible)", n), fixed = TRUE)
})

test_that("the coefficient plot points out other paths from X to Y", {
  fit <- lavaan::sem("read ~ math\n write ~ math\n science ~ read + math + write",
                     data = rmedsem::hsbdemo)
  out <- suppressWarnings(rmedsem(fit, "math", "read", "science"))
  expect_match(plot(out)$labels$caption, "other\npaths from 'math' to 'science'")
})

# --- interactions that are not analysed ---

interaction_data <- function(n = 400) {
  set.seed(1)
  d <- data.frame(X = rnorm(n, 5), Z = rnorm(n, 3))
  d$M <- 0.4*d$X + 0.3*d$Z + 0.4*d$X*d$Z + rnorm(n)
  d$Y <- 0.3*d$M + 0.2*d$X + rnorm(n)
  d$XZ <- d$X * d$Z
  d
}

test_that("a warning is given for interactions that are not taken into account", {
  d <- interaction_data()
  run <- function(model, ...)
    rmedsem(lavaan::sem(model, data = d), indep = "X", med = "M", dep = "Y",
            standardized = FALSE, inference = c("sobel", "delta"), ...)
  model <- "M ~ X + Z + X:Z\nY ~ M + X + Z"
  expect_warning(out <- run(model), "'X:Z'. The reported effects hold only where 'Z' is 0")
  # reference: predictions of regressions at Z = 0
  fit.m <- lm(M ~ X * Z, d)
  a0 <- diff(predict(fit.m, data.frame(X = 0:1, Z = 0)))
  b <- coef(lm(Y ~ M + X + Z, d))[["M"]]
  expect_equal(coef(out)[["indirect"]], unname(a0 * b), tolerance = 1e-5)
  # no warning if the interaction is analysed
  expect_no_warning(run(model, moderator = "Z"))
  expect_no_warning(rmedsem(lavaan::sem("M ~ X + Z + X:Z\nY ~ M + X + Z + X:Z", data = d),
                            indep = "X:Z", med = "M", dep = "Y", standardized = FALSE))
  # products named XZ, powers and interactions of M
  expect_warning(run("M ~ X + Z + XZ\nY ~ M + X + Z"), "'XZ'")
  expect_warning(run("M ~ X + X:X\nY ~ M + X"), "only where 'X' is 0")
  expect_warning(run("M ~ X + Z\nY ~ M + X + Z + M:Z"), "'M:Z'")
})

test_that("interactions of other variables are not reported as ignored", {
  p <- data.frame(lhs = c("M", "M", "M", "Y", "Y", "Y"),
                  rhs = c("X", "Z:V", "XZ", "M", "X", "X:Z"))
  f <- function(used = character(0), vars = c("X", "M", "Y", "Z", "V"))
    ignored_interactions(p, vars, used, "X", "M", "Y")
  expect_identical(f(), c(XZ = "'Z'", "X:Z" = "'Z'"))
  expect_length(f(used = c("XZ", "X:Z")), 0)
  # 'XZ' is an ordinary name if there is no variable Z
  expect_named(f(vars = c("X", "M", "Y")), "X:Z")
})

test_that("a warning is given for a moderator without main effect", {
  fit <- lavaan::sem("M ~ X + XZ\nY ~ M + X + Z", data = interaction_data())
  expect_warning(rmedsem(fit, "X", "M", "Y", moderator = "Z"), "not the path.s. 'M ~ Z'")
})

test_that("the error for a model with only a moderated direct path is correct", {
  fit <- lavaan::sem("M ~ X + Z\nY ~ M + X + Z + X:Z", data = interaction_data())
  expect_error(rmedsem(fit, "X", "M", "Y", moderator = "Z"),
               "with 'X' on 'M'.*with 'M' on 'Y': the indirect effect is not moderated")
})

test_that("paths from X to Y through a factor with indicator Y are found", {
  set.seed(2)
  n <- 500
  x <- rnorm(n)
  m <- 0.5*x + rnorm(n)
  f <- 0.6*x + rnorm(n)
  y <- 0.4*m + 0.2*x + 0.5*f + rnorm(n)
  d <- data.frame(x, m, y, i1 = f + rnorm(n, 0, 0.4), i2 = f + rnorm(n, 0, 0.4),
                  i3 = f + rnorm(n, 0, 0.4))
  fit <- lavaan::sem("F =~ i1 + i2 + i3 + l*y\nF ~ f*x\nm ~ a*x\ny ~ b*m + c*x
                      total := a*b + c + f*l", data = d)
  expect_warning(out <- rmedsem(fit, "x", "m", "y", standardized = FALSE), "x -> F -> y")
  expect_identical(out$other.routes, "x -> F -> y")
  expect_warning(RIT(out), "other paths")
  # reference: the missing part is the path through F, and the total effect of
  # the model is that of a regression of y on x
  pe <- lavaan::parameterEstimates(fit)
  total <- pe$est[pe$lhs == "total"]
  expect_equal(total, coef(lm(y ~ x))[["x"]], tolerance = 0.05)
  expect_equal(total - out$total.effect[["coef"]],
               prod(pe$est[pe$label %in% c("f", "l")]), tolerance = 1e-8)
  # a loading fixed at zero is no path
  fit0 <- lavaan::sem("F =~ i1 + i2 + i3 + 0*y\nF ~ x\nm ~ x\ny ~ m + x", data = d)
  expect_length(rmedsem(fit0, "x", "m", "y")$other.routes, 0)
})

test_that("long lists of other paths are shortened in messages", {
  expect_identical(format_routes(c("a", "b")), "a, b")
  expect_identical(format_routes(letters[1:7]), "a, b, c, d, e and 2 more")
})

test_that("the total effect has the p-value of lavaan's defined parameter", {
  fit <- lavaan::sem("read ~ a*math\nscience ~ b*read + c*math\ntotal := a*b + c",
                     data = rmedsem::hsbdemo[1:25, ])
  out <- rmedsem(fit, "math", "read", "science", standardized = FALSE,
                 inference = c("sobel", "delta"))
  pe <- lavaan::parameterEstimates(fit)
  expect_equal(out$total.effect[["pval"]], pe$pvalue[pe$lhs == "total"], tolerance = 1e-5)
  s <- summary(out)$effects
  expect_equal(s$pval[s$effect == "total"], out$total.effect[["pval"]])
})
