# The checks of the model structure must work for every backend: other paths
# from X to Y, and interactions that are not analysed

two_mediators <- "
  OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
  SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
  MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
  smv      =~ smv_kind + smv_caring + smv_understanding
  smv      ~ OwnLook
  SelfEst  ~ OwnLook
  MentWell ~ OwnLook + SelfEst + smv
"
with_interaction <- function(term) sprintf("
  OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
  SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
  MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
  smv      =~ smv_kind + smv_caring + smv_understanding
  SelfEst  ~ OwnLook + smv + %s
  MentWell ~ OwnLook + SelfEst + smv
", term)

# all warnings of an analysis, and its result
analyse <- function(fit, ...) {
  msg <- character(0)
  out <- withCallingHandlers(
    rmedsem(fit, "OwnLook", "SelfEst", "MentWell", seed = 1, ...),
    warning = function(w) {
      msg <<- c(msg, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  list(out = out, msg = msg)
}
check_backend <- function(fit, term, ...) {
  r <- analyse(fit(two_mediators), ...)
  expect_identical(r$out$other.routes, "OwnLook -> smv -> MentWell")
  expect_true(any(grepl("other directed paths", r$msg)))
  f <- fit(with_interaction(term))
  ignored <- "not taken into account.*hold only where 'smv' is 0"
  expect_true(any(grepl(ignored, analyse(f, ...)$msg)))
  expect_false(any(grepl(paste0(ignored, "|but not the path"),
                         analyse(f, moderator = "smv", ...)$msg)))
}

test_that("model checks: cSEM", {
  skip_on_cran()
  skip_if_not_installed("cSEM")
  check_backend(\(m) cSEM::csem(rmedsem::mchoice, m), "smv.OwnLook", nbootstrap = 20)
})

test_that("model checks: plssem", {
  skip_on_cran()
  skip_if_not_installed("plssem")
  check_backend(\(m) suppressWarnings(plssem::pls(m, rmedsem::mchoice, bootstrap = TRUE,
                                                  boot.R = 20, boot.iseed = 1)),
                "smv:OwnLook")
})

test_that("model checks: modsem", {
  skip_on_cran()
  skip_if_not_installed("modsem")
  fit <- \(m) suppressMessages(modsem::modsem(m, rmedsem::mchoice, method = "dblcent"))
  check_backend(fit, "smv:OwnLook")
  # a path fixed at zero is no path
  r <- analyse(fit(sub("smv      ~ OwnLook", "smv ~ 0*OwnLook", two_mediators)))
  expect_length(r$out$other.routes, 0)
})
