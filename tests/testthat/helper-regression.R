# Models and calls for the regression test (test-regression.R). The reference
# results in _ref/ were created with rmedsem 1.1.1 by _ref/make_refs.R, which
# uses the same definitions.

mchoice_measurement <- "
  OwnLook  =~ smv_attr_face + smv_attr_body + smv_sexy
  SelfEst  =~ ses_satis + ses_qualities + ses_able_todo
  MentWell =~ mwb_optimistic + mwb_useful + mwb_energy
"
mchoice_simple <- paste(mchoice_measurement, "
  SelfEst  ~ OwnLook
  MentWell ~ OwnLook + SelfEst
")
mchoice_interaction <- paste(mchoice_measurement, "
  smv =~ smv_kind + smv_caring + smv_understanding +
    smv_make_laughh + smv_funny + smv_sociable
  SelfEst ~ OwnLook + smv + smv:OwnLook
  MentWell ~ OwnLook + SelfEst + smv + smv:OwnLook
")
poldem_model <- "
  ind60 =~ x1 + x2 + x3
  dem60 =~ y1 + y2 + y3 + y4
  dem65 =~ y5 + y6 + y7 + y8
  dem60 ~ ind60
  dem65 ~ ind60 + dem60
"

regression_fits <- new.env()

# fit a model once per session
regression_fit <- function(name) {
  if (is.null(regression_fits[[name]]))
    regression_fits[[name]] <- switch(name,
      lavaan_hsb = lavaan::sem("read ~ math\nscience ~ read + math",
                               data = rmedsem::hsbdemo),
      lavaan_poldem = lavaan::sem(poldem_model, data = lavaan::PoliticalDemocracy),
      csem = cSEM::csem(rmedsem::mchoice, mchoice_simple),
      plssem = suppressWarnings(plssem::pls(mchoice_simple, rmedsem::mchoice,
                                            bootstrap = TRUE, boot.R = 200,
                                            boot.iseed = 1)),
      plssem_mcpls = suppressWarnings(plssem::pls(
        mchoice_interaction, rmedsem::mchoice,
        ordered = names(rmedsem::mchoice), bootstrap = TRUE, boot.R = 20,
        boot.iseed = 1)),
      blavaan = {
        # bsem() evaluates a call to blavaan() in the calling frame, which
        # must see the attached package
        suppressMessages(require(blavaan, quietly = TRUE))
        env <- list2env(list(model = poldem_model), parent = globalenv())
        suppressWarnings(eval(quote(
          blavaan::bsem(model, data = lavaan::PoliticalDemocracy, std.lv = TRUE,
                        meanstructure = TRUE, n.chains = 1, save.lvs = TRUE,
                        burnin = 250, sample = 250, seed = 1,
                        bcontrol = list(refresh = 0))), env))
      },
      modsem_simple = modsem::modsem(mchoice_simple, data = rmedsem::mchoice,
                                     method = "lms"),
      modsem_int = modsem::modsem(mchoice_interaction, data = rmedsem::mchoice,
                                  method = "lms"))
  regression_fits[[name]]
}

# one entry per reference result: the model, the rmedsem() arguments and the
# package needed
regression_cases <- list(
  lavaan_std = list(fit = "lavaan_hsb", pkg = "lavaan",
                    args = list(indep = "math", med = "read", dep = "science")),
  lavaan_unstd = list(fit = "lavaan_hsb", pkg = "lavaan",
                      args = list(indep = "math", med = "read", dep = "science",
                                  standardized = FALSE)),
  lavaan_latent = list(fit = "lavaan_poldem", pkg = "lavaan",
                       args = list(indep = "ind60", med = "dem60", dep = "dem65")),
  csem = list(fit = "csem", pkg = "cSEM",
              args = list(indep = "OwnLook", med = "SelfEst", dep = "MentWell",
                          nbootstrap = 200, seed = 1)),
  plssem = list(fit = "plssem", pkg = "plssem",
                args = list(indep = "OwnLook", med = "SelfEst", dep = "MentWell")),
  plssem_mcpls = list(fit = "plssem_mcpls", pkg = "plssem",
                      args = list(indep = "smv:OwnLook", med = "SelfEst",
                                  dep = "MentWell")),
  blavaan_et = list(fit = "blavaan", pkg = "blavaan",
                    args = list(indep = "ind60", med = "dem60", dep = "dem65")),
  blavaan_hdi = list(fit = "blavaan", pkg = c("blavaan", "HDInterval"),
                     args = list(indep = "ind60", med = "dem60", dep = "dem65",
                                 hdi = TRUE)),
  modsem_simple = list(fit = "modsem_simple", pkg = "modsem",
                       args = list(indep = "OwnLook", med = "SelfEst",
                                   dep = "MentWell")),
  modsem_medmod = list(fit = "modsem_int", pkg = "modsem",
                       args = list(indep = "smv:OwnLook", med = "SelfEst",
                                   dep = "MentWell")),
  modsem_modmed = list(fit = "modsem_int", pkg = "modsem",
                       # standardized as in 1.1.1 (the default is now
                       # unstandardized with a moderator)
                       args = list(indep = "OwnLook", med = "SelfEst",
                                   dep = "MentWell", moderator = "smv",
                                   standardized = TRUE))
)

# run one case with a fixed seed
regression_run <- function(case) {
  set.seed(1)
  suppressWarnings(do.call(rmedsem, c(list(regression_fit(case$fit)), case$args)))
}
