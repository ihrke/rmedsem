# --- Helpers ---
fit_hsbdemo_out <- function(...) {
  mod <- lavaan::sem("read ~ math\nscience ~ read + math", data = rmedsem::hsbdemo)
  rmedsem(mod, indep = "math", med = "read", dep = "science", ...)
}

# minimal result object, e.g. modified by the user
fake_rmedsem <- function(p_moi = 0.01, p_dom = 0.01, p_doi = 0.01,
                         p_ind = 0.01, approach = c("bk", "zlc")) {
  est <- function(p) c(coef = 0.3, se = 0.1, zval = 3, pval = p, lower = 0.1, upper = 0.5)
  structure(list(
    package = "fakepkg", standardized = TRUE,
    vars = list(med = "M", indep = "X", dep = "Y"),
    est.methods = c("sobel", "perm"),
    sobel = est(p_ind), perm = est(p_ind),
    direct.effect = c(coef = 0.2, se = 0.1, pval = p_doi, lower = 0, upper = 0.4),
    total.effect = c(coef = 0.5, se = 0.1, lower = 0.3, upper = 0.7),
    med.approach = approach,
    effect.size = list(),
    med.data = list(sig_thresh = 0.05,
                    coefs = list(moi = 0.5, dom = 0.6, doi = 0.2),
                    pvals = list(moi = p_moi, dom = p_dom, doi = p_doi))
  ), class = "rmedsem")
}


# --- S3 dispatch ---

test_that("rmedsem has a single result class with registered methods", {
  expect_false(is.null(getS3method("print", "rmedsem", optional = TRUE)))
  expect_null(getS3method("print", "rmedsem_blavaan", optional = TRUE))
  expect_null(getS3method("print", "rmedsem_modsem", optional = TRUE))
  methods <- as.character(utils::methods(class = "rmedsem"))
  expect_true(all(c("print.rmedsem", "summary.rmedsem", "coef.rmedsem",
                    "confint.rmedsem", "nobs.rmedsem", "plot.rmedsem",
                    "as.data.frame.rmedsem") %in% methods))
})

test_that("print works for results with unknown methods", {
  out <- fake_rmedsem()
  output <- capture.output(print(out))
  expect_true(any(grepl("Model estimated with package 'fakepkg'", output)))
  # unknown method is labelled by its name and used for ZLC by default
  expect_true(any(grepl("perm", output[grepl("Sobel", output)])))
  expect_true(any(grepl("Test of the indirect effect: perm,", output)))
})

test_that("zlc.method selects the method used for ZLC", {
  out <- fake_rmedsem()
  out$zlc.method <- "sobel"
  output <- capture.output(print(out))
  expect_true(any(grepl("Test of the indirect effect: Sobel,", output)))
})

test_that("built-in frequentist backends store zlc.method", {
  out <- fit_hsbdemo_out()
  expect_equal(out$zlc.method, "montc")
})


# --- BK / ZLC conclusions ---

test_that("BK always prints a conclusion", {
  grid <- expand.grid(p_moi = c(0.01, 0.5), p_dom = c(0.01, 0.5),
                      p_doi = c(0.01, 0.5), p_ind = c(0.01, 0.5))
  for (i in seq_len(nrow(grid))) {
    out <- do.call(fake_rmedsem, c(as.list(grid[i, ]), approach = "bk"))
    output <- capture.output(print(out))
    output <- gsub(" +", " ", paste(output, collapse = " "))
    expect_true(grepl("classified as|no evidence of mediation", output), info = paste(i))
  }
})

test_that("ZLC always prints a conclusion, including competitive mediation", {
  grid <- expand.grid(p_doi = c(0.01, 0.5), p_ind = c(0.01, 0.5))
  for (i in seq_len(nrow(grid))) {
    out <- do.call(fake_rmedsem, c(as.list(grid[i, ]), approach = "zlc"))
    output <- capture.output(print(out))
    output <- gsub(" +", " ", paste(output, collapse = " "))
    expect_true(grepl("classified as", output), info = paste(i))
  }
  out <- fake_rmedsem(approach = "zlc")
  out$med.data$coefs$doi <- -0.2
  expect_true(any(grepl("competitive", capture.output(print(out)))))
})

test_that("p-value equal to threshold counts as not significant", {
  out <- fake_rmedsem(p_moi = 0.05, approach = "bk")
  expect_true(grepl("no evidence of mediation",
                    gsub(" +", " ", paste(capture.output(print(out)), collapse = " "))))

  out <- fake_rmedsem(p_doi = 0.05, approach = "zlc")
  expect_true(grepl("indirect-only \\(full\\) mediation",
                    gsub(" +", " ", paste(capture.output(print(out)), collapse = " "))))
})

test_that("NA p-values do not break printing", {
  out <- fake_rmedsem(p_doi = NA, p_ind = NA)
  expect_no_error(capture.output(print(out)))
})


# --- print arguments ---

test_that("digits and indent are passed on correctly", {
  out <- fit_hsbdemo_out()
  output <- capture.output(print(out, indent = 6))
  expect_true(any(grepl("^      STEP 1", output)))
  expect_true(any(grepl("^      RIT = ", output)))

  wide <- capture.output(print(out, digits = 6))
  narrow <- capture.output(print(out, digits = 2))
  expect_gt(nchar(wide[grepl("^Indirect effect", wide)]),
            nchar(narrow[grepl("^Indirect effect", narrow)]))
})

test_that("output ends with an empty line (prompt on new line)", {
  output <- capture.output(print(fit_hsbdemo_out(effect.size = "RID")))
  expect_equal(output[length(output)], "")
})

test_that("print and summary agree on the type of mediation", {
  grid <- expand.grid(p_moi = c(0.01, 0.5), p_doi = c(0.01, 0.5), p_ind = c(0.01, 0.5))
  bk_text <- c(none = "no evidence of mediation", complete = "classified as complete",
               partial = "classified as partial")
  zlc_text <- c("indirect-only" = "indirect-only", "direct-only" = "direct-only",
                "no-effect" = "no-effect", complementary = "complementary",
                competitive = "competitive")
  for (i in seq_len(nrow(grid))) {
    out <- do.call(fake_rmedsem, as.list(grid[i, ]))
    s <- summary(out)
    output <- gsub(" +", " ", paste(capture.output(print(out)), collapse = " "))
    expect_true(grepl(bk_text[[s$mediation$bk]], output), info = paste(i))
    expect_true(grepl(zlc_text[[s$mediation$zlc]], output), info = paste(i))
  }
})

test_that("very small p-values are not printed as 0", {
  out <- fake_rmedsem(p_ind = 0)
  output <- capture.output(print(out))
  pline <- output[startsWith(output, "p-value")]
  expect_match(pline, "<")
  expect_false(grepl("\\b0\\b", sub("<.*", "", sub("^p-value", "", pline))))
})

test_that("table columns use the same number of decimals", {
  out <- fit_hsbdemo_out()
  output <- capture.output(print(out))
  se <- strsplit(trimws(sub("^Std. Err.", "", output[startsWith(output, "Std. Err.")])), " +")[[1]]
  expect_equal(unique(nchar(sub(".*\\.", "", se))), 3L)
})

test_that("RID is not reported if the direct effect is not significant", {
  out <- fake_rmedsem(p_doi = 0.5)
  out$effect.size <- list(RID = list(es = 1.5, ind_eff = 0.3, dir_eff = 0.2),
                          RIT = list(es = 0.6, ind_eff = 0.3, tot_eff = 0.5))
  output <- capture.output(print(out))
  expect_true(any(grepl("RID is not reported: direct effect 0.200 is not significant", output)))
  expect_false(any(grepl("times as", output)))
  expect_warning(RID(out), "RID should not be interpreted: direct effect")
  expect_no_warning(RIT(out))

  out$direct.effect[["pval"]] <- 0.01
  expect_true(any(grepl("times as", capture.output(print(out)))))
  expect_no_warning(RID(out))
})

test_that("RIT accessor warns if the total effect is too small", {
  out <- fake_rmedsem()
  out$effect.size <- list(RIT = list(es = 0.5, ind_eff = 0.05, tot_eff = 0.1))
  expect_warning(RIT(out), "total effect 0.100 is too small")
  expect_true(any(grepl("RIT is not reported", capture.output(print(out)))))
})

test_that("printed lines are at most 80 characters wide", {
  out <- fit_hsbdemo_out()
  widths <- nchar(c(capture.output(print(out)), capture.output(print(summary(out)))))
  expect_lte(max(widths), 80)
})

test_that("BK/ZLC steps use arrows and format small p-values", {
  out <- fake_rmedsem(p_moi = 0.0001, p_dom = 0.02)
  output <- capture.output(print(out))
  expect_true(any(grepl("STEP 1 - 'X' -> 'M' \\(X -> M\\) with B=0.500 and p<0.001", output)))
  expect_true(any(grepl("STEP 2 - 'M' -> 'Y' \\(M -> Y\\) with B=0.600 and p=0.020", output)))
  expect_false(any(grepl("'X:M'", output)))
})

test_that("RIT interpretation has no double space", {
  out <- fit_hsbdemo_out()
  expect_true(any(grepl("Meaning that about [0-9]+% of", capture.output(print(out)))))
})

test_that("summary and plot_effect flag effect sizes that should not be interpreted", {
  out <- fake_rmedsem(p_doi = 0.5)
  out$effect.size <- list(RIT = list(es = 0.5, ind_eff = 0.05, tot_eff = 0.1),
                          RID = list(es = 0.25, ind_eff = 0.05, dir_eff = 0.2))
  s <- summary(out)
  expect_named(s$effect.size.problems, c("RIT", "RID"))
  output <- capture.output(print(s))
  expect_true(any(grepl("not interpreted: total effect 0.100 is too small", output)))
  expect_true(any(grepl("not interpreted: direct effect 0.200 is not significant", output)))
  expect_lte(max(nchar(output)), 80)

  p <- plot_effect(out)
  expect_match(p$labels$caption, "is not interpreted")
  expect_false(grepl("is\\smediated\\sby", p$labels$caption))

  ok <- fake_rmedsem()
  ok$effect.size <- list(RIT = list(es = 0.6, ind_eff = 0.3, tot_eff = 0.5),
                         RID = list(es = 1.5, ind_eff = 0.3, dir_eff = 0.2))
  expect_length(summary(ok)$effect.size.problems, 0)
  expect_match(plot_effect(ok)$labels$caption, "is\\smediated\\sby")
})

test_that("as.data.frame handles methods with different stored estimates", {
  out <- fake_rmedsem()
  out$perm <- c(out$perm, extra = 42)
  df <- as.data.frame(out)
  expect_s3_class(df, "data.frame")
  expect_equal(names(df), c("package", "effect", "method", "coef", "se", "zval", "pval",
                            "lower", "upper", "extra"))
  expect_equal(df$extra, c(NA, 42))
  expect_equal(df$method, c("sobel", "perm"))
})

test_that("missing tests give an indeterminate classification", {
  # BK: missing p-value of STEP 3
  out <- fake_rmedsem(p_doi = NA, approach = "bk")
  expect_equal(classify(out)$bk, "indeterminate")
  output <- gsub(" +", " ", paste(capture.output(print(out)), collapse = " "))
  expect_match(output, "cannot be determined: the result of STEP 3 \\(X -> Y\\) is not available")
  # ... but a nonsignificant STEP 1 decides without it
  expect_equal(classify(fake_rmedsem(p_moi = 0.5, p_dom = NA))$bk, "none")
  # ZLC: missing interval of the indirect effect
  out <- fake_rmedsem(p_ind = NA, approach = "zlc")
  expect_equal(classify(out)$zlc, "indeterminate")
  s <- summary(out)
  expect_equal(s$mediation$zlc, "indeterminate")
  expect_match(gsub(" +", " ", paste(capture.output(print(s)), collapse = " ")),
               "the test of the indirect effect is not available")
})

test_that("digits apply to all sections, p-values are never printed as 0", {
  set.seed(1)
  n <- 300
  x <- rnorm(n); w <- rnorm(n)
  m <- 0.5 * x + 0.3 * x * w + rnorm(n)
  y <- 0.4 * m + 0.2 * x * w + rnorm(n)
  fit <- lavaan::sem("m ~ x + w + x:w\n y ~ m + x + w + x:w", data = data.frame(x, w, m, y))
  out <- rmedsem(fit, "x", "m", "y", moderator = "w")
  output <- capture.output(print(out, digits = 5, ci_moderation = TRUE))
  steps <- output[grepl("STEP [0-9] - ", output)]
  expect_true(all(grepl("B=-?[0-9]+\\.[0-9]{5} ", steps)))
  mod <- output[grepl("\\| w:", output)]
  expect_true(all(grepl("B = -?[0-9]+\\.[0-9]{5}, se = [0-9]+\\.[0-9]{5}", mod)))
  expect_false(any(grepl("p = 0\\.0+$|p = 0\\.0+,", output)))
  expect_true(any(grepl("p < 0\\.00001", output)))
  expect_true(any(grepl("\\(0\\.[0-9]{5}/0\\.[0-9]{5}\\)", output)) ||
                any(grepl("not reported", output)))
  # N, interval level, number of samples and the moderator reference value
  expect_true(any(grepl("\\(N = 300\\)", output)))
  expect_true(any(grepl("^95% CI", output)))
  expect_true(any(grepl("Samples: Monte-Carlo 5000", output)))
  expect_true(any(grepl("effects at w = 0", output)))
})

test_that("moderation effects are in summary, coef, confint and as.data.frame", {
  set.seed(1)
  n <- 300
  x <- rnorm(n); w <- rnorm(n)
  m <- 0.5 * x + 0.3 * x * w + rnorm(n)
  y <- 0.4 * m + 0.2 * x * w + rnorm(n)
  fit <- lavaan::sem("m ~ a*x + w + a3*x:w\n y ~ b*m + x + w + c3*x:w\n index := a3*b\n tm := a3*b + c3",
                     data = data.frame(x, w, m, y))
  out <- rmedsem(fit, "x", "m", "y", moderator = "w")
  pe <- lavaan::parameterEstimates(fit)
  ref <- setNames(pe$est, pe$label)
  cf <- coef(out)
  expect_named(cf, c("indirect", "direct", "total", "indirect.moderation",
                     "direct.moderation", "total.moderation"))
  # reference: lavaan's := estimates
  expect_equal(cf[["indirect.moderation"]], ref[["index"]], tolerance = 1e-8)
  expect_equal(cf[["direct.moderation"]], ref[["c3"]], tolerance = 1e-8)
  expect_equal(cf[["total.moderation"]], ref[["tm"]], tolerance = 1e-8)
  ci <- confint(out, parm = c("indirect.moderation", "total.moderation"))
  expect_equal(dim(ci), c(2, 2))
  s <- summary(out)
  expect_true(all(c("indirect.moderation", "total.moderation") %in% s$effects$effect))
  expect_equal(s$moderator, "w")
  expect_match(paste(capture.output(print(s)), collapse = " "), "Indirect moderation")
  df <- as.data.frame(out)
  expect_equal(df$coef[df$effect == "total.moderation"], ref[["tm"]], tolerance = 1e-8)
  expect_true(is.na(df$method[df$effect == "direct.moderation"]))
  expect_error(confint(out, parm = "foo"), "'indirect.moderation'")
})

test_that("levels close to 100% are not shown as 100%", {
  expect_identical(vapply(c(0.95, 0.999, 0.9999), format_percent, ""),
                   c("95%", "99.9%", "99.99%"))
})

test_that("the RID formula shows the absolute values", {
  fit <- lavaan::sem("read ~ math\n science ~ read + math", data = rmedsem::hsbdemo)
  out <- rmedsem(fit, "math", "read", "science", seed = 1)
  expect_output(print(out), "RID = (|Indirect effect| / |Direct effect|)", fixed = TRUE)
  # long method names in the accessors
  expect_identical(confint(out, method = "montecarlo"), confint(out, method = "montc"))
  expect_error(coef(out, method = "bootstrap"), "must be one of")
})

test_that("small estimates are not printed as zero", {
  expect_identical(format_estimate(c(0.1234, 4.017e-05, -2e-04, 0, NA), 3),
                   c("0.123", "4.0e-05", "-2.0e-04", "0.000", ""))
  # the same model in other units of X
  h <- transform(rmedsem::hsbdemo, math = math * 1e4)
  fit <- suppressMessages(lavaan::sem("read ~ math\nscience ~ read + math", data = h))
  out <- rmedsem(fit, "math", "read", "science", standardized = FALSE, seed = 1)
  txt <- capture.output(print(out), print(summary(out)))
  expect_false(any(grepl("[0.000, 0.000]", txt, fixed = TRUE)))
  expect_true(any(grepl("STEP 3.*B=4.0e-05", txt)))
})
