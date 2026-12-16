# Replay and settings contract tests. Run from the repository root.
env <- new.env(parent = globalenv())
for (expr in parse("shinylive-app/app.R")) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.symbol(expr[[2]]) &&
      is.call(expr[[3]]) && identical(expr[[3]][[1]], as.name("function"))) eval(expr, env)
}
only_unit <- identical(Sys.getenv("QUICKSTATS_REPRO_UNIT_ONLY"), "true")
if (only_unit) {
  evalq({
    qs_fit_spec <- function(data, spec) list(fit = stats::lm(stats::reformulate(spec$predictors, spec$outcome), data))
    qs_tidy_fit <- function(result, type) broom::tidy(result$fit, conf.int = TRUE)
  }, env)
}
stopifnot(exists("qs_fit_spec", env, inherits = FALSE), exists("qs_tidy_fit", env, inherits = FALSE))
data <- data.frame(y = c(1, 4, 2, 8, 6, 10, 9, 12, 13, 14, NA, 15),
                   x = c(seq_len(11), NA), arm = rep(c('usual care', 'new "treatment"'), 6))
spec <- list(model_type = "lm", outcome = "y", predictors = "x",
             var_types = data.frame(variable = names(data), type = c("numeric","numeric","categorical")),
             event = "", references = setNames(character(), character()), time_var = "",
             random_var = "", cluster_var = "", robust_se = FALSE, offset_var = "",
             offset_unit = "", population_group = "", risk_exposure = "", filters = list(variable = "", levels = character()))
test_error <- function(expr) stopifnot(inherits(try(force(expr), silent = TRUE), "try-error"))
encoded <- env$qs_repro_settings(spec, data)
stopifnot(!grepl("new", encoded, fixed = TRUE), !("data" %in% names(jsonlite::fromJSON(encoded))))
restored <- env$qs_repro_read(encoded, data)
stopifnot(isTRUE(all.equal(restored, spec)))
spec2 <- spec
spec2$predictors <- c("x", "arm")
spec2$references <- c(arm = 'new "treatment"')
spec2$filters <- list(variable = "arm", levels = "usual care")
roundtrip <- env$qs_repro_read(env$qs_repro_settings(spec2, data), data)
stopifnot(identical(roundtrip$predictors, spec2$predictors),
          identical(roundtrip$references, spec2$references),
          identical(roundtrip$filters, spec2$filters))
test_error(env$qs_repro_read(sub('"version": 1', '"version": 9', encoded, fixed = TRUE), data))
test_error(env$qs_repro_read(encoded, data["x"]))
test_error(env$qs_repro_read('{"schema":"quickstats-model","version":1,"model":{"unsupported":42}}', data))
test_error(env$qs_repro_settings(utils::modifyList(spec, list(restriction_rows = 1:3)), data))
fit <- env$qs_fit_spec(data, spec)
tidy <- env$qs_tidy_fit(fit, spec$model_type)
tmp <- tempfile("qs-repro-tests-")
dir.create(tmp)
old <- getwd()
setwd(tmp)
on.exit(setwd(old))
write.csv(data, "original.csv", row.names = FALSE)
script <- env$qs_repro_script(spec, data, character(),
                              expected = list(n = env$n_obs_used(fit$fit), tidy = tidy))
writeLines(script, "replay.R", useBytes = TRUE)
verify <- function() {
  system2(file.path(R.home("bin"), "Rscript"), c("replay.R", "original.csv"),
          stdout = TRUE, stderr = TRUE)
}
run <- verify()
if (!is.null(attr(run, "status"))) stop(paste(run, collapse = "\n"))
replayed <- read.csv("quickstats-estimates.csv", check.names = FALSE)
stopifnot(isTRUE(all.equal(replayed, tidy, tolerance = 1e-8, check.attributes = FALSE)))
original_model_data <- data
data$y[2] <- 50
write.csv(data, "original.csv", row.names = FALSE)
run_different <- suppressWarnings(verify())
stopifnot(!is.null(attr(run_different, "status")),
          any(grepl("Replay differs from the original fit", run_different, fixed = TRUE)))
setwd(old)
message("PASS: saved settings, quoted labels, schema guards, exact standalone replay and altered-data rejection")

if (!only_unit) {
  trial <- env$make_trial_example(300L)
  trial$person_time <- pmax(0.2, trial$followup_months / 12)
  set.seed(117L)
  trial$admissions <- rnbinom(nrow(trial), mu = trial$person_time *
                              ifelse(trial$arm == "Control", 1.5, 0.8), size = 0.65)
  trial$eligible <- ifelse(seq_len(nrow(trial)) %% 5L == 0, "outside", "include")
  tr_spec <- spec
  tr_spec$var_types <- env$classify_variables(trial)
  tr_spec$population_group <- "arm"
  tr_spec$filters <- list(variable = "eligible", levels = "include")
  checks <- list(
    list(model_type = "glm", outcome = "bp_controlled", predictors = c("arm","age"),
         robust_se = TRUE, cluster_var = "site", event = "Yes"),
    list(model_type = "poisson", outcome = "admissions", predictors = c("arm","age"),
         offset_var = "person_time", offset_unit = "person-years"),
    list(model_type = "cox", outcome = "cv_event", time_var = "followup_months",
         predictors = c("arm","age"), event = "1"))
  if (exists("qs_rr_vcov", env, inherits = FALSE))
    checks <- c(checks, list(list(model_type = "riskratio", outcome = "bp_controlled",
                                  predictors = c("arm", "age"), risk_exposure = "arm", event = "Yes")))
  if (requireNamespace("MASS", quietly = TRUE))
    checks <- c(checks, list(utils::modifyList(checks[[2]], list(model_type = "negbin"))))
  if (requireNamespace("nlme", quietly = TRUE))
    checks <- c(checks, list(list(model_type = "lmer", outcome = "sbp_followup",
                                  predictors = c("arm","age"), random_var = "site")))
  if (requireNamespace("lme4", quietly = TRUE))
    checks <- c(checks, list(list(model_type = "lmer", outcome = "bp_controlled",
                                  predictors = c("arm","age"), random_var = "site", event = "Yes")))
  left <- utils::modifyList(tr_spec, checks[[1]])
  left$paired_spec <- utils::modifyList(left, list(predictors = c("arm")))
  all_specs <- c(lapply(checks, function(a) utils::modifyList(tr_spec, a)), list(left))
  setwd(tmp)
  write.csv(trial, "original.csv", row.names = FALSE)
  for (s in all_specs) {
    nfit <- if (is.null(s$paired_spec)) env$qs_fit_spec(trial, s) else
      env$qs_fit_paired(trial, s, s$paired_spec)$left
    fitted <- env$qs_tidy_fit(nfit, s$model_type)
    risks <- if (s$model_type == "riskratio")
      env$qs_binary_risks(nfit$fit, nfit$df, s$risk_exposure, nfit$cluster)
    writeLines(env$qs_repro_script(s, trial, character(),
                                   list(n = env$n_obs_used(nfit$fit), tidy = fitted,
                                        binary_risks = risks)), "replay.R", useBytes = TRUE)
    res <- verify()
    if (!is.null(attr(res, "status")))
      stop(paste(c(s$model_type, res), collapse = "\n"))
    stopifnot(isTRUE(all.equal(read.csv("quickstats-estimates.csv", check.names = FALSE), fitted,
                               tolerance = 1e-8, check.attributes = FALSE)))
    if (!is.null(risks)) for (nm in c("observed", "adjusted", "contrasts")) {
      stopifnot(nrow(risks[[nm]]) > 0)
      reopened <- read.csv(paste0("quickstats-risks-", nm, ".csv"), check.names = FALSE)
      stopifnot(isTRUE(all.equal(reopened, risks[[nm]], tolerance = 1e-8, check.attributes = FALSE)))
    }
    message("PASS: standalone replay ", s$model_type,
            if (!is.null(s$paired_spec)) " on fixed common sample")
  }
  setwd(old)
}

if (!only_unit && requireNamespace("shiny", quietly = TRUE)) {
  # Exercise the real Shiny module without a browser.
  shared <- shiny::reactiveValues(data = original_model_data, model_result = list(repro_spec = spec,
                                  fit = fit$fit, tidy = tidy), restore_spec = NULL)
  settings <- file.path(tmp, "test-settings.json")
  writeLines(encoded, settings, useBytes = TRUE)
  suppressPackageStartupMessages(library(shiny))
  mock <- shiny::MockShinySession$new()
  downloads <- list()
  mock$sendCustomMessage <- function(type, message) {
    if (type == "downloadTextFile") downloads[[message$filename]] <<- message$content
  }
  shiny::testServer(env$results_server, args = list(shared = shared), session = mock, {
    session$setInputs(repro_settings_file = list(datapath = settings,
                                                size = file.info(settings)$size))
    stopifnot(shiny::isolate(identical(shared$restore_spec$predictors, spec$predictors)))
    session$setInputs(repro_download_settings = 1, repro_download_script = 1)
  })
  stopifnot(identical(names(downloads), c("quickstats-model-settings.json", "quickstats-analysis.R")),
            identical(env$qs_repro_read(downloads[[1]], original_model_data)$predictors, spec$predictors),
            length(parse(text = downloads[[2]])) > 0)
  message("PASS: settings upload and both downloads wired through the actual Shiny module")
}
