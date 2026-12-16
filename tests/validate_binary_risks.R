expr <- parse("shinylive-app/app.R")
for (x in expr) {
  if (is.call(x) && identical(x[[1L]], as.name("<-")) &&
      as.character(x[[2L]])[1L] %in% c("qs_rr_vcov", "qs_binary_risks",
                                      "is_exp_model", "exp_label", "exp_label_full"))
    eval(x, envir = globalenv())
}
# Reference risks: a = .2, b = .4; equal group counts and balanced nuisance strata.
d <- data.frame(arm = factor(rep(c("a","b"), each = 100)),
                z = factor(rep(rep(c("x","y"), each = 50), 2)),
                y = c(rep(c(1,rep(0,4)), 20),rep(c(1,1,0,0,0), 20)),
                cluster = rep(1:40, each=5))
rr <- glm(y ~ arm + z, family=poisson(), data=d)
stopifnot(abs(exp(coef(rr)[["armb"]])-2)<1e-6,
          isTRUE(all.equal(qs_rr_vcov(rr), sandwich::vcovHC(rr, type="HC1"))),
          isTRUE(all.equal(qs_rr_vcov(rr,d$cluster),sandwich::vcovCL(rr,cluster=d$cluster,type="HC1"))),
          exp_label("riskratio") == "RR", is_exp_model("riskratio"))
x <- qs_binary_risks(rr, d, "arm")
stopifnot(isTRUE(all.equal(x$observed$Risk,c(.2,.4))),
          isTRUE(all.equal(x$adjusted$Risk,c(.2,.4))),
          abs(x$contrasts$Difference-.2)<1e-6,
          x$contrasts$Lower < .2 && x$contrasts$Upper > .2,
          all(x$adjusted$Lower >= 0 & x$adjusted$Upper <= 1))
d$z[1] <- NA
fit <- glm(y ~ arm + z, family=poisson(), data=d)
xx <- qs_binary_risks(fit,d,"arm",d$cluster)
stopifnot(identical(xx$observed$N, c(99L,100L)),
          abs(xx$observed$Risk[1] - 19/99) < 1e-8,
          !is.null(xx$adjusted), is.null(qs_binary_risks(fit,d,"not_present")))
d2 <- d; d2$y <- as.integer(d2$arm=="b")
fit2 <- glm(y~arm, family=poisson(), data=d2)
x2 <- qs_binary_risks(fit2,d2,"arm")
stopifnot(is.null(x2$adjusted), length(x2$warning)>0L)
stopifnot(inherits(try(qs_rr_vcov(rr, rep(1, nrow(d))), silent=TRUE), "try-error"))
cat("PASS: modified-Poisson ratios, robust variances, detected events/denominators, bounded standardisation, clustered and missing-row alignment, unstable-fit handling\n")
