# Validate the actual shared fit path, not a duplicate implementation.
env <- new.env()
for (expr in parse("shinylive-app/app.R")) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) &&
      is.call(expr[[3]]) && identical(expr[[3]][[1]], as.name("function"))) eval(expr, env)
}
run <- function() {
  spec <- list(model_type="lm",outcome="labelled outcome",predictors="arm",
               population_group="arm",filters=list(variable="eligible",levels="Yes"),
               references=c(arm="Control"))
  d <- data.frame("labelled outcome"=c(1,2,3,9,8,7,5,4,6,99,99,NA),
    arm=rep(c("Control","Treatment"),each=6),
    eligible=c(rep("Yes",9),"No",NA,"Yes"),age=c(44,38,32,22,NA,57,38,45,32,26,25,34),
    trial_event=c("Yes","No","No","Yes","No","Yes","Yes","No","No","No","No",NA),
    site=rep(letters[1:4],3), check.names=FALSE)
  base <- qs_fit_spec(d,spec)
  pop <- base$population
  stopifnot(pop$n_input==12,pop$n_eligible==10,pop$n_used==9,pop$n_excluded==2,
    identical(unname(pop$groups$Analysed),c(6L,3L)),pop$missing$Rows[1]==1,
    isTRUE(all.equal(unname(coef(base$fit)[2]),mean(c(5,4,6))-mean(c(1,2,3,9,8,7)))))
  adjusted <- spec
  adjusted$predictors <- c("arm","age")
  both <- qs_fit_paired(d,spec,adjusted)
  stopifnot(identical(both$left$used,both$right$used),length(both$left$used)==8L,
            base$population$n_used==9L)
  binary <- spec
  binary$model_type <- "glm";binary$outcome <- "trial_event";binary$event <- "No"
  binary$cluster_var <- "site";binary$robust_se <- TRUE
  qr <- qs_fit_spec(d,binary)
  stopifnot(sum(qr$population$groups$Events)==5L,length(qr$cluster)==9,
            !is.null(qr$robust),length(qs_tidy_fit(qr,"glm")$ci_lower)==2)
  stopifnot(inherits(try(qs_var("probe`bad"),silent=TRUE),"try-error"))
  stopifnot(inherits(try(qs_var("probe\nbad"),silent=TRUE),"try-error"))
  stopifnot(inherits(try(qs_var("probe\\bad"),silent=TRUE),"try-error"))
  # Identical person-time rates despite a doubling of raw counts.
  p <- data.frame(arm=rep(c("A","B"),each=30), count=rep(1:30,2)*rep(c(1,2),each=30),
                  person_years=rep(c(1,2),each=30), eligible="Yes")
  off <- list(model_type="poisson",outcome="count",predictors="arm",offset_var="person_years",
              offset_unit="person-years",population_group="arm")
  fit <- qs_fit_spec(p,off)
  stopifnot(abs(coef(fit$fit)[2])<1e-10, all(is.finite(qs_tidy_fit(fit,"poisson")$conf.low)))
  unoffset <- off; unoffset$offset_var <- ""
  stopifnot(isTRUE(all.equal(unname(coef(qs_fit_spec(p,unoffset)$fit)[2]),log(2))))
  for (v in c(0,-1,Inf)) {
    bad <- p; bad$person_years[1] <- v
    stopifnot(inherits(try(qs_fit_spec(bad,off),silent=TRUE),"try-error"))
  }
  missing <- p;missing$person_years[1] <- NA
  stopifnot(qs_fit_spec(missing,off)$population$n_used==59L)
  if (requireNamespace("MASS", quietly=TRUE)) {
    off$model_type <- "negbin"
    nf <- qs_fit_spec(p,off)
    stopifnot(abs(coef(nf$fit)[2])<1e-6,all(is.finite(qs_tidy_fit(nf,"negbin")$conf.low)))
  }
  invisible(TRUE)
}
environment(run) <- env
run()
cat("PASS: exclusions, levels, clusters, common-sample comparisons, offsets and invalid inputs\n")
