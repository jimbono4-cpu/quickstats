// Source for both the WebR fit and exported verification script.
// User-supplied column names, factor labels and values are never parsed as code.
// z is pre-filtered to the common sample. Factor levels start with the reference.
function advancedR(kind, options = {}) {
  if (!['linear','logistic','poisson','negbin','risk','mixed'].includes(kind)) throw Error('Unsupported model.')
  let se = options.se || 'standard'
  if (!['standard','robust','cluster'].includes(se)) throw Error('Unsupported variance estimator.')
  if (kind === 'risk' && se === 'standard') se = 'robust'
  if (kind === 'mixed' && se !== 'standard') throw Error('Random-intercept models use model-based standard errors.')
  return `# QuickStats regression in R. Complete-case design, treatment coding and an intercept.
options(contrasts=c("contr.treatment","contr.poly"))
qs_kind <- "${kind}"
qs_se <- "${se}"
qs_interaction <- ${options.interaction?'TRUE':'FALSE'}
qs_compare <- ${options.crude?'TRUE':'FALSE'}
qs_nb <- qs_kind=="negbin"
qs_offset <- "exposure" %in% names(z)
qs_mix <- qs_kind=="mixed"
qs_ratio <- !qs_kind %in% c("linear","mixed")
qs_x <- grep("^x[1-9][0-9]*$",names(z),value=TRUE)
qs_n <- nrow(z)
if (!length(qs_x) || !identical(qs_x,paste0("x",seq_along(qs_x)))) stop("Check predictor order.")
if (qs_interaction && length(qs_x)<2L) stop("Choose two predictors for an interaction.")
if (anyNA(z) || !all(is.finite(z$y)) || length(unique(z$y))<2L) stop("Check complete cases and outcome variation.")
if (qs_kind %in% c("logistic","risk") && !all(z$y %in% 0:1)) stop("Binary outcomes must be coded 0 and 1.")
if (qs_offset && (!qs_kind %in% c("poisson","negbin") || !is.numeric(z$exposure) || any(!is.finite(z$exposure) | z$exposure<=0))) stop("Select a finite, strictly positive exposure for a count model.")
if (qs_nb && !requireNamespace("MASS",quietly=TRUE)) stop("Install MASS to fit negative binomial models.")
if (qs_kind %in% c("poisson","negbin") && any(z$y<0 | z$y!=floor(z$y))) stop("Use non-negative integer counts.")
qs_G <- 0L
if (qs_mix || qs_se=="cluster") {
  if (!"cluster" %in% names(z)) stop("Select a grouping variable.")
  z$cluster <- factor(z$cluster)
  qs_G <- nlevels(z$cluster)
  if (qs_G<2L || (qs_mix && qs_G>=qs_n)) stop("A random intercept needs repeated measurements within groups. Check the number of groups.")
}
if (qs_mix && !requireNamespace("nlme",quietly=TRUE)) stop("Install nlme and lattice for a random-intercept model.")
qs_strict <- function(expr) withCallingHandlers(expr,warning=function(w) stop(conditionMessage(w),call.=FALSE))
qs_fit <- function(rhs) {
  form <- reformulate(c(rhs,if(qs_offset) "offset(log(exposure))"),response="y")
  X <- model.matrix(form,data=z)
  k <- ncol(X)
  if (k>=qs_n || qr(X)$rank!=k) stop("No residual degrees of freedom or rank-deficient design. Check collinearity and empty cells.")
  obj <- qs_strict(if (qs_mix) {
    nlme::lme(fixed=form,data=z,random=~1|cluster,method="REML",na.action=na.fail)
  } else if (qs_nb) {
    # NB2: var(Y|X) = mu + mu^2/theta. Log link, estimated theta.
    tryCatch(withCallingHandlers(MASS::glm.nb(form,data=z,link=log,control=glm.control(maxit=60),na.action=na.fail),
      warning=function(w) stop(conditionMessage(w),call.=FALSE)),
      error=function(e) stop("Negative binomial fit failed. Check overdispersion and try Poisson if appropriate. ",conditionMessage(e),call.=FALSE))
  } else if (qs_ratio) {
    glm(form,data=z,family=if (qs_kind=="logistic") binomial("logit") else poisson("log"),na.action=na.fail,singular.ok=FALSE)
  } else lm(form,data=z,na.action=na.fail,singular.ok=FALSE))
  if (qs_ratio && (!isTRUE(obj$converged) || isTRUE(obj$boundary))) stop("GLM did not converge or reached the boundary.")
  if (qs_nb && (!is.null(obj$th.warn) || !is.finite(obj$theta) || obj$theta<=0 || !is.finite(obj$SE.theta) || obj$SE.theta<=0)) stop("Unstable negative binomial dispersion. Check whether Poisson is appropriate.")
  s <- qs_strict(summary(obj))
  beta <- if (qs_mix) nlme::fixef(obj) else coef(obj)
  if (!identical(names(beta),colnames(X)) || !all(is.finite(beta))) stop("Unexpected design or unestimable coefficients.")
  V <- vcov(obj)
  df <- if (qs_mix) s$tTable[,"DF"] else if(qs_se=="cluster") qs_G-1L else if(qs_ratio) Inf else qs_n-k
  if (any(is.na(df)) || any(df<=0)) stop("Insufficient degrees of freedom for inference.")
  if (qs_mix) {
    # REML fixed effects with nlme's approximate term-specific denominator df.
    if (!is.matrix(obj$apVar)) stop("Unstable random-effect variance. Check the grouping variable or use a simpler model.")
    if (as.numeric(nlme::VarCorr(obj)[1,2]) <= s$sigma*1e-5) stop("Random-intercept variance at boundary. Check the model.")
  } else if (qs_se!="standard") {
    # GLM coefficient score contributions aligned with sandwich::estfun.glm (final
    # IRLS working weights and residuals). Linear models use unscaled X'X inverse.
    # HC1 scales by n/(n-k). Clustered CR1 scales cluster score cross-products
    # by (G/(G-1))*((n-1)/(n-k)), with t inference on G-1 df.
    U <- X * as.numeric(if(qs_ratio) residuals(obj,type="working")*weights(obj,type="working") else residuals(obj))
    bread <- s$cov.unscaled[colnames(X),colnames(X),drop=FALSE]
    if (qs_se=="cluster") {
      U <- rowsum(U,z$cluster,reorder=FALSE)
      scale <- (qs_G/(qs_G-1))*((qs_n-1)/(qs_n-k))
    } else scale <- qs_n/(qs_n-k)
    V <- scale * crossprod(U %*% bread)
  }
  se <- sqrt(diag(V))
  stat <- beta/se
  prob <- 2*pt(-abs(stat),df)
  cv <- qt(0.975,df)
  rows <- cbind(estimate=beta,se=se,statistic=stat,p=prob,lower=beta-cv*se,upper=beta+cv*se)
  if (any(!is.finite(rows)) || any(se<=0)) stop("Invalid estimates or intervals. Check variation, sparse cells and separation.")
  if (qs_ratio) {
    ef <- exp(rows[-1,c(1,5,6),drop=FALSE])
    if (any(!is.finite(ef)) || any(ef<=0)) stop("Unstable ratios. Check separation and sparse data.")
  }
  list(obj=obj,s=s,beta=beta,V=V,rows=rows,df=df,X=X)
}
qs_rhs <- c(qs_x,if(qs_interaction) "x1:x2")
qs_a <- qs_fit(qs_rhs)
fit <- qs_a$obj
sm <- qs_a$s
co <- qs_a$rows[,1:4,drop=FALSE]
ci <- qs_a$rows[,5:6,drop=FALSE]
effects <- if (qs_ratio) exp(qs_a$rows[-1,c(1,5,6),drop=FALSE]) else numeric()
qs_k <- nrow(co)
qs_crude <- matrix(numeric(),0,6)
if (qs_compare) {
  # Each predictor separately on exactly the adjusted model's complete cases.
  # Mixed models retain the same random-intercept grouping and REML method.
  qs_crude <- do.call(rbind,lapply(qs_x,function(v) qs_fit(v)$rows[-1,,drop=FALSE]))
}
qs_testDF <- min(qs_a$df)
qs_pred <- matrix(numeric(),0,6)
if (qs_interaction) {
  # Standardise over the analysed covariate distribution. Vary the first
  # two predictors over all factor levels or their observed quartiles.
  # Response-scale delta SE. Wald CI on logit/log/identity scale of the mean
  # conditional on the empirical covariate distribution. For linear mixed
  # models average fixed predictions using the smallest denominator df.
  qs_grid <- function(x) if(is.factor(x)) seq_along(levels(x)) else unique(as.numeric(quantile(x,c(.25,.5,.75))))
  grid <- expand.grid(a=qs_grid(z$x1),b=qs_grid(z$x2))
  if (nrow(grid)*qs_n*qs_k>25000000 || nrow(grid)>100) stop("The prediction grid is too large. Simplify the interaction.")
  qs_set <- function(x,val) if(is.factor(x)) factor(rep(levels(x)[val],qs_n),levels=levels(x)) else rep(val,qs_n)
  qs_pred <- t(vapply(seq_len(nrow(grid)),function(i) {
    new <- z
    new$x1 <- qs_set(z$x1,grid$a[i])
    new$x2 <- qs_set(z$x2,grid$b[i])
    mat <- model.matrix(reformulate(qs_rhs),data=new)
    # Count models with exposure report the standardised rate at exposure=1.
    eta <- drop(mat %*% qs_a$beta)
    fam <- if(qs_ratio) family(fit) else gaussian()
    avg <- mean(fam$linkinv(eta))
    gradient <- colMeans(mat * fam$mu.eta(eta))
    st <- sqrt(drop(crossprod(gradient,qs_a$V %*% gradient)))
    centre <- fam$linkfun(avg)
    half <- qt(.975,qs_testDF)*st/fam$mu.eta(centre)
    c(grid$a[i],grid$b[i],avg,st,fam$linkinv(centre-half),fam$linkinv(centre+half))
  },numeric(6)))
  if (any(!is.finite(qs_pred))) stop("Unstable standardised predictions. Check model support.")
}
qs_tau <- qs_icc <- 0
if (qs_mix) {
  qs_tau <- unname(sqrt(nlme::getVarCov(fit)[1,1]))
  qs_icc <- qs_tau^2/(qs_tau^2+sm$sigma^2)
  qs_meta <- c(qs_icc,qs_tau,sm$sigma)
  diagvals <- c(fitted(fit,level=1),residuals(fit,level=1),rep(NaN,3*qs_n))
} else {
  qs_meta <- if (qs_ratio) c(sum(residuals(fit,type="pearson")^2)/(qs_n-qs_k),sum(z$y),AIC(fit)) else c(sm$r.squared,sm$adj.r.squared,sm$sigma)
  diagvals <- c(fitted(fit),if(qs_ratio) residuals(fit,type="pearson") else residuals(fit),hatvalues(fit),if(qs_ratio) rstandard(fit,type="pearson") else rstandard(fit),cooks.distance(fit))
}
if(qs_nb) {
  qs_tau <- fit$theta
  qs_icc <- fit$SE.theta
}
diagvals[!is.finite(diagvals)] <- NaN
qs_vif <- matrix(numeric(),0,3)
${options.vif?`# Term GVIF from model-based coefficient correlations (intercept removed).
# Robust inference does not change the design diagnostic. With interactions
# interpret term GVIFs cautiously: they ignore the hierarchy of terms.
qs_assign <- attr(qs_a$X,"assign")[-1]
qs_cor <- cov2cor(vcov(fit)[-1,-1,drop=FALSE])
qs_logdet <- function(x) if(!nrow(x)) 0 else 2*sum(log(diag(chol(x))))
qs_ld <- qs_logdet(qs_cor)
qs_vif <- t(vapply(seq_along(qs_rhs),function(j) {
  keep <- qs_assign==j
  df_term <- sum(keep)
  ld <- qs_logdet(qs_cor[keep,keep,drop=FALSE])+qs_logdet(qs_cor[!keep,!keep,drop=FALSE])-qs_ld
  c(GVIF=exp(ld),Df=df_term,adjusted=exp(ld/(2*df_term)))
},numeric(3)))
rownames(qs_vif) <- qs_rhs
if(any(!is.finite(qs_vif))) stop("Unstable GVIF. Check collinearity.")`:''}
qs_result <- as.numeric(c(qs_n,qs_n-qs_k,qs_meta,t(qs_a$rows),t(effects),diagvals,
  qs_G,qs_icc,qs_tau,nrow(qs_pred),nrow(qs_crude),if(is.finite(qs_testDF)) qs_testDF else 0,t(qs_pred),t(qs_crude),t(qs_vif)))
qs_result`
}
