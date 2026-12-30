// R expression for complete-outcome additive linear regression.
// z = data.frame(y, x1, ...), with actual factors for categorical variables.
// Returns flattened rows (estimate, se, t, p, lo, hi, df, fmi), intercept first.
function imputeR({m=20, seed=1234}={}, densityPlot=false) {
  if (!Number.isInteger(m) || m<2 || m>1000) throw Error("Choose 2 to 1,000 imputations.");
  if (!Number.isInteger(seed) || seed<0 || seed>2147483647) throw Error("Use an integer seed from 0 to 2147483647.");
  return `tryCatch((function(z){
    m <- ${m}L
    seed <- ${seed}L
    stopifnot(is.data.frame(z), "y" %in% names(z), ncol(z)>1L)
    if (!is.numeric(z$y) || any(!is.finite(z$y)))
      stop("Multiple imputation requires a fully observed numeric outcome.")
    if (anyDuplicated(names(z))) stop("Use distinct column names.")
    x <- z[names(z)!="y"]
    for (j in seq_along(x)) {
      v <- x[[j]]
      if (is.factor(v)) {
        if (anyNA(v)) stop("Categorical predictors must be fully observed.")
        if (nlevels(v)<2L || any(tabulate(v, nbins=nlevels(v))==0L))
          stop("Check for empty groups or constant categorical predictors.")
        contrasts(v) <- contr.treatment(levels(v),base=1L)
        x[[j]] <- v
      } else {
        if (!is.numeric(v) || any(is.infinite(v)) || any(is.nan(v)))
          stop("Use finite numeric columns and complete factors. Encode missing observations as NA.")
        if (anyNA(v) && length(unique(v[!is.na(v)]))<3L)
          stop("Only continuous predictors can be imputed. Check binary and sparse columns.")
      }
    }
    idx <- which(vapply(x,anyNA,logical(1)))
    if (!length(idx)) stop("No missing predictors. Fit the ordinary linear model instead.")
    # model.matrix retains all rows via placeholders. Overwrite every placeholder
    # with a sampled value before fitting a substantive model.
    temp <- x
    for (j in idx) temp[[j]][is.na(temp[[j]])] <- 0
    D <- model.matrix(~ ., data=temp)
    cols <- match(idx,attr(D,"assign"))
    n <- nrow(z); k <- ncol(D); q <- length(cols)
    if (anyNA(cols) || nrow(D)!=n || n<=k) stop("Check the predictor coding and residual degrees of freedom.")
    W <- cbind(D[,-cols,drop=FALSE],z$y)
    F <- as.matrix(x[idx])
    d <- ncol(W)
    observed <- rowSums(!is.na(F))
    cc <- which(observed==q)
    partial <- which(observed>0L & observed<q)
    absent <- which(observed==0L)
    nc <- length(cc)
    if (nc<=d+q+1L)
      stop("Not enough complete rows for finite posterior variances. Simplify the model or choose a different missing-data method.")
    # Standardise for posterior simulation. W includes outcome, complete predictors
    # and the intercept. X_mis | W follows a multivariate Gaussian regression.
    W[,-1] <- scale(W[,-1,drop=FALSE])
    mu <- colMeans(F,na.rm=TRUE)
    sdF <- apply(F,2L,sd,na.rm=TRUE)
    F <- scale(F,center=mu,scale=sdF)
    if (any(!is.finite(W)) || any(!is.finite(F[cc,,drop=FALSE])))
      stop("Check for constant predictors or outcome.")
    block <- qr(cbind(W[cc,,drop=FALSE],F[cc,,drop=FALSE]))
    if (block$rank<d+q || rcond(qr.R(block))<1e-8)
      stop("Complete rows do not identify a stable imputation model. Check for collinearity, empty groups or a perfect fit.")
    # Compress fully observed rows by QR. This preserves every residual crossproduct
    # for the imputation regression. Posterior df use the original row counts.
    R <- qr.R(block)
    W0 <- R[,seq_len(d),drop=FALSE]
    F0 <- R[,d+seq_len(q),drop=FALSE]
    initialQR <- qr(W0)
    if (length(partial)) {
      augQR <- qr(rbind(W0,W[partial,,drop=FALSE]))
      patterns <- split(partial,apply(is.na(F[partial,,drop=FALSE]),1L,paste,collapse=""))
    }
    # Reference prior p(B,Sigma) proportional to |Sigma|^(-(q+1)/2).
    # Bartlett factor L gives Sigma = C'C with C = solve(L, chol(SSE)).
    posterior <- function(dec, X, count) {
      bh <- matrix(qr.coef(dec,X),d,q)
      E <- matrix(qr.resid(dec,X),ncol=q)
      L <- diag(sqrt(rchisq(q,count-d+1L-seq_len(q))),q,q)
      L[lower.tri(L)] <- rnorm(q*(q-1L)/2L)
      C <- forwardsolve(L,chol(crossprod(E)))
      draw <- bh + backsolve(qr.R(dec),matrix(rnorm(d*q),d,q) %*% C)
      list(beta=draw,S=crossprod(C),C=C)
    }
    hadSeed <- exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)
    if (hadSeed) previous <- get(".Random.seed",envir=.GlobalEnv)
    on.exit(if (hadSeed) assign(".Random.seed",previous,envir=.GlobalEnv)
      else if (exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)) rm(".Random.seed",envir=.GlobalEnv))
    set.seed(seed,kind="Mersenne-Twister",normal.kind="Inversion")
    Q <- U <- matrix(NA_real_,m,k)${densityPlot?`
    # Same simulated values as the regression. Keep only kernel summaries
    # during plotting. Use each observed column's bandwidth for every draw.
    qs_kernel <- function(v, h) {
      kd <- stats::density(v,bw=h,kernel="gaussian",n=256,cut=4)
      list(l=kd$x[1L],u=kd$x[256L],y=kd$y)
    }
    qs_density <- lapply(idx,function(j) {
      v <- x[[j]][!is.na(x[[j]])]
      h <- stats::bw.nrd0(v)
      list(index=j,observed=length(v),missing=n-length(v),bw=h,
           obs=qs_kernel(v,h),curves=vector("list",m))
    })`:''}
    for (a in seq_len(m)) {
      par <- posterior(initialQR,F0,nc)
      draw <- F
      # Independently restart each data-augmentation chain. With only one
      # incomplete variable or one joint missing block the draws are exact.
      if (length(partial)) for (sweep in seq_len(50L)) {
        for (ix in patterns) {
          missed <- is.na(F[ix[1L],])
          expected <- W[ix,,drop=FALSE] %*% par$beta
          OM <- par$S[!missed,missed,drop=FALSE]
          G <- solve(par$S[!missed,!missed,drop=FALSE],OM)
          V <- par$S[missed,missed,drop=FALSE] - crossprod(OM,G)
          residual <- F[ix,!missed,drop=FALSE] - expected[,!missed,drop=FALSE]
          noise <- matrix(rnorm(length(ix)*sum(missed)),nrow=length(ix)) %*% chol(V)
          draw[ix,missed] <- expected[,missed,drop=FALSE] + residual %*% G + noise
        }
        par <- posterior(augQR,rbind(F0,draw[partial,,drop=FALSE]),nc+length(partial))
      }
      if (length(absent)) {
        draw[absent,] <- W[absent,,drop=FALSE] %*% par$beta +
          matrix(rnorm(length(absent)*q),nrow=length(absent)) %*% par$C
      }
      for (j in seq_len(q)) {
        ix <- is.na(F[,j])
        D[ix,cols[j]] <- mu[j]+sdF[j]*draw[ix,j]${densityPlot?`
        qs_density[[j]]$curves[[a]] <- qs_kernel(D[ix,cols[j]],qs_density[[j]]$bw)`:''}
      }
      fit <- lm.fit(D,z$y)
      if (fit$rank!=k || any(!is.finite(fit$coefficients))) stop("An imputed model could not be estimated.")
      s2 <- sum(fit$residuals^2)/(n-k)
      Q[a,] <- fit$coefficients
      U[a,fit$qr$pivot] <- s2*diag(chol2inv(qr.R(fit$qr)))
    }
    # Rubin scalar pooling with Barnard-Rubin small-sample df and adjusted FMI.
    estimate <- colMeans(Q); within <- colMeans(U)
    extra <- (1+1/m)*apply(Q,2L,var)
    total <- within+extra
    if (any(!is.finite(total)) || any(within<=0)) stop("Unstable pooled variance.")
    lambda <- extra/total
    residualDF <- n-k
    observedDF <- residualDF*(residualDF+1)/(residualDF+3)*(within/total)
    df <- 1/(lambda^2/(m-1)+1/observedDF)
    fmi <- lambda+(within/total)*2/(df+3)
    se <- sqrt(total); tstat <- estimate/se
    p <- 2*pt(-abs(tstat),df)
    width <- qt(.975,df)*se
    pooled <- cbind(estimate,se,tstat,p,estimate-width,estimate+width,df,fmi)
    if (any(!is.finite(pooled))) stop("The pooled intervals are numerically unstable.")
    ${densityPlot?'structure(as.numeric(t(pooled)),qs_density=qs_density)':'as.numeric(t(pooled))'}
  })(z), error=function(e) stop(conditionMessage(e),call.=FALSE))`;
}
