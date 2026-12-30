// Logistic GLMM with one normal random intercept, complete data, no weights.
// Returns log-odds coefficients; exponentiate the estimates and CI bounds
// (but not their SEs) for conditional odds ratios.
function binaryMixedR(options={}) {
  if(options.interaction||options.crude||options.se&&options.se!=='standard')
    throw Error('Use a main-effects model with model-based standard errors for mixed logistic regression.')
  return `# Complete-case mixed logistic regression. Requires lme4 and its dependencies.
if (!requireNamespace("lme4", quietly=TRUE)) stop("Install the lme4 package for mixed logistic regression.")
qs_x <- grep("^x[1-9][0-9]*$",names(z),value=TRUE)
if (!length(qs_x) || !identical(qs_x,paste0("x",seq_along(qs_x))))
  stop("Check predictor order.")
if (!all(c("y","cluster") %in% names(z)) || anyNA(z))
  stop("Supply a grouping variable and complete model observations.")
if (!is.numeric(z$y) || !all(z$y %in% c(0,1)) || length(unique(z$y))!=2L)
  stop("Use a binary outcome coded 0 and 1 with both outcomes present.")
z$cluster <- factor(z$cluster)
qs_n <- nrow(z)
qs_G <- nlevels(z$cluster)
if(qs_G<2L || qs_G>=qs_n)
  stop("Use two or more groups with repeated observations within groups.")
for (key in qs_x) {
  if(is.factor(z[[key]])) {
    if(nlevels(z[[key]])<2L || any(table(z[[key]])==0L))
      stop("Check for empty groups or constant predictors.")
    contrasts(z[[key]]) <- contr.treatment(levels(z[[key]]),base=1L)
  } else if(!is.numeric(z[[key]]) || !all(is.finite(z[[key]]))) {
    stop("Use finite numeric predictors or factors.")
  }
}
qs_X <- model.matrix(reformulate(qs_x),data=z)
qs_k <- ncol(qs_X)
if (qs_n<=qs_k || qr(qs_X)$rank!=qs_k) stop("Rank-deficient design. Check sample size, empty cells and collinearity.")
qs_strict <- function(expr) withCallingHandlers(expr,warning=function(w) stop(conditionMessage(w),call.=FALSE))
# A fixed-effect separation screen, not a formal separation test.
qs_screen <- qs_strict(glm.fit(qs_X,z$y,family=binomial("logit"),singular.ok=FALSE))
if(!isTRUE(qs_screen$converged) || isTRUE(qs_screen$boundary))
  stop("Check the binary outcome for sparse cells or separation.")
qs_form <- reformulate(c(qs_x,"(1 | cluster)"),response="y")
fit <- qs_strict(lme4::glmer(qs_form, data=z, family=binomial(link="logit"),
  nAGQ=1L,na.action=na.fail,control=lme4::glmerControl(optimizer="bobyqa",optCtrl=list(rhoend=1e-8,maxfun=200000L),tolPwrss=1e-9,calc.derivs=TRUE,check.rankX="stop.deficient")))
if (lme4::isSingular(fit,tol=1e-4))
  stop("The random-intercept variance is on or near the boundary. Review the grouping variable or use a simpler model.")
qs_info <- fit@optinfo
if (!isTRUE(qs_info$conv$opt==0) || length(qs_info$conv$lme4$messages) || length(qs_info$warnings))
  stop("The mixed logistic model did not converge reliably. Check separation, scaling or sparse groups.")
qs_H <- qs_info$derivs$Hessian
if (is.null(qs_H) || !all(is.finite(qs_H)) || !isTRUE(min(eigen(qs_H,symmetric=TRUE,only.values=TRUE)$values)>0))
  stop("Unstable mixed-model curvature. Check scaling, separation and the grouping variable.")
sm <- qs_strict(summary(fit,use.hessian=TRUE))
co <- sm$coefficients
if (!identical(rownames(co),colnames(qs_X)) || ncol(co)!=4L || nobs(fit)!=qs_n)
  stop("Unexpected mixed-model coefficient order or observation count.")
qs_tau <- as.numeric(attr(lme4::VarCorr(fit)$cluster,"stddev"))[1L]
qs_ll <- as.numeric(logLik(fit))
ci <- cbind(co[,1]-qnorm(.975)*co[,2],co[,1]+qnorm(.975)*co[,2])
qs_rows <- cbind(co,ci)
qs_or <- exp(qs_rows[-1L,c(1L,5L,6L),drop=FALSE])
if (!all(is.finite(c(qs_rows,qs_tau,qs_ll,qs_or))) || any(co[,2]<=0) || any(qs_or<=0))
  stop("Unstable mixed logistic estimates. Check for sparse groups or separation.")
qs_a <- list(rows=qs_rows)
qs_result <- c(qs_n,qs_G,qs_tau,qs_ll,as.numeric(t(qs_rows)))
qs_result`
}

function companionBinary(m) {
  const quote=s=>JSON.stringify(String(s).replace(/[\u0000-\u001f\u007f]/g,' ').trim())
  const sub=(m.sample?'Synthetic trial  |  ':'')+m.y.label+'  |  Event: '+m.event+'  |  Grouping: '+m.options.cluster.label
  return `local({
    # Conditional modes and their approximate pointwise conditional SDs.
    b <- lme4::ranef(fit,condVar=TRUE)$cluster
    v <- as.numeric(attr(b,"postVar")[1L,1L,])
    if(length(v)!=nrow(b) || any(!is.finite(v)) || any(v<=0))
      stop("Conditional variances could not be estimated for all groups.")
    d <- data.frame(value=as.numeric(b[[1L]]),half=qnorm(.975)*sqrt(v))
    d <- d[order(d$value),,drop=FALSE]
    d$position <- seq_len(nrow(d))
    ticks <- if(nrow(d)<=12L) d$position else pretty(d$position,n=7)
    plot <- ggplot(d,aes(position,value)) +
      geom_hline(yintercept=0,linetype=2,colour="#465861",linewidth=.45) +
      geom_linerange(aes(ymin=value-half,ymax=value+half),colour="#527886",
        linewidth=if(nrow(d)>100L).3 else .65,alpha=if(nrow(d)>200L).35 else .85) +
      geom_point(size=if(nrow(d)>100L)1 else 2.5,colour="#00665E") +
      scale_x_continuous(breaks=ticks[ticks>=1 & ticks<=nrow(d)]) +
      labs(title="Group-specific random intercepts",
        subtitle=paste(strwrap(paste0(${quote(sub)},"  |  N = ",nrow(z)),width=88),collapse="\\n"),
        x="Groups ordered by conditional mode",y="Deviation from fixed intercept (log odds)",
        caption=paste0(nrow(d)," groups. Bars show approximate pointwise 95% conditional intervals.\\n",
          "Fixed effects and variance components are held at their fitted values.")) +
      theme_minimal(base_size=11,base_family="sans") +
      theme(text=element_text(colour="#173443"),axis.text=element_text(colour="#173443"),
        plot.title=element_text(size=14,face="bold"),plot.title.position="plot",
        plot.subtitle=element_text(size=10,margin=margin(b=10)),
        plot.caption=element_text(hjust=0,size=9,margin=margin(t=10)),
        plot.caption.position="plot",panel.grid.minor=element_blank(),
        panel.grid.major=element_line(colour="#E0E7E9",linewidth=.3),
        plot.background=element_rect(fill="white",colour=NA),plot.margin=margin(12,14,12,14))
    print(plot)
  })`
}

// Versions in the shipped WebR packs. Keep desktop libraries under user control.
function mixedEnvironmentR(){
 return `qs_versions <- c(R="4.4.1",lme4="1.1.37",Matrix="1.7.3",minqa="1.2.8",
 Rcpp="1.0.13",Rdpack="2.6.4",nloptr="2.0.3",reformulas="0.4.0",
 rbibutils="2.3",boot="1.3.31",nlme="3.1.168",MASS="7.3.65",lattice="0.22.7")
qs_native <- c(R=as.character(getRversion()),vapply(names(qs_versions)[-1],function(pkg)
 tryCatch(as.character(packageVersion(pkg)),error=function(e) "missing"),character(1)))
qs_drift <- names(qs_versions)[qs_versions!=qs_native]
if(length(qs_drift)) warning("Versions differ from QuickStats (WebR vs desktop): ",
 paste(sprintf("%s %s vs %s",qs_drift,qs_versions[qs_drift],qs_native[qs_drift]),collapse=", "),immediate.=TRUE)`
}

// Shared by the standalone check, plotted output and publication export.
function mixedCheckR(m,publication){
 const labels=['Intercept',...tableRows(m).slice(1).map(r=>r[0])]
 return `stopifnot(length(actual)==length(expected),nrow(z)==${m.n},all(is.finite(actual)),all(is.finite(expected)))
qs_labels <- c(${labels.map(x=>JSON.stringify(x)).join(',')})
qs_metrics <- c("log odds","SE","z","p","lower log CI","upper log CI")
qs_expand <- function(x) {
  mat <- matrix(x[-(1:4)],ncol=6,byrow=TRUE)
  c(x,x[3]^2,as.vector(t(exp(mat[-1,c(1,5,6),drop=FALSE]))))
}
qs_audit <- data.frame(
 term=c(rep("Model",4),rep(qs_labels,each=6),"Model",rep(qs_labels[-1],each=3)),
 statistic=c("N","groups","random intercept SD","log likelihood",rep(qs_metrics,length(qs_labels)),
 "random intercept variance",rep(c("OR","lower OR CI","upper OR CI"),length(qs_labels)-1)),
 browser=qs_expand(expected),desktop=qs_expand(actual))
stopifnot(all(is.finite(qs_audit$desktop)),all(is.finite(qs_audit$browser)))
delta <- abs(qs_audit$browser-qs_audit$desktop)/(1+abs(qs_audit$desktop))
qs_audit$scaled_difference <- delta
qs_audit$strict_match <- delta<=1e-8
strict_match <- all(qs_audit$strict_match)
${publication?'write.csv(qs_audit,"verification.csv",row.names=FALSE)\nwrite.csv(data.frame(package=names(qs_versions),browser=qs_versions,desktop=qs_native),"versions.csv",row.names=FALSE)':'if(!strict_match) print(qs_audit[!qs_audit$strict_match,])'}
if(any(actual[1:2]!=expected[1:2]) || sum(z$y)!=${m.total}) stop("Observation, group or event counts differ.")
qs_decisions <- function(x) {
 b <- matrix(x[-(1:4)],ncol=6,byrow=TRUE)
 cbind(direction=sign(b[,1]),p_below_05=b[,4]<.05,lower=sign(b[,5]),upper=sign(b[,6]))
}
if(any(qs_decisions(expected)!=qs_decisions(actual))) stop("Effect direction, p < 0.05 or CI relation to the null differs. Review the fit.")
if(max(delta)>1e-4) stop("Mixed model discrepancy exceeds the reporting limit.")
${rTableCode(m,false)}
browser_cells <- c(${tableRows(m).slice(1).flat().map(x=>JSON.stringify(x)).join(',')})
if(!identical(as.vector(t(cells)),browser_cells) || fmt(actual[3],3)!=${JSON.stringify(fmt(m.tau,3))})
 stop("Displayed estimates or random-intercept SD differ. Review the fit.")
if(!strict_match) {
 detail <- paste("Strict numerical verification failed. Displayed values agree. Maximum scaled difference:",signif(max(delta),4),". Review the fit and package versions before reporting.")
 cautions <- c(cautions,detail)
 ${publication?'warning(detail,immediate.=TRUE)':'stop(detail)'}
} else message("Primary results verified within strict tolerance.")`
}
