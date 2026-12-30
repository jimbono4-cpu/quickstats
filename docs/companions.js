'use strict'
const rQuote=s=>JSON.stringify(String(s))
const rStrings=a=>'c('+a.map(rQuote).join(',')+')'
const paperTheme=`theme_minimal(base_size=12) +
 theme(plot.title=element_text(face="bold",colour="#153844",size=15),
 panel.grid.minor=element_blank(),panel.grid.major=element_line(colour="#e3ecee"),
 axis.title=element_text(colour="#234350"),axis.text=element_text(colour="#193744"),
 strip.text=element_text(face="bold"),plot.caption=element_text(hjust=0,colour="#455e6a"),
 plot.margin=margin(16,22,14,16),legend.position="bottom")`
function responsePlot(m,j){
 const c=m.xs[j],lev=m.cols[j+1][2],risk=m.family==='risk',binary=risk||m.family==='logistic'
 const count=['poisson','negbin'].includes(m.family),offset=count&&m.cols.some(a=>a[0]==='exposure')
 const axis=(binary?'Event probability':offset?'Rate per unit exposure':count?'Expected count':'Mean')+' · '+target(m)
 return `
field <- "x${j+1}"
x <- z[[field]]
categorical <- is.factor(x)
grid <- if(categorical) seq_along(levels(x)) else if(length(unique(x))<=25) sort(unique(x)) else seq(min(x),max(x),length.out=41)
# Average over the empirical covariate distribution with the focal predictor set to each value.
fam <- if(qs_ratio) family(fit) else gaussian()
response <- t(vapply(grid,function(v){
 new <- z
 new[[field]] <- if(categorical) factor(rep(v,nrow(z)),levels=levels(x)) else rep(v,nrow(z))
 X <- model.matrix(reformulate(qs_rhs),new)
 # When an offset is fitted, evaluate the rate at exposure=1.
 eta <- drop(X %*% qs_a$beta)
 mu <- fam$linkinv(eta)
 avg <- mean(mu)
 grad <- colMeans(X * fam$mu.eta(eta))
 se <- sqrt(drop(crossprod(grad,qs_a$V %*% grad)))
 centre <- fam$linkfun(avg)
 delta <- qt(.975,qs_testDF)*se/fam$mu.eta(centre)
 c(avg,fam$linkinv(centre-delta),fam$linkinv(centre+delta),max(mu))
},numeric(4)))
if(!all(is.finite(response)))stop("Non-finite predictions. Check the fitted model and predictor support.")
d <- data.frame(x=grid,avg=response[,1],lo=response[,2],hi=response[,3])
${risk?'if(any(d$avg>1))stop("Predicted risks above 1. Change the specification before plotting risks.")':''}
p <- ggplot(d,aes(x,avg)) +
 ${lev?`geom_errorbar(aes(ymin=lo,ymax=hi),width=.14,linewidth=.8,colour="#065f62") +
 geom_point(size=3.5,colour="#006962") +
 scale_x_continuous(breaks=grid,labels=${rStrings(lev)}) + coord_flip()`:
 `geom_ribbon(aes(ymin=lo,ymax=hi),fill="#76c5c1",alpha=.32) +
 geom_line(linewidth=1.04,colour="#006962") +
 geom_point(size=1.3,colour="#006962")`} +
 ${binary?'scale_y_continuous(labels=scales::label_percent(accuracy=.1)) +':''}
 labs(title=${rQuote(m.sample?'Synthetic trial · Standardised predictions':'Standardised predictions')},
 x=${rQuote(c.label)},y=${rQuote(axis)},
 subtitle=paste0("N = ",nrow(z),"   |   Pointwise 95% confidence intervals"),
 caption=${risk?'if(any(response[,4]>1 | d$hi>1)) "Caution: some individual fitted values or confidence limits exceed 100%." else ':''}"Averaged over observed covariates. ${offset?'Exposure set to one unit. ':''}Check support for the combinations shown.") +
 ${paperTheme}
print(p)`
}
function checkPlot(m,kind){
 if(kind==='calibration')return `
mu <- fitted(fit)
cuts <- unique(quantile(mu,seq(0,1,length.out=min(10,max(1,floor(nrow(z)/10)))+1)))
grp <- if(length(cuts)<2) rep(1,nrow(z)) else cut(mu,cuts,include.lowest=TRUE)
d <- do.call(rbind,lapply(split(seq_along(mu),grp,drop=TRUE),function(i)
 data.frame(pred=mean(mu[i]),observed=mean(z$y[i]),n=length(i))))
limit <- max(1,mu)
print(ggplot(d,aes(pred,observed))+
 geom_abline(intercept=0,slope=1,colour="#607784",linetype=2)+
 geom_point(aes(size=n),colour="#006962",alpha=.88)+
 scale_size_continuous(range=c(3,7),name="Group size")+
 coord_equal(xlim=c(0,limit),ylim=c(0,limit))+
 labs(title=${rQuote((m.sample?'Synthetic trial · ':'')+'Apparent calibration')},x="Mean fitted value",y="Observed event proportion",
 subtitle=${rQuote(target(m))},
 caption=paste0(nrow(d)," groups of similar fitted values. Dashed line denotes agreement.\\nTraining data only. Grouping may obscure miscalibration.",if(limit>1)" Some fitted values exceed 1." else ""))+
 ${paperTheme})`
 if(kind==='rootogram')return `
lambda <- fitted(fit)
# Fitted count means retain each row's observed exposure.
last <- min(30,max(3,max(z$y),if(qs_nb) qnbinom(.995,size=fit$theta,mu=max(lambda)) else qpois(.995,max(lambda))))
k <- 0:(last-1)
expected <- if(qs_nb) {
  c(vapply(k,function(j) sum(dnbinom(j,size=fit$theta,mu=lambda)),0.0),
    sum(pnbinom(last-1,size=fit$theta,mu=lambda,lower.tail=FALSE)))
} else c(vapply(k,function(j) sum(dpois(j,lambda)),0.0),sum(ppois(last-1,lambda,lower.tail=FALSE)))
observed <- tabulate(pmin(z$y,last)+1,nbins=last+1)
stopifnot(abs(sum(expected)-nrow(z))<1e-6,sum(observed)==nrow(z))
d <- data.frame(x=0:last,top=sqrt(expected),bottom=sqrt(expected)-sqrt(observed))
print(ggplot(d,aes(x,top))+
 geom_rect(aes(xmin=x-.4,xmax=x+.4,ymin=bottom,ymax=top),fill="#91c9c5",colour="#397f7b",linewidth=.3)+
 geom_hline(yintercept=0,linewidth=.45)+geom_line(colour="#a6461e",linewidth=.85)+
 geom_point(colour="#a6461e",size=2)+
 scale_x_continuous(breaks=d$x,labels=c(k,paste0(last,"+")))+
 labs(title=${rQuote((m.sample?'Synthetic trial · ':'')+(m.family==='negbin'?'Negative binomial':'Poisson')+' hanging rootogram')},x=${rQuote(m.y.label)},y="Square root of frequency",
 subtitle=paste0("N = ",nrow(z),"   |   Line shows fitted frequencies on the square-root scale"),
 caption="Bars hang from the fitted curve. Bars below zero indicate more observations than predicted.")+
 ${paperTheme})`
 throw Error('Unknown figure.')
}
function descriptiveForest(m){
 const km=m.family==='km',group=km?m.xs[0]:m.y
 const groups=rStrings(group?orderedLevels(group):['Overall'])
 if(km)return `
# Use one common time within the observed follow-up of every group.
at <- ${m.horizon==null?'min(median(z$y),min(tapply(z$y,km_group,max)))':Number(m.horizon)}
if(!is.finite(at)||at<0||at>min(tapply(z$y,km_group,max)))stop("Choose a time within follow-up for every group.")
d <- do.call(rbind,lapply(levels(km_group),function(g){
 a <- z[km_group==g,]
 s <- survival::survfit(survival::Surv(y,status)~1,data=a,conf.type="log-log",timefix=FALSE)
 i <- sum(s$time<=at)
 data.frame(s=if(i)s$surv[i] else 1,lo=if(i)s$lower[i] else NA_real_,hi=if(i)s$upper[i] else NA_real_,risk=sum(a$y>=at))
}))
d$group <- factor(rev(seq_len(nrow(d))),labels=rev(paste0(${groups},"  (at risk: ",d$risk,")")))
d$lo[d$s %in% c(0,1)] <- d$hi[d$s %in% c(0,1)] <- NA_real_
print(ggplot(d,aes(s,group))+
 geom_segment(aes(x=lo,xend=hi,yend=group),colour="#006962",linewidth=.85,na.rm=TRUE)+
 geom_point(shape=15,size=3.6,colour="#006962")+
 scale_x_continuous(limits=c(0,1),labels=scales::label_percent())+
 labs(title=${rQuote((m.sample?'Synthetic trial · ':'')+'Survival at a common time')},
 subtitle=paste(${rQuote(m.y.label)}, "=", signif(at,6)),x="Kaplan–Meier survival probability",y=NULL,
 caption="Pointwise 95% log-log intervals omitted at boundaries. Risk sets immediately before the stated time.")+
 ${paperTheme})`
 return `
groups <- ${groups}
lab <- ${rStrings(m.xs.map(c=>c.label))}
lev <- list(${m.xs.map((c,i)=>m.cols[i+1][2]?rStrings(m.cols[i+1][2]):'NULL').join(',')})
parts <- list()
for(j in seq_along(lab)) for(g in seq_along(groups)){
 x <- z[[j+1]][as.integer(tbl_group)==g]
 x <- x[!is.na(x)]
 n <- length(x)
 if(!n)next
 if(is.factor(x)){
  counts <- as.numeric(table(x))
  ci <- t(vapply(counts,function(k) binom.test(k,n)$conf.int[1:2],numeric(2)))
  out <- data.frame(panel=paste0(lab[j]," · ",lev[[j]]," (%)"),est=100*counts/n,lo=100*ci[,1],hi=100*ci[,2])
 }else{
  delta <- if(n>1) qt(.975,n-1)*sd(x)/sqrt(n) else NA_real_
  out <- data.frame(panel=paste0(lab[j]," · mean"),est=mean(x),lo=mean(x)-delta,hi=mean(x)+delta)
 }
 out$group <- groups[g]
 parts[[length(parts)+1]] <- out
}
d <- do.call(rbind,parts)
if(!nrow(d))stop("No observed data to summarise.")
d$group <- factor(d$group,levels=rev(groups))
d$panel <- factor(d$panel,levels=unique(d$panel))
print(ggplot(d,aes(est,group))+
 geom_segment(aes(x=lo,xend=hi,yend=group),linewidth=.8,colour="#006962",na.rm=TRUE)+
 geom_point(shape=15,size=3.1,colour="#006962")+
 facet_wrap(~panel,scales="free_x",ncol=2,labeller=label_wrap_gen(32))+
 labs(title=${rQuote((m.sample?'Synthetic trial · ':'')+'Descriptive forest plot')},x="Mean or percentage in each group",y=NULL,
 subtitle="95% t intervals for means (n > 1) and exact binomial intervals for percentages",
 caption="Observed values only. Separate scales per panel. Assumes independent observations. No group comparisons.")+
 ${paperTheme})`
}

