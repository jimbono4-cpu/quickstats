// Requires an existing fit and analysis frame z. The caller owns the device.
function companionFit(m,kind){
  const f=m.family,mixed=f==='mixed',gaussian=mixed||f==='linear'
  if(!(gaussian||['logistic','poisson','negbin','risk'].includes(f))||
     !(kind==='residual'||kind==='qq'&&gaussian||kind==='random'&&mixed))
    throw Error('This diagnostic is unavailable for the selected model.')
  const q=s=>JSON.stringify(String(s).replace(/[\u0000-\u001f\u007f]/g,' ').trim())
  const heading={random:'Group-specific random intercepts',residual:'Residuals versus fitted values',qq:'Normal Q-Q plot'}[kind]
  const sub=(m.sample?'Synthetic trial  |  ':'')+(m.spec?.title||f)+'  |  '+m.y.label
  const body=kind==='random'?`
  # Gaussian random-intercept model with independent, homoscedastic errors.
  # Conditional precision = prior precision + group sample size / residual variance.
  b <- nlme::ranef(fit,level=1)
  counts <- as.numeric(table(z$cluster)[rownames(b)])
  tau2 <- as.numeric(nlme::getVarCov(fit)[1,1])
  half <- qnorm(.975)/sqrt(1/tau2 + counts/fit$sigma^2)
  stopifnot(all(is.finite(half)), all(counts>0))
  d <- data.frame(value=b[[1]],half=half)
  d <- d[order(d$value),]
  d$position <- seq_len(nrow(d))
  ticks <- if(nrow(d)<=12) d$position else pretty(d$position,n=7)
  p <- ggplot(d,aes(position,value)) +
    geom_hline(yintercept=0,linetype=2,colour="#465861") +
    geom_linerange(aes(ymin=value-half,ymax=value+half),colour="#527886",
                   linewidth=if(nrow(d)>100) .3 else .65,alpha=if(nrow(d)>200) .35 else .85) +
    geom_point(size=if(nrow(d)>100) 1 else 2.5,colour="#00665E") +
    scale_x_continuous(breaks=ticks[ticks>=1 & ticks<=nrow(d)]) +
    labs(x="Groups ordered by estimated random intercept",y="Deviation from fixed intercept",
       caption=paste0(nrow(d)," groups. Bars show pointwise 95% conditional intervals.\\n",
          "Fixed effects and variance components are held at their fitted values."))`:
    kind==='qq'?`
  r <- as.numeric(${mixed?'residuals(fit,level=1,type="pearson")':'rstandard(fit)'})
  y <- sort(r[is.finite(r)])
  if(length(y)<2) stop("Too few finite residuals for a Q-Q plot.")
  d <- data.frame(x=qnorm(ppoints(length(y))),y=y)
  a <- qnorm(c(.25,.75))
  b <- quantile(y,c(.25,.75),names=FALSE)
  slope <- diff(b)/diff(a)
  p <- ggplot(d,aes(x,y)) +
    geom_abline(slope=slope,intercept=b[1]-slope*a[1],colour="#9E4823",linewidth=.7) +
    geom_point(size=1.6,alpha=.58,colour="#00665E") +
    labs(x="Theoretical normal quantile",y="${mixed?'Conditional Pearson':'Standardised'} residual quantile",
      caption=paste0("Reference line through the first and third quartiles.",
         if(length(y)<length(r)) paste0(" Undefined residuals omitted: ",length(r)-length(y)) else ""))`:`
  d <- data.frame(x=as.numeric(${mixed?'fitted(fit,level=1)':'fitted(fit)'}),
                  y=as.numeric(${mixed?'residuals(fit,level=1)':gaussian?'residuals(fit)':'residuals(fit,type="pearson")'}))
  if(any(!is.finite(as.matrix(d)))) stop("Non-finite fitted values or residuals.")
  # Midranks keep tied fitted values together, even for categorical-only models.
  bins <- min(15L,max(2L,floor(sqrt(nrow(d)))))
  key <- signif(d$x,12)
  group <- if(length(unique(key))<=bins) key else ceiling(rank(key,ties.method="average")*bins/nrow(d))
  avg <- aggregate(d,list(group=group),mean)
  p <- ggplot(d,aes(x,y)) +
    geom_hline(yintercept=0,colour="#465861",linetype=2) +
    geom_point(size=1.6,alpha=.5,colour="#00665E") +
    (if(nrow(avg)>1) geom_line(data=avg,linewidth=.65,colour="#9E4823")) +
    geom_point(data=avg,shape=23,size=2.7,colour="#9E4823",fill="white") +
    labs(x="${mixed?'Conditional fitted value':f==='logistic'?'Fitted probability':f==='risk'?'Fitted risk':['poisson','negbin'].includes(f)?'Fitted expected count':'Fitted value'}",
         y="${mixed?'Conditional residual':gaussian?'Residual':f==='risk'?'Working-Poisson Pearson residual':'Pearson residual'}",
         caption="Diamonds show mean residuals grouped by fitted value.${f==='risk'?'\\nWorking Poisson variance is used for scaling only.':f==='logistic'?'\\nTwo bands are expected for a binary response.':''}")`
  return `local({${body}
  p <- p + labs(title="${heading}",
    subtitle=paste(strwrap(paste0(${q(sub)},"  |  N = ",nrow(z)),width=88),collapse="\\n")) +
    theme_minimal(base_size=11,base_family="sans") +
    theme(text=element_text(colour="#173443"),axis.text=element_text(colour="#173443"),
          plot.title=element_text(size=14,face="bold"),plot.title.position="plot",
          plot.subtitle=element_text(size=10,margin=margin(b=10)),
          plot.caption=element_text(hjust=0,size=9,margin=margin(t=10)),
          plot.caption.position="plot",panel.grid.minor=element_blank(),
          panel.grid.major=element_line(colour="#E0E7E9",linewidth=.3),
          plot.background=element_rect(fill="white",colour=NA),plot.margin=margin(12,14,12,14))
  print(p)
})`
}
