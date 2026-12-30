'use strict'
// Call in the same local R environment as extraR, with ggplot2 attached.
// Terminology and methods: survival::cox.zph, survival::survfit, Morris et al.
// BMJ Open 2019;9:e030215 and CONSORT 2025 explanation, BMJ 2025;389:e081124.
function companionSurv(m,kind){
 const q=v=>JSON.stringify(String(v??''))
 const vec=a=>a?.length?'c('+a.map(q).join(',')+')':'character()'
 const order=c=>c?.levels?.includes(c.ref)?[c.ref,...c.levels.filter(l=>l!==c.ref)]:c?.levels||[]
 const cols=m.xs||[],time=m.y?.label||'Follow-up time'
 const endpoint=m.options?.status?.label||'Event'
 const head=m.sample?'Synthetic trial · ':''
 const theme=`
qs_theme <- theme_minimal(base_size=11.5) +
 theme(panel.grid.minor=element_blank(),panel.grid.major.x=element_blank(),
       strip.background=element_rect(fill="#e7eff2",colour=NA),
       strip.text=element_text(face="bold",colour="#142c38",margin=margin(5,4,5,4)),
       plot.title=element_text(face="bold",size=15,colour="#142c38"),
       axis.text=element_text(colour="#233f51"),
       plot.caption=element_text(hjust=0,colour="#344c58",size=9.5),
       legend.position="bottom",plot.margin=margin(10,16,10,10))
qs_palette <- c("#00645e","#a34609","#3955a1","#842b66","#546912","#635740")
qs_wrap <- function(x,w=32) vapply(x,function(s)paste(strwrap(s,w),collapse="\\n"),character(1),USE.NAMES=FALSE)
`
 if(kind==='ph'){
 const labs=cols.flatMap(c=>c.type==='categorical'?order(c).slice(1).map(l=>c.label+' · '+l+' vs '+c.ref):[c.label])
 return theme+`
qs_zph <- survival::cox.zph(fit,terms=FALSE,transform="km")
qs_names <- ${vec(labs)}
if(length(qs_names)!=ncol(qs_zph$y))qs_names <- colnames(qs_zph$y)
qs_names <- make.unique(qs_wrap(qs_names,41))
qs_b <- data.frame(term=factor(qs_names,levels=qs_names),beta=unname(coef(fit)))
qs_res <- do.call(rbind,lapply(seq_along(qs_names),function(i){
 d <- data.frame(time=qs_zph$x,scaled=qs_zph$y[,i],term=qs_b$term[i])
 d[is.finite(d$scaled)&is.finite(d$time),,drop=FALSE]
}))
# The smoothing spline is descriptive. The PH test is the score test in cox.zph.
qs_smooth <- do.call(rbind,lapply(split(qs_res,qs_res$term),function(d){
 if(length(unique(d$time))<4 || nrow(d)<6)return(NULL)
 a <- aggregate(scaled~time,d,mean)
 weights <- as.numeric(table(match(d$time,a$time)))
 s <- tryCatch(stats::smooth.spline(a$time,a$scaled,w=weights,df=min(4,nrow(a)-1)),error=function(e)NULL)
 if(is.null(s))return(NULL)
 pred <- predict(s,seq(min(a$time),max(a$time),length.out=100))
 data.frame(time=pred$x,scaled=pred$y,term=d$term[1])
}))
plot <- ggplot(qs_res,aes(time,scaled)) +
 geom_hline(data=qs_b,aes(yintercept=beta),colour="#676767",linetype=2,linewidth=.55) +
 geom_point(size=1.55,colour="#163a57",alpha=.52) +
 facet_wrap(~term,scales="free_y",ncol=min(2,nrow(qs_b))) +
 labs(x="Kaplan–Meier transformed event time",y="Scaled Schoenfeld residual",
      title=${q(head+'Proportional hazards diagnostics')},
      subtitle=paste0("Events = ",fit$nevent,"   ·   Global proportional hazards test p ",
       if(qs_zph$table["GLOBAL","p"]<.001)"< 0.001" else paste0("= ",formatC(qs_zph$table["GLOBAL","p"],digits=3,format="f"))),
      caption="Dashed lines show constant fitted log hazard ratios. Smooths are descriptive where data permit.\\nLook for systematic departures from a horizontal trend. A large p-value does not establish proportionality.") +
 qs_theme
if(!is.null(qs_smooth))plot <- plot+geom_line(data=qs_smooth,colour=qs_palette[1],linewidth=.95)
print(plot)
`
 }
 if(kind==='cumulative'||kind==='survival')return theme+`
qs_names <- ${vec(order(cols[0]))}
if(length(km_parts)==1)qs_names <- "Overall"
if(length(qs_names)!=length(km_parts))stop("Group labels do not match the survival estimates.")
qs_n <- length(km_parts)
qs_curves <- do.call(rbind,lapply(seq_len(qs_n),function(i){
 a <- matrix(km_parts[[i]][-seq_len(9)],ncol=5,byrow=TRUE)
 data.frame(group=factor(qs_names[i],levels=qs_names),time=c(0,a[,1]),
   end=c(a[,1],NA_real_),risk=c(0,1-a[,2]),
   low=c(NA_real_,ifelse(a[,4]>=0,1-a[,4],NA_real_)),
   high=c(NA_real_,ifelse(a[,3]>=0,1-a[,3],NA_real_)),
   censor=c(0,a[,5]))
}))
${kind==="survival"?"qs_curves <- transform(qs_curves,risk=1-risk,low=1-high,high=1-low)":""}
# Transform S limits in reverse order and draw constant intervals up to the next time.
qs_ci <- subset(qs_curves,is.finite(low)&is.finite(high)&is.finite(end)&end>time)
qs_risk <- do.call(rbind,lapply(seq_len(qs_n),function(i)
 data.frame(group=factor(qs_names[i],levels=qs_names),time=km_ticks,
   y=-.09-i*.105,count=km_parts[[i]][4:8])))
qs_breaks <- c(seq(0,1,.25),-.09,-.09-seq_len(qs_n)*.105)
qs_ticks <- c(paste0(seq(0,100,25),"%"),"At risk",qs_wrap(qs_names,20))
plot <- ggplot() +
 geom_rect(data=qs_ci,aes(xmin=time,xmax=end,ymin=low,ymax=high,fill=group),alpha=.17,show.legend=FALSE) +
 geom_step(data=qs_curves,aes(time,risk,colour=group,linetype=group),direction="hv",linewidth=.9) +
 geom_point(data=subset(qs_curves,censor>0),aes(time,risk,colour=group),shape=124,size=3,show.legend=FALSE) +
 geom_text(data=qs_risk,aes(time,y,label=count,colour=group),size=3.45,show.legend=FALSE) +
 scale_colour_manual(values=qs_palette,name=NULL) + scale_fill_manual(values=qs_palette,name=NULL) +
 scale_linetype_discrete(name=NULL) +
 scale_x_continuous(breaks=km_ticks,expand=expansion(mult=.04)) +
 scale_y_continuous(breaks=qs_breaks,labels=qs_ticks,limits=c(min(qs_breaks)-.04,1.01),expand=expansion(mult=.01)) +
 labs(x=${q(time)},y=NULL,title=${q(head+(kind==='survival'?'Kaplan–Meier survival':'Cumulative event probability'))},
 subtitle=${q(endpoint+' = '+(m.event??1)+(kind==='survival'?'   ·   Unadjusted':'   ·   1 − Kaplan–Meier'))},
 caption="Shading shows pointwise 95% confidence intervals where estimable. Vertical ticks indicate censoring.\\nNumbers at risk are counted immediately before each time. Single endpoint only. Do not use for competing risks.") +
 qs_theme + theme(panel.grid.major.y=element_blank()) +
 geom_hline(yintercept=0,linewidth=.35,colour="#62727b")
print(plot)
`
 if(kind!=='distribution')throw Error('Unknown companion figure.')
 return theme+`
qs_groups <- ${vec(order(m.y))}
if(length(tbl_parts)==1)qs_groups <- "Overall"
if(length(qs_groups)!=length(tbl_parts))stop("Unmatched Table 1 groups.")
qs_labels <- ${vec(cols.map(c=>c.label))}
qs_levels <- list(${cols.map(c=>c.type==='categorical'?vec(order(c)):'NULL').join(',')})
qs_x <- z[names(z)!="y"]
if(ncol(qs_x)!=length(qs_labels))stop("Unmatched Table 1 columns.")
qs_g <- factor(qs_groups[as.integer(tbl_group)],levels=qs_groups)
qs_cont <- list()
qs_prop <- list()
for(i in seq_along(qs_x)){
 a <- qs_x[[i]]
 ok <- !is.na(a)
 if(!any(ok))next
 if(is.factor(a)){
  b <- as.data.frame(table(qs_g[ok],a[ok]),stringsAsFactors=FALSE)
  names(b) <- c("group","category","count")
  b$den <- ave(b$count,b$group,FUN=sum)
  b <- b[b$den>0,,drop=FALSE]
  b$value <- b$count*100/b$den
  b$panel <- paste0(qs_labels[i]," · ",qs_levels[[i]][match(as.character(b$category),levels(a))]," (%)")
  qs_prop[[i]] <- b
 }else{
  qs_cont[[i]] <- data.frame(group=qs_g[ok],value=a[ok],panel=qs_labels[i])
 }
}
qs_box <- do.call(rbind,qs_cont)
qs_bars <- do.call(rbind,qs_prop)
if(is.null(qs_box)&&is.null(qs_bars))stop("No observed values to plot.")
plot <- ggplot()
if(!is.null(qs_box))plot <- plot +
 geom_boxplot(data=qs_box,aes(x=group,y=value,fill=group),colour="#243e53",
   linewidth=.48,alpha=.66,width=.58,outlier.size=1.2,outlier.alpha=.58,show.legend=FALSE)
if(!is.null(qs_bars))plot <- plot +
 geom_col(data=qs_bars,aes(x=group,y=value,fill=group),width=.6,alpha=.9,show.legend=FALSE) +
 geom_blank(data=qs_bars,aes(x=group,y=100))
plot <- plot +
 scale_fill_manual(values=setNames(qs_palette[seq_along(qs_groups)],qs_groups)) +
 scale_x_discrete(limits=qs_groups,labels=qs_wrap(qs_groups,14)) +
 facet_wrap(~panel,ncol=min(2,length(unique(c(qs_box$panel,qs_bars$panel)))),scales="free_y",labeller=label_wrap_gen(36)) +
 labs(title=${q(head+'Distributions of participant characteristics')},
      x=${q(m.y?.label||'Overall')},y=NULL,
      caption="Boxes show medians and quartiles. Whiskers extend to observations within 1.5 interquartile ranges.\\nBars show percentages within each group among observed values. Empty groups have no observations.") +
 qs_theme + theme(axis.text.x=element_text(angle=if(length(qs_groups)>3)35 else 0,hjust=if(length(qs_groups)>3)1 else .5))
print(plot)
`
}
