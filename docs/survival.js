'use strict'
// All return vectors begin with n. Table 1: n,G,V; then per group N,
// then per variable [level count, missing, counts or five-number summary];
// then, if requested with 2+ groups, the same block for all rows and
// per variable [test code, p] where p = -1 means unavailable.
// KM: n,G,last observation, 5 risk ticks; per group N,events,median,
// 5 at-risk counts, number of steps, then [time,S,lower,upper,censored].
// Cox: n, events, k, AIC, concordance, global PH p; k rows of 10 values.
// Negative one encodes unavailable nonnegative KM statistics only.
function extraR(kind,options={}){
 const timeChecks=`
if(anyNA(z) || !all(is.finite(z$y)) || any(z$y < 0) || max(z$y)<=0 ||
   !all(z$status %in% c(0,1))) stop("Use complete non-negative follow-up times, at least one positive time and a binary event indicator.")
`
 const code={
 table1:`
if(anyNA(z$y) || ncol(z)<2) stop("Choose one or more characteristics. Exclude rows with a missing group.")
tbl_group <- if(is.factor(z$y)) z$y else factor(rep(1,nrow(z)))
if(nlevels(tbl_group)>6 || any(table(tbl_group)==0)) stop("Use one to six non-empty groups.")
tbl_sum <- function(d) {
 c(nrow(d),unlist(lapply(d,function(x) {
   miss <- sum(is.na(x))
   if(is.factor(x)) return(c(nlevels(x),miss,as.numeric(table(x))))
   if(any(!is.finite(x[!is.na(x)]))) stop("Check non-finite observations.")
   c(0,miss,if(miss==length(x)) rep(0,5) else as.numeric(quantile(x,na.rm=TRUE,type=7)))
 })))
}
tbl_vars <- z[names(z)!="y"]
tbl_parts <- lapply(levels(tbl_group),function(g) tbl_sum(tbl_vars[tbl_group==g,,drop=FALSE]))
# Optional overall column and unadjusted comparison tests (two or more groups only).
tbl_overall <- ${options.overall?'if(nlevels(tbl_group)>1) tbl_sum(tbl_vars) else numeric()':'numeric()'}
tbl_tests <- ${options.tests?`if(nlevels(tbl_group)>1) t(vapply(tbl_vars,function(x) {
 ok <- !is.na(x); g <- droplevels(tbl_group[ok]); x <- x[ok]
 if(nlevels(g)<2) return(c(0,-1))
 if(is.factor(x)) {
  tb <- table(droplevels(x),g)
  if(nrow(tb)<2) return(c(0,-1))
  ex <- suppressWarnings(stats::chisq.test(tb)$expected)
  if(all(ex>=5)) return(c(1,suppressWarnings(stats::chisq.test(tb)$p.value)))
  p <- tryCatch(stats::fisher.test(tb)$p.value,error=function(e) NA_real_)
  if(!is.na(p)) return(c(2,p))
  set.seed(20261230)
  c(5,stats::fisher.test(tb,simulate.p.value=TRUE,B=10000)$p.value)
 } else {
  if(length(unique(x))<2) return(c(0,-1))
  if(nlevels(g)==2) c(3,suppressWarnings(stats::wilcox.test(x~g)$p.value)) else c(4,stats::kruskal.test(x~g)$p.value)
 }
},numeric(2))) else matrix(numeric(),0,2)`:'matrix(numeric(),0,2)'}
tbl_tests[!is.finite(tbl_tests)] <- -1
extra_values <- as.numeric(c(nrow(z),length(tbl_parts),ncol(z)-1,unlist(tbl_parts),tbl_overall,as.numeric(t(tbl_tests))))
extra_values`,
 km:timeChecks+`
km_group <- if("x1" %in% names(z)) z$x1 else factor(rep(1,nrow(z)))
if(!is.factor(km_group) || nlevels(km_group)>6 || any(table(km_group)==0))
 stop("Use one to six non-empty groups.")
km_ticks <- seq(0,max(z$y),length.out=5)
km_parts <- lapply(levels(km_group),function(g){
 d <- z[km_group==g,,drop=FALSE]
 s <- survival::survfit(survival::Surv(y,status)~1,data=d,conf.type="log-log",timefix=FALSE)
 med <- as.numeric(quantile(s,probs=.5,conf.int=FALSE))
 risk <- vapply(km_ticks,function(t)sum(d$y>=t),numeric(1))
 steps <- cbind(s$time,s$surv,s$lower,s$upper,s$n.censor)
 steps[!is.finite(steps)] <- -1
 c(nrow(d),sum(d$status),if(is.finite(med))med else -1,risk,nrow(steps),as.numeric(t(steps)))
})
extra_values <- as.numeric(c(nrow(z),length(km_parts),max(z$y),km_ticks,unlist(km_parts)))
extra_values`,
 cox:timeChecks+`
options(contrasts=c("contr.treatment","contr.poly"))
if(!sum(z$status) || ncol(z)<3) stop("Cox regression needs observed events and predictors.")
cox_formula <- reformulate(names(z)[!names(z)%in%c("y","status")],response="survival::Surv(y,status)")
fit <- withCallingHandlers(survival::coxph(cox_formula,data=z,na.action=na.fail,ties="efron",singular.ok=FALSE,x=TRUE,y=TRUE,model=TRUE),warning=function(w)stop(conditionMessage(w),call.=FALSE))
if(fit$nevent<=length(coef(fit)))stop("Too few events for the number of fitted parameters.")
sm <- summary(fit)
co <- sm$coefficients[,c("coef","se(coef)","z","Pr(>|z|)"),drop=FALSE]
ci <- stats::confint.default(fit)
effects <- exp(cbind(co[,1],ci))
if(any(!is.finite(c(co,ci,effects))) || any(co[,2]<=0) || any(effects<=0)) stop("Unstable hazard ratios. Check sparse event counts and predictors.")
ph <- survival::cox.zph(fit,terms=FALSE,transform="km")$table
if(any(!is.finite(ph))) stop("Proportional hazards diagnostics unavailable. Check sparse groups or ties.")
extra_values <- as.numeric(c(fit$n,fit$nevent,nrow(co),AIC(fit),sm$concordance[1],ph[nrow(ph),"p"],as.numeric(t(cbind(co,ci,effects,ph[seq_len(nrow(co)),"p"])))))
extra_values`
 }
 if(!code[kind])throw Error('Unsupported analysis.')
 return code[kind]
}
function extraOutput(kind,values,meta){
 const v=Array.from(values);let pos=0
 const get=()=>v[pos++],take=k=>v.slice(pos,pos+=k),n=get(),ng=get()
 const levels=c=>c?.levels?.includes(c.ref)?[c.ref,...c.levels.filter(l=>l!==c.ref)]:c?.levels||[]
 const group=kind==='km'?meta.xs?.[0]:meta.y
 const groups=ng===1?['Overall']:levels(group)
 if(n!==meta.n||groups.length!==ng||v.some(x=>!Number.isFinite(x)))throw Error('Invalid summary or group labels returned from R.')
 const fmt=x=>x===0?'0':Math.abs(x)<.01||Math.abs(x)>=1e5?x.toExponential(2):String(+x.toFixed(2))
 const safe=s=>String(s).replaceAll('&','&amp;').replaceAll('<','&lt;').replaceAll('>','&gt;')
 const pal=['#00635c','#a44309','#3c57a1','#882569','#476700','#675345']
 let marks='',height=0,grid,notes,t1
 const text=(x,y,s,anchor='start',size=17,bold=false)=>{marks+='<text x="'+x+'" y="'+y+'" text-anchor="'+anchor+'" font-size="'+size+'" font-weight="'+(bold?700:400)+'">'+safe(s)+'</text>'}
 const line=(x,y,u,w,col='#304553',weight=1)=>{marks+='<line x1="'+x+'" y1="'+y+'" x2="'+u+'" y2="'+w+'" stroke="'+col+'" stroke-width="'+weight+'"/>'}
 const wrap=(s,max)=>String(s).match(new RegExp('.{1,'+max+'}(?:\\s+|$)|.{1,'+max+'}','gu'))||['']
 function label(x,y,s,k,size=17,bold=false){const parts=wrap(s,k);parts.forEach((r,i)=>text(x,y+20*i,r,'start',size,bold));return Math.max(0,(parts.length-1)*20)}
 let top=30+label(18,30,(meta.sample?'Synthetic trial · ':'')+(kind==='km'?'Kaplan–Meier survival':'Participant characteristics')+(ng>1?' by '+group.label:''),69,22,true)
 text(18,top+30,'N = '+n+'   •   '+(meta.excluded||0)+' excluded','start',16)
 top+=65
 if(kind==='km'){
  const max=get(),ticks=take(5),X=t=>230+t/max*785,Y=p=>top+355-355*p
  const tickText=ticks.map(t=>String(+t.toPrecision(5)))
  grid=[['Group','N','Events','Median',...tickText.map(t=>'At risk · '+t)]]
  for(let i=0;i<=4;i++){line(230,Y(i/4),1015,Y(i/4),'#dce3e7');text(210,Y(i/4)+6,i*25+'%','end')}
  line(230,Y(1),230,Y(0));line(230,Y(0),1015,Y(0))
  text(18,top+5,'Survival','start',18,true)
  ticks.forEach((t,i)=>text(X(t),Y(0)+29,tickText[i],'middle',15))
  const timeTitle=meta.y.label
  const axisLines=wrap(timeTitle,72)
  axisLines.forEach((s,i)=>text(620,Y(0)+60+20*i,s,'middle',17,true))
  let y=Y(0)+78+20*axisLines.length
  text(18,y,'Number at risk','start',18,true);y+=32
  for(let g=0;g<ng;g++){
   const count=get(),events=get(),median=get(),risk=take(5),k=get(),colour=pal[g]
   grid.push([groups[g],String(count),String(events),median<0?'Not reached':fmt(median),...risk.map(String)])
   const xx=t=>+X(t).toFixed(2),yy=p=>+Y(p).toFixed(2)
   let path='M230 '+yy(1),cens=''
   for(let i=0;i<k;i++){
    const [t,s,lo,hi,c]=take(5)
    path+=' H'+xx(t)+' V'+yy(s)
    if(c)cens+=' M'+xx(t)+' '+(yy(s)-4)+' v8'
   }
   marks+='<path d="'+path+'" stroke="'+colour+'" stroke-width="3" fill="none"/><path d="'+cens+'" stroke="'+colour+'" stroke-width="1.5" fill="none"/>'
   line(18,y-5,48,y-5,colour,4)
   const add=label(56,y,groups[g],15,16)
   risk.forEach((num,j)=>text(X(ticks[j]),y,num,'middle',16));y+=34+add
  }
  text(18,y,'Vertical ticks indicate censoring. Numbers at risk are shown immediately before each displayed time.','start',16)
  height=y+24
  notes='Kaplan–Meier estimates for '+timeTitle+'. Event = '+(meta.event??'1')+'. The median is reported in the same units as follow-up. At-risk counts refer to participants still under observation immediately before the time shown. Curves end at the last observed time in each group. Assumes independent censoring within groups.'
 }else if(kind==='table1'){
  if(get()!==meta.xs.length)throw Error('Summary variables do not match the current model.')
  const totals=[],parts=[]
  for(let g=0;g<ng;g++){
   const N=get();totals.push(N)
   parts.push(meta.xs.map(c=>{const k=get(),miss=get();return {k,miss,avail:N-miss,stats:take(k||5)}}))
  }
  const o=meta.options||{},multi=ng>1
  let all=null,allN=0,tests=null
  if(o.overall&&multi){allN=get();all=meta.xs.map(()=>{const k=get(),miss=get();return {k,miss,avail:allN-miss,stats:take(k||5)}})}
  if(o.tests&&multi)tests=meta.xs.map(()=>{const code=get(),p=get();return {code,p}})
  t1={all:!!all,tests:!!tests}
  const testNames=['—','Chi-squared','Fisher exact','Wilcoxon rank-sum','Kruskal–Wallis','Fisher exact (simulated)']
  const pText=p=>p<0?'—':p<.001?'<0.001':p.toFixed(3)
  const tail=(j,first)=>tests?[first?pText(tests[j].p):'',first?testNames[tests[j].code]||'—':'']:[]
  grid=[['Characteristic',...all?['Overall (N = '+allN+')']:[],...groups.map((g,i)=>g+' (N = '+totals[i]+')'),...tests?['p-value','Test']:[]]]
  let y=top
  meta.xs.forEach((c,j)=>{
   const cols=parts.map(a=>a[j]),k=cols[0].k,lev=levels(c),cells=all?[all[j],...cols]:cols
   if(k&&lev.length!==k)throw Error('Missing category labels.')
   line(18,y-14,1032,y-14,'#b8c7ca')
   y+=label(18,y+9,c.label+(k?' · n (%)':' · median (Q1, Q3)'),86,18,true)+39
   if(!k)grid.push([c.label+' · median (Q1, Q3)',...cells.map(a=>a.avail?fmt(a.stats[2])+' ('+fmt(a.stats[1])+', '+fmt(a.stats[3])+')':'—'),...tail(j,true)])
   const available=cols.filter(a=>a.avail)
   const min=k?0:Math.min(...available.map(a=>a.stats[0])),max=k?100:Math.max(...available.map(a=>a.stats[4]))
   const X=v=>max===min?645:295+685*(v-min)/(max-min)
   for(let h=0;h<(k||1);h++){
    if(k){
     grid.push([c.label+': '+lev[h],...cells.map(a=>a.avail?a.stats[h]+' ('+(100*a.stats[h]/a.avail).toFixed(1)+'%)':'—'),...tail(j,h===0)])
     y+=label(18,y+4,lev[h],88,16,true)+26
    }
    cols.forEach((a,g)=>{
     const add=label(35,y+5,groups[g],23,16),colour=pal[g]
     if(!a.avail)text(295,y+5,'No observations')
     else if(k){const pct=100*a.stats[h]/a.avail;line(295,y,980,y,'#e0eaeb',10);line(295,y,X(pct),y,colour,10);text(1044,y+5,pct.toFixed(1)+'%','end',15)}
     else{
      const [a0,b,m,q,r]=a.stats
      line(X(a0),y,X(r),y,colour,1.5)
      for(const z of [a0,r])line(X(z),y-5,X(z),y+5,colour,2)
      line(X(b),y,X(q),y,colour,13);line(X(m),y-10,X(m),y+10,'#091317',3)
     }
     y+=27+add
    })
   }
   if(!k&&available.length){for(const a of max===min?[0]:[0,.25,.5,.75,1]){const z=min+(max-min)*a;text(X(z),y+2,fmt(z),'middle',15)}y+=24}
   if(cols.some(a=>a.miss))grid.push([c.label+' · missing, n',...cells.map(a=>String(a.miss)),...tail(j,false)])
   y+=13
  })
  notes='Continuous variables show median (Q1, Q3). In the figure, thin lines span the minimum to maximum, thick lines span the quartiles and a vertical mark shows the median. Categorical variables show counts and percentages among non-missing observations within each group. Missing counts are shown when present.'+(tests?' p-values are unadjusted two-sided tests of any difference between groups among observed values: Wilcoxon rank-sum (two groups) or Kruskal–Wallis for continuous variables; chi-squared (continuity-corrected for 2 × 2 tables) for categorical variables, or Fisher’s exact test where any expected count is below 5. No adjustment for multiple comparisons. Baseline significance tests are not recommended for randomised trials (CONSORT).':' No baseline significance tests.')
  y+=label(18,y,'Continuous: minimum–maximum, interquartile range and median. Categorical: percentage among observed values.',110,15)
  height=y+25
 }else throw Error('Unexpected summary.')
 if(pos!==v.length)throw Error('Unexpected result length.')
 const svg='<svg xmlns="http://www.w3.org/2000/svg" role="img" width="1060" height="'+height+'" viewBox="0 0 1060 '+height+'" font-family="Arial, Helvetica, sans-serif" fill="#142c38"><rect width="100%" height="100%" fill="white"/>'+marks+'</svg>'
 return {grid,svg,notes,t1}
}

// Optional ggplot2 output. Append immediately after extraR(kind) in the same scope.
// Only labels are interpolated and they are encoded as R strings.
function extraGG(kind,meta={}){
 const quote=s=>JSON.stringify(String(s))
 const ordered=c=>c?.levels?.includes(c.ref)?[c.ref,...c.levels.filter(l=>l!==c.ref)]:c?.levels||[]
 const vector=arr=>arr.length?'c('+arr.map(quote).join(',')+')':'character()'
 const named=kind==='km'?meta.xs?.[0]:meta.y
 const label=quote(meta.y?.label||'Follow-up time')
 const groupLabels=vector(ordered(named))
 const theme=' + ggplot2::theme_classic(base_size=12) + ggplot2::theme(legend.position="bottom",plot.title=ggplot2::element_text(face="bold"))'
 if(kind==='km')return `
kg <- ${groupLabels}
if(length(km_parts)==1)kg <- "Overall"
if(length(kg)!=length(km_parts))kg <- paste("Group",seq_along(km_parts))
gp <- do.call(rbind,lapply(seq_along(km_parts),function(i){
 p <- km_parts[[i]]
 a <- matrix(p[-seq_len(9)],ncol=5,byrow=TRUE)
 data.frame(time=c(0,a[,1]),survival=c(1,a[,2]),censor=c(0,a[,5]),group=factor(kg[i],levels=kg))
}))
ggplot2::ggplot(gp,ggplot2::aes(x=time,y=survival,colour=group,linetype=group)) +
 ggplot2::geom_step(linewidth=.85,direction="hv") +
 ggplot2::geom_point(data=gp[gp$censor>0,,drop=FALSE],shape=124,size=3,show.legend=FALSE) +
 ggplot2::scale_y_continuous(limits=c(0,1),breaks=seq(0,1,.25),labels=paste0(seq(0,100,25),"%")) +
 ggplot2::labs(x=${label},y="Survival probability",title="Kaplan–Meier survival",colour=NULL,linetype=NULL,caption="Vertical ticks indicate censoring.")${theme}`
 if(kind==='cox'){
  const terms=(meta.xs||[]).flatMap(c=>c.type==='categorical'?ordered(c).slice(1).map(l=>c.label+': '+l+' vs '+c.ref):[c.label])
  return `
cl <- ${vector(terms)}
if(length(cl)!=nrow(co))cl <- rownames(co)
gp <- data.frame(term=factor(cl,levels=rev(cl)),hr=effects[,1],low=effects[,2],high=effects[,3])
ggplot2::ggplot(gp,ggplot2::aes(x=hr,y=term)) +
 ggplot2::geom_vline(xintercept=1,linetype=2,colour="grey50") +
 ggplot2::geom_segment(ggplot2::aes(x=low,xend=high,yend=term),linewidth=.7) +
 ggplot2::geom_point(size=3,shape=15,colour="#00635c") + ggplot2::scale_x_log10() +
 ggplot2::labs(x="Hazard ratio (95% CI, log scale)",y=NULL,title="Cox proportional hazards model")${theme}`
 }
 const colLabels=vector((meta.xs||[]).map(c=>c.label))
 const cats='list('+(meta.xs||[]).map(c=>c.type==='categorical'?vector(ordered(c)):'NULL').join(',')+')'
 return `
tg <- ${groupLabels}
tl <- ${colLabels}
tc <- ${cats}
if(length(tbl_parts)==1) tg <- "Overall"
if(length(tg)!=length(tbl_parts))tg <- paste("Group",seq_along(tbl_parts))
if(length(tl)!=ncol(z)-1)tl <- names(z)[-1]
gp <- do.call(rbind,lapply(seq_along(tbl_parts),function(i){
 v <- tbl_parts[[i]]
 pos <- 2
 out <- list()
 for(j in seq_along(tl)){
  k <- v[pos]
  n <- v[1]-v[pos+1]
  pos <- pos+2
  if(k==0){
   a <- v[pos+(0:4)]
   pos <- pos+5
   if(n>0) out[[j]] <- data.frame(panel=tl[j],group=tg[i],point=a[3],lo=a[2],hi=a[4])
  }else{
   labels <- if(length(tc)>=j && length(tc[[j]])==k) tc[[j]] else as.character(seq_len(k))
   a <- v[pos+seq_len(k)-1]
   pos <- pos+k
   if(n>0) out[[j]] <- data.frame(panel=paste0(tl[j]," · ",labels," (%)"),group=tg[i],point=100*a/n,lo=100*a/n,hi=100*a/n)
  }
 }
 do.call(rbind,out)
}))
gp$group <- factor(gp$group,levels=rev(tg))
gp$panel <- factor(gp$panel,levels=unique(gp$panel))
ggplot2::ggplot(gp,ggplot2::aes(x=point,y=group)) +
 ggplot2::geom_segment(ggplot2::aes(x=lo,xend=hi,yend=group),linewidth=.75) +
 ggplot2::geom_point(size=2.7,colour="#00635c") +
 ggplot2::facet_wrap(~panel,scales="free_x",ncol=2) +
 ggplot2::labs(title="Participant characteristics",x="Median (interquartile range) or percentage among observed values",y=NULL)${theme}`
}
