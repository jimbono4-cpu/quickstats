'use strict'
const plotMenu={
 glmm:['binaryRandom'], negbin:['rootogram','response','residual'],
 linear:['response','scatter','residual','qq'],
 logistic:['roc','response','calibration','residual'],
 risk:['response','calibration','residual'],
 poisson:['rootogram','response','residual'],
 mixed:['random','response','scatter','residual','qq'],
 table1:['distribution','summary'], km:['survival','cumulative'],
 cox:['ph','kmgroup'], impute:['density']
}
const plotNames={binaryRandom:'Random intercepts',response:'Standardised predictions',scatter:'Exposure and outcome',residual:'Residuals vs fitted',qq:'Normal Q–Q',roc:'ROC curve and AUC',calibration:'Apparent calibration',rootogram:'Hanging rootogram',random:'Random intercepts',distribution:'Boxplots and proportions',summary:'Medians and proportions',survival:'Survival and numbers at risk',cumulative:'Cumulative event probability',ph:'Proportional hazards check',kmgroup:'Unadjusted survival',density:'Observed vs imputed densities',pred:'Interaction predictions',forest:'Forest plot'}
const plotNotes={binaryRandom:'Conditional random intercepts on the log-odds scale. Inspect cluster counts and avoid ranking clusters.',
 response:'Average fitted outcomes at each predictor value, holding the distribution of other covariates fixed. Pointwise 95% intervals. Check support before interpreting.',
 scatter:'Unadjusted observations. The fitted line for numeric predictors ignores other covariates.',
 residual:'Look for systematic trends and changing spread. Binary responses naturally produce bands.',
 qq:'Compare residual quantiles with the normal reference line. Focus on systematic departures.',
 roc:'Discrimination on the analysis sample. The AUC may be optimistic and does not assess calibration.',
 calibration:'Observed versus fitted values on the analysis sample. Groups can conceal local departures.',
 rootogram:'Bars below zero indicate more observations than expected at that count. The last category includes the tail.',
 random:'Conditional cluster deviations with shrinkage. Intervals treat the fitted model parameters as fixed.',
 distribution:'Compare spread and category proportions. Boxplot whiskers extend to values within 1.5 IQR of the quartiles.',
 summary:'Medians and interquartile ranges for numeric variables. Percentages use observed denominators.',
 survival:'Kaplan–Meier estimates with pointwise confidence bands and censoring marks.',
 cumulative:'One minus survival for a single endpoint. Unsuitable for competing risks.',
 ph:'A systematic trend in scaled Schoenfeld residuals can indicate non-proportional hazards.',
 kmgroup:'Unadjusted Kaplan–Meier estimates for the Cox analysis sample. These curves do not adjust for covariates.',
 density:'Compare distributions, allowing for differences caused by missingness. This cannot establish convergence or validate the missingness assumptions.',
 pred:'Standardised predictions at combinations of the first two predictors, with pointwise 95% intervals.',
 forest:'Squares and intervals show estimates and 95% confidence limits.'
}
function choicesForPlot(m){
 const kinds=plotMenu[m.family].slice()
 if(m.pred?.length)kinds.unshift('pred')
 return [...kinds,'forest']
}
function classicPlot(m,kind,j){
 if(kind==='roc')return `
p <- fitted(fit)
k <- order(p,decreasing=TRUE)
# End each block of tied predictions together. Trapezoids give ties half weight.
pos <- z$y[k]
last <- !duplicated(p[k],fromLast=TRUE)
sens <- c(0,cumsum(pos)[last]/sum(pos))
fpr <- c(0,cumsum(1-pos)[last]/sum(1-pos))
area <- sum(diff(fpr)*(head(sens,-1)+tail(sens,-1))/2)
n1 <- sum(pos)
rank_auc <- (sum(rank(p)[z$y==1])-n1*(n1+1)/2)/(n1*(length(p)-n1))
stopifnot(abs(area-rank_auc)<1e-9)
print(ggplot(data.frame(fpr,sens),aes(fpr,sens))+
 geom_abline(slope=1,intercept=0,linetype=2,colour="#737e89")+
 geom_path(colour="#006962",linewidth=1.05)+coord_equal()+
 labs(title=${rQuote((m.sample?'Synthetic trial · ':'')+'Receiver operating characteristic')},
 subtitle=paste0("Apparent AUC = ",sprintf("%.3f",area),"   |   N = ",length(p)),
 x="1 − specificity",y="Sensitivity",caption=${rQuote(target(m)+' · In-sample performance')})+
 ${paperTheme})`
 if(kind==='kmgroup'){
  const group=j<0?null:m.xs[j]
  return `local({
 z <- data.frame(y=z$y,status=z$status${group?',x1=z$x'+(j+1):''})
 ${extraR('km')}
 ${companionSurv({...m,xs:group?[group]:[]},'survival')}
})`
 }
 const levels=m.cols[j+1][2]
 return `
d <- data.frame(x=z$x${j+1},y=z$y)
print(ggplot(d,aes(x,y))+
 ${levels?`geom_boxplot(fill="#c9e9e5",colour="#006962")+
 scale_x_discrete(labels=${rStrings(levels)})+coord_flip()`:
 `geom_point(colour="#006962",alpha=.45,size=1.6)+geom_smooth(method="lm",formula=y~x,colour="#183f5b",fill="#aac6d3")`}+
 labs(title=${rQuote((m.sample?'Synthetic trial · ':'')+'Unadjusted association')},
 x=${rQuote(m.xs[j].label)},y=${rQuote(m.y.label)},subtitle=paste("N =",nrow(d)))+
 ${paperTheme})`
}
function plotKey(m,kind){
 const j=m.focus??0
 return ['response','scatter','kmgroup'].includes(kind)?kind+'-'+(j+1):kind==='forest'&&m.family==='km'?kind+'-'+(m.horizon??'auto'):kind
}
function ggCode(m,kind='forest',format='svg',refit=false){
 if(typeof kind==='boolean')kind=kind?'pred':'forest'
 const j=m.focus??0,panels=m.terms.length-1+m.xs.filter(c=>c.type==='categorical').length
 let height=5.8,body
 if(kind==='forest'&&!m.special||kind==='pred'){
  height=kind==='pred'?Math.max(5,2.3+.45*m.pred.length):Math.max(4.5,2.1+m.rows.slice(1).reduce((s,r)=>s+(r.crude?.estimate!=null?.84:.56),0))
  body=ggModels(m,kind==='pred',refit)
 }else if(kind==='forest'){
  height=m.family==='km'?4.6:2+Math.ceil(panels/2)*Math.max(2,.5*m.raw[1]+.8)
  body=descriptiveForest(m)
 }else if(kind==='binaryRandom'){body=companionBinary(m)
 }else if(kind==='density'){
  height=2.8+2.75*Math.ceil(m.xs.filter(x=>x.missing).length/2)
  body=companionMI(m,kind)
 }else if(kind==='response'||kind==='scatter'){
  height=Math.max(5.8,2.5+(m.cols[j+1][2]?.length??0)*.42)
  body=kind==='response'?responsePlot(m,j):classicPlot(m,kind,j)
 }else if(kind==='roc'||kind==='kmgroup'){
  height=6.8;body=classicPlot(m,kind,j)
 }else if(['ph','survival','cumulative','distribution','summary'].includes(kind)){
  height=kind==='ph'?2+2.6*Math.ceil((m.terms.length-1)/2):m.family==='km'?6.8:2+2.35*Math.ceil(panels/2)
  body=kind==='summary'?'print({'+extraGG(m.family,m)+'})':companionSurv(m,kind)
 }else if(['residual','qq','random'].includes(kind))body=companionFit(m,kind)
 else body=checkPlot(m,kind)
 const device=format==='pdf'?'cairo_pdf("figure.pdf"':'svg("figure.svg"'
 return ['library(ggplot2)','local({',device+',width=10,height='+height+',bg="white")','on.exit(dev.off())',body,'})'].join('\n')
}
function plotScript(m,kind){
 return rScript(m,kind==='density')+'\n'+ggCode(m,kind).replace('"figure.svg"','"'+plotKey(m,kind)+'.svg"')
}
function drawGG(m,kind,format='svg',active=()=>true){
 const job=queue.then(async()=>{
  const {r}=await rReady
  if(!active())return
  await packages(r,['shared','graphics'])
  if(!active())return
  const code=ggCode(m,kind,format)
  if((kind===false||kind==='forest'||kind==='pred'||kind===true)&&!m.special)await r.evalRVoid(code)
  else await withBinary(r,m,()=>r.evalRVoid(nativeCode(m,code)))
  const path='/home/web_user/figure.'+format
  const bytes=await r.FS.readFile(path)
  await r.FS.unlink(path)
  return new Blob([bytes],{type:format==='pdf'?'application/pdf':'image/svg+xml'})
 })
 queue=job.catch(()=>{})
 return job
}
