'use strict'
const assertFit=(ok,message)=>{if(!ok)throw Error(message)}
const absent=v=>v===''||v==='NA'
const numeric=v=>/^[+-]?(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?$/.test(v)&&Number.isFinite(+v)
const trialLabels={visits:'Clinic visits',readmitted:'Readmission',bp_controlled:'Blood pressure controlled',cv_event:'Cardiovascular event',age:'Age (years)',arm:'Trial arm',sex:'Sex',sbp_baseline:'Baseline SBP (mmHg)',sbp_followup:'Follow-up SBP (mmHg)',site:'Study site',bmi:'BMI (kg/m²)',admissions:'Admissions',followup_months:'Follow-up (months)'}
function parseData(text,sample=false,delimiter=','){
 assertFit(!/[\u0000-\u0008\u000b\u000c\u000e-\u001f\ufffd]/.test(text),'Choose UTF-8 text without control characters.')
 const parsed=Papa.parse(text,{delimiter,delimitersToGuess:[',','\t',';','|'],skipEmptyLines:true})
 assertFit(!parsed.errors.length,'Check the delimiter and quotes in the file.')
 const dataset=fromRows(parsed.data,sample)
 dataset.delimiter=parsed.meta.delimiter
 return dataset
}
function fromRows(matrix,sample=false){
 const rows=matrix.map(r=>r.map(v=>v.trim())),names=rows.shift()||[]
 assertFit(rows.length*names.length<=3000000,'Use at most three million cells.')
 assertFit(![names,...rows].some(r=>r.some(x=>/[\u0000-\u0008\u000b\u000c\u000e-\u001f\ufffd]/.test(x))),'Invalid characters in the dataset.')
 assertFit(names.length>=2&&names.length<=250&&names.every(Boolean)&&new Set(names).size===names.length,'Use 2–250 columns with unique names in the first row.')
 assertFit(rows.length>=3&&rows.length<=50000&&rows.every(r=>r.length===names.length),'Use a table with 3–50,000 rows of equal width.')
 const cols=names.map((name,i)=>{
  const v=rows.map(r=>r[i]).filter(x=>!absent(x)),levels=[...new Set(v)].sort(),num=v.every(numeric)
  const id=/^(id|patient_id|subject_id|record_id|participant_id)$/i.test(name)
  return {count:num&&v.every(x=>Number.isSafeInteger(+x)&&+x>=0),name,i,label:sample&&Object.hasOwn(trialLabels,name)?trialLabels[name]:name,num,levels,id,
   type:num&&levels.length>2?'continuous':'categorical',ref:levels[0],missing:rows.length-v.length,
   usable:!id&&levels.length>1&&(num||levels.length<=30)}
 })
 assertFit(cols.filter(c=>c.usable).length>=2,'Choose a dataset with an outcome and at least one predictor. Check column types and missing values.')
 return {rows,cols,sample}
}
const families={
 linear:{title:'Linear regression',measure:'Coefficient',routine:'lm',stat:'t',example:'sbp_followup'},
 logistic:{title:'Logistic regression',measure:'Odds ratio',routine:'glm',stat:'z',example:'bp_controlled'},
 poisson:{title:'Poisson regression',measure:'Count ratio',routine:'glm',stat:'z',example:'admissions'}
}
Object.assign(families,{
 table1:{title:'Participant characteristics',routine:'stats::quantile',example:'arm'},
 risk:{title:'Modified Poisson regression',measure:'Risk ratio',routine:'stats::glm',example:'bp_controlled'},
 km:{title:'Kaplan–Meier survival',routine:'survival::survfit',example:'followup_months'},
 cox:{title:'Cox regression',measure:'Hazard ratio',routine:'survival::coxph',example:'followup_months'},
 mixed:{title:'Random-intercept linear model',measure:'Coefficient',routine:'nlme::lme',example:'sbp_followup'},
 negbin:{title:'Negative binomial regression',measure:'Count ratio',routine:'MASS::glm.nb',stat:'z',example:'visits'},
 glmm:{title:'Random-intercept logistic model',measure:'Odds ratio',routine:'lme4::glmer',stat:'z',example:'readmitted'},
 impute:{title:'Linear regression with multiple imputation',measure:'Coefficient',routine:'stats::lm',example:'sbp_baseline'}
})
function eligible(c,f){
 return c.usable&&(f==='table1'?c.levels.length<=6:['logistic','risk','glmm'].includes(f)?c.levels.length===2:['poisson','negbin'].includes(f)?c.count&&c.levels.length>2:c.num&&c.levels.length>2)
}
const orderedLevels=c=>[c.ref,...c.levels.filter(l=>l!==c.ref)]
function prepare(dataset,y,xs,family,event,options={}){
 const tab=family==='table1',km=family==='km',mi=family==='impute',binary=['risk','logistic','glmm'].includes(family),surv=km||family==='cox'
 const {status,cluster,interaction,crude}=options
 if(family==='risk'&&(!options.se||options.se==='standard'))options.se='robust'
 assertFit((tab&&!y||y&&eligible(y,family))&&(km||xs.length),'Choose an outcome and the variables to include.')
 assertFit(!surv||status?.levels.length===2,'Choose a binary event indicator.')
 assertFit(!(binary||surv)||(surv?status:y).levels.includes(event),'Select the event to model.')
 assertFit(!(['mixed','glmm'].includes(family)||options.se==='cluster')||cluster,'Choose a cluster identifier.')
 assertFit(!interaction||xs.length>=2,'Select at least two predictors for an interaction.')
 assertFit(!km||!xs.length||xs.length===1&&xs[0].levels.length<=6,'Select up to one grouping variable with at most six levels.')
 const {exposure,rule,groupBy}=options
 const fields=[y,...xs,status,cluster,exposure].filter(Boolean)
 assertFit(new Set(fields).size===fields.length,'Choose distinct columns for each role.')
 if(dataset.sample&&!tab)assertFit(!fields.some(c=>c.name==='bp_controlled')||!fields.some(c=>c.name==='sbp_followup'),'Blood pressure control is defined from follow-up SBP. Do not include both.')
 const rowIDs=[],pop=new Map(),allowed=rule&&new Set(rule.levels)
 const cases=dataset.rows.filter((r,i)=>{
  const label=groupBy?(absent(r[groupBy.i])?'(Missing)':r[groupBy.i]):'Overall'
  if(!pop.has(label))pop.set(label,[0,0,0])
  const p=pop.get(label);p[0]++
  if(rule&&!allowed.has(r[rule.field.i]))return false
  p[1]++
  if(options.common&&!options.common.has(i))return false
  if(!mi&&!fields.every(c=>tab&&c!==y||!absent(r[c.i])))return false
  rowIDs.push(i);p[2]++;return true
 })
 const popGrid=[[groupBy?.label||'Sample','Input','Eligible','Analysed'],...Array.from(pop,([g,a])=>[g,...a.map(String)])]
 const eligibleN=[...pop.values()].reduce((s,a)=>s+a[1],0)
 if(exposure)assertFit(exposure.num&&cases.every(r=>+r[exposure.i]>0),'Choose positive exposure values. Zero and negative times are invalid.')
 const n=cases.length,excluded=dataset.rows.length-n,terms=[{}],warnings=[],groups=[]
 assertFit(n>=3,'Too few observations.')
 if(!tab&&!mi)assertFit(new Set(cases.map(r=>binary?r[y.i]:+r[y.i])).size>=2,'Too little variation in the outcome.')
 const cols=[['y',y,tab&&y?orderedLevels(y):null,binary]]
 const blocks=xs.map((c,i)=>{
  const levels=km||c.type==='categorical'?orderedLevels(c):null
  cols.push(['x'+(i+1),c,levels])
  if(!levels){assertFit(c.num,'Use numeric continuous predictors.');return [{c}]}
  assertFit(levels.length<=30,'Use up to 30 categories.')
  const counts=levels.map(l=>cases.reduce((s,r)=>s+(r[c.i]===l),0))
  if(!tab){
   assertFit(!counts.includes(0),'An entire level of '+c.name+' is missing after exclusions.')
   if(Math.min(...counts)<5)warnings.push(c.name+' has a group with fewer than five rows.')
   groups.push(c.name+' — '+levels.map((l,j)=>l+' ('+counts[j]+')').join(', '))
  }
  return levels.slice(1).map(level=>({c,level}))
 })
 terms.push(...blocks.flat())
 if(interaction)for(const b of blocks[1])for(const a of blocks[0])terms.push({pair:[a,b]})
 if(exposure)cols.push(['exposure',exposure])
 if(status)cols.push(['status',status,null,true])
 if(cluster)cols.push(['cluster',cluster,[...new Set(cases.map(r=>r[cluster.i]))]])
 if(!tab&&!km){
  assertFit(terms.length<n&&terms.length<=60&&n*terms.length**2<=120000000,'Reduce the number of coefficients or increase the sample size.')
  if(n-terms.length<10)warnings.push('Few residual degrees of freedom. Estimates may be unstable.')
 }else assertFit(terms.length<=150,'Choose fewer variables to keep the figure readable.')
 const values=new Float64Array(n*cols.length)
 cols.forEach(([,c,levels,ev],j)=>{
  const code=levels&&new Map(levels.map((v,k)=>[v,k+1]))
  cases.forEach((r,i)=>{const v=c?r[c.i]:'1';values[j*n+i]=absent(v)?NaN:code?code.get(v):ev?Number(v===event):Number(v)})
 })
 return {n,excluded,rowIDs,popGrid,eligibleN,xs,y,terms,warnings,groups:groups.join('. '),sample:dataset.sample,importCode:dataset.importCode,ext:dataset.ext,choice:dataset.choice,delimiter:dataset.delimiter,family,spec:exposure?{...families[family],measure:'Rate ratio'}:families[family],event,ratio:['risk','poisson','logistic','cox','negbin','glmm'].includes(family),values,cols,fields,options,special:tab||km,retain:tab||mi}
}
function fitCode(m,density=false){
 const f=m.family
 return 'qs_value <- {\n'+(f==='glmm'?binaryMixedR(m.options):m.special||f==='cox'?extraR(f,m.options):f==='impute'?imputeR(m.options,density):advancedR(f,m.options))+'\n}\nqs_value'
}
function nativeCode(m,after=''){
 return ['local({','z <- as.data.frame(matrix(readBin("qs.bin","double",n='+m.values.length+',size=8,endian="little"),nrow='+m.n+'))',
 'z[is.na(z)] <- NA_real_',
 'names(z) <- c('+m.cols.map(([n])=>JSON.stringify(n)).join(',')+')',
 ...m.cols.map(([n,,l])=>l?'z$'+n+' <- factor(z$'+n+', levels=seq_len('+l.length+'))':''),fitCode(m,after.includes("# QS_MI_DENSITY")),after,'})'].join('\n')
}
async function withBinary(r,m,fn){
 await r.FS.writeFile('/home/web_user/qs.bin',new Uint8Array(m.values.buffer))
 try{return await fn()}finally{await r.FS.unlink('/home/web_user/qs.bin').catch(()=>{})}
}
async function evaluateModel(r,m){
 const a=await withBinary(r,m,async()=>{
  const out=await r.evalR(nativeCode(m))
  try{return Array.from(await out.toArray())}finally{await r.destroy(out)}
 })
 const {family:f,n,terms,options:o,warnings}=m,k=terms.length
 let pos=0
 function take(len){const v=a.slice(pos,pos+len);pos+=len;return v}
 function row(len=6){const [estimate,se,t,p,lo,hi,df,fmi]=take(len);return {estimate,se,t,p,lo,hi,...len===8?{df,fmi}:{}}}
 if(m.special)return {...m,raw:a,...extraOutput(f,a,m)}
 if(f==='impute'){
  assertFit(a.length===8*k&&a.every(Number.isFinite),'Invalid imputation results.')
  warnings.push('Experimental. Check plausibility, Monte Carlo error and convergence separately. No automatic convergence diagnosis.')
  return {...m,raw:a,rows:terms.map(()=>row(8))}
 }
 if(f==='glmm'){
  const [N,G,tau,logLik]=take(4)
  assertFit(n===N&&a.length===4+6*k&&a.every(Number.isFinite),'Unexpected mixed logistic result.')
  const rows=terms.map(()=>row())
  for(const r of rows.slice(1))Object.assign(r,{effect:Math.exp(r.estimate),lower:Math.exp(r.lo),upper:Math.exp(r.hi)})
  if(G<30)warnings.push('Only '+G+' clusters. Interpret uncertainty and random-effect variance cautiously.')
  return {...m,raw:a,rows,G,tau,logLik,total:m.values.subarray(0,n).reduce((a,b)=>a+b,0)}
 }
 if(f==='cox'){
  const [N,total,K,aic,concordance,ph]=take(6)
  assertFit(n===N&&K===k-1&&a.length===6+K*10,'Unexpected Cox result.')
  const rows=[{},...terms.slice(1).map(()=>{const b=row(),[effect,lower,upper,ph]=take(4);return {...b,effect,lower,upper,ph}})]
  if(total<10*K)warnings.push('Few events relative to the number of coefficients. Check model stability.')
  return {...m,raw:a,total,aic,concordance,ph,rows}
 }
 const [N,df,one,two,three]=take(5),rows=terms.map(()=>row())
 if(m.ratio)for(const b of rows.slice(1)){const [effect,lower,upper]=take(3);Object.assign(b,{effect,lower,upper})}
 const end=pos,fitted=take(n),residuals=take(n),leverage=take(n),standard=take(n),cooks=take(n)
 const [G,icc,tau,np,nc,testDF]=take(6)
 const label=(j,v)=>m.cols[j][2]?.[v-1]??String(+v.toPrecision(7))
 const pred=Array.from({length:np},()=>{const [x,g,mean,se,lo,hi]=take(6);return {x:label(1,x),g:label(2,g),mean,se,lo,hi}})
 for(let i=1;i<=nc;i++)rows[i].crude=row()
 let vifGrid
 if(o.vif){
  const labels=m.xs.map(c=>c.label)
  if(o.interaction)labels.push(labels[0]+' × '+labels[1])
  vifGrid=[['Term','VIF / GVIF','df','GVIF^(1/2df)'],...labels.map(l=>{const [v,d,adj]=take(3);return [l,fmt(v,3),String(d),fmt(adj,3)]})]
 }
 assertFit(N===n&&df===n-k&&a.length===pos,'Unexpected result from R.')
 if(f==='poisson'&&one>1.5)warnings.push('Pearson χ²/df exceeds 1.5. Check overdispersion.')
 if(['risk','logistic'].includes(f)&&Math.min(two,n-two)<10*(k-1))warnings.push('Few events or non-events relative to model size. Check sparse cells and separation.')
 if(f==='risk'&&(fitted.some(v=>v>1)||pred.some(v=>v.hi>1)))warnings.push('Some fitted values or interval limits exceed one. Do not interpret these as valid probabilities.')
 if(G&&G<30)warnings.push('Only '+G+' clusters. Inference may be unreliable.'+(o.se==='cluster'?' Cluster covariance rank is at most '+(G-1)+'.':''))
 return {...m,rows,df,vifGrid,diagStart:end,raw:a.slice(0,end).concat(a.slice(end+5*n)),fitted,residuals,leverage,standard,cooks,G,icc,tau,pred,testDF,diagnostics:f!=='mixed',...(m.ratio?{pearson:one,total:two,aic:three}:{r2:one,adjR2:two,sigma:three})}
}
const fmt=(x,d=2)=>x===0?(0).toFixed(d):Math.abs(x)<.5*10**(-d)||Math.abs(x)>=1e5?x.toExponential(2):x.toFixed(d)
function effectText(r){
 const a=r.effect??r.estimate,b=r.lower??r.lo,c=r.upper??r.hi
 let digits=2
 while(digits<6&&(b.toFixed(digits)===c.toFixed(digits)||(r.effect!==undefined&&[a,b,c].some(v=>v!==1&&v.toFixed(digits)===(1).toFixed(digits)))))digits++
 return [a,b,c].map(v=>fmt(v,digits))
}
const pFmt=p=>p<.001?'<0.001':p.toFixed(3)
const termName=t=>t.pair?t.pair.map(termName).join(' × '):!t.c?'Intercept':t.c.label+(t.level===undefined?'':': '+t.level+' vs '+t.c.ref)
const target=m=>(m.y?.label||'Overall')+(m.event?' ('+(m.options.status?.label||'event')+' = '+m.event+')':'')
const title=m=>(m.sample?'Synthetic trial · ':'')+m.spec.title+(m.family==='table1'?m.y?' by '+m.y.label:'': ' for '+target(m))
const routine=m=>(m.spec.routine.includes('::')?'':'stats::')+m.spec.routine
function note(m){
 const o=m.options,f=m.family
 const what=m.special?m.notes:f==='impute'?'Pooled across '+o.m+' imputations using Rubin’s rules and Barnard–Rubin degrees of freedom. FMI = fraction of missing information.':
 f==='glmm'?m.total+' events. Random intercept by '+o.cluster.label+' ('+m.G+' groups). SD = '+fmt(m.tau,3)+'. Conditional odds ratios. Laplace approximation and Wald z tests.':
 f==='mixed'?'REML random intercept by '+o.cluster.label+' ('+m.G+' groups). ICC = '+fmt(m.icc,3)+'. Term-specific t tests.':
 f==='cox'?m.total+' events. Efron ties. Proportional hazards (PH) test, global p '+(m.ph<.001?'<0.001':'= '+pFmt(m.ph))+'. Wald z tests.':
 (f==='linear'?'Adjusted R² = '+fmt(m.adjR2,3)+'. ':['poisson','negbin'].includes(f)?m.total+' counts. Pearson χ²/df = '+fmt(m.pearson)+'. '+(f==='negbin'?'Dispersion θ = '+fmt(m.tau,3)+'. ':'')+(o.exposure?'Log exposure offset for '+o.exposure.label+(o.unit?' ('+o.unit+')':'')+'. ':'Equal exposure assumed. '):m.total+' events. ')+
 (o.se==='cluster'?'CR1 clustered by '+o.cluster.label+' ('+m.G+' groups). ':o.se==='robust'?'HC1 robust SE. ':'Model-based SE. ')+(m.testDF?'t tests with '+m.testDF+' df.':'Wald z tests.')
 return (o.rule?'Eligible '+m.eligibleN+' ('+o.rule.field.label+' in '+o.rule.levels.join(', ')+'). ':'')+'N = '+m.n+' of '+(m.n+m.excluded)+' ('+m.excluded+' excluded). '+what+(m.special?'':' Two-sided tests and 95% CIs. Continuous effects per unit.'+(m.ratio?' SE on log scale.':'')+(o.crude?' Each crude model uses the same observations.':'')+(o.interaction?' Main effects are conditional at zero or the reference category of the interacting variable.':''))+' '+m.version+' · '+routine(m)+'().'
}
function methods(m){
 return (m.ext?'Input format '+m.ext.toUpperCase()+(m.choice?' · '+m.choice:'')+'. ':'')+title(m)+'. '+(m.retain?m.special?'Summaries use available values within each group.':'Seed '+m.options.seed+'. Gaussian imputation conditional on the observed outcome and covariates, assuming missingness at random. Only continuous predictors may be incomplete.':'Complete cases only. ')+
 (m.options.status?'One row per participant. Other status level treated as right censored. Assume independent censoring. ':'')+
 (m.options.interaction?'Standardised predictions average over the observed covariates at selected levels or quartiles. Delta method intervals. Check support before interpreting. ':'')+
 m.cols.map(([n,c,l])=>n+' = '+(c?.name||'Overall')+(l&&n!=='cluster'?' (levels in order: '+l.join(', ')+')':'')).join('. ')
}
function tableRows(m){
 if(m.special)return m.grid
 const o=m.options,mi=m.family==='impute',cox=m.family==='cox'
 const header=['Term',...o.crude?['Crude (95% CI)']:[],(o.crude?'Adjusted ':'')+m.spec.measure,'95% CI',m.ratio?'SE (log)':'SE','p-value',...mi?['df','FMI']:cox?['PH p']:[]]
 return [header,...m.rows.slice(+m.ratio).map((r,j)=>{
  const [a,b,c]=effectText(r),q=r.crude
  let crude='—'
  if(q){const [x,y,z]=effectText(m.ratio?{effect:Math.exp(q.estimate),lower:Math.exp(q.lo),upper:Math.exp(q.hi)}:q);crude=x+' ('+y+' to '+z+')'}
  return [termName(m.terms[j+Number(m.ratio)]),...o.crude?[crude]:[],a,b+' to '+c,fmt(r.se),pFmt(r.p),...mi?[fmt(r.df,1),fmt(r.fmi,3)]:cox?[pFmt(r.ph)]:[]]
 })]
}
function rScript(m,density=false,publication=false){
 const q=JSON.stringify
 return ['# QuickStats | Rscript verify.R original-file',
 'args <- commandArgs(trailingOnly=TRUE)',
 datasetReader(m),
 'names(d) <- trimws(names(d))',
 'clean <- function(x) { x <- trimws(x); x[x %in% c("", "NA")] <- NA_character_; x }',
 'stopifnot(all(c('+m.fields.map(c=>q(c.name)).join(',')+') %in% names(d)))',
 m.options.rule?'stopifnot('+q(m.options.rule.field.name)+' %in% names(d))\nd <- d[clean(d[['+q(m.options.rule.field.name)+']]) %in% c('+m.options.rule.levels.map(v=>q(v)).join(',')+'),,drop=FALSE]':'',
 'z <- data.frame(row.names=seq_len(nrow(d)))',
 ...m.cols.map(([n,c,l,ev])=>{
 const v=c?'clean(d[['+q(c.name)+']])':'rep(1,nrow(d))'
 if(n==='cluster')return 'z$cluster <- '+v
 return 'z$'+n+' <- '+(l?'factor(match('+v+',c('+l.map(v=>q(v)).join(',')+')),levels=seq_len('+l.length+'))':ev?'as.numeric('+v+'=='+q(m.event)+')':'as.numeric('+v+')')
 }),
 m.retain?m.special?'z <- z[!is.na(z$y),,drop=FALSE]':'':'z <- z[complete.cases(z),,drop=FALSE]',
 m.options.cluster?'z$cluster <- factor(match(z$cluster,unique(z$cluster)))':'',
 m.family==='glmm'?mixedEnvironmentR():'',
 fitCode(m,density),'expected <- c('+m.raw.join(',')+')',
 m.pred?'actual <- qs_value[-('+ m.diagStart+' + seq_len(5*nrow(z)))]':'actual <- qs_value',
 m.family==='glmm'?mixedCheckR(m,publication):'stopifnot(length(actual)==length(expected),nrow(z)=='+m.n+',all(abs(expected-actual)<=1e-8*(1+abs(actual))))',
 m.special||m.family==='glmm'?'print(qs_value)':m.family==='impute'?'print(matrix(qs_value,ncol=8,byrow=TRUE))':m.family==='cox'?'print(sm); print(ph)':'print(qs_a$rows);print(qs_crude);print(qs_pred); print(qs_vif)',
 m.family==='glmm'?'':'message("Verified primary results within tolerance.")'].join('\n')
}
