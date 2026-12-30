'use strict'
const $=id=>document.getElementById(id)
const set=(id,text)=>$(id).textContent=text
function el(name,text,cls){const node=document.createElement(name);node.textContent=text??'';if(cls)node.className=cls;return node}
let dataset,selected=new Set(),model,epoch=0,view='table',loadID=0,charts
function stage(a,b){set('stage',a);set('stageText',b)}
$('retry').onclick=()=>location.reload()
function invalidate(){
 $('download').disabled=true;$('closeSetup').disabled=true
 $('run').disabled=false;set('run','Run in R');set('pairCount','')
 stage('Ready to fit','Choose your variables, then select Run in R to update both outputs.')
 epoch++;model=null;charts=null;$('results').hidden=true;$('pending').hidden=false;set('problem','');set('feedback','')
 for(const id of ['labels','forest','diagnostic','estimates'])$(id).replaceChildren()
}
function problem(e){set('problem',e.message||String(e));setupOpen(true)}
function load(text,sample,name){
 let next=typeof text==='string'?parseData(text,sample):text
 invalidate();dataset=next;selected.clear();$('search').value=''
 const {rows,cols}=dataset
 set('name',sample?'Synthetic trial':name);set('size',rows.length+' rows')
 $('trialLink').hidden=!sample;configureDataset()
 const preview=el('table')
 for(const r of [cols.map(c=>c.name),...rows.slice(0,5)]){
  const tr=preview.insertRow();for(const v of r)tr.insertCell().textContent=v
 }
 $('preview').replaceChildren(preview);dictionary(dataset)
 if(sample){
  const col=n=>cols.find(c=>c.name===n)
  selected=new Set(['arm','sbp_baseline','age','sex'].map(col))
 }else{
  const first=Object.keys(families).find(f=>cols.some(c=>eligible(c,f)))
  if(first)$('family').value=first
 }
 chooseFamily()
 if(!sample)$('outcome').focus()
}

const field=id=>dataset.cols[$(id).value]
function populate(id,filter,placeholder,example){
 const node=$(id)
 node.replaceChildren(new Option(placeholder,''))
 for(const c of dataset.cols)if(filter(c)){node.add(new Option(c.label,c.i));if(dataset.sample&&c.name===example)node.value=c.i}
}
function eventOptions(){
 const f=$('family').value,surv=['km','cox'].includes(f)
 const y=field(surv?'status':'outcome'),binary=surv||['logistic','risk','glmm'].includes(f)
 $('eventBox').hidden=!binary||!y
 const codeHint=[field('outcome'),surv?field('status'):null].filter(c=>c?.codes).map(c=>c.name+' · '+c.codes).join(' / ')
 set('codeHint',codeHint+(codeHint&&!binary&&!surv&&f!=='table1'?' Check these numeric codes are suitable for a quantitative outcome.':''))
 $('event').replaceChildren(new Option('Choose the event',''))
 if(binary&&y){
  for(const v of y.levels)$('event').add(new Option(v,v))
  if(dataset.sample)$('event').value=y.levels.includes('Yes')?'Yes':y.levels[1]
 }
}
function roles(){
 $('clusterBox').hidden=!['mixed','glmm'].includes($('family').value)&&$('se').value!=='cluster'
 return [field('outcome'),!$('statusBox').hidden&&field('status'),!$('clusterBox').hidden&&field('cluster'),!$('offsetBox').hidden&&field('exposure')].filter(Boolean)
}
function chooseFamily(auto=true){
 invalidate()
 const f=$('family').value,tab=f==='table1',km=f==='km',surv=km||f==='cox',mi=f==='impute'
 $('statusBox').hidden=!surv;$('miBox').hidden=!mi
 $('offsetBox').hidden=!['poisson','negbin'].includes(f);$('exposure').value='';$('unit').value='';$('unitBox').hidden=true
 $('vifBox').hidden=mi||surv||tab||f==='glmm';$('vif').checked=false
 for(const id of ['t1pBox','t1allBox'])if($(id))$(id).hidden=!tab
 if(!tab)for(const id of ['t1p','t1all'])if($(id))$(id).checked=false
 $('advanced').hidden=mi||surv||tab||f==='glmm';$('settings').hidden=$('advanced').hidden||f==='mixed'
 $('se').options[0].disabled=f==='risk';$('se').value=f==='risk'?'robust':'standard'
 $('interaction').checked=$('crude').checked=false
 set('yLabel',tab?'Stratify by (optional)':surv?'Follow-up time':'Outcome')
 set('xLabel',tab?'Characteristics':km?'Group by (optional)':'Predictors')
 populate('outcome',c=>eligible(c,f),tab?'Overall':'Choose a variable',families[f].example)
 populate('status',c=>c.usable&&c.levels.length===2,'Choose a variable','cv_event')
 populate('exposure',c=>c.usable&&c.num,'Equal exposure',f==='negbin'?'followup_months':null)
 $('unitBox').hidden=!field('exposure');if(field('exposure'))$('unit').value='person-months'
 populate('cluster',c=>c.levels.length>1&&c.levels.length<dataset.rows.length,'Choose a variable','site')
 $('search').value=''
 selected.clear()
 if(dataset.sample){
  const names=tab?['age','sex','bmi','sbp_baseline']:km?['arm']:mi?['bmi','arm','age','sex']:surv?['arm','age','sex']:['arm','sbp_baseline','age','sex']
  selected=new Set(names.map(name=>dataset.cols.find(c=>c.name===name)))
 }
 set('familyHint',({linear:'Continuous outcome · mean differences',logistic:'Binary outcome · odds ratios',poisson:'Counts with a log link. Select an exposure to estimate rates.',negbin:'Overdispersed counts. Includes a log offset when exposure is specified.',glmm:'Binary outcome with one normally distributed random intercept per cluster. Conditional odds ratios.',risk:'Binary outcome · risk ratios with sandwich standard errors.',table1:'Up to six groups. Summaries use observed values and report missingness.',km:'One row per person. Other status level is censored. Choose one group variable or clear for overall.',cox:'One row per person. Other status level is censored. Includes proportional hazards tests.',mixed:'Continuous outcome with one random intercept per cluster (REML).',impute:'Experimental · complete outcome and categorical variables required. Incomplete continuous predictors assumed conditionally Gaussian and missing at random.'})[f])
 eventOptions();choices()
 if(dataset.sample&&auto)fit(false)
}
$('family').onchange=chooseFamily
$('event').onchange=invalidate
for(const id of ['cluster','status','se','exposure'])$(id).onchange=()=>{invalidate();if(id==='status')eventOptions();if(id==='exposure'){$('unitBox').hidden=!field('exposure');$('unit').value=''};if(id==='se'&&$('se').value==='cluster')panel('variables');choices()}
for(const id of ['draws','seed','crude','interaction','vif','unit'])$(id).oninput=()=>{invalidate();pair()}
function pair(){
 set('pair',$('interaction').checked?'First two selected · '+[...selected].slice(0,2).map(c=>c.label).join(' × '):'')
}
function choices(){
 const wrap=$('choices'),scroll=wrap.scrollTop;wrap.replaceChildren()
 const excluded=roles(),km=$('family').value==='km';excluded.forEach(c=>selected.delete(c));pair()
 set('number','('+selected.size+')')
 for(const c of dataset.cols){
  if(excluded.includes(c)||km&&c.levels.length>6)continue
  const box=el('div','','option'),label=el('label'),input=el('input')
  input.type='checkbox';input.checked=selected.has(c);input.disabled=!c.usable
  label.append(input,el('span',c.label+(c.description&&c.description!==c.label?' · '+c.description:'')));box.append(label)
  if(input.checked&&c.codes)box.append(el('small',c.codes))
  box.dataset.key=(c.label+' '+c.name+' '+(c.description||'')+' '+(c.codes||'')).toLowerCase()
  input.onchange=()=>{invalidate();if(input.checked){if(km)selected.clear();selected.add(c)}else selected.delete(c);choices();$('c'+c.i).focus({preventScroll:true})}
  input.id='c'+c.i
  if(!c.usable)box.append(el('small',c.id?'Identifier excluded':c.levels.length<=1?'No variation':'Over 30 categories · excluded'))
  if(input.checked&&!km){
   const type=el('select');type.setAttribute('aria-label','Type for '+c.name)
   if(c.num)type.add(new Option('Continuous · per unit','continuous'))
   if(c.levels.length<=30)type.add(new Option('Categorical · '+c.levels.length+' levels','categorical'))
   type.value=c.type;type.onchange=()=>{invalidate();c.type=type.value;choices();dictionary(dataset)}
   const details=el('details'),summary=el('summary')
   summary.textContent=c.type==='categorical'?'Reference · '+c.ref:'Continuous · per unit'
   details.append(summary,type);box.append(details)
   if(c.type==='categorical'){
    const ref=el('select');ref.setAttribute('aria-label','Reference for '+c.name)
    for(const l of c.levels)ref.add(new Option('Reference: '+l,l))
    ref.value=c.ref;ref.onchange=()=>{invalidate();c.ref=ref.value;summary.textContent='Reference · '+c.ref}
    details.append(ref)
   }
   if(c.missing)box.append(el('small',c.missing+' missing'))
  }
  wrap.append(box)
 }
 filter();wrap.scrollTop=scroll
}
function filter(){for(const b of $('choices').children)b.hidden=!b.dataset.key.includes($('search').value.trim().toLowerCase())}
$('search').oninput=filter
$('outcome').onchange=()=>{invalidate();selected.delete(dataset.cols[$('outcome').value]);eventOptions();choices()}
$('clear').onclick=()=>{invalidate();selected.clear();$('search').value='';choices()}
let pendingFile
function finishImport(){
 pendingFile=null
 $('chooseData').hidden=$('trustR').hidden=true
 $('sheet').replaceChildren()
 set('fileStatus','')
}
function startFile(f){
 if(!$('dataDialog').open)$('dataDialog').showModal()
 finishImport()
 const ext=f.name.split('.').pop().toLowerCase(),key=++loadID
 if(f.size>50000000||!supportedFiles.includes(ext)){
  set('fileStatus',f.size>50000000?'Choose a file up to 50 MB.':'Choose delimited text, Excel, SPSS, Stata, SAS or an R dataset.')
  return
 }
 pendingFile={key,ext,f}
 if(rFiles.includes(ext)){
  $('trustR').hidden=false;set('trustName',f.name);$('trustYes').focus()
 }else readSelected()
}
async function readSelected(choice){
 if(!pendingFile)return
 const {f,key,ext}=pendingFile
 $('trustR').hidden=$('chooseData').hidden=true
 set('fileStatus','Reading '+f.name+' on this device…')
 try{
  let data
  if(plainFiles.includes(ext))data=importText(await f.text(),ext)
  else{
   const bytes=new Uint8Array(await f.arrayBuffer())
   if(key!==loadID)return
   if(!choice&&[...excelFiles,'rda','rdata'].includes(ext)){
    const names=await queueImport(bytes,ext,null)
    if(key!==loadID)return
    assertFit(names.length,'No worksheets or data frames found.')
    if(names.length>1){
     $('sheet').replaceChildren(...names.map(s=>new Option(s,s)))
     set('choiceLabel',excelFiles.includes(ext)?'Worksheet':'Data frame')
     $('chooseData').hidden=false;set('fileStatus',f.name+' · '+names.length+' available')
     $('sheet').focus();return
    }
    choice=names[0]
   }
   data=await queueImport(bytes,ext,choice||'')
  }
  if(key!==loadID)return
  load(data,false,f.name);finishImport();notifyUser('Loaded '+f.name+' · '+data.rows.length+' rows')
  set('fileStatus','Loaded '+f.name+(choice?' · '+choice:'')+' · '+data.rows.length+' rows × '+data.cols.length+' columns. Review variable types before fitting.')
 }catch(e){
  if(key!==loadID)return
  const message=String(e.message||e).split('\n').filter(Boolean).pop().slice(-280)
  set('fileStatus',f.name+' could not be opened. '+message+' The previous dataset is still selected.')
  if(choice&&$('sheet').options.length>1)$('chooseData').hidden=false
 }
}
$('file').accept=supportedFiles.map(s=>'.'+s).join(',')
$('file').onchange=e=>{const f=e.target.files[0];e.target.value='';if(f)startFile(f)}
$('trustYes').onclick=()=>readSelected()
$('loadSheet').onclick=()=>readSelected($('sheet').value)
$('cancelSheet').onclick=$('trustNo').onclick=()=>{loadID++;finishImport()}
$('sample').onclick=()=>{loadID++;finishImport();$('family').value='linear';load(trialText,true)}
$('cars').onclick=async()=>{
 const key=++loadID;finishImport();set('fileStatus','Opening the cars example in R…')
 try{
  const {r}=await rReady
  const csv=await r.evalRString('paste(capture.output(write.csv(mtcars,row.names=FALSE)),collapse="\\n")')
  if(key!==loadID)return
  const data=parseData(csv)
  data.importCode='d <- datasets::mtcars'
  load(data,false,'Cars · mtcars')
  $('outcome').value=0;selected=new Set(data.cols.filter(c=>['wt','hp'].includes(c.name)))
  choices();set('fileStatus','Cars · 32 observations from R datasets::mtcars.');fit(false)
 }catch{if(key===loadID)set('fileStatus','Unable to load cars. Please try the trial example.')}
}
function dictionary(data){
 const t=el('table'),h=t.insertRow()
 for(const v of ['Field','Type','Missing','Distinct','Values'])h.append(el('th',v))
 for(const c of data.cols){
  const tr=t.insertRow()
  const values=c.codes||(c.levels.length<=6?c.levels.join(', '):c.num?Math.min(...c.levels.map(Number))+' to '+Math.max(...c.levels.map(Number)):'—')
  for(const v of [c.name+(c.description?' · '+c.description:''),c.id?'ID':c.sourceType==='date'?'Date':c.type,c.missing,c.levels.length,values])tr.insertCell().textContent=v
 }
 $('dictionary').replaceChildren(t);$('dictSearch').value=''
 $('dictSearch').oninput=()=>{for(const tr of Array.from(t.rows).slice(1))tr.hidden=!tr.textContent.toLowerCase().includes($('dictSearch').value.toLowerCase())}
 set('sourceNote',((data.ext&&rFiles.includes(data.ext))?'R row names are excluded. Use an explicit ID column. ':'')+'Blank cells and NA count as missing. Labelled fields use their stored codes. Check missing codes, date fields and reference levels.')
}
async function fit(scroll){
 invalidate()
 const key=epoch,active=()=>key===epoch
 const began=performance.now()
 try{
  const y=dataset.cols[$('outcome').value]
  const f=$('family').value
  if(f==='impute')assertFit(+$('draws').value<=100&&$('seed').value!=='','Choose up to 100 imputations and a seed.')
  const data=prepare(dataset,y,[...selected],f,$('event').value,{rule:ruleSelection(),groupBy:field('sampleGroup'),exposure:$('offsetBox').hidden?undefined:field('exposure'),unit:$('unit').value.trim(),tests:f==='table1'&&!!$('t1p')?.checked,overall:f==='table1'&&!!$('t1all')?.checked,vif:!$('vifBox').hidden&&$('vif').checked,status:$('statusBox').hidden?undefined:field('status'),cluster:$('clusterBox').hidden?undefined:field('cluster'),se:$('se').value,interaction:$('interaction').checked,crude:$('crude').checked,m:+$('draws').value,seed:+$('seed').value})
  set('pairCount',data.n+' rows · '+data.excluded+' excluded · '+data.xs.length+' selected variables')
  stage('Preparing R…','Edit your selections while R starts. No data is sent to a server.')
  $('run').disabled=true;set('run','Waiting for R…')
  await rReady
  if(!active())return
  stage('Fitting in R…','Calculating estimates, confidence intervals and diagnostics.')
  set('run','Fitting…')
  const result=await runNative(data,active)
  if(!active()||!result)return
  model=result;set('run','Run in R');$('run').disabled=false
  $('labels').replaceChildren()
  for(const c of model.fields){
   const label=el('label',c.name),input=el('input')
   input.value=c.label;input.maxLength=80
   input.oninput=()=>{c.label=input.value.trim()||c.name;epoch++;render()}
   label.append(input);$('labels').append(label)
  }
  view='table';render()
  model.rendered=performance.now()-began;performance.mark('qs-results');set('timing','R analysis · '+model.elapsed+' ms   /   Results ready · '+Math.round(model.rendered)+' ms');
  if(scroll){setupOpen(false);$('results').focus({preventScroll:true})}
 }catch(e){
  if(!active())return
  invalidate()
  stage('No results produced','Check your data and model settings before trying again.')
  const message=String(e.message||e).split('\n').filter(Boolean).pop().slice(-300)
  problem(Error(/singular|rank.deficient/i.test(message)?'The model is rank deficient. Check for redundant variables or empty categories.':message))
 }
}
$('run').onclick=()=>fit(true)
function render(){
 const m=model;charts={}
 if(m.special)Object.assign(m,extraOutput(m.family,m.raw,m))
 plotSetup(m)
 $('predictions').hidden=!m.pred?.length
 if(m.pred?.length){
  const t=el('table')
  predictionGrid(m).forEach((row,i)=>{const tr=t.insertRow();row.forEach(v=>tr.insertCell().textContent=i&&typeof v==='number'?fmt(v,3):v)})
  $('predGrid').replaceChildren(t)
 }
 setupStudio(m)
 $('results').hidden=false;$('pending').hidden=true
 set('dataKind',m.version+' · '+routine(m)+'()')
 set('timing','R analysis · '+m.elapsed+' ms')
 set('plotNote',m.special?m.notes:(m.ratio?'Ratios on a log scale. The null value is 1.':'Coefficients on a linear scale. The null value is 0.')+' Bars show 95% confidence intervals. Intercept omitted.')

 set('title',m.spec.title+(m.y?' · '+m.y.label:''));set('notes',note(m));set('methods',methods(m));set('warning',m.warnings.join(' '))
 set('missing','Missing by field before exclusions: '+m.fields.map(c=>c.name+' ('+c.missing+')').join(', ')+'. '+m.groups)
 $('numbers').replaceChildren()
 const stats=[['Analysed',m.n],['Excluded',m.excluded],m.family==='impute'?['Imputations',m.options.m]:m.special?['Groups',m.raw[1]]:['mixed','glmm'].includes(m.family)?['Clusters',m.G]:m.ratio?[['poisson','negbin'].includes(m.family)?'Count sum':'Events',m.total]:['Adjusted R²',fmt(m.adjR2,3)],m.family==='cox'?['Concordance',fmt(m.concordance,3)]:['Variables',m.xs.length]]
 for(const [s,v] of stats){
 const div=el('div',s);div.append(el('b',v));$('numbers').append(div)
 }
 const table=el('table')
 const grid=tableRows(m)
 grid.forEach((r,i)=>{const tr=el('tr');r.forEach((v,j)=>{const cell=el(i?'td':'th',v);cell.dataset.name=grid[0][j];tr.append(cell)});table.append(tr)})
 $('estimates').replaceChildren(table)
 show(view)
}
function show(id){
 view=id
 for(const b of document.querySelectorAll('[data-view]')){
  $(b.dataset.view).hidden=b.dataset.view!==id;b.setAttribute('aria-pressed',b.dataset.view===id?'true':'false')
 }
 $('panes').scrollTop=0
 if(id==='plot')$('forest').innerHTML=charts.forest??=forestSvg(model)
 if(id==='checks'&&model.diagnostics){
  const c=charts.diag??=diagSvg(model)
  $('diagnostic').innerHTML=c.svg
  set('influence',c.desc+' Check the left plot for curvature or changing spread. Review high-leverage observations with large residuals in the right plot. Do not remove cases automatically. These are observation-level plots. Check disclosure risk before sharing.')
 }
}
for(const b of document.querySelectorAll('[data-view]'))b.onclick=()=>show(b.dataset.view)
const fileTypes={rall:['QuickStats.R',()=>new Blob([rPublication(snapshot())],{type:'text/plain;charset=utf-8'})],word:['table.docx',wordTable],csv:['results.csv',m=>new Blob([modelCsv(m)],{type:'text/csv;charset=utf-8'})],rcode:['verify.R',m=>new Blob([rScript(m)],{type:'text/plain'})],diag:['diagnostics.svg',m=>new Blob([diagSvg(m).svg],{type:'image/svg+xml'})],bundle:['QuickStats-results.zip',bundle]}
for(const [id,[name,make]] of Object.entries(fileTypes))$(id).onclick=async()=>{
 if(!model)return
 const key=epoch;set('feedback','Preparing '+name+'…')
 try{
  let data=model
  if(id==='bundle'){
   data=await reportData(key);if(key!==epoch)return
  }
  const file=await make(data);if(key===epoch){saveBlob(name,file);set('feedback','Prepared '+name+'. '+(data.omitted?.length?'Missing figures: '+data.omitted.join(' / '):''))}}
 catch(e){set('feedback','Export failed. '+e.message)}
}
$('copy').onclick=async()=>{
 try{await navigator.clipboard.writeText([title(model),...tableRows(model).map(r=>r.join('\t')),note(model)].join('\n'));set('feedback','Table copied.')}
 catch{set('feedback','Clipboard access unavailable. Use Word table or CSV.')}
}
let artURL,artTicket=0
function setupStudio(m){
 m.figures={};m.scripts={};m.pending=new Map()
 $('variant').replaceChildren(...choicesForPlot(m).map(k=>new Option(plotNames[k],k)))
 $('variant').value=choicesForPlot(m)[0]
 $('horizon').value=''
 set('forestHint',m.family==='km'?'Survival at a common time. The default is median observed follow-up, capped at the shortest group maximum.':'Means and percentages with 95% intervals. The descriptive table reports medians and quartiles separately.')

 $('timePicker').hidden=m.family!=='km'
 selectFigure(false)
}
function selectFigure(draw=true){
 const kind=$('variant').value
 $('focusBox').hidden=!['response','scatter','kmgroup'].includes(kind)
 const picks=model.xs.flatMap((c,j)=>kind!=='kmgroup'||model.cols[j+1][2]?.length<=6?[new Option(c.label,j)]:[])
 if(kind==='kmgroup')picks.push(new Option('Overall',-1))
 $('focusVar').replaceChildren(...picks)
 set('figureHelp',(kind==='forest'&&model.special?$('forestHint').textContent:plotNotes[kind])+(['scatter','residual','ph','distribution','qq'].includes(kind)?' This figure can show individual observations. Review before sharing.':''))
 clearArt()
 if(draw)drawSelected()
}
function clearArt(){
 artTicket++
 if(artURL)URL.revokeObjectURL(artURL)
 $('art').hidden=true;$('draw').disabled=false;set('ggStatus','')
}
function snapshot(){
 const time=$('horizon').value
 return {...model,focus:Number($('focusVar').value),horizon:time===''?null:Number(time)}
}
async function obtain(m,kind,key){
 const id=plotKey(m,kind)
 if(m.figures[id])return m.figures[id]
 if(!m.pending.has(id)){
  const job=drawGG(m,kind,'svg',()=>key===epoch).then(file=>{
   if(file&&key===epoch){m.figures[id]=file;m.scripts[id]=plotScript(m,kind)}
   return file
  }).finally(()=>m.pending.delete(id))
  m.pending.set(id,job)
 }
 return m.pending.get(id)
}
async function drawSelected(){
 if(!model)return
 const key=epoch,m=snapshot(),kind=$('variant').value
 clearArt();const ticket=artTicket
 $('draw').disabled=true;set('ggStatus',installed.has('graphics')?'Drawing in R…':'Starting ggplot2 on this device…')
 try{
  const result=await obtain(m,kind,key)
  if(key!==epoch||ticket!==artTicket||!result)return
  $('ggImage').src=artURL=URL.createObjectURL(result);$('ggImage').alt=plotNames[kind]+' · '+title(m)
  $('art').hidden=false;set('ggStatus','Included in Export all.')
 }catch(e){if(key===epoch&&ticket===artTicket)set('ggStatus','Could not draw figure. '+e.message.slice(-250))}
 finally{if(ticket===artTicket)$('draw').disabled=false}
}
$('horizon').oninput=clearArt
$('applyTime').onclick=drawSelected
$('variant').onchange=()=>selectFigure()
$('focusVar').onchange=$('draw').onclick=drawSelected
$('source').onclick=()=>saveBlob('plot.R',new Blob([plotScript(snapshot(),$('variant').value)]))
$('predCSV').onclick=()=>saveBlob('predictions.csv',new Blob([Papa.unparse(predictionGrid(model),{escapeFormulae:true})]))

initWorkspace();performance.mark('qs-interface');try{load(trialText,true)}catch(e){problem(e)}
