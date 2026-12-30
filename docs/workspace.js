'use strict'
let pinned=null,compareTurn=0,feedbackTimer
const canCompare=m=>m&&!m.special&&m.family!=='impute'
function panel(step){
 for(const b of document.querySelectorAll('[data-step]')){
  $(b.dataset.step).hidden=b.dataset.step!==step
  b.setAttribute('aria-pressed',String(b.dataset.step===step))
 }
 $('setupBody').scrollTop=0
}
function setupOpen(open){
 $('workspace').classList.toggle('editing',open)
 $('closeSetup').disabled=!model
}
function configureDataset(){
 pinned=null;compareTurn++
 const low=c=>c.levels.length>1&&c.levels.length<=100&&!c.id
 populate('filterVar',low,'All observations')
 populate('sampleGroup',low,'Overall only')
 filterLevels()
 $('dataDialog').close()
 panel('variables')
 setupOpen(!dataset.sample)
}
function filterLevels(){
 const c=field('filterVar')
 $('levels').replaceChildren()
 if(c)for(const l of c.levels){
  const b=el('input'),row=el('label')
  b.type='checkbox';b.value=l;b.checked=true
  b.onchange=()=>{invalidate();countEligible()}
  row.append(b,el('span',l));$('levels').append(row)
 }
 countEligible()
}
function ruleSelection(){
 const c=field('filterVar')
 return c?{field:c,levels:Array.from($('levels').querySelectorAll('input:checked'),e=>e.value)}:null
}
function countEligible(){
 const rule=ruleSelection(),allowed=new Set(rule?.levels)
 const n=rule?dataset.rows.filter(r=>allowed.has(r[rule.field.i])).length:dataset.rows.length
 set('eligibleN',n+' of '+dataset.rows.length+' rows eligible')
 $('workspace').classList.toggle('filtered',!!rule)
}
function renderGrid(id,grid){
 const table=el('table')
 grid.forEach((row,i)=>{
  const tr=table.insertRow()
  for(const v of row)tr.append(el(i?'td':'th',v))
 })
 $(id).replaceChildren(table)
}
function saveGrid(name,grid){
 saveBlob(name+'.csv',new Blob([Papa.unparse(grid,{escapeFormulae:true,quotes:true})],{type:'text/csv;charset=utf-8'}))
}
function settingsFor(m){
 const o=m.options
 return {version:1,family:m.family,outcome:m.y?.name,event:m.event,variables:m.xs.map(c=>({name:c.name,type:c.type,ref:c.type==='categorical'?c.ref:undefined})),se:o.se,cluster:o.cluster?.name,status:o.status?.name,exposure:o.exposure?.name,unit:o.unit,vif:o.vif,crude:o.crude,interaction:o.interaction,draws:o.m,seed:o.seed,filter:o.rule?.field.name,levels:o.rule?.levels,group:o.groupBy?.name,tests:o.tests||undefined,overall:o.overall||undefined}
}
function restoreSettings(spec){
 const col=name=>dataset.cols.find(c=>c.name===name)
 assertFit(spec.version===1&&Object.hasOwn(families,spec.family)&&Array.isArray(spec.variables),'Choose a QuickStats settings file.')
 for(const key of ['outcome','cluster','status','exposure','filter','group'])assertFit(!spec[key]||col(spec[key]),'Missing field '+spec[key])
 for(const x of spec.variables){
  const c=col(x.name)
  assertFit(c?.usable&&(x.type==='continuous'?c.num:x.type==='categorical'&&c.levels.length<=30&&c.levels.includes(x.ref)),'Check variable type or reference for '+x.name)
 }
 assertFit(!spec.filter||Array.isArray(spec.levels)&&spec.levels.every(l=>col(spec.filter).levels.includes(l)),'Check eligibility categories.')
 $('family').value=spec.family
 chooseFamily(false)
 const setCol=(id,name)=>{
  $(id).value=name?col(name).i:''
  assertFit(!name||field(id)===col(name),'Incompatible '+id+' field.')
 }
 for(const [id,key] of [['outcome','outcome'],['cluster','cluster'],['status','status'],['exposure','exposure'],['filterVar','filter'],['sampleGroup','group']])setCol(id,spec[key])
 eventOptions()
 $('event').value=spec.event||''
 $('se').value=spec.se||'standard'
 assertFit($('se').value&&(!spec.event||$('event').value===spec.event),'Check standard errors and event coding.')
 $('draws').value=spec.draws??20;$('seed').value=spec.seed??1234
 $('unit').value=spec.unit||'';$('unitBox').hidden=!spec.exposure
 for(const key of ['vif','crude','interaction'])$(key).checked=!!spec[key]
 if($('t1p'))$('t1p').checked=!!spec.tests;if($('t1all'))$('t1all').checked=!!spec.overall
 filterLevels()
 for(const b of $('levels').querySelectorAll('input'))b.checked=spec.levels.includes(b.value)
 countEligible()
 selected=new Set(spec.variables.map(v=>{
  const c=col(v.name);c.type=v.type;c.ref=v.ref??c.levels[0];return c
 }))
 choices();dictionary(dataset);panel('variables');setupOpen(true)
 stage('Settings restored','Review the model, reference levels and sample. Run in R to fit the model.')
 $('dataDialog').close()
}
function pinModel(){
 if(!canCompare(model))return
 const {y,xs,family,event,options,rows,terms,ratio,n,spec,rowIDs,version}=model
 pinned=structuredClone({y,xs,family,event,options,rows,terms,ratio,n,spec,rowIDs,version})
 pinned.settings=settingsFor(model)
 compareTurn++
 set('pin','Model saved')
 notifyUser('Model saved for this dataset. Change predictors, run again and open Compare.')
 comparison()
}
function notifyUser(msg){set('feedback',msg);set('downloadStatus',msg)}
function contrastGrid(a,b){
 const keys=m=>m.terms.map((t,i)=>[JSON.stringify(t.pair?t.pair.map(key):key(t)),t,m.rows[i]]).slice(+m.ratio)
 function key(t){return t.c?[t.c.name,t.level,t.level===undefined?null:t.c.ref]:[]}
 const rows=new Map()
 for(const [j,m] of [a,b].entries())for(const [k,t,r] of keys(m)){
  if(!rows.has(k))rows.set(k,[termName(t),'—','—'])
  const [v,lo,hi]=effectText(r);rows.get(k)[j+1]=v+' ('+lo+' to '+hi+')'
 }
 const desc=m=>m.options.rule?m.options.rule.field.name+' = '+m.options.rule.levels.join(', '):'All rows'
 const se=m=>(m.options.se||'standard')+(m.options.cluster?' · '+m.options.cluster.name:'')
 return [['Term','Saved · N = '+a.n,'Current · N = '+b.n],['Eligibility',desc(a),desc(b)],['SE / group',se(a),se(b)],['Exposure',a.options.exposure?.name||'—',b.options.exposure?.name||'—'],...rows.values()]
}
function comparison(a=pinned,b=model,common=false){
 const ok=canCompare(b)&&a&&a.family===b.family&&a.y.name===b.y.name&&a.event===b.event&&a.options.status?.name===b.options.status?.name&&!!a.options.exposure===!!b.options.exposure
 $('clearPin').hidden=!a
 for(const id of ['sameRows','originalRows','compareCSV'])$(id).hidden=!ok
 $('originalRows').hidden=!common
 $('sameRows').disabled=false
 $('compareGrid').replaceChildren();set('compareHelp','')
 if(!ok){
  model.comparisonGrid=null
  set('compareNote',a?'Saved '+a.spec.title+' for '+target(a)+'. Use the same analysis, outcome, event and exposure scale to compare.':'Select Save model, change your predictors, then run the model again. Both sets of estimates will appear here. Saved fits stay in this tab until you change datasets.')
  return
 }
 const same=a.n===b.n&&a.rowIDs.every((v,i)=>b.rowIDs[i]===v)
 set('compareNote',b.spec.measure+' (95% CI) · '+target(b)+' · '+(common?'Refitted on the same observations':same?'Same observations':'Different samples'))
 $('sameRows').hidden=common||same
 set('compareHelp',same?'The table compares estimates only. Changes can reflect adjustment, coding or specification.':'Samples differ. Refit on common rows to separate changes in sample from changes in specification.')
 model.comparisonGrid=contrastGrid(a,b)
 model.comparisonGrid.splice(1,0,['Sample',common?'Common rows':'Original',common?'Common rows':'Original'])
 renderGrid('compareGrid',model.comparisonGrid)
}
async function commonRows(){
 const key=epoch,turn=++compareTurn,active=()=>epoch===key&&turn===compareTurn
 const a=pinned,b=model,ids=new Set(a.rowIDs),common=new Set(b.rowIDs.filter(i=>ids.has(i)))
 $('sameRows').disabled=true;set('compareHelp','Refitting both specifications in R…')
 try{
  const refit=m=>runNative(prepare(dataset,m.y,m.xs,m.family,m.event,{...m.options,common}),active)
  const left=await refit(a)
  if(!active())return
  const right=await refit(b)
  if(active())comparison(left,right,true)
 }catch(e){if(active()){set('compareHelp','Could not refit. '+e.message.slice(-180));$('sameRows').disabled=false}}
}
function displayChecks(m){
 renderGrid('popGrid',m.popGrid)
 $('diagPanel').hidden=!m.diagnostics
 $('vifPanel').hidden=!m.vifGrid
 if(m.vifGrid)renderGrid('vifGrid',m.vifGrid)
 const div=$('moreChecks');div.replaceChildren()
 for(const k of choicesForPlot(m).filter(k=>['qq','residual','random','binaryRandom','rootogram','calibration','roc','density','ph'].includes(k))){
  const b=el('button',plotNames[k]+' →')
  b.onclick=()=>{$('figurePick').value=k;show('plot');choosePlot()}
  div.append(b)
 }
 if(m.family==='cox')div.prepend(el('p','Global proportional hazards test p '+(m.ph<.001?'<0.001':'= '+pFmt(m.ph))))
}
function plotSetup(m){
 const primaryName=m.family==='km'?'Survival and risk table':m.family==='table1'?'Characteristics':'Forest plot'
 const names=choicesForPlot(m).map(k=>new Option(plotNames[k]+(k==='forest'&&!m.special?' · ggplot2':''),k))
 $('figurePick').replaceChildren(new Option(primaryName,'instant'),...names)
 $('downloadPlot').replaceChildren(...Array.from($('figurePick').options,x=>new Option(x.text,x.value)))
 $('instant').hidden=false;$('studio').hidden=true
 $('download').disabled=false
 set('gridTitle',m.family==='km'?'Survival estimates':m.family==='table1'?'Characteristics':'Model estimates')
 set('downloadName',title(m))
 $('pin').hidden=!canCompare(m);set('pin',pinned?'Replace saved':'Save model')
 document.querySelector('[data-view="compare"]').hidden=!canCompare(m)
 displayChecks(m)
 comparison()
}
function choosePlot(){
 const k=$('figurePick').value
 $('downloadPlot').value=k
 $('instant').hidden=k!=='instant'
 $('studio').hidden=k==='instant'
 if(k==='instant')return
 $('variant').value=k
 $('timePicker').hidden=!(model.family==='km'&&k==='forest')
 selectFigure()
}
async function exportPlot(format){
 if(!model)return
 const key=epoch,id=$('downloads').open?'downloadPlot':'figurePick',kind=$(id).value
 const data=snapshot(),instant=kind==='instant'
 if(!instant&&kind!==$('variant').value)data.focus=0
 const k=instant?(model.special?model.family==='km'?'survival':'summary':'forest'):kind
 try{
  notifyUser('Preparing '+format.toUpperCase()+'…')
  const blob=format==='pdf'?await drawGG(data,k,'pdf',()=>key===epoch):instant?new Blob([forestSvg(data)],{type:'image/svg+xml'}):await obtain(data,k,key)
  if(key!==epoch)return
  const file=format==='png'?await raster(await blob.text()):blob
  if(key===epoch){saveBlob(plotKey(data,k)+'.'+format,file);notifyUser('Downloaded '+format.toUpperCase()+(format==='pdf'&&instant?' · ggplot2 version':'')+'.')}
 }catch(e){notifyUser('Plot unavailable. '+e.message.slice(-220))}
}
async function reportData(key){
 const m=snapshot(),picked=$('figurePick').value
 const kinds=new Set([plotMenu[m.family][0]])
 if(picked!=='instant')kinds.add(picked)
 if(m.special)kinds.add('forest')
 m.omitted=[]
 for(const kind of kinds){
  if(epoch!==key)return
  const data=kind===picked||kind==='forest'?m:{...m,focus:0}
  try{await obtain(data,kind,key)}catch(e){m.omitted.push(plotNames[kind]+' · '+e.message.slice(-150))}
 }
 return m
}
async function saveReport(format){
 const key=epoch
 try{
  notifyUser('Preparing report…')
  const data=await reportData(key);if(key!==epoch)return
  const blob=await fullReport(data,format)
  if(key!==epoch)return
  if(format==='html'){
   const url=URL.createObjectURL(blob),a=el('a','Open printable report ↗')
   a.href=url;a.target='_blank';a.rel='noopener'
   set('feedback','')
   $('downloadStatus').replaceChildren(a,el('p','Use Print → Save as PDF in the report window.'))
   setTimeout(()=>URL.revokeObjectURL(url),300000)
  }else{saveBlob('QuickStats-report.'+(format==='word'?'docx':'txt'),blob);notifyUser('Report prepared.'+(data.omitted.length?' Check the report for missing figures.':''))}
 }catch(e){notifyUser('Report failed. '+e.message.slice(-220))}
}
function initWorkspace(){
 $("zoomPlot").onclick=()=>{const on=$("forest").classList.toggle("large");$("zoomPlot").setAttribute("aria-pressed",String(on));set("zoomPlot",on?"Fit to screen":"Enlarge plot")}
 for(const b of document.querySelectorAll('[data-step]'))b.onclick=()=>panel(b.dataset.step)
 for(const b of document.querySelectorAll('[data-save]'))b.onclick=()=>exportPlot(b.dataset.save)
 for(const b of document.querySelectorAll('[data-dismiss]'))b.onclick=()=>b.closest('dialog').close()
 for(const b of document.querySelectorAll('[data-click]'))b.onclick=()=>$(b.dataset.click).click()
 for(const b of document.querySelectorAll('[data-report]'))b.onclick=()=>saveReport(b.dataset.report)
 $('dataBtn').onclick=()=>$('dataDialog').showModal()
 $('openLocal').onclick=()=>$('file').click()
 $('editSetup').onclick=()=>setupOpen(true)
 $('closeSetup').onclick=()=>setupOpen(false)
 $('download').onclick=()=>{set('downloadStatus','');$('downloadPlot').value=$('figurePick').value;$('downloads').showModal()}
 $('filterVar').onchange=()=>{invalidate();filterLevels()}
 $('sampleGroup').onchange=invalidate
 $('figurePick').onchange=choosePlot
 $('pin').onclick=pinModel
 $('clearPin').onclick=()=>{pinned=null;compareTurn++;set('pin','Save model');comparison()}
 $('sameRows').onclick=commonRows
 $('originalRows').onclick=()=>{compareTurn++;comparison()}
 $('compareCSV').onclick=()=>saveGrid('comparison',model.comparisonGrid)
 $('vifCSV').onclick=()=>saveGrid('collinearity',model.vifGrid)
 $('saveConfig').onclick=()=>saveBlob('QuickStats-settings.json',new Blob([JSON.stringify(settingsFor(model),null,2)],{type:'application/json'}))
 $('restore').onchange=async e=>{
  const file=e.target.files[0];e.target.value=''
  if(!file)return
  try{assertFit(file.size<1048576,'Choose settings smaller than 1 MB.');restoreSettings(JSON.parse(await file.text()))}
  catch(err){set('fileStatus','Cannot restore settings. '+err.message)}
 }
 new MutationObserver(()=>{
  clearTimeout(feedbackTimer)
  const text=$('feedback').textContent
  if(text&&$('downloads').open)set('downloadStatus',text)
  if(text&&!/^Preparing/.test(text))feedbackTimer=setTimeout(()=>set('feedback',''),4800)
 }).observe($('feedback'),{childList:true})
}

