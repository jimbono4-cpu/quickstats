'use strict'
const rStart=performance.now()
function rStatus(value){document.getElementById('runtime').textContent=value}
const rReady=(async()=>{
 const {WebR,ChannelType}=await import('./webr/webr.mjs')
 const r=new WebR({baseUrl:new URL('./webr/',location.href).href,channelType:ChannelType.PostMessage})
 await r.init()
 const version=await r.evalRString('paste0("R ",getRversion())')
 const seconds=(performance.now()-rStart)/1000
 rStatus(version+' ready · '+seconds.toFixed(1)+' s')
 return {r,version}
})()
rReady.catch(()=>{rStatus('R failed to start');document.getElementById('retry').hidden=false})
let queue=Promise.resolve()
function runNative(run,active){
 const job=queue.then(async()=>{
  const {r,version}=await rReady
  if(!active())return null
  const t0=performance.now()
  await packages(r,packsFor(run.family));if(!active())return null
  const values=await evaluateModel(r,run)
  return {...values,version,elapsed:Math.round(performance.now()-t0)}
 })
 queue=job.catch(()=>{})
 return job
}
