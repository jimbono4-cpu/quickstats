const installed=new Set()
async function packages(r,ids){
 const pending=ids.filter(id=>!installed.has(id))
 const data=await Promise.all(pending.map(async id=>{
  const res=await fetch('./packs/'+id+'.tgz')
  if(!res.ok)throw Error('Could not load '+id+'. Check your connection and retry.')
  return new Uint8Array(await res.arrayBuffer())
 }))
 for(const [i,id] of pending.entries()){
  await r.FS.writeFile('/tmp/pkg.tgz',data[i])
  await r.evalRVoid('dir.create("/tmp/lib",showWarnings=FALSE);.libPaths(c("/tmp/lib",.libPaths()));utils::untar("/tmp/pkg.tgz",exdir="/tmp/lib",tar="internal");unlink("/tmp/pkg.tgz")')
  installed.add(id)
 }
}
const packsFor=f=>f==='negbin'?['mass']:f==='glmm'?['lattice','mixed','survival','mass','binaryMixed']:['km','cox'].includes(f)?['lattice','survival']:f==='mixed'?['lattice','mixed']:[]
