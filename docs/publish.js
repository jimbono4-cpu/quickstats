'use strict'
const esc=s=>String(s).replaceAll('&','&amp;').replaceAll('<','&lt;').replaceAll('>','&gt;').replaceAll('"','&quot;')
function saveBlob(name,blob){
 const a=document.createElement('a');a.download=name;a.href=URL.createObjectURL(blob);document.body.append(a);a.click();a.remove();setTimeout(()=>URL.revokeObjectURL(a.href),60000)
}
function predictionGrid(m){
 return [[m.xs[0].label,m.xs[1].label,'Mean','SE','Lower 95%','Upper 95%'],...m.pred.map(p=>[p.x,p.g,p.mean,p.se,p.lo,p.hi])]
}
function modelCsv(m){
 if(m.special)return Papa.unparse(m.grid,{escapeFormulae:true})
 const rows=[['outcome','model','term','estimate_link_scale','std.error',m.family==='impute'||m.family==='mixed'||m.testDF?'t':'z','p.value','low_link_scale','high_link_scale',m.spec.measure,'low_95','high_95','n','excluded','df','software','sample','crude_link','crude_lo_link','crude_hi_link','PH_p','FMI','test_df'],
 ...m.rows.map((r,i)=>[target(m),m.family,termName(m.terms[i]),r.estimate,r.se,r.t,r.p,r.lo,r.hi,r.effect??r.estimate,r.lower??r.lo,r.upper??r.hi,m.n,m.excluded,m.df,m.version,m.sample?'synthetic':m.ext||'tabular data',r.crude?.estimate,r.crude?.lo,r.crude?.hi,r.ph,r.fmi,r.df??(m.family==='mixed'?'':m.testDF||'')]).slice(m.ratio?1:0)]
 return Papa.unparse(rows.map(r=>r.map(v=>typeof v==='string'&&/^[=+@\s-]/.test(v)?"'"+v:v)),{quotes:true})
}
function wordTable(m){
 const z=new JSZip()
 const xml='<?xml version="1.0" encoding="UTF-8" standalone="yes"?>'
 z.file('[Content_Types].xml',xml+'<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>')
 z.file('_rels/.rels',xml+'<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/></Relationships>')
 const p=(s,size=20,bold=false,right=false)=>'<w:p><w:pPr><w:spacing w:before="65" w:after="65"/><w:jc w:val="'+(right?'right':'left')+'"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/>'+(bold?'<w:b/>':'')+'<w:sz w:val="'+size+'"/></w:rPr><w:t>'+esc(s)+'</w:t></w:r></w:p>'
 const size=tableRows(m)[0].length,wide=size>5,w=wide?14292:9360
 const widths=size===5?[3150,1580,2190,1120,1320]:Array.from({length:size},(_,i)=>Math.floor(w*(i?1:1.8)/(size+.8)))
 const grid='<w:tblGrid>'+widths.map(w=>'<w:gridCol w:w="'+w+'"/>').join('')+'</w:tblGrid>'
 const border=(side,n)=>'<w:'+side+' w:val="single" w:sz="'+n+'" w:color="222222"/>'
 let table='<w:tbl><w:tblPr><w:tblW w:w="'+w+'" w:type="dxa"/><w:tblBorders>'+border('top',10)+border('bottom',10)+'</w:tblBorders><w:tblLayout w:type="fixed"/></w:tblPr>'+grid
 table+=tableRows(m).map((r,i)=>'<w:tr><w:trPr><w:cantSplit/>'+(i?'':'<w:tblHeader/>')+'</w:trPr>'+r.map((v,j)=>'<w:tc><w:tcPr><w:tcW w:w="'+widths[j]+'" w:type="dxa"/>'+(i?'':'<w:tcBorders>'+border('bottom',5)+'</w:tcBorders>')+'</w:tcPr>'+p(v,20,i===0,j>0)+'</w:tc>').join('')+'</w:tr>').join('')+'</w:tbl>'
 z.file('word/document.xml',xml+'<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"><w:body>'+p('Table 1. '+title(m),23,true)+table+p(note(m),18)+m.warnings.map(w=>p(w,18)).join('')+'<w:sectPr>'+(wide?'<w:pgSz w:w="16838" w:h="11906" w:orient="landscape"/>':'<w:pgSz w:w="11906" w:h="16838"/>')+'<w:pgMar w:top="1150" w:right="1273" w:bottom="1150" w:left="1273" w:header="600" w:footer="600" w:gutter="0"/></w:sectPr></w:body></w:document>')
 return z.generateAsync({type:'blob',mimeType:'application/vnd.openxmlformats-officedocument.wordprocessingml.document',compression:'DEFLATE'})
}
const txt=(x,y,v,size=17,anchor='start',bold=false)=>'<text x="'+x+'" y="'+y+'" font-size="'+size+'" text-anchor="'+anchor+'" font-weight="'+(bold?700:400)+'">'+esc(v)+'</text>'
const line=(x,y,X,Y,colour='#20313c',w=1,dash='')=>'<line x1="'+x+'" y1="'+y+'" x2="'+X+'" y2="'+Y+'" stroke="'+colour+'" stroke-width="'+w+'" stroke-dasharray="'+(dash||'none')+'"/>'
const wrapText=(v,n)=>String(v).match(new RegExp('.{1,'+n+'}(?:\\s+|$)|.{1,'+n+'}','gu'))||['']
function startFigure(m){
 const lines=wrapText(title(m),70)
 return {top:lines.length*26+50,svg:lines.map((l,i)=>txt(18,28+26*i,l,21,'start',true)).join('')+txt(18,lines.length*26+30,'N = '+m.n+' of '+(m.n+m.excluded)+'   •   '+m.version+'   •   '+routine(m),16)}
}
function figure(h,s){
 return '<svg xmlns="http://www.w3.org/2000/svg" role="img" width="1060" height="'+h+'" viewBox="0 0 1060 '+h+'" font-family="Arial, Helvetica, sans-serif" fill="#142c38"><rect width="100%" height="100%" fill="white"/>'+s+'</svg>'
}
function forestSvg(m){
 if(m.special)return m.svg
 let {top,svg}=startFigure(m),y=top+38
 const rr=m.rows.slice(1),l=Math.min(0,...rr.map(r=>r.lo)),h=Math.max(0,...rr.map(r=>r.hi)),span=h-l
 const step0=span/4,pow=10**Math.floor(Math.log10(step0))
 const step=m.ratio&&span>=.45&&span<18?[1.2,1.5,2,3,5,10,100].map(Math.log).find(v=>v>=span/5):[1,2,2.5,5,10].find(v=>v*pow>=step0)*pow
 const lo=Math.floor(l/step)*step,hi=Math.ceil(h/step)*step,xx=v=>375+385*(v-lo)/(hi-lo)
 svg+=txt(18,top+17,'Predictor or contrast',17,'start',true)+txt(565,top+17,m.spec.measure+(m.ratio?' (log scale)':''),17,'middle',true)+txt(1040,top+17,'Estimate (95% CI)',17,'end',true)+line(18,top+28,1040,top+28)
 let marks=''
 rr.forEach((r,i)=>{
  const label=wrapText(termName(m.terms[i+1]),32),height=30+label.length*21,mid=y+height/2
  label.forEach((l,j)=>{marks+=txt(18,y+31+j*21,l,17)})
  marks+=line(xx(r.lo),mid,xx(r.hi),mid,'#005e59',3)+line(xx(r.lo),mid-6,xx(r.lo),mid+6,'#005e59',2)+line(xx(r.hi),mid-6,xx(r.hi),mid+6,'#005e59',2)+'<rect x="'+(xx(r.estimate)-5)+'" y="'+(mid-5)+'" width="10" height="10" fill="#142c38"/>'
  const [a,b,c]=effectText(r);const str=a+' ('+b+' to '+c+')'
  marks+=txt(1040,mid+6,str,Math.min(17,440/str.length),'end')
  y+=height
 })
 for(let j=0;j<=Math.round((hi-lo)/step);j++){
  const v=lo+j*step,x=xx(v),zero=Math.abs(v)<step/1000
  svg+=line(x,top+30,x,y,zero?'#455a65':'#dae1e4',zero?1.6:1,zero?'6 4':'')+txt(x,y+24,zero?(m.ratio?'1':'0'):Number((m.ratio?Math.exp(v):v).toPrecision(m.ratio&&step<.02?5:3)),15,'middle')
 }
 return figure(y+88,svg+marks+line(375,y,760,y)+txt(18,y+60,'Squares show '+(m.ratio?'ratios':'coefficients')+' per unit or contrast. Bars show 95% CIs. Dashed line at '+(m.ratio?'1':'0')+'. Intercept omitted.',16))
}
function diagSvg(m){
 let {top,svg}=startFigure(m)
 const rr=m.residuals,lev=m.leverage,st=m.standard,cooks=m.cooks
 const flag=cooks.filter(c=>Number.isFinite(c)&&c>4/m.n).length,undef=st.filter(v=>!Number.isFinite(v)).length
 const desc=flag+' above Cook’s D = 4/N (screening only). '+undef+' undefined due to leverage near 1.'
 ;[[m.fitted,rr,'Fitted values',m.ratio?'Pearson residuals':'Residuals'],[lev,st,'Leverage',m.ratio?'Standardised Pearson residuals':'Standardised residuals']].forEach(([x,y,xl,yl],j)=>{
  const left=80+525*j,right=left+420,t=top+40,bt=t+270,valid=y.filter(Number.isFinite)
  const min=Math.min(...x),max=Math.max(...x),b=Math.max(1e-12,...valid.map(Math.abs))*1.07
  const X=v=>left+420*(max===min?.5:(v-min)/(max-min)),Y=v=>t+135-135*v/b
  svg+=txt(left,top+16,yl,18,'start',true)+line(left,t,left,bt)+line(left,bt,right,bt)+line(left,Y(0),right,Y(0),'#586c7a',1,'5 4')+txt(left+210,bt+54,xl,17,'middle')
  for(let i=0;i<=4;i++){
   const xv=min+(max-min)*i/4,yv=-b+i*b/2
   if(max!==min||i===2)svg+=txt(X(xv),bt+24,fmt(xv,j?3:2),14,'middle')
   svg+=txt(left-7,Y(yv)+5,fmt(yv,1),14,'end')
  }
  x.forEach((v,i)=>{if(Number.isFinite(y[i]))svg+='<circle cx="'+X(v).toFixed(2)+'" cy="'+Y(y[i]).toFixed(2)+'" r="'+(m.n>2000?1.4:3)+'" fill="#006e61" fill-opacity=".5"/>'})
 })
 return {svg:figure(top+430,svg+txt(18,top+407,desc,16)),desc}
}
async function raster(svg){
 const url=URL.createObjectURL(new Blob([svg],{type:'image/svg+xml'}))
 try{
 const img=new Image();img.src=url;await img.decode()
 const canvas=document.createElement('canvas');canvas.width=3200;canvas.height=Math.round(3200*img.naturalHeight/img.naturalWidth)
 if(canvas.height>5000){canvas.width=Math.round(5000*img.naturalWidth/img.naturalHeight);canvas.height=5000}
 canvas.getContext('2d').drawImage(img,0,0,canvas.width,canvas.height)
 return await new Promise((resolve,reject)=>canvas.toBlob(v=>v?resolve(v):reject(Error('Use the vector SVG export for this figure.')),'image/png'))
 }finally{URL.revokeObjectURL(url)}
}
async function bundle(m){
 const z=new JSZip(),f=forestSvg(m)
 z.file('table.docx',await wordTable(m));z.file('results.csv',modelCsv(m));z.file('figure.svg',f)
 if(m.diagnostics)z.file('diagnostics.svg',diagSvg(m).svg)
 if(m.omitted?.length)z.file('Missing figures.txt',m.omitted.join('\n'))
 z.file('plot.R',plotScript(m,'forest'))
 for(const [key,script] of Object.entries(m.scripts||{}))z.file('plot-'+key+'.R',script)

 if(m.pred?.length){
  z.file('predictions.csv',Papa.unparse(predictionGrid(m),{escapeFormulae:true}))
  z.file('predictions.R',rScript(m)+'\n'+ggCode(m,true).replace('"figure.svg"','"predictions.svg"'))
 }
 for(const [key,file] of Object.entries(m.figures||{}))z.file('ggplot-'+key+'.svg',file)
 z.file('verify.R',rScript(m))
 z.file('QuickStats.R',rPublication(m))
 z.file('settings.json',JSON.stringify(settingsFor(m),null,2))
 if(m.popGrid)z.file('analysis-population.csv',Papa.unparse(m.popGrid,{escapeFormulae:true}))
 if(m.vifGrid)z.file('collinearity.csv',Papa.unparse(m.vifGrid,{escapeFormulae:true}))
 if(m.comparisonGrid){
  z.file('comparison.csv',Papa.unparse(m.comparisonGrid,{escapeFormulae:true}))
  if(pinned)z.file('saved-model.json',JSON.stringify(pinned.settings,null,2))
 }
 z.file('report.docx',await fullReport(m,'word'))
 z.file('report.html',await fullReport(m,'html'))
 z.file('report.txt',await fullReport(m,'text'))
 z.file('methods.txt',[title(m),note(m),methods(m),m.groups,...m.warnings,'Check assumptions and coding. Diagnostic figures contain observation-level points. Use Rscript verify.R original-file to compare in R.'].join('\n\n'))
 if(m.sample)z.file('trial.csv',trialText)
 try{z.file('figure.png',await raster(f))}catch{z.file('PNG-note.txt','Raster export unavailable. Use figure.svg.')}
 return z.generateAsync({type:'blob',compression:'DEFLATE'})
}
