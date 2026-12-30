'use strict'
// One content plan keeps the three exports in sync. Only include figures already in memory.
async function fullReport(m,format){
 if(!['word','text','html'].includes(format))throw Error('Unknown report format')
 const clean=v=>String(v??'').replace(/[\u0000-\u0008\u000b\u000c\u000e-\u001f\ufffe\uffff]/g,'')
 const e=v=>esc(clean(v)),head=title(m)
 const main=m.family==='km'?'Kaplan–Meier survival':m.family==='table1'?'Participant characteristics':'Model estimates'
 const tables=[[main,tableRows(m),note(m)]]
 if(m.popGrid)tables.push(["Analysis population",m.popGrid,"Eligibility is assessed before handling missing values."]);if(m.comparisonGrid?.length)tables.push(['Model comparison',m.comparisonGrid,'Compare models using the same outcome and observations.'])
 if(m.vifGrid?.length)tables.push(['Collinearity diagnostics',m.vifGrid,'Interpret inflation in the context of the design and the precision of the estimates.'])
 if(m.pred?.length)tables.push(['Standardised predictions',predictionGrid(m).map(row=>row.map((v,i)=>i>1&&typeof v==='number'?fmt(v,4):v)),'Intervals are pointwise. Check support for each combination of predictors.'])
 const figures=[[main,m.special?m.notes:'Bars show 95% confidence intervals. The intercept is omitted.',()=>forestSvg(m)]]
 for(const [key,file] of Object.entries(m.figures||{})){
  const [kind,ix]=key.split('-'),focus=['response','scatter','kmgroup'].includes(kind)&&m.xs[ix-1]?.label
  const label=typeof plotNames!=='undefined'&&Object.hasOwn(plotNames,kind)?plotNames[kind]:key
  const caption=typeof plotNotes!=='undefined'&&Object.hasOwn(plotNotes,kind)?plotNotes[kind]:''
  figures.push([label+(focus?' · '+focus:''),caption,()=>typeof file==='string'?file:file.text()])
 }
 const warnings=[...(m.warnings||[])]
 if(m.omitted?.length)warnings.push('Unavailable figures include '+m.omitted.join(', ')+'.')
 const intro=[['Methods and variable coding',methods(m),m.groups],...(warnings.length?[['Warnings',...warnings]]:[]),
 ['Reproducibility','Check coding, exclusions and model assumptions before interpreting the results. To reproduce the analysis in R, use verify.R from the export bundle and run Rscript verify.R original-file with the original input path. This report does not certify independent verification.'+(figures.length>1?' Some plots may show individual observations. Review them before sharing.':'')]]
 const tb=(i,s)=>'Table '+(i+1)+'. '+s,fg=(i,s)=>'Figure '+(i+1)+'. '+s
 if(format==='text'){
  const parts=[head,...intro.flat(),...tables.flatMap(([s,g,n],i)=>[tb(i,s),g.map(row=>row.map(v=>clean(v).replace(/\s+/g,' ')).join('\t')).join('\n'),n]),'Figure captions only. The HTML and Word reports include the images.',...figures.map(([s,n],i)=>fg(i,s)+'\n'+n)]
  return new Blob([parts.filter(Boolean).map(clean).join('\n\n')+'\n'],{type:'text/plain;charset=utf-8'})
 }
 const wide=tables.some(([,g])=>g[0].length>5)
 if(format==='html'){
  const parts=['<!doctype html><html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><meta http-equiv="Content-Security-Policy" content="default-src \'none\'; img-src data:; style-src \'unsafe-inline\'"><title>'+e(head)+'</title><style>',
   'body{font:11pt/1.45 Arial,sans-serif;color:#153448;max-width:68rem;margin:auto;padding:4vw;overflow-wrap:anywhere}h1{font: bold 21pt Georgia,serif}h2,caption,figcaption{font-weight:bold;font-size:13pt;text-align:left;margin:1.2em 0 .5em;break-after:avoid}nav{color:#14685f}div{overflow:auto}table{width:100%;border-collapse:collapse;border-block:1.5pt solid;font-size:10pt}th,td{text-align:right;padding:.45em}th:first-child,td:first-child{text-align:left}th{border-bottom:1pt solid}td{border-bottom:.4pt solid #cad8dc}tr,figure{break-inside:avoid}figure{margin:2em 0}img{display:block;margin:auto;max-width:100%;height:auto;width:100%;object-fit:contain}p{white-space:pre-line}',
   '@page{size:A4 '+(wide?'landscape':'portrait')+';margin:16mm}@media print{nav{display:none}body{padding:0;font-size:10pt}div{overflow:visible}table{font-size:9pt;table-layout:fixed}figure{break-before:page;margin:0}img{max-height:'+(wide?134:212)+'mm}}',
   '</style><body><nav>QuickStats · Choose Print in your browser to save a PDF.</nav><h1>'+e(head)+'</h1>']
  for(const [s,...lines] of intro)parts.push('<h2>'+e(s)+'</h2>',...lines.filter(Boolean).map(x=>'<p>'+e(x)+'</p>'))
  tables.forEach(([s,[h,...rows],n],i)=>parts.push('<div><table><caption>'+e(tb(i,s))+'</caption><thead><tr>'+h.map(v=>'<th scope="col">'+e(v)+'</th>').join('')+'</tr></thead><tbody>'+rows.map(r=>'<tr>'+r.map(v=>'<td>'+e(v)+'</td>').join('')+'</tr>').join('')+'</tbody></table></div><p>'+e(n)+'</p>'))
  for(const [i,[s,n,svg]] of figures.entries()){
   const str=await svg()
   parts.push('<figure><figcaption>'+e(fg(i,s))+'</figcaption><img alt="'+e(s)+'" src="data:image/svg+xml;charset=utf-8,'+encodeURIComponent(str)+'"><p>'+e(n)+'</p></figure>')
  }
  return new Blob([...parts,'</body></html>'],{type:'text/html;charset=utf-8'})
 }
 const z=new JSZip(),xml='<?xml version="1.0" encoding="UTF-8" standalone="yes"?>'
 const ns='http://schemas.openxmlformats.org/',r=ns+'officeDocument/2006/relationships',pic=ns+'drawingml/2006/picture'
 const rels=a=>xml+'<Relationships xmlns="'+ns+'package/2006/relationships">'+a.join('')+'</Relationships>'
 const rel=(id,t,path)=>'<Relationship Id="rId'+id+'" Type="'+r+'/'+t+'" Target="'+path+'"/>'
 const links=[],width=wide?14292:9360
 z.file('[Content_Types].xml',xml+'<Types xmlns="'+ns+'package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Default Extension="png" ContentType="image/png"/><Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>')
 z.file('_rels/.rels',rels([rel(1,'officeDocument','word/document.xml')]))
 const p=(s,size=21,bold=false,right=false,page=false)=>'<w:p><w:pPr>'+(bold?'<w:keepNext/>':'')+(page?'<w:pageBreakBefore/>':'')+'<w:spacing w:before="'+(size>=24?210:60)+'" w:after="80"/><w:jc w:val="'+(right?'right':'left')+'"/></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Arial" w:hAnsi="Arial"/>'+(bold?'<w:b/>':'')+'<w:color w:val="153448"/><w:sz w:val="'+size+'"/></w:rPr><w:t xml:space="preserve">'+e(s)+'</w:t></w:r></w:p>'
 const body=[p(head,34,true)]
 for(const [s,...lines] of intro)body.push(p(s,24,true),...lines.filter(Boolean).map(x=>p(x)))
 tables.forEach(([s,g,n],i)=>{
  const count=g[0].length,ws=g[0].map((_,j)=>Math.floor(width*(j?1:1.65)/(count+.65)))
  const border=side=>'<w:'+side+' w:val="single" w:sz="7" w:color="153448"/>'
  body.push(p(tb(i,s),24,true),'<w:tbl><w:tblPr><w:tblW w:w="'+width+'" w:type="dxa"/><w:tblBorders>'+border('top')+border('bottom')+'</w:tblBorders><w:tblLayout w:type="fixed"/></w:tblPr><w:tblGrid>'+ws.map(w=>'<w:gridCol w:w="'+w+'"/>').join('')+'</w:tblGrid>')
  g.forEach((row,k)=>body.push('<w:tr><w:trPr><w:cantSplit/>'+(k?'':'<w:tblHeader/>')+'</w:trPr>'+row.map((v,j)=>'<w:tc><w:tcPr><w:tcW w:w="'+ws[j]+'" w:type="dxa"/>'+(k?'':'<w:tcBorders>'+border('bottom')+'</w:tcBorders>')+'</w:tcPr>'+p(v,count>6?18:20,!k,j>0)+'</w:tc>').join('')+'</w:tr>'))
  body.push('</w:tbl>',p(n,19))
 })
 for(const [i,[s,n,svg]] of figures.entries()){
  const id=i+1,path='media/figure'+id+'.png'
  body.push(p(fg(i,s),24,true,false,true))
  try{
   const bytes=new Uint8Array(await (await raster(await svg())).arrayBuffer()),v=new DataView(bytes.buffer)
   const w=v.getUint32(16),h=v.getUint32(20),scale=635*Math.min(width/w,(wide?7500:12300)/h)
   const dim=' cx="'+Math.round(w*scale)+'" cy="'+Math.round(h*scale)+'"'
   z.file('word/'+path,bytes,{compression:'STORE'})
   links.push(rel(id,'image',path))
   body.push('<w:p><w:pPr><w:jc w:val="center"/></w:pPr><w:r><w:drawing><wp:inline><wp:extent'+dim+'/><wp:docPr id="'+id+'" name="Figure '+id+'" descr="'+e(s)+'"/><a:graphic><a:graphicData uri="'+pic+'"><pic:pic><pic:nvPicPr><pic:cNvPr id="'+id+'" name="Figure '+id+'"/><pic:cNvPicPr/></pic:nvPicPr><pic:blipFill><a:blip r:embed="rId'+id+'"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill><pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext'+dim+'/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>')
  }catch{body.push(p('Image conversion failed. See the HTML report for this figure.'))}
  if(n)body.push(p(n,19))
 }
 body.push('<w:sectPr>'+(wide?'<w:pgSz w:w="16838" w:h="11906" w:orient="landscape"/>':'<w:pgSz w:w="11906" w:h="16838"/>')+'<w:pgMar w:top="1150" w:right="1273" w:bottom="1150" w:left="1273" w:header="600" w:footer="600" w:gutter="0"/></w:sectPr>')
 z.file('word/_rels/document.xml.rels',rels(links))
 z.file('word/document.xml',xml+'<w:document xmlns:w="'+ns+'wordprocessingml/2006/main" xmlns:r="'+r+'" xmlns:wp="'+ns+'drawingml/2006/wordprocessingDrawing" xmlns:a="'+ns+'drawingml/2006/main" xmlns:pic="'+pic+'"><w:body>'+body.join('')+'</w:body></w:document>')
 return z.generateAsync({type:'blob',mimeType:'application/vnd.openxmlformats-officedocument.wordprocessingml.document',compression:'DEFLATE'})
}
