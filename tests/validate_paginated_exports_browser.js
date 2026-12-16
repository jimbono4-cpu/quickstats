// Run from repo root with packages/docs served: node tests/validate_paginated_exports_browser.js URL extracted.js outputDir
const {chromium}=require('playwright'),fs=require('node:fs'),path=require('node:path');
(async()=>{
  const base=process.argv[2], dest=process.argv[4];
  const browser=await chromium.launch(process.env.CHROMIUM_PATH ?
    {executablePath:process.env.CHROMIUM_PATH,args:['--no-sandbox']} : {});
  try{
    const page=await browser.newPage({acceptDownloads:true});
    page.on('pageerror',e=>console.error(e));
    if (base === 'https://quickstats.test/') {
      await page.route('https://quickstats.test/**',route=>{
        const url=new URL(route.request().url());
        if(url.pathname==='/') return route.fulfill({contentType:'text/html',body:'<!doctype html><html><head></head><body></body></html>'});
        return route.fulfill({path:path.resolve('docs'+url.pathname)});
      });
    }
    await page.goto(base);
    await page.addScriptTag({url:new URL('html2pdf.bundle.min.js',base).href});
    await page.evaluate(()=>{window.Shiny={addCustomMessageHandler:()=>{}};});
    await page.addScriptTag({content:fs.readFileSync(process.argv[3],'utf8')});
    const bytes=await page.evaluate(async()=>{
      const canvas=document.createElement('canvas');canvas.width=720;canvas.height=240;
      canvas.getContext('2d').fillRect(0,0,720,240);
      const img=canvas.toDataURL('image/png');
      const table='<table><thead><tr><th>Characteristic</th><th>Control</th><th>Intervention</th></tr></thead><tbody>'+
        Array.from({length:95},(_,i)=>'<tr><td>Unique row #'+(i+1)+'</td><td>Data A '+(i+1)+'</td><td>Data B '+(i+1)+'</td></tr>').join('')+
        '<tr><td>Risk difference, percentage points</td><td>23.9</td><td>95% CI 7.1, 40.7</td></tr></tbody></table>';
      const text='<h1>Statistical Report &amp; café</h1><h2>Table 1</h2>'+table+
        '<p>Final Table 1 footnote: denominators exclude missing responses.</p>';
      const pdf=await window.qsBuildReportPDF({content:text,figures:[{title:'Aspect ratio example',caption:'Figure caption with 95% CI.',img}]});
      const result=window.qsBuildDocx(text+'<div class="qs-report-figure"><img src="'+img+'"><p>Figure title</p><p>Figure caption</p></div>');
      return [Array.from(new Uint8Array(pdf.output('arraybuffer'))),Array.from(new Uint8Array(await result.arrayBuffer()))];
    });
    for(const [i,ext] of ['pdf','docx'].entries())fs.writeFileSync(path.join(dest,'report.'+ext),Buffer.from(bytes[i]));
  }finally{await browser.close();}
})().catch(e=>{console.error(e);process.exit(1);});
