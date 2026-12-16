// With Playwright installed: node tests/validate_docx_browser.js <extracted JS> <output DOCX>
// The actual app handler is exercised in Chromium; use unzip -t and inspect document.xml.
const { chromium } = require('playwright');
const fs = require('node:fs');
(async () => {
  const browser = await chromium.launch(process.env.CHROMIUM_PATH ?
    {executablePath:process.env.CHROMIUM_PATH, args:['--no-sandbox']} : {});
  try {
    const page = await browser.newPage({acceptDownloads:true});
    await page.evaluate(() => {
      window.handlers = {};
      window.Shiny = {addCustomMessageHandler:(key,fn) => {window.handlers[key] = fn;}};
    });
    await page.addScriptTag({content:fs.readFileSync(process.argv[2],'utf8')});
    const downloadPromise = page.waitForEvent('download');
    await page.evaluate(() => {
      const canvas = document.createElement('canvas');
      const png = canvas.toDataURL('image/png');
      window.handlers.downloadWordFile({filename:'analysis_report.docx',
        content:'<h1>QuickStats &amp; trial ü</h1><p>Methods</p><table><tr><th>Arm</th><th>N</th></tr><tr><td>Control</td><td>24</td></tr></table><img src="' + png + '"><img src="https://invalid.example/x.png">'});
    });
    const download = await downloadPromise;
    if(download.suggestedFilename() !== 'analysis_report.docx') throw Error('Wrong extension');
    await download.saveAs(process.argv[3]);
  } finally { await browser.close(); }
})().catch(err => {console.error(err);process.exit(1);});
