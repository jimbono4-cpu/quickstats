// Local Shinylive acceptance check; no external upload or real data.
const { chromium } = require('playwright');
const { strict: assert } = require('node:assert');
const fs = require('node:fs/promises');
const path = require('node:path');
const { execFileSync } = require('node:child_process');
(async () => {
  const out = process.env.QUICKSTATS_BROWSER_OUT || '/tmp/quickstats-variable-editor-tests';
  await fs.mkdir(out,{recursive:true});
  const columns=['arm','outcome',...Array.from({length:13},(_,i)=>'v'+String(i+3).padStart(2,'0')),'category_code','last_variable'];
  const csv=[columns.join(',')];
  for(let i=0;i<120;i++) csv.push([i<60?'Control':'Treatment',Math.sin(i)+((i%12)+1)**2/10,...Array.from({length:13},(_,j)=>i%(j+2)),i%12+1,i+1].join(','));
  const file=path.join(out,'synthetic.csv');await fs.writeFile(file,csv.join('\n'));
  const b=await chromium.launch({executablePath:process.env.CHROMIUM_PATH,args:['--no-sandbox','--disable-dev-shm-usage','--disable-gpu']});
  try {
    const p=await b.newPage({acceptDownloads:true,viewport:{width:1200,height:900}}); p.setDefaultTimeout(30000);
    p.on('pageerror',e=>console.error('Browser error:',e.message));
    await p.goto(process.env.QUICKSTATS_URL||'http://127.0.0.1:8765/',{waitUntil:'domcontentloaded'});
    const f=p.frameLocator('iframe').first(),el=id=>f.locator('#'+id);
    await el('upload-use_trial').waitFor({state:'visible',timeout:180000});
    await el('upload-file').setInputFiles(file);
    await f.getByText(/Loaded 120 rows x 17 columns/).first().waitFor({timeout:90000});
    const go=async(n,label)=>{await f.getByRole('button',{name:`Go to step ${n}: ${label}`,exact:true}).click(); await f.locator(`.tab-pane[data-value=step${n}]`).waitFor({state:'visible'});};
    const choose=async(id,v)=>{await el(id).waitFor({state:'attached'});for(let i=0;i<30;i++){if(await el(id).evaluate((e,v)=>{if(e.selectize){if(!Object.hasOwn(e.selectize.options,v))return false;e.selectize.setValue(v);}else{if(!Array.from(e.options).some(x=>x.value===v))return false;e.value=v;e.dispatchEvent(new Event('change',{bubbles:true}));}return true;},v))return;await new Promise(r=>setTimeout(r,200));}throw Error('Missing option '+id+' '+v);};
    const search=async(v)=>{const w=f.locator('#explore-edit_var + .selectize-control');const t=w.locator('input');await w.locator('.selectize-input').click();await t.press('Backspace');await t.fill(v);await w.locator('.selectize-dropdown [data-value="'+v+'"]').click();const pos=columns.indexOf(v)+1;await f.locator('input[id^="explore-label_"][id$="_'+pos+'"]').waitFor({state:'visible'});};
    await go(2,'Explore');
    await el('explore-edit_var').waitFor({state:'attached'}); assert.match((await el('explore-label_editor').innerText()).replace(/\s+/g,' '),/Search all 17 variables/);
    await search('category_code');
    await f.getByLabel('Variable label',{exact:true}).fill('Category code');
    await f.getByLabel('Analysis type',{exact:true}).selectOption('categorical');
    await el('explore-apply_labels').click();
    await f.getByText(/Updated category_code/).first().waitFor();
    await el('explore-label_2_16').waitFor({state:'visible'});
    // Switching to another variable and back retains the first edit.
    await search('last_variable'); await f.getByLabel('Variable label',{exact:true}).fill('Last column'); await el('explore-apply_labels').click();
    await f.getByText(/Updated last_variable/).first().waitFor(); await el('explore-label_3_17').waitFor({state:'visible'});
    await search('category_code');
    assert.equal(await f.getByLabel('Variable label',{exact:true}).inputValue(),'Category code');
    assert.equal(await f.getByLabel('Analysis type',{exact:true}).inputValue(),'categorical');
    await p.screenshot({path:path.join(out,'editor-desktop.png')});
    await p.setViewportSize({width:390,height:844}); await p.screenshot({path:path.join(out,'editor-mobile.png')});
    await p.setViewportSize({width:1200,height:900});
    console.log('PASS browser: searchable variables 16 and 17, edits persist across selection');
    await go(3,'Table 1');
    await choose('table1-preset','trial'); await choose('table1-by_var','arm'); await el('table1-add_overall').check();
    // Select only the variable under test, so counts are easy to audit.
    for(const c of columns) {const cb=el('table1-vars').locator(`input[value="${c}"]`);if(await cb.count() && c!=='category_code' && await cb.isChecked())await cb.uncheck();}
    await el('table1-generate').click();
    await el('table1-table1_output').getByText('Category code',{exact:false}).waitFor();
    const table=await el('table1-table1_output').innerText(); assert.match(table,/category_code\s+n \(%\)/); assert.match(table,/5\/60 \(8\.3%\)/); assert.match(table,/10\/120 \(8\.3%\)/);
    await go(4,'Model');await choose('model-model_type','lm');await choose('model-outcome','outcome');await el('model-predictors').locator('input[value="category_code"]').check();
    await el('model-fit_model').click(); await el('model-model_results').getByText('Category code',{exact:false}).waitFor({timeout:120000});
    const model=await el('model-model_results').innerText(); assert.match(model,/category_code12/); assert.match(model,/Category code/);
    console.log('PASS browser: Table 1 reports frequencies, model fits categorical contrasts');
    await go(5,'Results');await f.locator('[data-value="step5"] a').filter({hasText:/^Export$/}).click();
    const download=async(id)=>{const event=p.waitForEvent('download',{timeout:120000});await el(id).click();const d=await event;const dest=path.join(out,d.suggestedFilename());await d.saveAs(dest);return dest;};
    const pdf=await download('results-download_pdf');const pdfText=execFileSync('pdftotext',[pdf,'-'],{encoding:'utf8'});assert.match(pdfText,/Category code/);assert.match(pdfText,/category_code12/);assert.match(pdfText,/5\/60/);assert.match(pdfText,/Continuous analysis variables:\s*6/);assert.match(pdfText,/Categorical analysis variables:\s*11/);
    const word=await download('results-download_word');const wordXml=execFileSync('unzip',['-p',word,'word/document.xml'],{encoding:'utf8'});assert.match(wordXml,/Category code/);assert.match(wordXml,/category_code12/);assert.match(wordXml,/5\/60/);assert.match(wordXml,/Continuous analysis variables:/);assert.match(wordXml,/Categorical analysis variables:/);
    const tc=await download('results-download_table_csv');assert.match(await fs.readFile(tc,'utf8'),/5\/60/);
    const mc=await download('results-download_model_csv');assert.match(await fs.readFile(mc,'utf8'),/category_code12/);
    console.log('PASS browser: PDF, editable Word, Table 1 CSV and regression CSV use corrected variables');
    await go(2,'Explore');await search('category_code');await f.getByLabel('Analysis type',{exact:true}).selectOption('numeric');await el('explore-apply_labels').click();await f.getByText(/Updated category_code/).first().waitFor();
    await go(3,'Table 1');await el('table1-table1_output').getByText(/Generate Table 1/).waitFor();
    await go(4,'Model');await el('model-model_results').getByText(/Fit Model/).waitFor();
    console.log('PASS browser: changing analysis type invalidates old results');
  } catch(e) {const pg=b.contexts().flatMap(x=>x.pages())[0];if(pg){await pg.screenshot({path:path.join(out,'failure.png')}).catch(()=>{});console.error((await pg.frames().at(-1).locator('body').innerText().catch(()=>'' )).slice(0,8000));}throw e;}
  finally{await b.close();}
})().catch(e=>{console.error(e);process.exitCode=1;});
