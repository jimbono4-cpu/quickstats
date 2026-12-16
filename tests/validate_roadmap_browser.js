// Run against a local Shinylive export with node + Playwright Chromium.
// Only synthetic example data is used. Outputs go to QUICKSTATS_BROWSER_OUT.
const {chromium} = require('playwright');
const {strict:assert} = require('node:assert');
const fs = require('node:fs/promises');
const path = require('node:path');
const {execFileSync} = require('node:child_process');
(async () => {
  const b = await chromium.launch({executablePath:process.env.CHROMIUM_PATH,args:['--no-sandbox','--disable-dev-shm-usage','--disable-gpu']});
  try {
    const p=await b.newPage({acceptDownloads:true});
    p.setDefaultTimeout(15000);
    p.on('pageerror',e=>console.error('Browser error:',e));
    p.on('console',m=>{if (m.text().startsWith('QS_NOTICE:') || m.type()==='error' && !/preload error|Failed to load resource/.test(m.text())) console.error(m.text().slice(0,500));});
    await p.goto(process.env.QUICKSTATS_URL||'http://127.0.0.1:8765/',{waitUntil:'domcontentloaded'});
    const f=p.frameLocator('iframe').first(), el=id=>f.locator('#'+id);
    await el('upload-use_trial').click({timeout:120000});
    await f.getByText('Loaded synthetic clinical trial:',{exact:false}).waitFor();
    await f.locator('body').evaluate((body)=>new MutationObserver(()=>{
      const node=body.querySelector('#shiny-notification-panel');
      if(node?.innerText && node.innerText !== window.__qsLastNotice){
        window.__qsLastNotice=node.innerText; console.info('QS_NOTICE: '+node.innerText.replace(/\n/g,' '));
      }
    }).observe(body,{childList:true, subtree:true,characterData:true}));
    const go = async (n, label, anchor) => {
      for(let attempt=0;attempt<25;attempt++){
        await f.getByRole('button',{name:`Go to step ${n}: ${label}`,exact:true}).click();
        try {await f.locator('.tab-pane[data-value=step'+n+']').waitFor({state:'visible',timeout:2000});return;} catch(e) {if(attempt===24)throw e;}
      }
    };
    const tab=async(name,step)=> f.locator(`[data-value="step${step}"] a`).filter({hasText:new RegExp('^'+name+'$')}).click();
    async function choose(id,value) {
      await el(id).waitFor({state:'attached'});
      for(let j=0;j<35;j++){
        if(await el(id).evaluate((e,v)=> {
          const vs=Array.isArray(v)?v:[v];
          if (e.selectize) {
            if (vs.some(w=>w!==''&&!Object.hasOwn(e.selectize.options,w))) return false;
            e.selectize.setValue(v);
          } else {
            if(vs.some(w=>!Array.from(e.options).some(o=>o.value===w)))return false;
            for(const opt of e.options)opt.selected=vs.includes(opt.value);
            e.dispatchEvent(new Event('change',{bubbles:true}));
          }
          return true;
        },value)) return;
        await new Promise(r=>setTimeout(r,180));
      }
      throw Error('No option '+value+' in '+id);
    }
    const check=async(id,value)=> {const x=el(id).locator('input[value="'+value+'"]'); await x.check();};
    const waitText=(id,re)=>el(id).getByText(re).first().waitFor();
    const out=process.env.QUICKSTATS_BROWSER_OUT||'/tmp/quickstats-browser-tests';
    await fs.mkdir(out,{recursive:true});
    async function get(id,filename){
      const d=p.waitForEvent('download',{timeout:120000});
      await el(id).click();
      const download=await d;
      if(filename) assert.equal(download.suggestedFilename(),filename);
      const dest=path.join(out,download.suggestedFilename());await download.saveAs(dest);return dest;
    }
    await go(3,'Table 1','table1-generate');
    await choose('table1-preset','trial');
    await choose('table1-by_var','arm');
    await choose('table1-median_vars',['age']);
    await el('table1-generate').click();
    await waitText('table1-table1_output',/No baseline significance tests/);
    assert.match(await el('table1-table1_output').innerText(),/Median/);
    console.log('PASS browser: trial Table 1 preset including per-variable summary');

    await go(4,'Model','model-fit_model');
    await choose('model-model_type','riskratio');
    await choose('model-outcome','bp_controlled');
    await check('model-predictors','arm');
    await choose('model-risk_exposure','arm');
    await f.getByText('Eligibility, event and reference levels',{exact:true}).click();
    await choose('model-eligible_var','sex');
    await choose('model-eligible_levels_4',['Female']);
    await choose('model-population_group','arm');
    await choose('model-event_level_9','Yes');
    await choose('model-reference_2','Control');
    await el('model-fit_model').click();
    await waitText('model-model_results',/Risk ratios from modified-Poisson/);
    await waitText('model-binary_risks',/Standardised risk differences/);
    console.log('PASS browser: Risk ratios, observed and standardised risks and risk differences');
    await tab('Analysis population',4);
    await waitText('model-population_table',/300 input rows;/);
    assert.match(await el('model-population_table').innerText(),/Control[\s\S]*Treatment[\s\S]*outside eligibility/);
    console.log('PASS browser: chosen event and reference, eligibility/exclusions, arm denominators');
    await tab('Compare models',4);
    await el('model-pin_model').click();
    await check('model-predictors','bmi');
    await el('model-fit_model').click();
    await waitText('model-comparison_table',/bmi/);
    await el('model-common_sample').check();
    await waitText('model-comparison_table',/Both models were refitted/);
    console.log('PASS browser: saved vs adjusted model comparison, same-sample refit');

    // Reproduce the audited failure: never visit the refreshed Model Results
    // tab before exporting. The documents must use the current BMI fit.
    await go(5,'Results','results-show_table1');
    await tab('Export',5);
    const binaryOut=path.join(out,'refit_binary');
    await fs.mkdir(binaryOut,{recursive:true});
    for(const [id,name] of [['results-download_pdf','analysis_report.pdf'],
                            ['results-download_word','analysis_report.docx']]){
      await fs.copyFile(await get(id,name),path.join(binaryOut,name));
    }

    await go(5,'Results','results-show_table1');
    await tab('Reproduce model',5);
    const rfile=await get('results-repro_download_script','quickstats-analysis.R');
    const settingfile=await get('results-repro_download_settings','quickstats-model-settings.json');
    const settings=JSON.parse(await fs.readFile(settingfile,'utf8'));
    assert.equal(settings.model.model_type,'riskratio');
    assert.deepEqual(settings.model.filters.levels,['Female']);
    assert.match(await fs.readFile(rfile,'utf8'),/qs_fit_spec/);
    await go(4,'Model','model-fit_model');
    await choose('model-model_type','lm');
    await choose('model-outcome','sbp_followup');
    await go(5,'Results','results-repro_download_script');
    await el('results-repro_settings_file').setInputFiles(settingfile);
    await f.getByText(/Model settings loaded/).first().waitFor();
    await go(4,'Model','model-fit_model');
    assert.equal(await el('model-model_type').inputValue(),'riskratio');
    assert.equal(await el('model-outcome').inputValue(),'bp_controlled');
    assert.equal(await el('model-event_level_9').inputValue(),'Yes');
    assert.deepEqual(await el('model-eligible_levels_4').evaluate(e=>e.selectize.items),['Female']);
    await el('model-fit_model').click();
    console.log('PASS browser: model R/settings downloads and settings round trip');

    await choose('model-model_type','poisson');
    await choose('model-outcome','admissions');
    await choose('model-offset_var','followup_months');
    await el('model-offset_unit').fill('person-months');
    await tab('Results',4);
    await el('model-fit_model').click();
    await waitText('model-model_results',/Log exposure-time offset: followup_months \(person-months\)/);
    console.log('PASS browser: count model exposure offset and unit');

    await choose('model-model_type','cox');
    await choose('model-outcome','cv_event');
    await choose('model-time_var','followup_months');
    await choose('model-event_level_12','1');
    await el('model-fit_model').click();
    await waitText('model-model_results',/Hazard ratios/);
    await tab('Plots',4);
    await el('model-km_times').fill('6, 12, 24');
    await waitText('model-km_time_results',/Unadjusted survival estimates/);
    await el('model-model_plot').locator('img').waitFor({state:'visible'});
    assert.match(await el('model-km_time_results').innerText(),/At risk/);
    await choose('model-vector_figure','2');
    const kmPng=await get('model-download_plot','figure_2_600dpi.png');
    await fs.copyFile(kmPng,path.join(out,'km_600dpi.png'));
    await choose('model-vector_figure','1');
    const forestPng=await get('model-download_plot','figure_1_600dpi.png');
    await fs.copyFile(forestPng,path.join(out,'forest_600dpi.png'));
    await choose('model-vector_figure','2');
    const pdf=await get('model-download_vector','figure_2.pdf');
    assert.equal((await fs.readFile(pdf)).subarray(0,4).toString(),'%PDF');
    assert.match(execFileSync('pdftotext',[pdf,'-'],{encoding:'utf8'}),/Number at risk/);
    console.log('PASS browser: KM risk table, survival time points and combined vector download');

    await go(5,'Results','results-show_table1');
    await tab('Export',5);
    const fullpdf=await get('results-download_pdf','analysis_report.pdf');
    assert.ok(Number(/Pages:\s+(\d+)/.exec(execFileSync('pdfinfo',[fullpdf],{encoding:'utf8'}))[1]) >= 3);
    const docx=await get('results-download_word','analysis_report.docx');
    execFileSync('unzip',['-t',docx]);
    assert.match(execFileSync('unzip',['-p',docx,'word/document.xml'],{encoding:'utf8'}),/<w:tbl>/);
    assert.match(execFileSync('unzip',['-Z1',docx],{encoding:'utf8'}),/word\/media\//);
    const cs=await get('results-download_model_csv','regression_results.csv');
    assert.match(await fs.readFile(cs,'utf8'),/effect_ratio_ci_low/);
    const ts=await get('results-download_table_csv','table_1.csv');
    assert.match(await fs.readFile(ts,'utf8'),/Treatment/);
    console.log('PASS browser: editable DOCX with tables and figures, regression CSV and Table 1 CSV');

    await go(4,'Model','model-fit_model');
    await choose('model-model_type','glm');
    await choose('model-outcome','bp_controlled');
    await choose('model-event_level_9','Yes');
    await tab('Results',4);
    await el('model-fit_model').click();
    await waitText('model-model_results',/Odds ratios/);
    await tab('Plots',4);
    await choose('model-vector_figure','2');
    const rocPng=await get('model-download_plot','figure_2_600dpi.png');
    await fs.copyFile(rocPng,path.join(out,'roc_600dpi.png'));

    await choose('model-model_type','lm');
    await choose('model-outcome','sbp_followup');
    await tab('Results',4);
    await el('model-fit_model').click();
    await waitText('model-model_results',/coefficients/i);
    await tab('Plots',4);
    await choose('model-plot_type_lm','scatter');
    await choose('model-vector_figure','2');
    const boxPng=await get('model-download_plot','figure_2_600dpi.png');
    await fs.copyFile(boxPng,path.join(out,'box_600dpi.png'));
    await choose('model-vector_figure','3');
    const scatterPng=await get('model-download_plot','figure_3_600dpi.png');
    await fs.copyFile(scatterPng,path.join(out,'scatter_600dpi.png'));
    console.log('PASS browser: forest, Kaplan–Meier, ROC, box, and scatter PNG downloads');
  } catch(e) {
    const pages=b.contexts().flatMap(x=>x.pages());
    if(pages.length) {const frame=pages[0].frames().at(-1); console.error((await frame.locator("body").innerText().catch(()=>"" )).slice(0,6800));}
    throw e;
  } finally {await b.close();}
})().catch(e=>{console.error(e);process.exitCode=1;});
