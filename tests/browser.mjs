import assert from 'node:assert/strict';
import { createServer } from 'node:http';
import { readFile, mkdir } from 'node:fs/promises';
import { resolve, extname } from 'node:path';
import { chromium } from 'playwright';
const root=resolve('_site');
const types={'.html':'text/html','.js':'application/javascript','.css':'text/css','.json':'application/json','.wasm':'application/wasm','.svg':'image/svg+xml','.png':'image/png'};
let server;
let base=process.env.COURSE_TEST_URL;
if(!base){
 server=createServer(async(req,res)=>{
  try {
   let pathname=decodeURIComponent(new URL(req.url,'http://localhost').pathname).replace(/^\/clinical-data-science-in-r-course\//,'/');
   if(pathname.endsWith('/')) pathname+='index.html';
   const file=resolve(root,'.'+pathname);
   if(!file.startsWith(root+'/')) throw Error('invalid path');
   const body=await readFile(file); res.setHeader('Content-Type',types[extname(file)]||'application/octet-stream');res.end(body);
  }catch {res.statusCode=404;res.end('Not found');}
 });
 await new Promise(r=>server.listen(0,'127.0.0.1',r));
 base=`http://127.0.0.1:${server.address().port}/`;
}
const output=process.env.COURSE_SCREENSHOTS||'/tmp/clinical-course-browser';
await mkdir(output,{recursive:true});
const browser=await chromium.launch({headless:true,...(process.env.CHROMIUM_PATH?{executablePath:process.env.CHROMIUM_PATH}:{})});
const errors=[];
try {
 const page=await browser.newPage({colorScheme:'dark',viewport:{width:1440,height:1000}});
 page.on('pageerror',e=>errors.push(e.message));
 page.on('response',r=>{if(r.url().startsWith(base)&&r.status()>=400) errors.push(`${r.status()} ${r.url()}`)});
 const chooseMode = async mode => {
   await page.locator('#dropdown-lightswitch').click();
   await page.locator('[data-bs-theme-value="'+mode+'"]').click();
   assert.equal(await page.locator('[data-bs-theme-value="'+mode+'"]').getAttribute('aria-pressed'),'true');
 };
 await page.goto(base);await page.evaluate(()=>document.fonts.ready);
 assert.equal(await page.locator('.hero h1').innerText(),'Clinical Data Science in R');
 assert.ok(await page.locator('body').evaluate(el=>el.classList.contains('quarto-dark')), 'Auto follows the initial dark preference');
 await chooseMode('auto');
 await page.emulateMedia({colorScheme:'light'});
 await page.waitForFunction(()=>document.body.classList.contains('quarto-light'));
 await chooseMode('light');
 assert.ok(await page.locator('body').evaluate(el=>el.classList.contains('quarto-light')), 'Explicit toggle selects light');
 await page.reload();
 assert.ok(await page.locator('body').evaluate(el=>el.classList.contains('quarto-light')), 'Explicit light preference survives reload');
 await chooseMode('dark');
 await page.reload();
 assert.ok(await page.locator('body').evaluate(el=>el.classList.contains('quarto-dark')), 'Explicit dark preference survives reload');
 await page.evaluate(()=>localStorage.setItem('quarto-color-scheme','dark'));
 await page.reload();
 assert.ok(await page.locator('body').evaluate(el=>el.classList.contains('quarto-dark')), 'The explicit mode survives a stale sentinel');
 assert.equal(await page.evaluate(()=>document.documentElement.classList.contains('quarto-dark')), false, 'Theme classes belong to the body');

 assert.equal(await page.locator('img').evaluateAll(imgs=>imgs.filter(i=>!i.complete||i.naturalWidth===0).length),0);
 await page.screenshot({path:output+'/desktop-home.png',fullPage:true});
 await page.goto(base+'overview.html');
 await page.waitForFunction(()=>document.querySelectorAll('.tutorial-card').length===22);
 assert.equal(await page.locator('#tutorial-network canvas').count(),1);
 await page.screenshot({path:output+'/desktop-network.png',fullPage:true});
 const part=page.locator('#topic-filter-bar button').first();
 await part.click();
 await page.waitForFunction(()=>document.querySelectorAll('.tutorial-card').length===5);
 assert.match(page.url(),/topics=/);
 await page.reload();
 await page.waitForFunction(()=>document.querySelectorAll('.tutorial-card').length===5);
 await page.locator('#filter-reset').click();
 await page.waitForFunction(()=>document.querySelectorAll('.tutorial-card').length===22);
 await page.locator('#overview-search').fill('diagnostic');
 await page.waitForFunction(()=>{const n=document.querySelectorAll('.tutorial-card').length;return n>0&&n<22});
 assert.equal(await page.locator('#search-status').innerText(),'');
 await page.locator('#filter-reset').click();
 await page.locator('#heatmap-wrapper summary').click();
 await page.locator('#heatmap svg').waitFor({state:'visible'});
 await page.evaluate(()=>window.scrollTo(0,0));
 await chooseMode('light');
 await page.screenshot({path:output+'/desktop-network-alternate-theme.png',fullPage:true});
 await page.locator('.tutorial-card h3 a').first().click();
 assert.match(page.url(),/\/(lessons|exercises)\//);
 await page.locator('h1').waitFor({state:'visible'});
 assert.equal(await page.locator('h1').count(),1);
 await page.setViewportSize({width:390,height:844});
 await page.goto(base+'overview.html');
 await page.waitForFunction(()=>document.querySelectorAll('.tutorial-card').length===22);
 assert.ok(await page.locator('#all-tutorials-nav').isVisible());
 await page.screenshot({path:output+'/mobile-network.png',fullPage:true});
 assert.ok(await page.evaluate(()=>document.documentElement.scrollWidth<=innerWidth+1),'Mobile overview overflows');
 await page.screenshot({path:output+'/mobile-network.png',fullPage:true});
 await page.goto(base);
 assert.ok(await page.evaluate(()=>document.documentElement.scrollWidth<=innerWidth+1),'Mobile home overflows');
 await page.screenshot({path:output+'/mobile-home.png',fullPage:true});
 await page.locator('.navbar-toggler').click();
 await page.locator('#navbarCollapse').waitFor({state:'visible'});
 assert.equal(await page.locator('.navbar-toggler').getAttribute('aria-expanded'),'true');
 await page.locator('#navbarCollapse a[href$="overview.html"]').click();
 await page.locator('#tutorial-list .tutorial-card').first().waitFor({state:'visible'});
 // Verify rendered text/background pairs, including mid-luminance topic colours.
 for (const mode of ['light', 'dark']) {
  await page.goto(base+'overview.html');
  await page.waitForFunction(()=>document.querySelectorAll('.tutorial-card').length===22);
  if (!await page.evaluate(m=>document.body.classList.contains('quarto-'+m), mode)) {
   await chooseMode(mode);
  }
  await page.waitForFunction(m=>document.body.classList.contains('quarto-'+m), mode);
  const checkContrast = async selector => {
   const pairs = await page.locator(selector).evaluateAll(elements=>elements.map(el=>{
    const css=getComputedStyle(el);
    return {label:el.textContent,foreground:css.color,background:css.backgroundColor};
   }));
   assert.ok(pairs.length>0, 'Expected visible topic labels');
   const luminance = colour => {
    const rgb=colour.match(/[\d.]+/g).slice(0,3).map(Number).map(v=>v/255);
    return rgb.map(v=>v<=0.04045?v/12.92:((v+0.055)/1.055)**2.4)
      .reduce((sum,v,i)=>sum+v*[0.2126,0.7152,0.0722][i],0);
   };
   for (const pair of pairs) {
    const values=[luminance(pair.foreground),luminance(pair.background)].sort((a,b)=>a-b);
    const contrast=(values[1]+0.05)/(values[0]+0.05);
    assert.ok(contrast>=4.5, `${mode}: ${pair.label} contrast ${contrast} is below 4.5`);
   }
  };
  await checkContrast('.topic-pill');
  await page.locator('#overview-search').fill('W');
  await page.locator('.autocomplete-pill').first().waitFor({state:'visible'});
  await checkContrast('.autocomplete-pill');
 }
 assert.deepEqual(errors,[]);
 console.log('Browser checks passed: desktop/mobile, both themes, network, filters, URL restore, search, heatmap, navigation, no broken images or runtime errors.');
}finally{await browser.close();if(server)await new Promise(r=>server.close(r));}
