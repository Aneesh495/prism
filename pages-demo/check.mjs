import { chromium } from "playwright";
import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";
const [file,url]=process.argv.slice(2),raw=await readFile(file,"utf8"),data=JSON.parse(raw);
const browser=await chromium.launch({headless:true});
try{for(const width of [1280,375]){
 const page=await browser.newPage({viewport:{width,height:800}});const errors=[];page.on("pageerror",e=>errors.push(String(e)));await page.goto(url);await page.locator("#edges button").first().waitFor();
 let previous=0;for(let i=0;i<32;i++){const mask=i^(i>>1),change=mask^previous;if(change)await page.locator('#edges button[data-bit="'+Math.log2(change)+'"]').click();
 const state=data.states[mask];assert.equal(await page.locator("#pairs").textContent(),String(state.reachable.length));
 const yes=await page.locator("td.yes").evaluateAll(xs=>xs.map(x=>x.dataset.pair).sort());assert.deepEqual(yes,state.reachable.map(x=>x.join(",")).sort());
 const before=new Set(data.states[previous].reachable.map(p=>p.join(","))),after=new Set(state.reachable.map(p=>p.join(",")));
 if(i>0)assert.equal(await page.locator("#delta").textContent(),[...after].filter(x=>!before.has(x)).length+" / "+[...before].filter(x=>!after.has(x)).length);
 previous=mask;}
 await page.locator("#reset").click();assert.equal(await page.locator("#pairs").textContent(),"1");assert.equal(await page.evaluate(()=>document.documentElement.scrollWidth<=innerWidth),true);
 const response=await page.request.get(new URL("capture.json",url).href);assert.equal(await response.text(),raw);assert.deepEqual(errors,[]);await page.close();
}console.log("32 actual native graph states, 31 insert/retract transitions, every relation cell, delta counters, reset, exact export and mobile verified.");}finally{await browser.close();}