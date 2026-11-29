const assert=require('node:assert/strict');
const {chromium}=require('playwright-core');
(async()=>{
 const browser=await chromium.launch({executablePath:process.env.CHROMIUM_PATH,args:['--no-sandbox','--disable-dev-shm-usage','--disable-gpu']});
 try{
 const page=await browser.newPage({viewport:{width:360,height:740}});
 page.on('pageerror',e=>console.error(e.message));
 await page.goto('http://127.0.0.1:'+(process.env.PICK_FIXTURE_PORT||'17953'));
 await page.locator('#game-players').waitFor({state:'attached',timeout:9000}).catch(async e=>{console.log(await page.locator('body').innerText());throw e});
 await page.waitForFunction(()=>Number(document.querySelector('#reads').textContent)>=2);
 const reads=await page.locator('#reads').innerText();
 await page.evaluate(()=>$('#game-players')[0].selectize.setValue(['p1','p2']));
 await page.getByText('2 of 3 selected').waitFor();
 assert.equal(await page.getByRole('button',{name:'Save entry'}).isDisabled(),true);
 await page.evaluate(()=>$('#game-players')[0].selectize.setValue(['p1','p2','p3']));
 await page.getByText('3 of 3 selected').waitFor();
 assert.equal(await page.locator('#reads').innerText(),reads);
 await page.getByRole('button',{name:'Save entry'}).click();
 await page.getByText(/Saved entry/).waitFor();
 await page.evaluate(()=>$('#game-round')[0].selectize.setValue('r3'));
 await page.getByText('Round setup',{exact:true}).waitFor();
 await page.getByRole('button',{name:'Copy last round'}).click();
 await page.getByText('3 eligible players',{exact:true}).waitFor();
 assert.equal(await page.locator('#game-override').inputValue(),'3');
 await page.getByText('3 eligible players',{exact:true}).click();
 assert.equal(await page.evaluate(()=>document.documentElement.scrollWidth<=innerWidth),true);
 await page.getByRole('button',{name:'Publish round'}).click();
 await page.getByText('0 of 3 selected').waitFor();
 await page.evaluate(()=>$('#game-round')[0].selectize.setValue('r1'));
 await page.getByRole('button',{name:'Copy result'}).waitFor();
 assert.match(await page.locator('#game-results').innerText(),/other\s*·\s*No pick/);
 console.log('PASS 360px picker, confirmed entry, copied clubs/exclusion/count, preview, publication and no horizontal overflow');
 }finally{await browser.close()}
})().catch(e=>{console.error(e.message);process.exitCode=1});
