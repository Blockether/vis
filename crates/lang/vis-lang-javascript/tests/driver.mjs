import {spawn} from 'node:child_process';
import {mkdtempSync, copyFileSync, writeFileSync, readFileSync, renameSync, rmSync, existsSync} from 'node:fs';
import {once} from 'node:events';
import assert from 'node:assert/strict';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {setTimeout as sleep} from 'node:timers/promises';
const dir=mkdtempSync(join(tmpdir(),'vis js '));
const file=name=>join(dir,name);
for (const name of ['core.mjs','resolve.mjs','cancel.cjs','nest.cjs']) copyFileSync('src/driver/'+name,file(name));
copyFileSync('src/driver.mjs',file('driver.mjs'));
const nest=process.argv.includes('--nest');
const cwd=nest?join(process.cwd(),'tests/fixtures/nest-app'):dir;
writeFileSync(file('profile.json'),JSON.stringify(nest?{kind:'nest',entry:join(cwd,'dist/main.js'),init:false}:null));
const start=performance.now();
const child=spawn(process.argv[2]||'node',[file('driver.mjs')],{cwd,env:{...process.env,VIS_LANG_RENDEZVOUS:dir},stdio:['pipe','inherit','inherit']});
const exit=once(child,'exit');
async function wait(name){
 const end=performance.now()+5000;
 while(!existsSync(file(name))){assert.equal(child.exitCode,null);assert.ok(performance.now()<end, name);await sleep(1)}
 return JSON.parse(readFileSync(file(name)));
}
let id=0;
function send(code,op='eval'){
 const req={op,id:'r'+(++id),code};writeFileSync(file('pending'),JSON.stringify(req));renameSync(file('pending'),file('request'));child.stdin.write('1\n');return req.id;
}
try {
 const {runtime,version,setup}=await wait('live');
 if(nest){
  assert.equal(setup.module,'AppModule');
  assert.equal((await wait(send("svc('GreeterService').greet('REPL')"))).value,"'Hello, REPL!'");
  assert.equal((await wait(send('get(GreeterService).initialized'))).value,'false');
  await wait(send('await app.init()'));
  assert.equal((await wait(send('get(GreeterService).initialized'))).value,'true');
  for(const name of ['Stamp','RequestContext'])assert.match((await wait(send(`svc('${name}')`))).exc,/use await resolve/);
 }
 const cold=performance.now()-start;
 await wait(send('const persisted: number = 40'));
 const times=[];
 for(let i=0;i<50;i++) {const then=performance.now();const res=await wait(send('persisted + 2'));assert.equal(res.value,'42',JSON.stringify(res));times.push(performance.now()-then)}
 times.sort((a,b)=>a-b);
 console.log({runtime,version,cold,median:times[25],p95:times[47]});
 assert.ok((await wait(send('throw new Error("test error")'))).exc.includes('test error'));
 const pending=send('await new Promise(()=>{})');await sleep(200);writeFileSync(file('interrupt'),'!');assert.ok((await wait(pending)).exc);
 assert.equal((await wait(send('persisted'))).value,'40');
 const cancelled=send('await new Promise(()=>{})');
 await sleep(100);
 writeFileSync(file('interrupt'),cancelled);
 const following=send('persisted + 1');
 assert.ok((await wait(cancelled)).exc);
 assert.equal((await wait(following)).value,'41');
 send('','stop');await Promise.race([exit,sleep(3000,null,{ref:false}).then(()=>assert.fail('stop'))]);assert.equal(child.exitCode,0);
}finally{if(child.exitCode===null)child.kill();rmSync(dir,{recursive:true,force:true})}
