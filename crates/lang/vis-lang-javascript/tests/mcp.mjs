// Exercise the installed native worker, not a mock host. Run with an isolated VIS_HOME.
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {createInterface} from 'node:readline';
import {mkdirSync, mkdtempSync, readFileSync, writeFileSync, rmSync} from 'node:fs';
import {join, resolve} from 'node:path';
import {tmpdir} from 'node:os';
assert.ok(process.env.VIS_HOME, 'Set VIS_HOME to a test installation');
const cwd=mkdtempSync(join(tmpdir(),'js worker '));
mkdirSync(join(cwd,'unrecognized','.git'),{recursive:true});
const child=spawn('vis-agent',['mcp','serve','--db',resolve(process.env.VIS_HOME,'probe.db')],{cwd,stdio:['pipe','pipe','inherit']});
const lines=createInterface({input:child.stdout})[Symbol.asyncIterator]();
const send=v=>child.stdin.write(JSON.stringify({jsonrpc:'2.0',...v})+'\n');
let next=0;
async function call(method,params={}){
 const id=++next;send({id,method,params});
 for(;;){const line=await lines.next();assert.ok(!line.done,'MCP disconnected');const m=JSON.parse(line.value);if(m.id!==id)continue;assert.ifError(m.error);return m.result;}
}
async function run(code){
 const result=await call('tools/call',{name:'py3',arguments:{code}});
 assert.equal(result.isError,false,JSON.stringify(result));console.log(result.content[0].text);
}
const timer=setTimeout(()=>child.kill(),120000);
try{
 await call('initialize',{protocolVersion:'2025-06-18',capabilities:{},clientInfo:{name:'js-worker-test',version:'1'}});
 send({method:'notifications/initialized'});
 assert.ok((await call('tools/list')).tools.some(t=>t.name==='py3'));
 await run(`assert (await js.repl_status(cwd='unrecognized'))['state']=='stopped'
report=await js.check(cwd='unrecognized')
assert not report['is_clean']
assert any(d['message']=='No project checks ran' for d in report['diagnostics']),report
assert isinstance(report['text'],str) and report['text'].strip(),report
assert (await js.repl_status(cwd='unrecognized'))['state']=='stopped'`);
 if(process.platform!=='win32'){
 const project=join(cwd,'checks');
 const tools=join(project,'node_modules','.bin');
 mkdirSync(tools,{recursive:true});
 writeFileSync(join(project,'package.json'),'{}');
 writeFileSync(join(project,'tsconfig.json'),'{}');
 writeFileSync(join(tools,'biome'),`#!/usr/bin/env node
if (process.argv.slice(2).join(' ') !== 'lint --reporter=json .') process.exit(2);
console.log(JSON.stringify({summary:{unchanged:1},diagnostics:[{category:'lint/suspicious/noDebugger',severity:'warning',description:'Unexpected debugger statement',location:{path:{file:'a.js'},span:[0,8],sourceCode:'debugger;'}}]}));
`,{mode:0o755});
 writeFileSync(join(project,'.oxlintrc.json'),'{}');
 writeFileSync(join(tools,'oxlint'),`#!/usr/bin/env node
if (process.argv.slice(2).join(' ') !== '--format=json --ignore-pattern=node_modules') process.exit(2);
console.log(JSON.stringify({diagnostics:[{message:'Empty file',code:'unicorn(no-empty-file)',severity:'warning',filename:'c.js',labels:[]}],number_of_files:1}));
`,{mode:0o755});
 writeFileSync(join(tools,'tsc'),`#!/usr/bin/env node
if (!process.argv.includes('--noEmit') || !process.argv.includes('--tsBuildInfoFile')) process.exit(1);
console.log('b.ts(3,4): error TS2322: type mismatch');
console.log('Files: 1');
process.exitCode=2;
`,{mode:0o755});
 await run(`report=await js.check(cwd='checks')
assert report['files']==1 and report['errors']==1 and report['warnings']==2,report
assert {d['rule'] for d in report['diagnostics']}=={'lint/suspicious/noDebugger','unicorn/no-empty-file','TS2322'},report
assert isinstance(report['text'],str) and report['text'].strip(),report
print(report['text'])`);
 // Without Oxlint, a configured ESLint does the lint work.
 rmSync(join(project,'.oxlintrc.json'));
 writeFileSync(join(project,'eslint.config.mjs'),'export default [];');
 writeFileSync(join(tools,'eslint'),`#!/usr/bin/env node
if (process.argv.slice(2).join(' ') !== '--format json .') process.exit(2);
console.log(JSON.stringify([{filePath:process.cwd()+'/a.js',messages:[{severity:1,line:1,column:2,ruleId:'no-unused-vars',message:'unused'}]}]));
`,{mode:0o755});
 await run(`report=await js.check(cwd='checks')
assert report['errors']==1 and report['warnings']==2,report
assert {d['rule'] for d in report['diagnostics']}=={'lint/suspicious/noDebugger','no-unused-vars','TS2322'},report`);
 await run(`assert (await js.repl_stop(cwd='checks'))['state']=='stopped'`);
 const sourceFile=join(project,'input.ts');
 const original='let a=1;';
 const formatted='let a = 1;';
 writeFileSync(sourceFile,original);
 writeFileSync(join(project,'.prettierrc'),'{}');
 writeFileSync(join(tools,'prettier'),`#!/usr/bin/env node
const [flag, file, ...rest] = process.argv.slice(2);
if (flag !== '--stdin-filepath' || !file.endsWith('.ts') || rest.length) process.exit(2);
process.stdout.write(require('node:fs').readFileSync(0,'utf8').replace('a=1','a = 1'));
`,{mode:0o755});
 await run(`report=await js.format(cwd='checks',paths=['input.ts'],dry=True)
assert report['changed']==['input.ts'] and not report['is_written'],report
report=await js.format(cwd='checks',source='let a=1;',filename='input.ts')
assert report['source']=='let a = 1;' and not report['is_written'],report
report=await js.format(cwd='checks',source='',filename='input.ts')
assert report['source']=='' and not report['is_written'],report
for args in ({}, {'paths':[]}, {'paths':['input.ts','missing.ts']},
             {'paths':'input.ts','write':False}, {'paths':'input.ts','is_written':False},
             {'paths':'input.ts','dry':'false'}, {'paths':'input.ts','source':''}):
    try:
        await js.format(cwd='checks',**args)
    except Exception:
        pass
    else:
        raise AssertionError(args)`);
 assert.equal(readFileSync(sourceFile,'utf8'),original);
 await run(`report=await js.format(cwd='checks',paths='input.ts')
assert report['changed']==['input.ts'] and report['is_written'],report`);
 assert.equal(readFileSync(sourceFile,'utf8'),formatted);
 }
 for(const runtime of process.argv.slice(2)){
 assert.ok(['node','bun'].includes(runtime));
 const project = join(cwd,runtime);
 mkdirSync(project);
 writeFileSync(join(project,'package.json'),JSON.stringify(runtime==='bun' ? {packageManager:'bun@1.4.5'} : {}));
 const sample = runtime==='bun' ? `require('bun:test').test` : `require('node:test')`;
 const fixture = n=>writeFileSync(join(project,'one.test.js'),`${sample}('two',()=>require('node:assert').equal(1+1,${n}));`);
 fixture(2);
 await run(`report=await js.run_tests(cwd='${runtime}',runtime='${runtime}',paths='one.test.js',keyword='two')
assert report['is_passed'] and report['passed']==1,report
assert isinstance(report['text'],str) and report['text'].strip(),report
print('${runtime} test ms',report['duration_ms'])`);
 fixture(3);
 await run(`report=await js.run_tests(cwd='${runtime}',runtime='${runtime}')
assert not report['is_passed'] and report['failed']==1 and report['failures'],report
print(report['failures'][0]['test'])`);
 await run(`assert (await js.repl_status(cwd='${runtime}'))['state'] in ('warming','ready')
await js.repl_eval(cwd='${runtime}',code='const kept: number=40')
assert (await js.repl_start(cwd='${runtime}',runtime='${runtime}'))['state']=='ready'
print('started ${runtime}')`);
 await run(`import time,statistics
assert (await js.repl_start(cwd='${runtime}'))['state']=='ready'
times=[]
for i in range(20):
 start=time.monotonic()
 result=await js.repl_eval(cwd='${runtime}',code='kept+2')
 times.append((time.monotonic()-start)*1000)
 assert result['value']=='42',result
 assert '42' in result['text'],result
print('median ms',statistics.median(times))
assert (await js.repl_eval(cwd='${runtime}',code='await new Promise(()=>{})',timeout=0.25))['error']
assert (await js.repl_eval(cwd='${runtime}',code='kept'))['value']=='40'
assert (await js.repl_eval(cwd='${runtime}',code='while(true){}',timeout=0.25))['error']
assert (await js.repl_eval(cwd='${runtime}',code='kept'))['value']=='40'
assert (await js.repl_stop(cwd='${runtime}'))['state']=='stopped'
assert (await js.repl_status(cwd='${runtime}'))['state']=='stopped'`);
 }
}finally{clearTimeout(timer);child.stdin.end();rmSync(cwd,{recursive:true,force:true})}
