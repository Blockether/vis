// One runtime per project. A byte on stdin announces a new request. Rename publishes a complete message.
import fs from 'node:fs';
import readline from 'node:readline';
import path from 'node:path';
import { createRequire } from 'node:module';
import { Worker } from 'node:worker_threads';
import { createRepl, errorText } from './core.mjs';
const dir = process.env.VIS_LANG_RENDEZVOUS;
const file = name => path.join(dir, name);
const require = createRequire(import.meta.url);
const repl = createRepl({signals: process.platform !== 'win32', outside: process.stderr.write.bind(process.stderr)});
const profile = JSON.parse(fs.readFileSync(file('profile.json'), 'utf8'));
let since = Date.now(), busy = true;
const publish = (name, data) => {
  fs.writeFileSync(file(name+'.tmp'), JSON.stringify(data), {flag:'wx'});
  fs.renameSync(file(name+'.tmp'), file(name));
};
const close = () => { fs.rmSync(file('live'), {force:true}); process.exit(0); };
const idle = Number(process.env.VIS_LANG_IDLE_S || 900);
if (idle > 0) setInterval(() => {
  if (!busy && Date.now()-since > idle*1000) close();
}, Math.max(50, Math.min(60000, idle*100))).unref();
const interrupt = () => repl.interrupt('interrupted');
process.on('SIGINT', interrupt);
// A synchronous evaluation can block the main loop. Node's REPL breaks
// on SIGINT only if the handler is removed while it enters the evaluator.
if (process.platform !== 'win32') {
  const watcher = new Worker(`
    const fs = require('node:fs');
    const dir = process.env.VIS_LANG_RENDEZVOUS;
    fs.watch(dir, (_, name) => {
      if (name !== 'interrupt') return;
      try {fs.unlinkSync(dir+'/interrupt')} catch {return}
      process.kill(process.pid,'SIGINT');
    });`, {eval:true});
  watcher.unref();
}
async function read() {
  if (busy) return;
  let req;
  try { req = JSON.parse(fs.readFileSync(file('request'), 'utf8')); }
  catch (e) { if (e.code==='ENOENT') return; throw e; }
  fs.unlinkSync(file('request'));
  if (req.op === 'stop') return close();
  busy = true;
  since = Date.now();
  try {
    if (req.op === 'ping') return publish(req.id, {runtime:repl.runtime, version:repl.version});
    let evaluation;
    process.off('SIGINT', interrupt);
    try { evaluation = repl.evaluate(req.code); } finally { process.on('SIGINT', interrupt); }
    publish(req.id, await evaluation);
  } catch(e) { publish(req.id, {exc:errorText(e)}); }
  finally { busy = false; since = Date.now(); setImmediate(read); }
}
const input = readline.createInterface({input:process.stdin,crlfDelay:Infinity});
input.on('line', read);
input.on('close', close);
if (process.platform === 'win32') fs.watch(dir, (_,name) => {
  if (process.platform === 'win32' && name === 'interrupt' && fs.existsSync(file(name))) {
    fs.unlinkSync(file(name)); interrupt();
  }
});
try {
  const setup = profile?.kind === 'nest' ? await require('./nest.cjs').start(profile) : {};
  publish('live', {runtime:repl.runtime, version:repl.version, setup});
  busy = false;
  read();
} catch(e) { publish('failed', {exc:errorText(e)}); process.exit(1); }
