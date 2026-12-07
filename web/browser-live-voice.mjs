// Exercise the real full gateway, microphone graph, engines and turn admission on loopback.
import assert from "node:assert/strict";
import { createHash, randomUUID } from "node:crypto";
import { mkdtemp, readFile, rm } from "node:fs/promises";
import { createServer, request } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { openBrowser } from "./chromium.mjs";
import { listen, refuseVoiceSocket, serveFull } from "./serve.mjs";

const wav = await readFile(process.env.VIS_WEB_PARAKEET_WAV);
assert.equal(createHash("sha256").update(wav).digest("hex"), "148b936b43ce7c546a866e64da059f0458aee2d65e617f16e9d94f06e8d99ed6");
// Render duration can change punctuation, but must not change any word.
const words = text => text.replace(/[,.!?]/g, "").toLowerCase();
const expected = "ask not what your country can do for you ask what you can do for your country";
const answer = "The gateway reads this local reply.";
const prompts = [];
const token = randomUUID();
const server = createServer(async (req, res) => {
  if (req.url === "/fixture.wav") return res.writeHead(200, { "Content-Type": "audio/wav" }).end(wav);
  if (!req.url.startsWith("/scripted/")) return serveFull(req, res);
  let body = "";
  for await (const chunk of req) body += chunk;
  prompts.push(JSON.parse(body).messages.filter(row => row.role === "user").at(-1)?.content);
  res.writeHead(200, { "Content-Type": "text/event-stream" });
  const row = { model: "fixture-chat", choices: [{ index: 0, delta: { content: answer }, finish_reason: "stop" }] };
  res.end(`data: ${JSON.stringify(row)}\n\ndata: [DONE]\n\n`);
});
refuseVoiceSocket(server);

// A real handshake reaches the origin and receives a typed refusal, not 101.
function socketRefusal(port, path, ticket) {
  return new Promise((resolve, reject) => {
    const pending = request({ host: "127.0.0.1", port, path, headers: {
      Connection: "Upgrade", Upgrade: "websocket", "Sec-WebSocket-Version": "13",
      "Sec-WebSocket-Key": "dGhlIHNhbXBsZSBub25jZQ==", "Sec-WebSocket-Protocol": `vis-voice.v1, vis-ticket.${ticket}`,
    } }, async response => {
      try {
        let text = "";
        for await (const chunk of response) text += chunk;
        resolve([response.statusCode, JSON.parse(text)]);
      } catch (error) { reject(error); }
    });
    pending.once("error", reject);
    pending.setTimeout(5000, () => pending.destroy(new Error("No WebSocket refusal.")));
    pending.end();
  });
}

const home = await mkdtemp(join(tmpdir(), "vis-browser-live-"));
let browser;
try {
  const port = await listen(server, 0);
  browser = await openBrowser(home, `http://127.0.0.1:${port}/`);
  const evaluate = (expression, gesture) => browser.evaluate(expression, gesture);
  async function until(expression, label, count = 900) {
    for (let i = 0; i < count; i++) {
      const out = await evaluate(expression);
      if (out) return out;
      if (await evaluate("globalThis.voiceError ?? null")) throw new Error(await evaluate("voiceError"));
      await sleep(200);
    }
    const events = await evaluate("globalThis.voiceEvents ?? []");
    throw new Error(`${label}: ${JSON.stringify(events)}`);
  }
  await evaluate(`(async () => {
    const { start } = await import('/page.js');
    await start(${JSON.stringify(token)}, true, { id:'fixture', endpoint:new URL('/scripted',location.href).href,
      style:'chat', model:'fixture-chat', key:'local-fixture' });
    globalThis.api = async (path, method='GET', value) => {
      const r = await fetch(path, { method, headers: { authorization: 'Bearer ${token}', 'x-vis-protocol':'24',
        'content-type':'application/json' }, body: value === undefined ? undefined : JSON.stringify(value) });
      return [r.status, await r.json()];
    };
    globalThis.prepareVoice = async () => {
      for (const path of ['/v1/voice/model?engine=parakeet-local','/v1/speech/model?engine=pocket-tts-local&voice_id=alba']) {
        await api(path,'POST',{});
        for (let i=0; i<1200; i++) {
          const [,model] = await api(path);
          if (model.status === 'ready') break;
          if (['failed','unavailable'].includes(model.status)) throw new Error(JSON.stringify(model));
          await new Promise(resolve => setTimeout(resolve,200));
        }
      }
      globalThis.prepared = true;
    };
    globalThis.voiceEvents = [];
    void prepareVoice().catch(e => { globalThis.voiceError = String(e); });
  })()`);
  await until("globalThis.prepared ?? false", "models not ready", 1500);
  const [capStatus, capabilities] = await evaluate("api('/v1/voice/live/capabilities')");
  assert.equal(capStatus, 200);
  assert.equal(capabilities.available, true, JSON.stringify(capabilities));
  assert.equal(capabilities.engines.asr.engine, "parakeet-local");
  assert.equal(capabilities.limits.sample_rate, 24_000);
  const [sessionStatus, session] = await evaluate(`api('/v1/sessions','POST',{title:'Browser live fixture'})`);
  assert.equal(sessionStatus, 201, JSON.stringify(session));
  const sid = session.id;
  assert.match(sid, /^[a-f0-9-]{36}$/);
  const root = `/v1/sessions/${sid}/voice/live`;
  const create = { schema: 1, client_id: randomUUID(), language: "en", privacy: "local_speech", muted: false };
  const [created, lease] = await evaluate(`api(${JSON.stringify(root)},'POST',${JSON.stringify(create)})`);
  assert.equal(created, 201, JSON.stringify(lease));
  assert.equal(lease.ticket.length, 43);
  assert.equal(lease.capabilities.engines.asr.engine, "parakeet-local");
  assert.equal((await evaluate(`api(${JSON.stringify(root)},'POST',${JSON.stringify(create)})`))[0], 409);
  const address = `${root}/${lease.voice_session_id}`;
  const [unavailable, reason] = await socketRefusal(port, `${address}/media`, lease.ticket);
  assert.equal(unavailable, 501);
  assert.equal(reason.error.type, "voice-media-unavailable");
  assert.equal((await evaluate(`api(${JSON.stringify(address)})`))[1].state.capture, "live");
  const foreign = `(async () => {
    const { port1, port2 } = new MessageChannel();
    const reply = new Promise((resolve, reject) => {
      const timer = setTimeout(() => reject(new Error('No reply to the wrong window.')), 5000);
      port1.onmessage = ({ data }) => { clearTimeout(timer); port1.close(); resolve(data.refused === true); };
    });
    const { attachVoicePort } = await import('/page.js');
    attachVoicePort({session:${JSON.stringify(sid)},voice:${JSON.stringify(lease.voice_session_id)},ticket:${JSON.stringify(lease.ticket)}},port2);
    return reply;
  })()`;
  assert.equal(await evaluate(`(async () => {
    const frame = document.createElement('iframe');
    const ready = new Promise(resolve => { frame.onload = resolve; });
    frame.src = '/';
    document.body.append(frame);
    try { await ready; return await frame.contentWindow.eval(${JSON.stringify(foreign)}); }
    finally { frame.remove(); }
  })()`), true);
  await evaluate(`(async () => {
    globalThis.lease = ${JSON.stringify(lease)};
    const context = new AudioContext();
    const resume = context.resume();
    const dest = context.createMediaStreamDestination();
    const speech = await context.decodeAudioData(await (await fetch('/fixture.wav')).arrayBuffer());
    // Firefox stops sending input blocks when a buffer source ends. Add silence
    // so the pinned 3.845-second clip crosses the first 4-second ASR window.
    const clip = context.createBuffer(1, speech.length + Math.ceil(speech.sampleRate / 2), speech.sampleRate);
    clip.copyToChannel(speech.getChannelData(0), 0);
    const { connectVoice } = await import('/voice-page.js');
    const createSource = context.createBufferSource.bind(context);
    context.createBufferSource = () => {
      const node = createSource();
      const start = node.start.bind(node);
      const stop = node.stop.bind(node);
      node.start = (...args) => {
        start(...args);
        const audio = node.buffer;
        if (audio !== clip) globalThis.played = { rate:audio.sampleRate, count:audio.length,
          signal:audio.getChannelData(0).some(sample => Math.abs(sample) > 0.001), started:context.currentTime };
      };
      node.stop = (...args) => {
        stop(...args);
        if (node.buffer !== clip) played.stopped = context.currentTime;
      };
      return node;
    };
    const { attachVoicePort } = await import('/page.js');
    function attach(ticket) {
      return new Promise(resolve => {
        const { port1,port2 } = new MessageChannel();
        port1.onmessage = ({ data }) => { port1.close(); resolve(data.refused === true); };
        attachVoicePort({session:${JSON.stringify(sid)},voice:lease.voice_session_id,ticket},port2);
      });
    }
    globalThis.tryVoiceTicket = attach;
    globalThis.attachVoice = async () => {
      await resume;
      globalThis.invalidRejected = await attach('a'.repeat(43));
      let stopScheduled = false;
      globalThis.voice = await connectVoice(lease, { stream:dest.stream, context, onEvent:event => {
        voiceEvents.push(event);
        if (event.state?.output === 'playing' && !stopScheduled) {
          stopScheduled = true;
          setTimeout(() => voice.stopSpeech(), 200);
        }
      } });
      globalThis.replayRejected = await attach(lease.ticket);
      globalThis.talk = () => {
        const pcm = context.createBufferSource();
        pcm.buffer = clip;
        pcm.connect(dest);
        if (!voice.startUtterance()) throw new Error('Could not start the utterance.');
        const start = context.currentTime + 0.1;
        globalThis.clipEnd = start + clip.duration;
        pcm.start(start);
      };
      globalThis.voiceContext = context;
      talk();
    };
    void attachVoice().catch(e => { globalThis.voiceError = String(e); });
  })()`, true);
  assert.equal(await until("globalThis.replayRejected ?? null", "ticket replay not rejected"), true);
  assert.equal(await evaluate("invalidRejected"), true);
  await until("voiceEvents.find(e=>e.type==='transcript'&&!e.final)??null", "no provisional transcript");
  await evaluate("voice.finishUtterance()");
  const final = await until("voiceEvents.find(e=>e.type==='transcript'&&e.final)??null", "no final transcript");
  assert.equal(words(final.text), expected);
  assert.ok(final.revision >= 2, JSON.stringify(final));
  assert.ok(await evaluate("voiceEvents.some(e=>e.type==='transcript'&&!e.final)"));
  const admitted = await until("voiceEvents.find(e=>e.type==='utterance.admitted')??null", "no admitted turn");
  assert.match(admitted.turn_id, /^[a-f0-9-]{36}$/);
  assert.equal(admitted.idempotency_key, `voice/${lease.voice_session_id}/${admitted.utterance_id}`);
  const stop = await until("voiceEvents.find(e=>e.type==='output.interrupted'&&e.abort==='acknowledged')??null", "no stop acknowledgement");
  assert.equal(stop.output_epoch, 0);
  const playback = await evaluate("globalThis.played ?? null");
  assert.equal(playback?.rate, 24_000, JSON.stringify(playback));
  assert.ok(playback.count > 24_000 && playback.signal && playback.stopped >= playback.started, JSON.stringify(playback));
  await evaluate("talk()");
  // Wait for the render clock, not a second buffer-ended event from the test stream.
  await until("voiceContext.currentTime >= clipEnd + 0.25", "second capture did not complete", 100);
  await evaluate("voice.finishUtterance()");
  await until("voiceEvents.filter(e=>e.type==='utterance.admitted').length === 2", "no second admitted turn");
  for (let i = 0; i < 100 && prompts.length < 2; i++) await sleep(100);
  const snapshot = await evaluate(`api(${JSON.stringify(address)})`);
  assert.equal(snapshot[0], 200);
  assert.equal(snapshot[1].receipts.length, 2);
  assert.equal(snapshot[1].state.output_epoch, 1);
  assert.equal(prompts.length, 2);
  assert.ok(prompts.every(content => words(JSON.stringify(content)).includes(expected)), JSON.stringify(prompts));
  const [deleted, close] = await evaluate(`api(${JSON.stringify(address)},'DELETE')`);
  assert.equal(deleted, 200);
  assert.deepEqual(close, { closed: true });
  await until("voiceEvents.find(e=>e.type==='session.closed')??null", "page did not see close");
  const [, closed] = await evaluate(`api(${JSON.stringify(address)})`);
  assert.equal(closed.state.capture, "off");
  assert.equal(closed.state.output_epoch, 2);
  await evaluate(`(async () => {
    // Lose the port just after a page attaches. An open microphone must
    // not depend on the Worker being alive to send session.closed. The
    // gateway end of the next channel says ready and then closes.
    const Channel = globalThis.MessageChannel;
    const stream = voiceContext.createMediaStreamDestination().stream;
    const { connectVoice } = await import('/voice-page.js');
    globalThis.MessageChannel = function () {
      globalThis.MessageChannel = Channel;
      const channel = new Channel();
      channel.port2.postMessage({event:{type:'session.ready',state:lease.state}});
      channel.port2.close();
      return channel;
    };
    try {
      await connectVoice({...lease, limits:{...lease.limits, heartbeat_ms:60, lease_ms:250}},
        {stream, context:voiceContext});
      globalThis.lostTrack = stream.getAudioTracks()[0];
    } finally { globalThis.MessageChannel = Channel; }
  })()`, true);
  await until("lostTrack.readyState === 'ended'", "the page kept the microphone after port loss", 20);
  await evaluate("voiceContext.close().then(()=>true)");
  console.log(`${browser.version}: one-use ticket, partial and final words, two real turns, 24 kHz playback, stop, close and port loss`);
} finally {
  await browser?.close();
  await new Promise(resolve => server.close(resolve));
  await rm(home, { recursive: true, force: true });
}
