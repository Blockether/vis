import { readWav } from "./wave.js";

// Call from a user action so that microphone permission and audio playback can start.
export async function connectVoice(lease, { stream, context, onEvent = () => {} } = {}) {
  const ownsAudio = !context;
  const sid = /^\/v1\/sessions\/([a-f0-9-]+)\/voice\/live\/([a-f0-9-]+)\/media$/.exec(lease.media_path ?? "");
  if (!sid || sid[2] !== lease.voice_session_id) throw new Error("Invalid live voice lease.");
  const controller = navigator.serviceWorker.controller;
  if (!controller) throw new Error("Start the browser gateway first.");
  const { port1: port, port2: peer } = new MessageChannel();
  const tracks = () => stream?.getTracks() ?? [];
  let capture, source, mute, audio, heartbeat, timeout, state = lease.state, id = 0, closed = false, capturing = false;
  let freshEpoch = state.output_epoch;
  let lastHeartbeat;
  const send = (type, fields) => { if (!closed) port.postMessage(JSON.stringify({ type, ...fields })); };
  function stopAudio() {
    if (!audio) return;
    const node = audio;
    audio = undefined;
    node.onended = null;
    node.stop();
    node.disconnect();
  }
  function close(notify = true) {
    if (closed) return;
    if (notify) send("session.end");
    closed = true;
    clearInterval(heartbeat);
    clearTimeout(timeout);
    removeEventListener("pagehide", onHide);
    navigator.serviceWorker.removeEventListener("controllerchange", onHide);
    stopAudio();
    port.close();
    capture?.port.close();
    source?.disconnect();
    capture?.disconnect();
    mute?.disconnect();
    for (const track of tracks()) track.stop();
    if (ownsAudio && context && context.state !== "closed") void context.close();
  }
  const onHide = () => close();
  async function play(data, bytes) {
    if (closed || freshEpoch !== data.output_epoch) return;
    stopAudio();
    const { rate, data: pcm } = readWav(bytes);
    if (rate !== lease.limits.sample_rate) throw new Error("Invalid playback rate.");
    const buffer = context.createBuffer(1, pcm.length, rate);
    buffer.copyToChannel(pcm, 0);
    const node = context.createBufferSource();
    node.buffer = buffer;
    node.onended = () => {
      if (audio !== node) return;
      audio = undefined;
      node.disconnect();
      send("playback.receipt", { output_epoch: data.output_epoch, segment_id: data.segment_id, played: pcm.length });
    };
    audio = node;
    node.connect(context.destination);
    node.start();
  }
  try {
    context ??= new AudioContext();
    await context.resume();
    stream ??= await navigator.mediaDevices.getUserMedia({ audio: { channelCount: 1, sampleRate: lease.limits.sample_rate }, video: false });
    for (const track of tracks()) track.addEventListener("ended", onHide, { once: true });
    await context.audioWorklet.addModule(new URL("./voice-worklet.js", import.meta.url));
    capture = new AudioWorkletNode(context, "vis-voice-capture", { numberOfInputs: 1, numberOfOutputs: 1,
      channelCount: 1, channelCountMode: "explicit", processorOptions: lease.limits });
    capture.onprocessorerror = onHide;
    capture.port.onmessage = ({ data }) => {
      if (closed) return;
      if (data instanceof ArrayBuffer) port.postMessage(data, [data]);
      else if (data.overflow) close();
      else if (data.end) {
        capturing = false;
        send("utterance.end", { capture_generation: data.generation, utterance_id: data.id });
      }
    };
    source = context.createMediaStreamSource(stream);
    mute = context.createGain();
    mute.gain.value = 0;
    source.connect(capture).connect(mute).connect(context.destination);
    addEventListener("pagehide", onHide, { once: true });
    navigator.serviceWorker.addEventListener("controllerchange", onHide, { once: true });
    await new Promise((resolve, reject) => {
      timeout = setTimeout(() => reject(new Error("The live voice page could not attach.")), 5_000);
      port.onmessageerror = onHide;
      port.onmessage = ({ data }) => {
        if (data.heartbeat) { lastHeartbeat = performance.now(); return; }
        if (data.credit) { capture.port.postMessage({ credit: true }); return; }
        if (data.refused) { reject(new Error("The live voice ticket is not valid for this page.")); return; }
        const event = data.event;
        if (!event || closed) return;
        if (event.type === "session.ready") {
          clearTimeout(timeout);
          lastHeartbeat = performance.now();
          heartbeat = setInterval(() => {
            if (performance.now() - lastHeartbeat >= lease.limits.lease_ms) close(false);
            else send("heartbeat");
          }, lease.limits.heartbeat_ms);
          resolve();
        }
        if (event.type === "session.closed") close(false);
        if (event.state) {
          if (state.capture_generation !== event.state.capture_generation) {
            capturing = false;
            capture.port.postMessage({ abort: true });
          }
          state = event.state;
          freshEpoch = Math.max(freshEpoch, state.output_epoch);
        }
        if (event.type === "local.audio") { void play(event, data.bytes).catch(onHide); return; }
        if (event.type === "output.interrupted" && event.abort === "requested") {
          freshEpoch = Math.max(freshEpoch, event.output_epoch + 1);
          stopAudio();
          port.postMessage(`stopped:${event.output_epoch}`);
        }
        onEvent(event);
      };
      controller.postMessage({ type: "vis-voice-attach", session: sid[1], voice: sid[2], ticket: lease.ticket }, [peer]);
    });
  } catch (error) {
    close(false);
    throw error;
  }
  return {
    startUtterance() {
      if (closed || capturing || state.capture !== "live") return false;
      const generation = state.capture_generation;
      capturing = true;
      send("utterance.start", { capture_generation: generation, utterance_id: ++id });
      capture.port.postMessage({ start: true, id, generation });
      return true;
    },
    finishUtterance() { if (capturing) capture.port.postMessage({ end: true }); },
    stopSpeech() {
      const epoch = state.output_epoch;
      freshEpoch = Math.max(freshEpoch, epoch + 1);
      stopAudio();
      send("output.interrupt", { output_epoch: epoch, reason: "stop_speech" });
    },
    close: () => close(),
  };
}
