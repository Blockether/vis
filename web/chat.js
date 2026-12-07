import { openEvents, start } from "./page.js";
import * as host from "./config.js";
import { forgetCredential, loadCredential, saveCredential } from "./credentials.js";

export function attachChat(token) {
  const settings = document.querySelector("#provider");
  const chat = document.querySelector("#chat");
  const status = document.querySelector("#chat-status");
  const reply = document.querySelector("#reply");
  const send = chat.querySelector('button[type="submit"]');
  const cancel = document.createElement("button");
  cancel.type = "button";
  cancel.name = "cancel";
  cancel.textContent = "Cancel turn";
  cancel.disabled = true;
  chat.append(cancel);
  const defaultProfile = host.chatProfile?.(location);
  for (const name of ["id", "model", "endpoint", "style", "relay"]) {
    if (defaultProfile?.[name] !== undefined) settings.elements[name].value = defaultProfile[name];
  }
  const data = () => Object.fromEntries(new FormData(settings));
  function provider(fields) {
    const selected = { id:fields.id.trim(), model:fields.model.trim(), endpoint:fields.endpoint.trim(), style:fields.style, relay:fields.relay.trim() };
    if (defaultProfile && Object.keys(selected).every(name => selected[name] === (defaultProfile[name] ?? ""))) {
      selected.runtime = defaultProfile.runtime;
      selected.project = defaultProfile.project;
      selected.extensions = defaultProfile.extensions;
    }
    return selected;
  }
  async function call(path, method = "GET", body, accept = "application/json") {
    const open = accept === "text/event-stream" ? openEvents : fetch;
    const response = await open(path,{method,signal:AbortSignal.timeout(180_000),
      headers:{authorization:`Bearer ${token}`,"x-vis-protocol":"24",accept,
        ...(body === undefined ? {} : {"content-type":"application/json"})},
      body:body === undefined ? undefined : JSON.stringify(body)});
    if (!response.ok) throw new Error(`Gateway returned HTTP ${response.status}.`);
    return response;
  }
  let sid, base, activeTurn;
  async function refreshTranscript() {
    const transcript = await (await call(`${base}/transcript`)).json();
    reply.textContent = transcript.turns.flatMap(turn =>
      (turn.content ?? []).map(part => part.markdown ?? part.text).filter(Boolean)).join("\n\n");
  }
  settings.querySelector("fieldset").disabled = false;
  settings.onsubmit = async event => {
    event.preventDefault();
    const fields = data();
    const selected = provider(fields);
    settings.querySelector("fieldset").disabled = true;
    try {
      // Bind the saved session to the provider profile without storing a key or URL.
      const digest = new Uint8Array(await crypto.subtle.digest("SHA-256",
        new TextEncoder().encode(JSON.stringify(selected))));
      const sessionKey = "vis-chat-" + Array.from(digest, byte => byte.toString(16).padStart(2, "0")).join("");
      if (!selected.relay) {
        selected.key = fields.key || await loadCredential(selected) || "";
        if (fields.remember && fields.key) await saveCredential(selected, fields.key);
      }
      settings.elements.key.value = "";
      await start(token,true,selected);
      sid = sessionStorage.getItem(sessionKey);
      if (!sid) {
        const created = await call("/v1/sessions","POST",{title:"Browser chat",channel:"api"});
        sid = (await created.json()).id;
        sessionStorage.setItem(sessionKey, sid);
      }
      base = `/v1/sessions/${encodeURIComponent(sid)}`;
      await refreshTranscript();
      chat.hidden = false;
      document.querySelector("#health").disabled = true;
      status.textContent = "Ready.";
      chat.elements.request.focus();
    } catch (error) {
      settings.elements.key.value = "";
      status.textContent = error.message;
      settings.querySelector("fieldset").disabled = false;
    }
  };
  settings.querySelector("#forget").onclick = async () => {
    try { await forgetCredential(provider(data())); status.textContent = "Saved key removed."; }
    catch { status.textContent = "Cannot remove the saved key."; }
  };
  cancel.onclick = async () => {
    const turn = activeTurn;
    if (!turn) return;
    cancel.disabled = true;
    try { await call(`${base}/turns/${turn}/cancel`, "POST"); }
    catch (error) {
      if (activeTurn === turn) {
        status.textContent = error.message;
        cancel.disabled = false;
      }
    }
  };
  chat.onsubmit = async event => {
    event.preventDefault();
    const request = chat.elements.request.value.trim();
    if (!request || send.disabled) return;
    send.disabled = true;
    status.textContent = "Waiting for a reply…";
    try {
      const queued = await call(`${base}/turns`,"POST",{request});
      const { turn_id } = await queued.json();
      activeTurn = encodeURIComponent(turn_id);
      cancel.disabled = false;
      const stream = await call(`/v1/events?sids=${encodeURIComponent(sid)}&replay=full`,"GET",undefined,"text/event-stream");
      const readTurn = async () => (await (await call(`${base}/turns/${activeTurn}`)).json()).status;
      const terminal = await waitForTurn(stream.body, turn_id, readTurn);
      await refreshTranscript();
      status.textContent = terminal;
      chat.elements.request.value = "";
    } catch (error) {
      status.textContent = error.message;
    } finally {
      activeTurn = undefined;
      cancel.disabled = true;
      send.disabled = false;
    }
  };
}

export async function waitForTurn(body, id, readTurn) {
  const reader = body.pipeThrough(new TextDecoderStream()).getReader();
  try {
    let buffer = "";
    for (;;) {
      const {value,done} = await reader.read();
      if (done) throw new Error("The event stream ended before the reply.");
      buffer += value;
      for (let at; (at = buffer.indexOf("\n\n")) >= 0;) {
        const line = buffer.slice(0,at).split("\n").find(line=>line.startsWith("data: "));
        buffer = buffer.slice(at+2);
        if (!line) continue;
        const event = JSON.parse(line.slice(6));
        if (event.turn_id === id && ["turn.completed","turn.failed","turn.cancelled"].includes(event.type)) return event.type;
        if (event.type === "event.elided" && event.event_type === "replay") {
          const status = await readTurn();
          if (["completed", "failed", "cancelled", "suspended", "error", "sent"].includes(status)) return `turn.${status}`;
        }
      }
      if (buffer.length > 1024 * 1024) throw new Error("The event is too large.");
    }
  } finally { await reader.cancel().catch(() => {}); reader.releaseLock(); }
}
