// One private loopback peer. A native test gateway can own the execution.
import assert from "node:assert/strict";
import { createHash } from "node:crypto";

export function addRuntimeFixture(server, expectedOrigin, golden = false, native) {
  const calls = [];
  const closed = new Set();
  const results = new Map();
  let count = 0;
  server.on("upgrade", (req,socket) => {
    if (req.url !== "/runtime" || req.headers.origin !== expectedOrigin() ||
        req.headers["sec-websocket-protocol"] !== "vis-runtime.v1" || (native && !native.authorize(req))) { socket.end("HTTP/1.1 403 Forbidden\r\n\r\n"); return; }
    const connection = ++count;
    const stop = new AbortController();
    socket.on("close", () => { closed.add(connection); stop.abort(); });
    socket.on("error", () => socket.destroy());
    const accept = createHash("sha1").update(req.headers["sec-websocket-key"] + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11").digest("base64");
    socket.write(`HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Protocol: vis-runtime.v1\r\nSec-WebSocket-Accept: ${accept}\r\n\r\n`);
    let buffer = Buffer.alloc(0), asking, sessionId, running;
    function send(value) {
      const text = Buffer.from(JSON.stringify(value));
      const header = text.length < 126 ? Buffer.from([129,text.length]) : Buffer.from([129,126,text.length>>8,text.length&255]);
      socket.write(Buffer.concat([header,text]));
    }
    socket.on("data", chunk => {
      buffer = Buffer.concat([buffer,chunk]);
      try {
        while (buffer.length >= 2) {
          assert.ok(buffer[1] & 128);
          assert.ok(buffer[0] & 128);
          const kind = buffer[0] & 15;
          let size = buffer[1] & 127;
          let start = 2;
          if (size === 126) {
            if (buffer.length < 4) return;
            size = buffer.readUInt16BE(2); start = 4;
          }
          assert.ok(size < 4096);
          if (buffer.length < start + 4 + size) return;
          const data = buffer.subarray(start+4,start+4+size);
          for (let i=0;i<size;i++) data[i] ^= buffer[start+(i&3)];
          buffer = buffer.subarray(start+4+size);
          if (kind === 8) { socket.end(Buffer.concat([Buffer.from([136,size]),data])); return; }
          assert.equal(kind,1);
          const req = JSON.parse(data.toString());
          calls.push([connection,req]);
          let value;
          if (req.op === "hello") {
            assert.equal(req.protocol_version,1);
            assert.equal(req.role,"session");
            value = {protocol_version:1,capabilities:["session_context",
              ...(native ? ["browser_direct_context"] : []),
              ...(golden ? ["format_source"] : ["browser_input_views","browser_council","browser_goals"])]};
          } else if (req.op === "bind_data") {
            assert.deepEqual(Object.keys(req.slots),["session_context"]);
            const {session,filesystem_roots} = req.slots.session_context;
            assert.deepEqual(filesystem_roots,[]);
            assert.ok(session.id && (!sessionId || sessionId === session.id));
            sessionId = session.id;
            if (!(native && Object.keys(session).length === 1)) {
              assert.equal(session.env.host.type,"browser");
              assert.ok(Number.isInteger(session.turn) && session.turn >= 1);
            }
            value = {};
          } else if (req.op === "bind_tools") {
            assert.deepEqual(req.add,[]); assert.deepEqual(req.remove,[]); value = [];
          } else if (req.op === "format_source" && golden) {
            assert.equal(req.source,"print(6 * 7)");
            value = {source: req.source + "\n"};
          } else if (req.op === "eval") {
            if (req.source === "hold fixture runtime") continue;
            if (req.source === "open fixture input") {
              asking = {id:req.id,source:req.source};
              send({id:900,op:"host_call",call:"input-fixture",service:"hitl.ask",payload:{title:"Fixture question",
                nodes:[{id:"answer",name:"answer",type:"plaintext",label:"Answer",is_required:true}]}});
              continue;
            }
            if (["spawn browser child","report browser child"].includes(req.source)) {
              asking = {id:req.id,source:req.source};
              const spawn = req.source === "spawn browser child";
              send({id:900,op:"host_call",call:"council-fixture",service:spawn ? "council.run" : "council.result",
                payload:spawn ? {tasks:[{task:"Browser delegated fixture.",role:"verify",iteration_budget:4}]} :
                  {text:"Browser verification passed.",outcome:"passed"}});
              continue;
            }
            if (req.source === "complete browser goal") {
              asking = {id:req.id,source:req.source};
              send({id:900,op:"host_call",call:"goal-fixture",service:"update_goal",payload:{status:"complete"}});
              continue;
            }
            if (native?.evaluate) {
              assert.ok(sessionId && !running);
              running = native.evaluate(sessionId,req.source,stop.signal);
              void running.then(result => {
                running = undefined;
                if (!socket.destroyed) send({id:req.id,value:{settled:true,stdout:result.is_error ? "" : result.result,
                  ...(result.is_error ? {error:{code:"evaluation-error",message:result.result}} : {})}});
              },() => socket.destroy());
              continue;
            }
            assert.equal(req.source,golden ? "print(6 * 7)" : "return fixture value");
            value = {stdout:golden ? "42\n" : "Scripted runtime output",settled:true};
          } else if (req.id === 900 && asking) {
            if (asking.source === "open fixture input") {
              assert.equal(req.value.reason,"submitted");
              assert.equal(req.value.values.answer,"private fixture answer");
            } else if (asking.source === "spawn browser child") {
              assert.ok(req.value[0].session_id);
              results.set("child",req.value[0]);
            } else if (asking.source === "complete browser goal") {
              assert.deepEqual(req.value,{goal_status:"complete"});
              results.set("goal",true);
            } else {
              assert.equal(req.value,null);
              results.set("result",true);
            }
            send({id:asking.id,value:{stdout:"Scripted runtime output",settled:true}});
            asking = undefined;
            continue;
          } else throw new Error("Unexpected runtime operation.");
          send({id:req.id,value});
        }
      } catch (error) { socket.destroy(error); }
    });
  });
  return { calls, closed, results };
}
