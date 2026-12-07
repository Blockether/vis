"""Add the inference ports to the full edition. Do not edit the micro files."""

from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[2]


def patch(text, old, new):
    if text.count(old) != 1:
        raise ValueError(f"The browser boot interface changed: {old}")
    return text.replace(old, new)


def main(target):
    def overlay(name, *changes):
        text = (ROOT / "web" / name).read_text()
        for old, new in changes:
            text = patch(text, old, new)
        (target / name).write_text(text)

    overlay("page.js",
            ('  engine?.terminate();', '  for (const close of inferencePeers) close();\n  engine?.terminate();'),
            ('  await send(engine, { type: "vis-start", token, provider }, ports);',
             '  const {port, close} = inferencePort();\n'
             '  try { await send(engine, { type: "vis-start", token, provider }, [...ports, port]); }\n'
             '  catch (error) { close(); throw error; }'),
            ('function openEngine(script) {', """export function attachVoicePort(data, port) {
  if (engine) engine.postMessage({...data, type:"vis-voice-attach"}, [port]);
  else { port.postMessage({refused:true}); port.close(); }
}

const inferencePeers = new Set();
function inferencePort() {
  const {port1, port2} = new MessageChannel();
  const pending = [];
  let dispose = () => port1.close();
  function close() {
    if (!inferencePeers.delete(close)) return;
    pending.length = 0;
    dispose();
  }
  inferencePeers.add(close);
  port1.onmessage = event => {
    if (event.data.close) return close();
    if (pending.push(event) !== 1) return;
    void import("./inference-page.js").then(({inferencePeer}) => {
      if (!inferencePeers.has(close)) return;
      dispose = inferencePeer(port1, close);
      for (const queued of pending) port1.onmessage(queued);
      pending.length = 0;
    }, close);
  };
  return {port:port2, close};
}

function openEngine(script) {"""))
    overlay("worker-host.js",
            ('registerGateway(openGateway, bodyLimit)', 'registerGateway(openGateway, bodyLimit, attachPage)'),
            ('  let automationTimer;', '  let automationTimer;\n  let voiceLease;'),
            ('const { ports: [reply, storage, runtime], data } = event;',
             'const { data } = event;\n'
             '    const ports = [...event.ports];\n'
             '    const inferencePort = data?.type === "vis-start" && ports.pop();\n'
             '    const [reply, storage, runtime] = ports;'),
            ('    if (!reply) return;', """    if (!reply) return;
    if (data?.type === "vis-voice-attach") {
      if (voiceLease !== data.voice || !gateway || starting) {
        reply.postMessage({refused:true});
        reply.close();
      } else void Promise.all([gateway, import("./voice-host.js")]).then(([core, {attachVoice}]) =>
        attachVoice(core, reply, data, () => voiceLease));
      return;
    }"""),
            ('    if (data.type !== "vis-start") return;',
             '    if (data.type !== "vis-start" || !inferencePort) return;'),
            ('        requests++;', r"""        const path = new URL(url).pathname;
        const createsVoice = method === "POST" && /^\/v1\/sessions\/[^/]+\/voice\/live$/.test(path);
        if (createsVoice && !routeInfo.samePage) {
          response = Response.json({error: {type: "voice-page-required",
            message: "Start live voice from the authenticated gateway page."}}, {status:403});
          settle();
        } else {
        requests++;"""),
            ('          response = await answer(await active, request, bodyLimit(), finish);', """          const upload = method === "POST" && path === "/v1/decisions/models"
            ? (await import("./decision-body.js")).decisionBody(request) : undefined;
          response = await answer(await active, request, bodyLimit(), finish, upload);
          if (createsVoice && response.status === 201) {
            voiceLease = (await response.clone().json()).voice_session_id;
          }"""),
            ('          throw error;\n        }\n      }\n    } catch {',
             '          throw error;\n        }\n        }\n      }\n    } catch {'),
            ('      runtime?.close();\n      storage?.close();',
             '      runtime?.close();\n      storage?.close();\n      inferencePort.close();'),
            ('        reply.postMessage(true);',
             '        attachPage(inferencePort);\n        reply.postMessage(true);'),
            ('        reply.postMessage({ error: error?.code ?? error?.error ?? "gateway-unavailable" });',
             '        inferencePort.close();\n'
             '        reply.postMessage({ error: error?.code ?? error?.error ?? "gateway-unavailable" });'))
    for name in ("worker.js", "turn-worker.js"):
        tail = '}, () => body_limit());' if name == "worker.js" else '}, body_limit);'
        overlay(name,
                ('registerGateway(async', 'import { inference } from "./inference-host.js";\n\n'
                 'const media = inference();\nregisterGateway(async'),
                ('  config.set_openapi_loader(loadOpenApi);',
                 '  config.set_openapi_loader(loadOpenApi);\n  config.set_inference(media.call);'),
                (tail, tail[:-2] + ', media.attach);'))


if __name__ == "__main__":
    main(Path(sys.argv[1]))
