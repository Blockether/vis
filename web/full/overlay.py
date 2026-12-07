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
            ('import { storagePort } from "./storage.js";',
             'import { storagePort } from "./storage.js";\n'
             'import { inferencePort } from "./inference-page.js";'),
            ('  await send(workers.controller, { type: "vis-start", token, provider }, ports);',
             '  const port = inferencePort();\n'
             '  ports.push(port);\n'
             '  await send(workers.controller, { type: "vis-start", token, provider }, ports);'))
    overlay("worker-host.js",
            ('import { answer, readBody } from "./transport.js";',
             'import { answer, readBody } from "./transport.js";\nimport { attachVoice } from "./voice-host.js";\nimport { decisionBody } from "./decision-body.js";'),
            ('registerGateway(openGateway, bodyLimit)', 'registerGateway(openGateway, bodyLimit, attachPage)'),
            ('  let automationTimer;', '  let automationTimer;\n  let inferenceOwner;\n  let voiceLease;'),
            ('const { source, ports: [reply, storage, runtime], data } = event;',
             'const { source, data } = event;\n'
             '    const ports = [...event.ports];\n'
             '    const inferencePort = data?.type === "vis-start" && ports.pop();\n'
             '    const [reply, storage, runtime] = ports;'),
            ('    if (!reply || typeof data?.token !== "string") return;',
             '    if (reply && data?.type === "vis-voice-attach") {\n'
             '      if (inferenceOwner !== source.id || voiceLease?.owner !== source.id\n'
             '          || voiceLease.id !== data.voice || !gateway || starting) {\n'
             '        reply.postMessage({ refused: true });\n'
             '        reply.close();\n'
             '      } else event.waitUntil(gateway.then(async core => {\n'
             '        await attachVoice(worker, core, source, reply, data, () => inferenceOwner);\n'
             '      }));\n'
             '      return;\n'
             '    }\n'
             '    if (!reply || typeof data?.token !== "string") return;'),
             ('    if (data.type !== "vis-start") return;',
              '    if (data.type !== "vis-start" || !inferencePort) return;'),
            ('    requests++;',
             '    const createsVoice = event.request.method === "POST"\n'
             '      && /^\\/v1\\/sessions\\/[^/]+\\/voice\\/live$/.test(url.pathname);\n'
             '    const owner = event.clientId;\n'
             '    if (createsVoice && (!owner || owner !== inferenceOwner)) {\n'
             '      event.respondWith(Response.json({ error: { type: "voice-page-required",\n'
             '        message: "Start live voice from the authenticated gateway page." } }, { status: 403 }));\n'
             '      return;\n'
             '    }\n'
             '    requests++;'),
            ('core => answer(core, event.request, bodyLimit(), settle),',
             'async core => {\n'
             '        const request = event.request;\n'
             '        const upload = request.method === "POST" && url.pathname === "/v1/decisions/models"\n'
             '          ? decisionBody(request) : undefined;\n'
             '        const response = await answer(core, request, bodyLimit(), settle, upload);\n'
             '        if (createsVoice && response.status === 201) {\n'
             '          const lease = await response.clone().json();\n'
             '          voiceLease = { owner, id: lease.voice_session_id };\n'
             '        }\n'
             '        return response;\n'
             '      },'),
            ('      runtime?.close();\n      storage?.close();',
             '      runtime?.close();\n      storage?.close();\n      inferencePort.close();'),
            ('        owner = source.id;\n        reply.postMessage(true);',
              '        owner = source.id;\n        inferenceOwner = source.id;\n'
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
