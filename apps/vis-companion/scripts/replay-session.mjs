// Serve an offline capture of one idle session to Companion or vis-tui.
// Capture files (GET responses only; keep them out of Git):
//   session, transcript (all turns), forks, queue, vc, model, slashes,
//   keybindings, views-live, views-input, trace-<turn> (turn detail),
//   steps-<turn> (untruncated trace object). Each file ends in .json.
// The listener is loopback-only. Give vis-tui its URL, a dummy token and
// the captured session ID. This replays history, not live gateway events.
import { once } from 'node:events';
import { parseArgs } from 'node:util';
import { replayGateway } from './bench.mjs';

const { values } = parseArgs({ options: {
  capture: { type: 'string' }, dir: { type: 'string' }, port: { type: 'string', default: '0' },
} });
if (!values.capture) throw Error('Usage: node scripts/replay-session.mjs --capture DIRECTORY [--dir DIST] [--port PORT]');
const { gateway } = await replayGateway(values.dir, values.capture);
console.log(await gateway.start(Number(values.port)));
try {
  await Promise.race([once(process, 'SIGINT'), once(process, 'SIGTERM')]);
} finally {
  await gateway.close();
  if (gateway.unknown.size) console.error('Unmocked replay routes:', [...gateway.unknown].join(', '));
}
