// Set VIS_SHARED_SESSION_TEST_BIN to the identity-bootstrap gateway libtest executable.
// Stdio carries setup, model release and shutdown; all chat traffic uses loopback HTTP.
import { spawn } from 'node:child_process';
import { createInterface } from 'node:readline';
import { record } from './identity-people';

export const binary = process.env.VIS_SHARED_SESSION_TEST_BIN;
const scenario = 'identity_files::protection::host::tests::site::sharing::shared_session_identity_http_fixture';

export function gateway(executable: string) {
  const child = spawn(executable, ['--exact', scenario, '--nocapture'], {
    env: { ...process.env, VIS_TEST_SHARED_SESSION_HTTP: '1' },
    timeout: 45_000,
  });
  const lines = createInterface({ input: child.stdout })[Symbol.asyncIterator]();
  let diagnostics = '';
  const note = (text: string) => { diagnostics = (diagnostics + text).slice(-2000); };
  child.stderr.setEncoding('utf8').on('data', note);
  child.stdin.on('error', error => note(error.message));
  child.on('error', error => note(error.message));
  const closed = new Promise<number | null>(resolve => child.once('close', resolve));

  async function connect() {
    const prefix = 'MSG06 ready ';
    for (;;) {
      const line = await lines.next();
      if (line.done) throw new Error(`Gateway fixture did not start: ${diagnostics}`);
      if (!line.value.startsWith(prefix)) {
        note(`${line.value}\n`);
        continue;
      }
      const { port, owner, member, human, space, private_session, turn, attachment } = record(JSON.parse(line.value.slice(prefix.length)));
      if (typeof port !== 'number' || !Number.isInteger(port) || port < 1 || port > 65535 ||
          typeof owner !== 'string' || typeof member !== 'string' || typeof human !== 'string' ||
          typeof space !== 'string' || typeof private_session !== 'string' || typeof turn !== 'string' || typeof attachment !== 'string') {
        throw new Error('Invalid shared session fixture');
      }
      return { origin: `http://127.0.0.1:${port}`, owner, member, human, space, privateSession: private_session, turn, attachment };
    }
  }

  return {
    connect,
    releaseReply() { child.stdin.write('\n'); },
    async finish() {
      child.stdin.end();
      const code = await closed;
      if (code !== 0) throw new Error(`Gateway fixture exited with ${code}: ${diagnostics}`);
    },
    async stop() {
      if (child.exitCode === null && child.signalCode === null) child.kill();
      await closed;
    },
  };
}
