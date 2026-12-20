type Reading = { text: string; speechDetected: boolean };

export class DictationSocket {
  private socket?: WebSocket;
  private closed = false;
  private sent = 0;
  private queue = Promise.resolve();
  private fail?: () => void;

  private readonly opening: Promise<WebSocket | undefined>;

  constructor(open: () => Promise<WebSocket>) {
    this.opening = open().then((socket) => {
      if (this.closed) {
        socket.close();
        return undefined;
      }
      this.socket = socket;
      return socket;
    }, () => undefined);
  }

  close() {
    this.closed = true;
    this.fail?.();
    this.socket?.close();
  }

  async preview(pcm: Int16Array, offset: number) {
    return (await this.enqueue(pcm, offset, false)).text;
  }

  final(pcm: Int16Array) {
    return this.enqueue(pcm, 0, true);
  }

  async finish(wav: Blob) {
    return this.final(new Int16Array(await wav.arrayBuffer(), 44));
  }

  private enqueue(pcm: Int16Array, offset: number, final: boolean) {
    const next = this.queue.then(() => this.exchange(pcm, offset, final));
    this.queue = next.then(() => {}, () => this.close());
    return next;
  }

  private async exchange(pcm: Int16Array, offset: number, final: boolean): Promise<Reading> {
    const failure = () => new Error('Dictation socket ended before the transcript');
    if (this.closed || offset > this.sent) throw failure();
    const socket = await this.opening;
    if (!socket || this.closed) throw failure();
    if (socket.readyState !== 1) {
      socket.close();
      throw failure();
    }
    const end = offset + pcm.length;
    // The last preview may straddle a pause. Its suffix is already on the gateway.
    if (!final && end <= this.sent) return { text: '', speechDetected: false };
    while (this.sent < end) {
      const start = this.sent - offset;
      const frame = pcm.subarray(start, start + 4096);
      socket.send(new Int16Array(frame));
      this.sent += frame.length;
    }
    let timer: ReturnType<typeof setTimeout>;
    const result = await new Promise<Reading>((resolve, reject) => {
      const fail = () => reject(failure());
      timer = setTimeout(fail, final ? 60000 : 15000);
      this.fail = fail;
      socket.onerror = socket.onclose = () => {
        this.closed = true;
        this.fail?.();
      };
      socket.onmessage = ({ data }) => {
        try {
          const row = JSON.parse(data);
          if (row.final !== final || row.sample_offset !== end || typeof row.text !== 'string' ||
              typeof row.speech_detected !== 'boolean') return fail();
          resolve({ text: row.text, speechDetected: row.speech_detected });
        } catch { fail(); }
      };
      socket.send(JSON.stringify({ sample_offset: end, final }));
    }).finally(() => { clearTimeout(timer); this.fail = undefined; socket.onmessage = null; });
    if (final) this.sent -= end;
    return result;
  }

}
