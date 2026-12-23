type Reading = { text: string; speechDetected: boolean };
type Final = { end: number; resolve: (reading: Reading) => void; reject: (cause: Error) => void };

const failure = () => new Error('Dictation socket ended before the transcript');

// Audio leaves as soon as it is recorded. The gateway sends text whenever it changes, and
// only a final has a reply.
export class DictationSocket {
  private closed = false;
  // Samples of the current phrase that are already on the wire.
  private sent = 0;
  private finals: Final[] = [];
  private readonly show: (text: string, end: number) => void;
  private readonly opening: Promise<WebSocket | undefined>;

  constructor(open: () => Promise<WebSocket>, show: (text: string, end: number) => void) {
    this.show = show;
    this.opening = open().then((socket) => {
      if (this.closed) {
        socket.close();
        return undefined;
      }
      socket.onmessage = ({ data }) => this.receive(data);
      socket.onerror = socket.onclose = () => this.close();
      return socket;
    }, () => {
      this.close();
      return undefined;
    });
  }

  close() {
    if (this.closed) return;
    this.closed = true;
    void this.opening.then((socket) => socket?.close());
    for (const final of this.finals.splice(0)) final.reject(failure());
  }

  /** Send the samples of this phrase from `offset` that the gateway does not have yet. */
  push(pcm: Int16Array, offset: number) {
    if (this.closed || offset > this.sent) throw failure();
    for (let start = this.sent - offset; start < pcm.length; start += 4096) {
      const frame = new Int16Array(pcm.subarray(start, start + 4096));
      this.sent += frame.length;
      this.write(frame);
    }
  }

  async final(pcm: Int16Array): Promise<Reading> {
    this.push(pcm, 0);
    const end = pcm.length;
    this.sent -= end;
    this.write(JSON.stringify({ sample_offset: end, final: true }));
    let timer: ReturnType<typeof setTimeout> | undefined;
    return new Promise<Reading>((resolve, reject) => {
      timer = setTimeout(() => this.close(), 60000);
      this.finals.push({ end, resolve, reject });
    }).finally(() => clearTimeout(timer));
  }

  async finish(wav: Blob) {
    return this.final(new Int16Array(await wav.arrayBuffer(), 44));
  }

  private write(data: Int16Array<ArrayBuffer> | string) {
    void this.opening.then((socket) => {
      if (!socket || this.closed) return;
      if (socket.readyState === 1) socket.send(data);
      else this.close();
    });
  }

  private receive(data: string) {
    try {
      const row = JSON.parse(data);
      if (typeof row.text !== 'string' || typeof row.speech_detected !== 'boolean') throw failure();
      if (!row.final) {
        // Text sent before a final reply belongs to the phrase that the final replaces.
        if (!this.finals.length) this.show(row.text, row.sample_offset);
        return;
      }
      const final = this.finals.shift();
      if (!final) throw failure();
      if (row.sample_offset !== final.end) {
        final.reject(failure());
        throw failure();
      }
      final.resolve({ text: row.text, speechDetected: row.speech_detected });
    } catch {
      this.close();
    }
  }
}
