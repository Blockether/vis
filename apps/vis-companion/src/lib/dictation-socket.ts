import type { DictationCut, DictationText } from './wire.generated';

type Reading = { text: string; speechDetected: boolean };
type Final = { pcm: Int16Array; resolve: (reading: Reading) => void; reject: (cause: Error) => void };

/** `pcm` of a 16 kHz mono WAV. */
export const wavSamples = async (wav: Blob) => new Int16Array(await wav.arrayBuffer(), 44);

const failure = () => new Error('Dictation socket ended before the transcript');

// A gateway that restarts answers again in seconds. The waits add up to 20 seconds.
const RETRY_MS = [250, 500, 1000, 2000, 4000, 4000, 4000, 4000];

// Audio leaves as soon as it is recorded. The gateway sends text whenever it changes, and
// only a final has a reply. Audio without a reply stays here: a new connection starts with it.
export class DictationSocket {
  private closed = false;
  /** The open connection. Without one, audio only waits in `finals` and `phrase`. */
  private socket?: WebSocket;
  private retries = 0;
  private timer?: ReturnType<typeof setTimeout>;
  /** The audio of the current phrase, in order. */
  private phrase: Int16Array<ArrayBuffer>[] = [];
  /** Where `phrase` starts and ends in the recording, in samples. */
  private start = 0;
  private sent = 0;
  /** The cuts on this connection. The gateway numbers its phrases the same way. */
  private cuts = 0;
  private finals: Final[] = [];
  private readonly open: () => Promise<WebSocket>;
  private readonly show: (text: string, end: number) => void;

  constructor(open: () => Promise<WebSocket>, show: (text: string, end: number) => void) {
    this.open = open;
    this.show = show;
    this.connect(() => this.close());
  }

  /** The gateway did not come back. Send the recording as a file. */
  get isClosed() {
    return this.closed;
  }

  close() {
    if (this.closed) return;
    this.closed = true;
    clearTimeout(this.timer);
    this.socket?.close();
    this.phrase = [];
    for (const final of this.finals.splice(0)) final.reject(failure());
  }

  /** Send the samples from `offset` in the recording that the gateway does not have yet. */
  push(pcm: Int16Array, offset: number) {
    if (this.closed || offset > this.sent) throw failure();
    for (const frame of frames(pcm.subarray(this.sent - offset))) {
      this.phrase.push(frame);
      this.sent += frame.length;
      this.write(frame);
    }
  }

  /** Ends the phrase after `pcm`. Later samples are the next phrase, and its text comes meanwhile. */
  async final(pcm: Int16Array): Promise<Reading> {
    this.push(pcm, this.start);
    let left = pcm.length;
    this.start += left;
    this.cuts++;
    this.phrase = this.phrase.flatMap((frame) => {
      const rest = frame.slice(left);
      left = Math.max(0, left - frame.length);
      return rest.length ? [rest] : [];
    });
    this.write(cut(pcm));
    let timer: ReturnType<typeof setTimeout> | undefined;
    return new Promise<Reading>((resolve, reject) => {
      timer = setTimeout(() => this.close(), 60000);
      this.finals.push({ pcm, resolve, reject });
    }).finally(() => clearTimeout(timer));
  }

  async finish(wav: Blob) {
    return this.final(await wavSamples(wav));
  }

  private connect(failed: () => void) {
    this.open().then((socket) => {
      if (this.closed) {
        socket.close();
        return;
      }
      this.socket = socket;
      this.cuts = this.finals.length;
      socket.onmessage = ({ data }) => {
        if (this.socket === socket) this.receive(data);
      };
      socket.onerror = socket.onclose = () => {
        if (this.socket === socket) this.reconnect();
      };
      for (const { pcm } of this.finals) {
        for (const frame of frames(pcm)) this.write(frame);
        this.write(cut(pcm));
      }
      for (const frame of this.phrase) this.write(frame);
    }, failed);
  }

  private reconnect() {
    this.socket?.close();
    this.socket = undefined;
    if (this.closed) return;
    const wait = RETRY_MS[this.retries++];
    if (wait === undefined) {
      this.close();
      return;
    }
    clearTimeout(this.timer);
    this.timer = setTimeout(() => this.connect(() => this.reconnect()), wait);
  }

  private write(data: Int16Array<ArrayBuffer> | string) {
    if (this.socket?.readyState === 1) this.socket.send(data);
  }

  private receive(data: string) {
    try {
      const row = JSON.parse(data) as DictationText;
      if (typeof row.text !== 'string' || typeof row.speech_detected !== 'boolean') throw failure();
      if (!row.final) {
        // Text that left before the last cut belongs to a phrase that its final replaces.
        if (row.phrase === this.cuts) this.show(row.text, row.sample_offset);
        return;
      }
      const final = this.finals.shift();
      if (!final) throw failure();
      if (row.sample_offset !== final.pcm.length) {
        final.reject(failure());
        throw failure();
      }
      this.retries = 0;
      final.resolve({ text: row.text, speechDetected: row.speech_detected });
    } catch {
      this.close();
    }
  }
}

function frames(pcm: Int16Array): Int16Array<ArrayBuffer>[] {
  const parts: Int16Array<ArrayBuffer>[] = [];
  for (let start = 0; start < pcm.length; start += 4096) parts.push(new Int16Array(pcm.subarray(start, start + 4096)));
  return parts;
}

const cut = (pcm: Int16Array) => JSON.stringify({ sample_offset: pcm.length, final: true } satisfies DictationCut);
