export {};

declare const sampleRate: number;
declare class AudioWorkletProcessor {
  readonly port: MessagePort;
}
declare function registerProcessor(name: string, processor: typeof AudioWorkletProcessor): void;

// The audio thread owns these samples until transfer. A busy composer can
// delay delivery, but cannot overwrite an earlier microphone buffer.
class DictationCapture extends AudioWorkletProcessor {
  private frame = new Float32Array(2048);
  private used = 0;
  private queued = 0;
  private stopped = false;

  constructor() {
    super();
    this.port.onmessage = ({ data }) => {
      if (data === 'ack') this.queued--;
      if (data === 'stop') {
        this.stopped = true;
        if (this.used) this.port.postMessage(this.frame.slice(0, this.used));
        this.port.postMessage(null);
      }
    };
  }

  process(inputs: Float32Array[][]): boolean {
    if (this.stopped) return false;
    const input = inputs[0]?.[0];
    if (!input) return true;
    for (let i = 0; i < input.length; i++) {
      this.frame[this.used++] = input[i];
      if (this.used < this.frame.length) continue;
      if (this.queued * this.frame.length >= sampleRate * 30) {
        this.port.postMessage('overflow');
        this.stopped = true;
        return false;
      }
      this.queued++;
      this.port.postMessage(this.frame, [this.frame.buffer]);
      this.frame = new Float32Array(2048);
      this.used = 0;
    }
    return true;
  }
}

registerProcessor('vis-dictation', DictationCapture);
