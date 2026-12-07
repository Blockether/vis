// Convert the device rate to 24 kHz. Keep the fractional sample across render blocks.
class Capture extends AudioWorkletProcessor {
  constructor(options) {
    super();
    const { frame_samples, max_utterance_ms, sample_rate, max_pending_inputs } = options.processorOptions;
    this.rate = sample_rate;
    this.limit = sample_rate * max_utterance_ms / 1000;
    this.credit = max_pending_inputs;
    this.frameSize = frame_samples;
    this.port.onmessage = ({ data }) => {
      if (data.credit) { this.credit++; return; }
      if (data.start) {
        this.id = data.id;
        this.generation = data.generation;
        this.remaining = sampleRate;
        this.sum = 0;
        this.offset = 0;
        this.length = 0;
        this.frame = this.allocate();
      } else if (data.abort) {
        this.frame = undefined;
      } else if (data.end && this.frame) this.end();
    };
  }
  allocate() { return new DataView(new ArrayBuffer(12 + this.frameSize * 2)); }
  flush() {
    if (!this.length || !this.credit) return this.length === 0;
    const frame = this.frame;
    frame.setUint32(0, this.generation, true);
    frame.setUint32(4, this.id, true);
    frame.setUint32(8, this.offset, true);
    const bytes = frame.buffer.slice(0, 12 + this.length * 2);
    this.offset += this.length;
    this.length = 0;
    this.frame = this.allocate();
    this.credit--;
    this.port.postMessage(bytes, [bytes]);
    return true;
  }
  end() {
    const sent = this.flush();
    this.frame = undefined;
    this.port.postMessage({ end: sent, overflow: !sent, id: this.id, generation: this.generation });
  }
  process(inputs) {
    const sample = inputs[0]?.[0];
    if (!sample || !this.frame) return true;
    for (const value of sample) {
      let left = this.rate;
      while (left && this.frame) {
        const part = Math.min(left, this.remaining);
        this.sum += value * part;
        this.remaining -= part;
        left -= part;
        if (this.remaining) continue;
        const pcm = Math.max(-32768, Math.min(32767, Math.round(32768 * this.sum / sampleRate)));
        this.frame.setInt16(12 + 2 * this.length++, pcm, true);
        this.sum = 0;
        this.remaining = sampleRate;
        if (this.offset + this.length >= this.limit) this.end();
        else if (this.length === this.frameSize && !this.flush()) this.end();
      }
    }
    return true;
  }
}
registerProcessor("vis-voice-capture", Capture);
