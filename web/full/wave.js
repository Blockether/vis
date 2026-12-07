function viewOf(bytes) { return new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength); }
function id(view, at) { return view.getUint32(at); }

export function readWav(bytes) {
  const error = () => new Error("The WAV must contain 16-bit PCM samples");
  if (bytes.length < 44) throw error();
  const view = viewOf(bytes);
  if (id(view, 0) !== 0x52494646 || id(view, 8) !== 0x57415645 || view.getUint32(4, true) + 8 !== bytes.length) throw error();
  let rate = 0, channels = 0;
  for (let offset = 12; offset + 8 <= bytes.length;) {
    const length = view.getUint32(offset + 4, true);
    const at = offset + 8;
    if (at + length + (length % 2) > bytes.length) throw error();
    if (id(view, offset) === 0x666d7420 && length >= 16) {
      channels = view.getUint16(at + 2, true);
      rate = view.getUint32(at + 4, true);
      if (view.getUint16(at, true) !== 1 || ![1, 2].includes(channels) || rate < 8000 || rate > 192000
          || view.getUint16(at + 14, true) !== 16 || view.getUint16(at + 12, true) !== channels * 2
          || view.getUint32(at + 8, true) !== rate * channels * 2) throw error();
    } else if (id(view, offset) === 0x64617461) {
      if (!rate || !length || length % (channels * 2)) throw error();
      const data = new Float32Array(length / (channels * 2));
      for (let i = 0; i < data.length; i++) {
        const sample = at + i * channels * 2;
        let mono = view.getInt16(sample, true);
        if (channels === 2) mono = Math.trunc((mono + view.getInt16(sample + 2, true)) / 2);
        data[i] = mono / 32768;
      }
      return { rate, data };
    }
    offset = at + length + (length % 2);
  }
  throw error();
}

export function wav(chunks, rate, encode = sample => Math.max(-32768, Math.min(32767, sample * 32768))) {
  const count = chunks.reduce((n, chunk) => n + chunk.length, 0);
  if (!count || count > 1800 * rate) throw new Error("Invalid speech audio length.");
  const bytes = new Uint8Array(44 + count * 2);
  const view = viewOf(bytes);
  const u32 = (at, value) => view.setUint32(at, value, true);
  const u16 = (at, value) => view.setUint16(at, value, true);
  const ascii = (at, text) => bytes.set(new TextEncoder().encode(text), at);
  ascii(0, "RIFF"); u32(4, bytes.length - 8); ascii(8, "WAVEfmt ");
  u32(16, 16); u16(20, 1); u16(22, 1); u32(24, rate); u32(28, rate * 2);
  u16(32, 2); u16(34, 16); ascii(36, "data"); u32(40, count * 2);
  let at = 44;
  for (const chunk of chunks) {
    for (const sample of chunk) {
      view.setInt16(at, encode(sample), true);
      at += 2;
    }
  }
  return bytes;
}
