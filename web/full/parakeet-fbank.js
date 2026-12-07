// Frame and mel settings from the pinned NeMo transducer and Sherpa front end.
const N = 512;
const WINDOW = 400;
const STEP = 160;
export const BINS = 128;
const win = Float32Array.from({ length: WINDOW }, (_, i) => (0.5 - 0.5 * Math.cos(2 * Math.PI * i / (WINDOW - 1))) ** 0.85);
const reverse = Uint16Array.from({ length: N }, (_, k) => {
  let value = 0;
  for (let bits = N; bits > 1; bits >>= 1, k >>= 1) value = (value << 1) | (k & 1);
  return value;
});
const cos = Float32Array.from({ length: N / 2 }, (_, k) => Math.cos(-2 * Math.PI * k / N));
const sin = Float32Array.from({ length: N / 2 }, (_, k) => Math.sin(-2 * Math.PI * k / N));
const step = (15 + Math.log(7600 / 1000) * 27 / Math.log(6.4)) / (BINS + 1);
const edge = i => i * step <= 15 ? i * step * 200 / 3 : 1000 * 6.4 ** ((i * step - 15) / 27);
const mel = Array.from({ length: BINS }, (_, i) => {
  const left = edge(i), mid = edge(i + 1), right = edge(i + 2);
  const first = Math.ceil(left * N / 16000);
  const end = Math.floor(right * N / 16000);
  return { first, weights: Float32Array.from({ length: end - first + 1 }, (_, j) => {
    const hz = (first + j) * 16000 / N;
    return Math.max(0, Math.min((hz - left) / (mid - left), (right - hz) / (right - mid))) * 2 / (right - left);
  }) };
});

function fft(real, imag) {
  for (let length = 2; length <= N; length *= 2) {
    const half = length / 2;
    for (let offset = 0; offset < N; offset += length) {
      for (let i = 0; i < half; i++) {
        const a = offset + i, b = a + half, k = i * (N / length);
        const r = real[b] * cos[k] - imag[b] * sin[k];
        const j = real[b] * sin[k] + imag[b] * cos[k];
        real[b] = real[a] - r; imag[b] = imag[a] - j;
        real[a] += r; imag[a] += j;
      }
    }
  }
}

// A finite window with a low-pass cutoff at the destination Nyquist.
export function resample(pcm, rate) {
  if (rate === 16000) return pcm;
  const ratio = rate / 16000;
  const cutoff = 0.94 * Math.min(1, 1 / ratio);
  const width = Math.ceil(8 / cutoff);
  return Float32Array.from({ length: Math.ceil(pcm.length / ratio) }, (_, i) => {
    const at = i * ratio;
    let value = 0;
    for (let j = Math.max(0, Math.ceil(at - width)); j <= Math.min(pcm.length - 1, at + width); j++) {
      const x = at - j;
      const arg = Math.PI * cutoff * x;
      value += pcm[j] * cutoff * (arg === 0 ? 1 : Math.sin(arg) / arg) * (0.5 + 0.5 * Math.cos(Math.PI * x / width));
    }
    return value;
  });
}

export function fbank(pcm) {
  const frames = Math.floor((pcm.length + STEP / 2) / STEP);
  const data = new Float32Array(BINS * frames);
  const real = new Float32Array(N), imag = new Float32Array(N), power = new Float32Array(N / 2 + 1);
  for (let t = 0; t < frames; t++) {
    const offset = t * STEP + (STEP - WINDOW) / 2;
    real.fill(0); imag.fill(0);
    let prev;
    for (let s = 0; s < WINDOW; s++) {
      let i = offset + s;
      while (i < 0 || i >= pcm.length) i = i < 0 ? -1 - i : 2 * pcm.length - 1 - i;
      const cur = pcm[i];
      real[reverse[s]] = win[s] * (cur - 0.97 * (prev ?? cur));
      prev = cur;
    }
    fft(real, imag);
    for (let i = 0; i < power.length; i++) power[i] = real[i] ** 2 + imag[i] ** 2;
    for (const [i, { first, weights }] of mel.entries()) {
      let energy = 0;
      for (let n = 0; n < weights.length; n++) energy += power[first + n] * weights[n];
      data[i * frames + t] = Math.log(Math.max(energy, 2 ** -23));
    }
  }
  for (let i = 0; i < BINS; i++) {
    const values = data.subarray(i * frames, (i + 1) * frames);
    const mean = values.reduce((a, b) => a + b, 0) / frames;
    const variance = values.reduce((acc, v) => acc + (v - mean) ** 2, 0) / frames;
    const scale = Math.sqrt(variance) + 1e-5;
    values.forEach((v, j) => { values[j] = (v - mean) / scale; });
  }
  return { frames, data };
}
