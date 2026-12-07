import { installed } from "./model-store.js";
import { ints, session } from "./ort.js";
import { BINS, fbank, resample } from "./parakeet-fbank.js";
import { readWav } from "./wave.js";

const argmax = data => {
  let best = 0;
  for (let i = 1; i < data.length; i++) if (data[i] > data[best]) best = i;
  return best;
};

function render(words) {
  const filler = new Set(["ah", "eh", "er", "erm", "hm", "hmm", "mm", "uh", "um", "huh"]);
  const key = word => word?.text.replace(/^[^\p{L}\p{N}]+|[^\p{L}\p{N}]+$/gu, "").toLowerCase();
  const clean = [];
  for (let i = 0; i < words.length; i++) {
    const current = key(words[i]), next = key(words[i + 1]);
    if (current === "you" && next === "know" || current === "i" && next === "mean") i++;
    else if (!filler.has(current) && words[i].text) clean.push(words[i]);
  }
  for (let i = 0; i < clean.length;) {
    let repeated = 0;
    for (let n = Math.min(4, Math.floor((clean.length - i) / 2)); n > 0; n--) {
      if (clean.slice(i, i + n).every((word, j) => key(word) === key(clean[i + n + j]))) {
        repeated = n;
        break;
      }
    }
    if (repeated) clean.splice(i + repeated, repeated);
    else i++;
  }
  const segments = [];
  const phrase = line => line.map(word => word.text).join(" ").trim();
  let start = 0;
  const push = end => {
    const line = clean.slice(start, end);
    if (line.length) segments.push({ text: phrase(line), start: line[0].start, end: Math.max(...line.map(word => word.end)) });
    start = end;
  };
  for (const [i, word] of clean.entries()) {
    if (i > start && (word.start - clean[i - 1].end > 0.8 || i - start >= 24 || clean[i - 1].end - clean[start].start > 12)) push(i);
    if (/[.!?…][’'”")]*$/.test(word.text)) push(i + 1);
  }
  push(clean.length);
  return { text: phrase(clean), segments };
}

export async function loadParakeet(files) {
  const open = async name => session(await installed(files[`${name}.int8.onnx`]));
  const { graph: encoder, ort } = await open("encoder");
  const { graph: decoder } = await open("decoder");
  const { graph: joiner } = await open("joiner");
  const tokens = [];
  for (const line of new TextDecoder("utf-8", { fatal: true }).decode(await installed(files["tokens.txt"])).split("\n")) {
    const match = /^(.*) (\d+)\r?$/.exec(line);
    if (match) tokens[Number(match[2])] = match[1];
  }
  const blank = tokens.indexOf("<blk>");
  if (blank !== 8192 || tokens.length !== blank + 1) throw new Error("Invalid Parakeet vocabulary.");
  const float = (data, dims) => new ort.Tensor("float32", data, dims);
  const int = n => new ort.Tensor("int32", Int32Array.of(n), [1]);
  const zeros = () => float(new Float32Array(1280), [2, 1, 640]);
  const targetLength = int(1);
  async function decode(id, earlier) {
    return decoder.run({
      targets: new ort.Tensor("int32", Int32Array.of(id), [1, 1]), target_length: targetLength,
      "states.1": earlier?.states ?? zeros(), "onnx::Slice_3": earlier?.["162"] ?? zeros(),
    });
  }
  async function chunk(samples, offset, words, signal) {
    const { frames, data } = fbank(samples);
    const encoded = await encoder.run({ audio_signal: float(data, [1, BINS, frames]), length: ints(ort, [frames], [1]) });
    const { dims, data: output } = encoded.outputs;
    const [batch, size, stride] = dims;
    const length = Number(encoded.encoded_lengths.data[0]);
    if (batch !== 1 || size !== 1024 || length > stride) throw new Error("Invalid Parakeet encoder output.");
    let decoded = await decode(blank);
    let emitted = 0;
    const channel = new Float32Array(size);
    const current = [];
    for (let frame = 0; frame < length;) {
      if (signal?.aborted) throw new Error("Speech job cancelled.");
      for (let i = 0; i < size; i++) channel[i] = output[i * stride + frame];
      const joined = await joiner.run({ encoder_outputs: float(channel, [1, size, 1]), decoder_outputs: decoded.outputs });
      const logits = joined.outputs.data;
      if (logits.length !== blank + 6) throw new Error("Invalid Parakeet joiner output.");
      const token = argmax(logits.subarray(0, blank + 1));
      let skip = argmax(logits.subarray(blank + 1));
      if (token !== blank) {
        const at = offset + frame * 0.08;
        const end = at + skip * 0.08;
        const piece = tokens[token] ?? "";
        if (piece.startsWith("▁") || !current.length) current.push({ text: piece.replaceAll("▁", ""), start: at, end });
        else {
          const last = current.at(-1);
          last.text += piece;
          last.end = Math.max(last.end, end);
        }
        decoded = await decode(token, decoded);
        emitted++;
      }
      if (!skip && (token === blank || emitted >= 5)) skip = 1;
      if (skip) emitted = 0;
      frame += skip;
    }
    current.forEach((word, index) => {
      if (word.end <= word.start) word.end = current[index + 1]?.start ?? word.start + 0.2;
      if (word.text.trim()) words.push(word);
    });
  }
  return async (input, progress, signal) => {
    const { rate, data } = readWav(input);
    if (data.length < rate) throw new Error("Audio is too short to transcribe (minimum 1 second)");
    const words = [];
    for (let start = 0; start < data.length;) {
      let end = Math.min(data.length, start + rate * 20);
      if (data.length - end < rate) end = data.length;
      await chunk(resample(data.subarray(start, end), rate), start / rate, words, signal);
      start = end;
      progress?.(Math.min(99, Math.floor(100 * end / data.length)));
    }
    return render(words);
  };
}
