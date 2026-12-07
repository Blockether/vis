import { espeakPin, installed } from "./model-store.js";
import { ints, session } from "./ort.js";
import { wav } from "./wave.js";

const decoder = new TextDecoder("utf-8", { fatal: true });

export async function loadPiper(files) {
  const graphName = Object.keys(files).find(name => name.endsWith(".onnx"));
  const espeak = "espeak-ng.wasm";
  const root = "espeak-ng-data/";
  const [graphBytes, configBytes, { default: phonemize }, wasm] = await Promise.all([
    installed(files[graphName]), installed(files[`${graphName}.json`]),
    import("./inference/espeak/espeak-ng.js"),
    installed(await espeakPin(espeak), `./inference/espeak/${espeak}`),
  ]);
  const phonemeData = [];
  for (const [name, pin] of Object.entries(files)) {
    if (name.startsWith(root)) phonemeData.push([name.slice(root.length), await installed(pin)]);
  }
  const config = JSON.parse(decoder.decode(configBytes));
  const { graph, ort } = await session(graphBytes);
  return async (text, progress) => {
    const speaker = await phonemize({
      arguments: ["--path=/vis-data", "--phonout", "/phonemes", "--sep=", "-q", "-b", "1", "--ipa=1", "-v", config.espeak.voice, "--", text],
      wasmBinary: wasm,
      print: () => {},
      printErr: () => {},
      preRun: [module => {
        const base = "/vis-data/espeak-ng-data";
        module.FS_createPath("/", "vis-data/espeak-ng-data", true, true);
        for (const [name, data] of phonemeData) {
          const part = name.lastIndexOf("/");
          const folder = name.slice(0, part);
          if (part >= 0) module.FS_createPath(base, folder, true, true);
          module.FS_createDataFile(part < 0 ? base : `${base}/${folder}`, name.slice(part + 1), data, true, false);
        }
      }],
    });
    const lines = speaker.FS.readFile("/phonemes", { encoding: "utf8" }).trim().split("\n");
    const map = config.phoneme_id_map;
    const chunks = [];
    let total = 0;
    for (const line of lines) {
      const phones = [...line.replaceAll("_", "")];
      const ids = [...map["^"], ...map._];
      for (const ph of phones) {
        const encoded = Object.hasOwn(map, ph) && Array.isArray(map[ph]) ? map[ph] : undefined;
        if (encoded) ids.push(...encoded, ...map._);
      }
      if (ids.length <= 2) continue;
      ids.push(...map["$"]);
      const { noise_scale, length_scale, noise_w } = config.inference;
      const input = {
        input: ints(ort, ids, [1, ids.length]),
        input_lengths: ints(ort, [ids.length], [1]),
        scales: new ort.Tensor("float32", Float32Array.of(noise_scale, length_scale, noise_w), [3]),
      };
      if (graph.inputNames.includes("sid")) input.sid = ints(ort, [0], [1]);
      const output = (await graph.run(input)).output?.data;
      if (!output?.length || !output.every(Number.isFinite)) throw new Error("Piper did not produce audio.");
      total += output.length;
      if (total > config.audio.sample_rate * 1800) throw new Error("The audio output is too large.");
      chunks.push(output);
      progress?.(Math.min(99, Math.floor(100 * chunks.length / lines.length)));
    }
    const rate = config.audio.sample_rate;
    return { bytes: wav(chunks, rate), rate };
  };
}
