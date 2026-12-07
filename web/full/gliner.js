import { cpuSession, ints } from "./ort.js";
import pin from "./inference/gliner-pin.js";

// The full archive digest is checked by Rust before this reader runs. The
// pinned ZIP has stored members, so only read the slices the adapter needs.
async function members(file) {
  const allowed = new Set(pin.requires);
  const files = new Map();
  const decoder = new TextDecoder("utf-8", { fatal: true });
  let at = 0;
  for (let i = 0; i < allowed.size; i++) {
    const head = new DataView(await file.slice(at, at + 30).arrayBuffer());
    const flags = head.getUint16(6, true);
    const size = head.getUint32(18, true);
    const nameSize = head.getUint16(26, true);
    const extraSize = head.getUint16(28, true);
    if (head.getUint32(0, true) !== 0x04034b50 || flags & ~0x800 || head.getUint16(8, true)
        || size !== head.getUint32(22, true) || nameSize > 96) throw new Error("Invalid GLiNER ZIP member.");
    at += 30;
    const name = decoder.decode(await file.slice(at, at + nameSize).arrayBuffer());
    at += nameSize + extraSize;
    if (!allowed.has(name) || files.has(name) || size > file.size - at) throw new Error("Invalid GLiNER ZIP path or length.");
    files.set(name, file.slice(at, at + size));
    at += size;
  }
  if (new DataView(await file.slice(at, at + 4).arrayBuffer()).getUint32(0, true) !== 0x02014b50) {
    throw new Error("Invalid GLiNER ZIP directory.");
  }
  return files;
}

export async function loadGliner(file) {
  const files = await members(file);
  const json = async name => JSON.parse(await files.get(name).text());
  const provenance = await json("PROVENANCE.json");
  if (provenance.family !== "gliner2.5" || provenance.architecture !== "boundary" || provenance.format !== "onnx"
      || provenance.precision !== "fp32" || provenance.model !== pin.id || provenance.revision !== pin.revision
      || (await json("config.json")).architecture !== "boundary") throw new Error("Invalid GLiNER format.");
  const module = await import("./inference/decisions/browser_decisions.js");
  await module.default();
  const bytes = async name => new Uint8Array(await files.get(name).arrayBuffer());
  const encoder = new module.BrowserGliner(await bytes("encoder_config/config.json"), await bytes("tokenizer/tokenizer.json"));
  let graph;
  try {
    const runtime = await cpuSession(await bytes("model.onnx"));
    const ort = runtime.ort;
    graph = runtime.graph;
    const inputs = ["input_ids", "attention_mask", "label_indices"];
    if (graph.inputNames.length !== inputs.length || !inputs.every(name => graph.inputNames.includes(name))
        || graph.outputNames.length !== 1 || graph.outputNames[0] !== "logits") throw new Error("Invalid GLiNER graph signature.");
    const run = async data => {
      const prepared = JSON.parse(encoder.prepare(JSON.stringify(data)));
      if (!prepared.rows) return prepared;
      const heads = [];
      for (const [ids, markers] of prepared.rows) {
        const shape = [1, ids.length];
        const { logits } = await graph.run({ input_ids: ints(ort, ids, shape),
          attention_mask: ints(ort, ids.map(() => 1), shape), label_indices: ints(ort, markers, [1, markers.length]) });
        if (logits?.type !== "float32" || logits.dims.length !== 2 || logits.dims[0] !== 1
            || logits.dims[1] !== markers.length) throw new Error("Invalid GLiNER graph output.");
        heads.push([...logits.data]);
      }
      return JSON.parse(encoder.finish(JSON.stringify(heads)));
    };
    const result = await run({ model: pin.id, model_id: pin.id, model_ref: `sha256-${pin.sha256}`,
      revision: pin.revision, state: "Decision import validation", questions: [
        { id: "probe", kind: "choice", instructions: "Choose one option", criteria: { a: "First", b: "Second" } },
      ] });
    const answer = result.answer?.answers.probe;
    if (!Number.isFinite(answer?.probabilities.a) || !Number.isFinite(answer?.action.act_probability)) {
      throw new Error("The GLiNER model did not return a valid decision.");
    }
    return run;
  } catch (error) {
    encoder.free();
    await graph?.release();
    throw error;
  }
}
