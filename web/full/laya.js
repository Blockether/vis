import { installed } from "./model-store.js";
import { cpuSession, ints } from "./ort.js";

export async function loadLaya(files) {
  const module = await import("./inference/decisions/browser_decisions.js");
  await module.default();
  const read = name => installed(files[name]);
  const [config, tokenizer] = await Promise.all([read("rl_agent_config.json"), read("tokenizer/tokenizer.json")]);
  const encoder = new module.BrowserLaya(config, tokenizer);
  try {
    const [onnx, external] = await Promise.all([read("model.onnx"), read("model.onnx.data")]);
    const { ort, graph } = await cpuSession(onnx, { externalData: [{ path: "model.onnx.data", data: external }] });
    return async data => {
      let prepared;
      try { prepared = JSON.parse(encoder.prepare(JSON.stringify(data))); }
      catch (error) {
        if (error.message !== "invalid-request") throw error;
        return { invalid: true };
      }
      const { rows, pad } = prepared;
      const n = rows.length;
      const width = Math.max(...rows.map(([ids]) => ids.length));
      const markers = Math.max(...rows.map(([, pos]) => pos.length));
      const ids = [], mask = [], pos = [], present = [], types = [];
      for (const [tokens, positions, kind] of rows) {
        for (let i = 0; i < width; i++) { ids.push(tokens[i] ?? pad); mask.push(+(i < tokens.length)); }
        for (let i = 0; i < markers; i++) { pos.push(positions[i] ?? 0); present.push(+(i < positions.length)); }
        types.push(kind);
      }
      const output = await graph.run({
        input_ids: ints(ort, ids, [n, width]), attention_mask: ints(ort, mask, [n, width]),
        marker_pos: ints(ort, pos, [n, markers]), qtype: ints(ort, types, [n]),
        marker_mask: new ort.Tensor("bool", Uint8Array.from(present), [n, markers]),
      });
      const head = tensor => {
        if (tensor?.type !== "float32" || tensor.dims.length !== 2 || tensor.dims[0] !== n) {
          throw new Error("Invalid Laya graph output.");
        }
        return tensor.data;
      };
      return { answer: JSON.parse(encoder.finish(head(output.logits), head(output.act_logits), n)) };
    };
  } catch (error) {
    encoder.free();
    throw error;
  }
}
