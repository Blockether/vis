// Run with swift Tests/Smoke.swift /absolute/path/to/vis-mlx.
import Foundation

let executable = URL(fileURLWithPath: CommandLine.arguments[1])
let directory = FileManager.default.temporaryDirectory.appending(component: UUID().uuidString)
try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: false)
defer { try? FileManager.default.removeItem(at: directory) }

func run(_ arg: String, _ input: String = "", success: Bool = true) throws -> [[String: Any]] {
  let process = Process()
  process.executableURL = executable
  process.arguments = [arg]
  let stdin = Pipe()
  let stdout = Pipe()
  process.standardInput = stdin
  process.standardOutput = stdout
  try process.run()
  stdin.fileHandleForWriting.write(Data(input.utf8))
  stdin.fileHandleForWriting.closeFile()
  let data = stdout.fileHandleForReading.readDataToEndOfFile()
  process.waitUntilExit()
  precondition(
    process.terminationReason == .exit && (process.terminationStatus == 0) == success,
    "\(arg): status \(process.terminationStatus)")
  return try data.split(separator: 10).map {
    try JSONSerialization.jsonObject(with: $0) as! [String: Any]
  }
}

let probe = try run("--probe")
precondition(probe.count == 1 && probe[0]["devices"] as? [String] == ["metal"])
_ = try run("relative", success: false)
let raw = #"{"prompt":"a","raw":true,"max_tokens":2,"temperature":0}"#
let missing = try run(directory.path, raw)
precondition(missing.count == 1 && missing[0]["error"] is String)

// A one-layer, zero-weight Llama always picks token zero at temperature zero.
func put(_ name: String, _ contents: String) throws {
  try Data(contents.utf8).write(to: directory.appending(component: name))
}
try put(
  "config.json",
  #"""
  {"model_type":"llama","hidden_size":32,"intermediate_size":32,"num_hidden_layers":1,
   "num_attention_heads":1,"rms_norm_eps":0.00001,"vocab_size":2,"tie_word_embeddings":true}
  """#)
try put(
  "tokenizer_config.json",
  #"""
  {"tokenizer_class":"PreTrainedTokenizerFast","chat_template":"aaa"}
  """#)
try put(
  "tokenizer.json",
  #"""
  {"model":{"type":"BPE","vocab":{"a":0,"b":1},"merges":[]},"added_tokens":[]}
  """#)
var header = [String: Any]()
var size = 0
func weight(_ name: String, _ shape: [Int]) {
  let end = size + 4 * shape.reduce(1, *)
  header["model." + name + ".weight"] = [
    "shape": shape, "dtype": "F32", "data_offsets": [size, end],
  ]
  size = end
}
weight("embed_tokens", [2, 32])
weight("norm", [32])
weight("layers.0.input_layernorm", [32])
weight("layers.0.post_attention_layernorm", [32])
for key in [
  "self_attn.q", "self_attn.k", "self_attn.v", "self_attn.o", "mlp.gate", "mlp.up", "mlp.down",
] {
  weight("layers.0." + key + "_proj", [32, 32])
}
var metadata = try JSONSerialization.data(withJSONObject: header)
while metadata.count % 8 != 0 { metadata.append(32) }
let length = withUnsafeBytes(of: UInt64(metadata.count).littleEndian) { Data($0) }
try (length + metadata + Data(count: size)).write(
  to: directory.appending(component: "model.safetensors"))
let chat = raw.replacingOccurrences(of: "true", with: "false")
let replies = try run(directory.path, "bad\n\(raw)\n\(chat)\n")
print(replies)
precondition(replies.count == 3 && replies[0]["error"] is String)
for i in 1...2 {
  precondition(replies[i]["prompt_tokens"] as? Int == (i == 1 ? 1 : 3))
  precondition(replies[i]["generated_tokens"] as? Int == 2)
  precondition(replies[i]["text"] as? String == "aa")
}
