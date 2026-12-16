import Darwin
import Foundation
import MLX
import MLXLLM
import MLXLMCommon
import Metal

private struct Request: Decodable {
  let prompt: String
  let maxTokens: Int
  let temperature: Float
  let raw: Bool

  enum CodingKeys: String, CodingKey {
    case prompt, temperature, raw
    case maxTokens = "max_tokens"
  }
}

private struct Answer: Encodable {
  let text: String
  let promptTokens: Int
  let generatedTokens: Int

  enum CodingKeys: String, CodingKey {
    case text
    case promptTokens = "prompt_tokens"
    case generatedTokens = "generated_tokens"
  }
}

private enum Failure: String, Error {
  case invalid = "Invalid MLX request"
  case unavailable = "MLX requires Metal and mlx.metallib beside vis-mlx"
  case load = "Cannot load local MLX model or tokenizer"
  case generate = "MLX generation failed"
}

private func ready() -> Bool {
  guard let device = MTLCreateSystemDefaultDevice(),
    let executable = Bundle.main.executableURL,
    (try? device.makeLibrary(
      URL: executable.deletingLastPathComponent()
        .appending(component: "mlx.metallib"))) != nil
  else { return false }
  // Force MLX to dispatch a kernel, not just discover a Metal device.
  return sqrt(MLXArray([4.0 as Float]), stream: .gpu).item(Float.self) == 2
}

private func generate(_ request: Request, model: ModelContainer) async throws -> Answer {
  let input: LMInput
  if request.raw {
    input = LMInput(tokens: MLXArray(await model.encode(request.prompt)))
  } else {
    input = try await model.prepare(input: UserInput(prompt: request.prompt))
  }
  guard input.text.tokens.size > 0 else { throw Failure.invalid }
  let parameters = GenerateParameters(
    maxTokens: request.maxTokens, temperature: request.temperature)
  var text = ""
  for await event in try await model.generate(input: input, parameters: parameters) {
    switch event {
    case .chunk(let chunk): text += chunk
    case .info(let info):
      return Answer(
        text: text, promptTokens: info.promptTokenCount,
        generatedTokens: info.generationTokenCount)
    default: continue
    }
  }
  throw Failure.generate
}

@main
private enum Helper {
  static func main() async throws {
    let args = CommandLine.arguments
    guard args.count == 2 else { exit(EX_USAGE) }
    // Tokenizers can print warnings. Only replies belong on the wire.
    let fd = dup(STDOUT_FILENO)
    guard fd >= 0, dup2(STDERR_FILENO, STDOUT_FILENO) >= 0 else { exit(EX_IOERR) }
    let output = FileHandle(fileDescriptor: fd, closeOnDealloc: true)
    func send(_ value: some Encodable) throws {
      var data = try JSONEncoder().encode(value)
      data.append(10)
      try output.write(contentsOf: data)
    }
    if args[1] == "--probe" {
      guard ready() else { exit(EX_UNAVAILABLE) }
      try send(["devices": ["metal"]])
      return
    }
    guard args[1].hasPrefix("/") else { exit(EX_USAGE) }
    let directory = URL(fileURLWithPath: args[1], isDirectory: true)
    var model: ModelContainer?
    while let line = readLine() {
      guard let request = try? JSONDecoder().decode(Request.self, from: Data(line.utf8)),
        !request.prompt.isEmpty, request.maxTokens > 0,
        request.temperature.isFinite, request.temperature >= 0
      else {
        try send(["error": Failure.invalid.rawValue])
        continue
      }
      if model == nil {
        guard ready() else {
          try send(["error": Failure.unavailable.rawValue])
          continue
        }
        model = try? await LLMModelFactory.shared.loadContainer(
          configuration: ModelConfiguration(directory: directory))
      }
      guard let model else {
        try send(["error": Failure.load.rawValue])
        continue
      }
      do {
        let answer = try await generate(request, model: model)
        try send(answer)
      } catch {
        try send(["error": (error as? Failure ?? .generate).rawValue])
      }
    }
  }
}
