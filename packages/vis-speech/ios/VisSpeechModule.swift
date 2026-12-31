import ExpoModulesCore
import Foundation
import VisTranscribe
import os

private let progressEvent = "onProgress"

/// Each function that returns a string returns one JSON reply of the engine. `src/engine.ts` has its type.
public final class VisSpeechModule: Module {
  // The engine allows one call at a time, and a call can take minutes. Only this queue touches `engine`.
  private let queue = DispatchQueue(label: "com.blockether.vis.speech", qos: .userInitiated)
  private var engine: OpaquePointer?
  private let cancelled = OSAllocatedUnfairLock(initialState: false)

  public func definition() -> ModuleDefinition {
    Name("VisSpeech")
    Events(progressEvent)

    AsyncFunction("status") { () -> String in
      take(vis_transcribe_status(try self.models().path))
    }

    // Move a complete download into place. The engine checks the hashes when it opens the models.
    AsyncFunction("install") { (download: URL) in
      self.close()
      var models = try self.models()
      let files = FileManager.default
      if files.fileExists(atPath: models.path) { try files.removeItem(at: models) }
      try files.createDirectory(at: models.deletingLastPathComponent(), withIntermediateDirectories: true)
      try files.moveItem(at: download, to: models)
      var values = URLResourceValues()
      values.isExcludedFromBackup = true
      try models.setResourceValues(values)
    }.runOnQueue(queue)

    AsyncFunction("remove") {
      self.close()
      let models = try self.models()
      if FileManager.default.fileExists(atPath: models.path) {
        try FileManager.default.removeItem(at: models)
      }
    }.runOnQueue(queue)

    AsyncFunction("transcribe") { (recording: URL, language: String, mode: String) -> String in
      // JavaScript sends a cancel only during a call, so the flag always belongs to this one.
      defer { self.cancelled.withLock { $0 = false } }
      if self.engine == nil {
        let reply = take(vis_transcribe_open(try self.models().path, &self.engine))
        if self.engine == nil { return reply }
      }
      let context = Unmanaged.passUnretained(self).toOpaque()
      return take(vis_transcribe_wav(self.engine, recording.path, language, mode, { context, percent in
        guard let context else { return }
        Unmanaged<VisSpeechModule>.fromOpaque(context).takeUnretainedValue().report(percent)
      }, context))
    }.runOnQueue(queue)

    Function("cancel") {
      self.cancelled.withLock { $0 = true }
    }

    AsyncFunction("unload") {
      self.close()
    }.runOnQueue(queue)

    OnDestroy {
      self.cancelled.withLock { $0 = true }
      self.queue.async { self.close() }
    }
  }

  /// Runs on the queue, between the parts of a recording.
  private func report(_ percent: UInt32) {
    if cancelled.withLock({ $0 }) { vis_transcribe_cancel(engine) }
    sendEvent(progressEvent, ["percent": Int(percent)])
  }

  private func models() throws -> URL {
    try FileManager.default
      .url(for: .applicationSupportDirectory, in: .userDomainMask, appropriateFor: nil, create: true)
      .appendingPathComponent("vis-speech", isDirectory: true)
  }

  private func close() {
    if let engine { vis_transcribe_close(engine) }
    engine = nil
  }
}

/// Copy a reply of the engine and free it.
private func take(_ reply: UnsafeMutablePointer<CChar>?) -> String {
  guard let reply else { return "" }
  defer { vis_transcribe_free(reply) }
  return String(cString: reply)
}
