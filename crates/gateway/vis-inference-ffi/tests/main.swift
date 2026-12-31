import Foundation
import VisTranscribe

let models = CommandLine.arguments[1]
let dir = CommandLine.arguments[2]
var handle: OpaquePointer?

func emit(_ name: String, _ response: UnsafeMutablePointer<CChar>?) {
    defer { vis_transcribe_free(response) }
    print(name, String(cString: response!))
}

func memory(_ stage: String) {
    var info = mach_task_basic_info()
    var count = mach_msg_type_number_t(MemoryLayout.size(ofValue: info) / 4)
    let status = withUnsafeMutablePointer(to: &info) {
        $0.withMemoryRebound(to: integer_t.self, capacity: Int(count)) {
            task_info(mach_task_self_, task_flavor_t(MACH_TASK_BASIC_INFO), $0, &count)
        }
    }
    precondition(status == KERN_SUCCESS)
    print("memory", stage, info.resident_size, info.resident_size_max)
}

memory("start")
emit("missing", vis_transcribe_open(dir, &handle))
precondition(handle == nil)
emit("corrupt", vis_transcribe_open(dir + "/bad", &handle))
precondition(handle == nil)
emit("status", vis_transcribe_status(models))
emit("open", vis_transcribe_open(models, &handle))
precondition(handle != nil)
memory("loaded")
emit("pcm16", vis_transcribe_wav(handle, dir + "/pl16.wav", "pl", "clean", nil, nil))
emit("auto", vis_transcribe_wav(handle, dir + "/pl.wav", "auto", "verbatim", nil, nil))
emit("pl", vis_transcribe_wav(handle, dir + "/pl.wav", "pl", "clean", nil, nil))
let audio = try Data(contentsOf: URL(fileURLWithPath: dir + "/pl.wav"))
let samples = audio.dropFirst(44).withUnsafeBytes { Array($0.bindMemory(to: Float.self)) }
emit("pcm", vis_transcribe_pcm(handle, samples, samples.count, "pl", "clean", nil, nil))
emit("cancel", vis_transcribe_wav(handle, dir + "/long.wav", "pl", "clean", { ctx, percent in
    print("cancel_progress", percent)
    if percent > 20 { vis_transcribe_cancel(OpaquePointer(ctx)) }
}, UnsafeMutableRawPointer(handle)))
emit("tak", vis_transcribe_wav(handle, dir + "/tak.wav", "pl", "verbatim", nil, nil))
let silence = [Float](repeating: 0, count: 16000)
emit("silence", vis_transcribe_pcm(handle, silence, silence.count, "auto", "clean", nil, nil))
emit("long", vis_transcribe_wav(handle, dir + "/long.wav", "pl", "verbatim", { _, percent in
    print("progress", percent)
}, nil))
emit("live_start", vis_transcribe_live_start(handle, "pl", "clean", 1500))
emit("live_busy", vis_transcribe_pcm(handle, samples, samples.count, "pl", "clean", nil, nil))
let spoken = samples + [Float](repeating: 0, count: 32000)
for start in stride(from: 0, to: spoken.count, by: 1600) {
    let part = Array(spoken[start..<min(start + 1600, spoken.count)])
    emit("live", vis_transcribe_live_feed(handle, part, part.count))
}
emit("live_result", vis_transcribe_live_finish(handle))
emit("live_closed", vis_transcribe_live_feed(handle, silence, silence.count))
memory("decoded")
vis_transcribe_close(handle)
memory("closed")
