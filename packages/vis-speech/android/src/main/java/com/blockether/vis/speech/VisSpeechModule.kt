package com.blockether.vis.speech

import dev.vis.transcribe.VisTranscribe
import expo.modules.kotlin.exception.CodedException
import expo.modules.kotlin.exception.Exceptions
import expo.modules.kotlin.functions.Coroutine
import expo.modules.kotlin.jni.ArrayBuffer
import expo.modules.kotlin.modules.Module
import expo.modules.kotlin.modules.ModuleDefinition
import java.io.ByteArrayOutputStream
import java.io.File
import java.net.URI
import java.nio.ByteBuffer
import java.nio.ByteOrder
import java.util.concurrent.Executors
import java.util.concurrent.atomic.AtomicBoolean
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.asCoroutineDispatcher
import kotlinx.coroutines.withContext
import org.json.JSONObject

private const val PROGRESS_EVENT = "onProgress"
private const val DICTATION_EVENT = "onDictation"

/** Each function that returns a string returns one JSON reply of the engine. `src/engine.ts` has its type. */
class VisSpeechModule : Module() {
  // The engine allows one call at a time, and a call can take minutes. Only this thread touches `engine`.
  private val executor = Executors.newSingleThreadExecutor()
  private val worker = executor.asCoroutineDispatcher()
  private var engine: VisTranscribe? = null
  private val cancelled = AtomicBoolean()

  /** Audio of the microphone that the engine does not have yet. A busy engine then takes all of it at once. */
  private val waiting = ByteArrayOutputStream()

  private val models: File
    get() = File((appContext.reactContext ?: throw Exceptions.ReactContextLost()).noBackupFilesDir, "vis-speech")

  override fun definition() = ModuleDefinition {
    Name("VisSpeech")
    Events(PROGRESS_EVENT, DICTATION_EVENT)

    AsyncFunction("status") Coroutine { ->
      withContext(Dispatchers.IO) { native { VisTranscribe.status(models.path) } }
    }

    // Move a complete download into place. The engine checks the hashes when it opens the models.
    AsyncFunction("install") Coroutine { download: URI ->
      withContext(worker) {
        close()
        models.deleteRecursively()
        if (!File(download).renameTo(models)) throw InstallException()
      }
    }

    AsyncFunction("remove") Coroutine { ->
      withContext(worker) {
        close()
        models.deleteRecursively()
        Unit
      }
    }

    AsyncFunction("transcribe") Coroutine { recording: URI, language: String, mode: String ->
      withContext(worker) { native { transcribe(File(recording).path, language, mode) } }
    }

    Function("cancel") { cancelled.set(true) }

    AsyncFunction("startDictation") Coroutine { language: String, mode: String, silence: Int ->
      withContext(worker) {
        native {
          open() ?: run {
            take()
            engine!!.startLive(language, mode, silence)
          }
        }
      }
    }

    Function("feedDictation") { audio: ArrayBuffer ->
      val bytes = audio.withJSBytes { buffer -> ByteArray(buffer.remaining()).also(buffer::get) }
      synchronized(waiting) { waiting.write(bytes) }
      executor.execute { feed()?.let { sendEvent(DICTATION_EVENT, mapOf("reply" to it)) } }
    }

    AsyncFunction("finishDictation") Coroutine { ->
      withContext(worker) {
        feed()
        engine?.finishLive() ?: throw ClosedException()
      }
    }

    AsyncFunction("cancelDictation") Coroutine { ->
      withContext(worker) {
        take()
        engine?.cancelLive()
      }
    }

    AsyncFunction("unload") Coroutine { ->
      withContext(worker) { close() }
    }

    OnDestroy {
      cancelled.set(true)
      executor.execute { close() }
      executor.shutdown()
    }
  }

  private fun transcribe(recording: String, language: String, mode: String): String {
    try {
      open()?.let { return it }
      val open = engine!!
      return open.wav(recording, language, mode) { percent ->
        if (cancelled.get()) open.cancel()
        sendEvent(PROGRESS_EVENT, mapOf("percent" to percent))
      }
    } finally {
      // JavaScript sends a cancel only during a call, so the flag always belongs to this one.
      cancelled.set(false)
    }
  }

  /** Opens the models when they are closed. Returns the reply of a failure, which leaves no engine. */
  private fun open(): String? {
    if (engine != null) return null
    val next = VisTranscribe()
    val reply = next.open(models.path)
    if (JSONObject(reply).getString("event") != "ready") return reply
    engine = next
    return null
  }

  /** The audio that waits. */
  private fun take(): FloatArray {
    val bytes = synchronized(waiting) { waiting.toByteArray().also { waiting.reset() } }
    val floats = ByteBuffer.wrap(bytes).order(ByteOrder.nativeOrder()).asFloatBuffer()
    return FloatArray(floats.remaining()).also(floats::get)
  }

  /** Gives the engine the audio that waits. Returns null when there is none. */
  private fun feed(): String? {
    val samples = take()
    return if (samples.isEmpty()) null else engine?.feedLive(samples)
  }

  private fun close() {
    engine?.close()
    engine = null
  }

  /** The engine has no library for 32-bit processes. */
  private fun <T> native(block: () -> T): T = try {
    block()
  } catch (error: LinkageError) {
    throw UnsupportedDeviceException(error)
  }
}

private class InstallException : CodedException("Cannot move the speech models into place")

private class ClosedException : CodedException("The speech engine is closed")

private class UnsupportedDeviceException(cause: Throwable) :
  CodedException("Vis Speech needs a 64-bit device", cause)
