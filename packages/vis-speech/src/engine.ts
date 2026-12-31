import { requireNativeModule, type NativeModule } from 'expo';

/** A part of the text and its place in the recording. */
export type Timed = {
  text: string;
  start_ms: number;
  end_ms: number;
};

export type Word = Timed & {
  /** From 0 to 1. Absent when a correction replaced the word. */
  confidence?: number;
};

export type Transcript = {
  text: string;
  segments: Timed[];
  words: Word[];
};

/** The codes that the engine sends to an app. See `vis-inference-ffi/README.md`. */
export type EngineErrorCode =
  | 'busy'
  | 'cancelled'
  | 'internal'
  | 'invalid_arguments'
  | 'invalid_pcm'
  | 'invalid_wav'
  | 'model_corrupt'
  | 'model_load_failed'
  | 'models_missing'
  | 'transcription_failed'
  | 'unsupported_language'
  | 'unsupported_mode';

export type StatusReply = {
  event: 'status';
  asr_model_installed: boolean;
  vad_model_installed: boolean;
};

export type TranscriptReply =
  | (Transcript & { event: 'result' })
  | { event: 'error'; code: EngineErrorCode; error: string };

/** One JSON reply of the engine. `T` says which. */
type Json<T> = string & { readonly reply?: T };

export const parse = <T>(json: Json<T>): T => JSON.parse(json);

type VisSpeechEvents = {
  onProgress(event: { percent: number }): void;
};

declare class VisSpeechModule extends NativeModule<VisSpeechEvents> {
  status(): Promise<Json<StatusReply>>;
  /** Moves a directory with all model files into private storage without a backup. */
  install(directoryUri: string): Promise<void>;
  remove(): Promise<void>;
  /** Opens the models first when they are closed. */
  transcribe(
    recordingUri: string,
    language: string,
    mode: string,
  ): Promise<Json<TranscriptReply>>;
  /** Call it only while `transcribe` runs. */
  cancel(): void;
  unload(): Promise<void>;
}

export const engine = requireNativeModule<VisSpeechModule>('VisSpeech');
