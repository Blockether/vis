import { requireNativeModule, type NativeModule } from 'expo';

import type {
  TranscriptionDictation,
  TranscriptionFailure,
  TranscriptionLanguage,
  TranscriptionMode,
  TranscriptionReady,
  TranscriptionResult,
  TranscriptionStatus,
} from './transcription.generated';

/** One JSON reply of the engine. `T` says which. */
type Json<T> = string & { readonly reply?: T };

export const parse = <T>(json: Json<T>): T => JSON.parse(json);

type VisSpeechEvents = {
  onProgress(event: { percent: number }): void;
  /** After each audio that the engine took. Audio that waited comes as one. */
  onDictation(event: {
    reply: Json<TranscriptionDictation | TranscriptionFailure>;
  }): void;
};

declare class VisSpeechModule extends NativeModule<VisSpeechEvents> {
  status(): Promise<Json<TranscriptionStatus>>;
  /** Moves a directory with all model files into private storage without a backup. */
  install(directoryUri: string): Promise<void>;
  remove(): Promise<void>;
  /** Opens the models first when they are closed. */
  transcribe(
    recordingUri: string,
    language: TranscriptionLanguage | 'auto',
    mode: TranscriptionMode,
  ): Promise<Json<TranscriptionResult | TranscriptionFailure>>;
  /** Call it only while `transcribe` runs. */
  cancel(): void;
  /** Opens the models first when they are closed. `silence` is in milliseconds, and 0 never ends the dictation. */
  startDictation(
    language: TranscriptionLanguage | 'auto',
    mode: TranscriptionMode,
    silence: number,
  ): Promise<Json<TranscriptionReady | TranscriptionFailure>>;
  /** Mono float32 samples at 16 kHz. */
  feedDictation(audio: ArrayBuffer): void;
  finishDictation(): Promise<Json<TranscriptionResult | TranscriptionFailure>>;
  cancelDictation(): Promise<void>;
  unload(): Promise<void>;
}

export const engine = requireNativeModule<VisSpeechModule>('VisSpeech');
