import { requireNativeModule, type NativeModule } from 'expo';

import type {
  TranscriptionFailure,
  TranscriptionLanguage,
  TranscriptionMode,
  TranscriptionResult,
  TranscriptionStatus,
} from './transcription.generated';

/** One JSON reply of the engine. `T` says which. */
type Json<T> = string & { readonly reply?: T };

export const parse = <T>(json: Json<T>): T => JSON.parse(json);

type VisSpeechEvents = {
  onProgress(event: { percent: number }): void;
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
  unload(): Promise<void>;
}

export const engine = requireNativeModule<VisSpeechModule>('VisSpeech');
