import { downloadModels, modelBytes, type DownloadOptions } from './download';
import { engine, parse } from './engine';
import {
  TRANSCRIPTION_LANGUAGES,
  type TranscriptionErrorCode,
  type TranscriptionLanguage,
  type TranscriptionMode,
  type TranscriptionResult,
} from './transcription.generated';

export type { DownloadOptions } from './download';
export type {
  TranscriptionErrorCode as ErrorCode,
  TranscriptionMode as Mode,
  TranscriptionSegment as Segment,
  TranscriptionWord as Word,
} from './transcription.generated';

/** The languages of the model. `auto` detects the language of each part. */
export const languages = ['auto', ...TRANSCRIPTION_LANGUAGES] as const;

export type Language = TranscriptionLanguage | 'auto';

export type Transcript = Required<Omit<TranscriptionResult, 'event'>>;

export type TranscribeOptions = {
  language?: Language;
  /** `verbatim` keeps each word. `clean` removes fillers and corrects technical terms. */
  mode?: TranscriptionMode;
  /** Gets the finished part, from 0 to 1. */
  onProgress?: (progress: number) => void;
};

export class SpeechError extends Error {
  override name = 'SpeechError';

  constructor(
    readonly code: TranscriptionErrorCode,
    message: string,
  ) {
    super(message);
  }
}

let downloading = false;
let transcribing = false;

async function status() {
  const reply = parse(await engine.status());
  return reply.asr_model_installed && reply.vad_model_installed
    ? 'ready'
    : 'missing';
}

async function download(options: DownloadOptions = {}) {
  if (downloading) throw new SpeechError('busy', 'A download is running');
  downloading = true;
  try {
    if ((await status()) === 'missing') await downloadModels(options);
  } finally {
    downloading = false;
  }
}

async function transcribe(
  uri: string,
  { language = 'auto', mode = 'verbatim', onProgress }: TranscribeOptions = {},
): Promise<Transcript> {
  if (transcribing) throw new SpeechError('busy', 'A transcription is running');
  transcribing = true;
  const subscription = engine.addListener('onProgress', ({ percent }) =>
    onProgress?.(percent / 100),
  );
  try {
    const reply = parse(await engine.transcribe(uri, language, mode));
    if (reply.event === 'error') {
      // Without the damaged files, `status` tells the app to download again.
      if (reply.code === 'model_corrupt') await engine.remove();
      throw new SpeechError(reply.code, reply.error);
    }
    const { text = '', segments, words } = reply;
    return { text, segments, words };
  } finally {
    subscription.remove();
    transcribing = false;
  }
}

export const Speech = {
  /** The size of the models in bytes. */
  modelBytes,
  /** `ready` when all model files are on the device. */
  status,
  /** Downloads the models. Does nothing when they are on the device. */
  download,
  /** Transcribes a 16 kHz WAV file (PCM16 or float32). Loads the models on first use. */
  transcribe,
  /** Stops `transcribe`, which then throws `cancelled`. The current part of up to 20 s can finish first. */
  cancel() {
    if (transcribing) engine.cancel();
  },
  /** Releases about 850 MB of memory. The next `transcribe` loads the models again. */
  unload: () => engine.unload(),
  /** Deletes the models from the device. */
  remove: () => engine.remove(),
};
