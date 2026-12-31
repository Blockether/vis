import { downloadModels, modelBytes, type DownloadOptions } from './download';
import { engine, parse } from './engine';
import {
  TRANSCRIPTION_LANGUAGES,
  type TranscriptionDictation,
  type TranscriptionErrorCode,
  type TranscriptionFailure,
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

/** What the engine heard so far. `text` stays. `preview` is the open phrase, and it can change. */
export type DictationUpdate = Omit<TranscriptionDictation, 'event'>;

export type DictationOptions = {
  language?: Language;
  mode?: TranscriptionMode;
  /** The seconds of silence after speech that end the dictation. 0 never ends it. The default is 1.5. */
  silence?: number;
  /** When `ended` is true, stop the microphone and call `finish`. */
  onUpdate: (update: DictationUpdate) => void;
};

export type Dictation = {
  /** Takes all audio of the microphone, silence too: mono float32 samples at 16 kHz. */
  feed: (audio: ArrayBuffer) => void;
  /** Reads the last phrase and returns the whole text. */
  finish: () => Promise<Transcript>;
  /** Drops the dictation. */
  cancel: () => Promise<void>;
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
let dictation: Dictation | undefined;

/** The engine does one job at a time. */
function assertIdle() {
  if (transcribing) throw new SpeechError('busy', 'A transcription is running');
  if (dictation) throw new SpeechError('busy', 'A dictation is open');
}

/** The error of a failure. */
async function failure({ code, error }: TranscriptionFailure) {
  // Without the damaged files, `status` tells the app to download again.
  if (code === 'model_corrupt') await engine.remove();
  return new SpeechError(code, error);
}

function transcript({ text = '', segments, words }: TranscriptionResult): Transcript {
  return { text, segments, words };
}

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
  assertIdle();
  transcribing = true;
  const subscription = engine.addListener('onProgress', ({ percent }) =>
    onProgress?.(percent / 100),
  );
  try {
    const reply = parse(await engine.transcribe(uri, language, mode));
    if (reply.event === 'error') throw await failure(reply);
    return transcript(reply);
  } finally {
    subscription.remove();
    transcribing = false;
  }
}

async function dictate({
  language = 'auto',
  mode = 'verbatim',
  silence = 1.5,
  onUpdate,
}: DictationOptions): Promise<Dictation> {
  assertIdle();
  let failed: TranscriptionFailure | undefined;
  let last: DictationUpdate = { text: '', preview: '', speaking: false, ended: false };

  let subscription: { remove(): void } | undefined;
  const close = () => {
    subscription?.remove();
    if (dictation === current) dictation = undefined;
  };
  const assertOpen = () => {
    if (dictation !== current) throw new SpeechError('cancelled', 'The dictation is closed');
  };
  const current: Dictation = {
    feed(audio) {
      if (dictation === current && !last.ended) engine.feedDictation(audio);
    },
    async finish() {
      assertOpen();
      subscription?.remove();
      try {
        const reply = parse(await engine.finishDictation());
        assertOpen();
        if (failed) throw await failure(failed);
        if (reply.event === 'error') throw await failure(reply);
        return transcript(reply);
      } finally {
        close();
      }
    },
    async cancel() {
      if (dictation !== current) return;
      close();
      await engine.cancelDictation();
    },
  };

  dictation = current;
  try {
    const reply = parse(await engine.startDictation(language, mode, Math.round(silence * 1000)));
    if (reply.event === 'error') throw await failure(reply);
    assertOpen();
  } catch (error) {
    close();
    throw error;
  }
  // Not before the start: an update of the dictation before could still arrive.
  subscription = engine.addListener('onDictation', ({ reply }) => {
    const update = parse(reply);
    if (failed) return;
    if (update.event === 'error') {
      // `finish` throws it.
      failed = update;
      last = { ...last, speaking: false, ended: true };
    } else {
      const { text, preview, speaking, ended } = update;
      last = { text, preview, speaking, ended };
    }
    onUpdate(last);
  });
  return current;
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
  /** Turns the audio of a microphone into live text. Loads the models on first use. */
  dictate,
  /** Stops `transcribe`, which then throws `cancelled`. The current part of up to 20 s can finish first. */
  cancel() {
    if (transcribing) engine.cancel();
  },
  /** Releases about 850 MB of memory and cancels a dictation. The next `transcribe` loads the models again. */
  async unload() {
    await dictation?.cancel();
    await engine.unload();
  },
  /** Deletes the models from the device. */
  async remove() {
    await dictation?.cancel();
    await engine.remove();
  },
};
