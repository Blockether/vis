import type { GatewayClient } from './gateway';
import { getSpeechPrefs } from './storage';
import type { VoiceLiveCapabilities, VoiceModel } from './wire.generated';

export type VoiceModelSource = Pick<GatewayClient, 'speechModel' | 'voiceModel'>;

/** How often a download refreshes its progress. */
const POLL_MS = 1200;

/** What a local model does: it writes down speech, or it speaks. */
export type VoiceModelKind = 'transcription' | 'voice';
export type VoiceModelState = Pick<VoiceModel, 'status' | 'phase' | 'progress' | 'error'>;
/** A model that a hands-free start waits for. */
export type VoiceDownload = { kind: VoiceModelKind; model: VoiceModel };

/** What happens to a model that is not ready, without its percent. */
export function voiceModelAction(kind: VoiceModelKind, { status, phase, error }: VoiceModelState): string | null {
  if (status === 'downloading') return `${phase === 'extracting' ? 'Unpacking' : 'Downloading'} ${kind} model`;
  if (status !== 'failed') return null;
  return `${kind === 'voice' ? 'Voice' : 'Transcription'} model failed${error ? ` · ${error}` : ''}`;
}

/** One wording for a model that is not ready, for dictation and hands-free voice. */
export function voiceModelLabel(kind: VoiceModelKind, model: VoiceModelState): string | null {
  const action = voiceModelAction(kind, model);
  if (!action || model.status !== 'downloading') return action;
  return `${action}${model.progress == null ? '…' : ` · ${Math.round(model.progress)}%`}`;
}

/** Whether the voice that this device chose can speak without a download. */
async function canSpeak(client: VoiceModelSource, { available, engine, providers }: VoiceLiveCapabilities['engines']['tts']): Promise<boolean> {
  // Without providers the answer is about the local model alone.
  if (!providers.length) return available;
  const { ttsEngine } = await getSpeechPrefs();
  if (ttsEngine && providers.includes(ttsEngine)) return true;
  return (await client.speechModel({ engine })).status === 'ready';
}

/** Read a model until its download ends. `read` starts the download on its first call. */
async function awaitModel(
  kind: VoiceModelKind,
  read: (start: boolean) => Promise<VoiceModel>,
  isCurrent: () => boolean,
  onDownload: (download: VoiceDownload) => void,
): Promise<void> {
  let model = await read(true);
  while (isCurrent() && model.status === 'downloading') {
    onDownload({ kind, model });
    await new Promise((done) => setTimeout(done, POLL_MS));
    if (!isCurrent()) return;
    // A missed reading is no failure of the download. The next one asks again.
    model = await read(false).catch(() => model);
  }
  if (!isCurrent() || model.status === 'ready') return;
  if (model.licenses?.length) throw new Error(`Accept the terms of the ${kind} model in the speech settings first.`);
  throw new Error(voiceModelLabel(kind, model) ?? `This gateway has no ${kind} model to use.`);
}

/** Download the local models that a conversation needs. Resolves when Vis can hear and speak, or when `isCurrent` ends. */
export async function prepareVoice(
  client: VoiceModelSource,
  { available, engines: { asr, tts } }: VoiceLiveCapabilities,
  isCurrent: () => boolean,
  onDownload: (download: VoiceDownload) => void,
): Promise<void> {
  // The recognizer brings the detector that cuts the utterances.
  if (!available && !asr.available)
    await awaitModel('transcription', (start) => client.voiceModel({ start, engine: asr.engine }), isCurrent, onDownload);
  if (!isCurrent() || await canSpeak(client, tts) || !isCurrent()) return;
  await awaitModel('voice', (start) => client.speechModel({ start, engine: tts.engine }), isCurrent, onDownload);
}
