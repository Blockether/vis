import type { GatewayClient } from './gateway';
import { getSpeechPrefs } from './storage';
import type { VoiceLiveCapabilities, VoiceModel } from './wire.generated';

export type VoiceModelSource = Pick<GatewayClient, 'speechModel' | 'voiceModel'>;

/** How often a download refreshes its progress. */
const POLL_MS = 1200;

/** One wording for a voice model that is not ready, for dictation and hands-free voice. */
export function voiceModelLabel({ status, phase, progress, error }: Pick<VoiceModel, 'status' | 'phase' | 'progress' | 'error'>): string | null {
  if (status === 'downloading') {
    const action = phase === 'extracting' ? 'Unpacking' : 'Downloading';
    return `${action} voice model${progress == null ? '…' : ` · ${Math.round(progress)}%`}`;
  }
  return status === 'failed' ? `Voice model failed${error ? ` · ${error}` : ''}` : null;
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
  read: (start: boolean) => Promise<VoiceModel>,
  isCurrent: () => boolean,
  onDownload: (model: VoiceModel) => void,
): Promise<void> {
  let model = await read(true);
  while (isCurrent() && model.status === 'downloading') {
    onDownload(model);
    await new Promise((done) => setTimeout(done, POLL_MS));
    if (!isCurrent()) return;
    // A missed reading is no failure of the download. The next one asks again.
    model = await read(false).catch(() => model);
  }
  if (!isCurrent() || model.status === 'ready') return;
  if (model.licenses?.length) throw new Error('Accept the terms of the voice model in the speech settings first.');
  throw new Error(voiceModelLabel(model) ?? 'This gateway has no voice model to use.');
}

/** Download the local models that a conversation needs. Resolves when Vis can hear and speak, or when `isCurrent` ends. */
export async function prepareVoice(
  client: VoiceModelSource,
  { available, engines: { asr, tts } }: VoiceLiveCapabilities,
  isCurrent: () => boolean,
  onDownload: (model: VoiceModel) => void,
): Promise<void> {
  // The recognizer brings the detector that cuts the utterances.
  if (!available && !asr.available)
    await awaitModel((start) => client.voiceModel({ start, engine: asr.engine }), isCurrent, onDownload);
  if (!isCurrent() || await canSpeak(client, tts) || !isCurrent()) return;
  await awaitModel((start) => client.speechModel({ start, engine: tts.engine }), isCurrent, onDownload);
}
