import { DictationSocket } from '../../lib/dictation-socket';
import { savePendingVoice } from '../../lib/pending-voice';
import type { WavRecording } from '../../lib/voice';

// WebKit acquisition and cleanup can outlive the screen that started them.
let dictationAudioWork: Promise<void> = Promise.resolve();

export function trackDictationAudio(work: Promise<void>): void {
  // An earlier failure stops one handoff only. It must not fail the work that follows.
  const earlier = dictationAudioWork.catch(() => undefined);
  dictationAudioWork = Promise.all([earlier, work]).then(() => undefined);
  void dictationAudioWork.catch(() => undefined);
}

/** Keep what a dictation captured in the outbox; true when there was speech to keep. */
export async function shelveDictation(recording: WavRecording & { socket?: DictationSocket }, mailbox: string): Promise<boolean> {
  const wav = await recording.stop().catch(async () => {
    await recording.cancel();
    return null;
  });
  recording.socket?.close();
  if (!wav?.size) return false;
  await savePendingVoice(mailbox, wav);
  return true;
}

/** Wait for the tracked microphone work. A failed release rejects once, then clears. */
export async function dictationAudioSettled(): Promise<void> {
  const work = dictationAudioWork;
  try {
    await work;
  } catch (cause) {
    if (dictationAudioWork === work) dictationAudioWork = Promise.resolve();
    throw cause;
  }
}
