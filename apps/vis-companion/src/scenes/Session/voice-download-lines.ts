import type { StatusLine } from '@/components/StatusLines/StatusLines';
import { voiceModelAction, type VoiceModelKind, type VoiceModelState } from '@/lib/live-voice-model';
import type { SessionViewModel } from './model';

type ShownModel = { kind: VoiceModelKind; model: VoiceModelState };

/** The models to show above the composer: the one that hands-free waits for and the one of dictation. */
function shownModels(model: SessionViewModel): ShownModel[] {
  const { securePage, voiceRequested, speechDownload } = model.voiceState;
  const { voiceModel } = model.voiceCapabilities;
  const shown: ShownModel[] = speechDownload ? [speechDownload] : [];
  // Hands-free may wait for the same model as dictation. It then shows once.
  if (!voiceModel || speechDownload?.kind === 'transcription') return shown;
  const isShown = voiceModel.status === 'downloading' ? securePage : voiceRequested && voiceModel.status === 'failed';
  return isShown ? [{ kind: 'transcription', model: voiceModel }, ...shown] : shown;
}

/** The downloads of local speech models, one status line each. */
export function voiceDownloadLines(model: SessionViewModel): StatusLine[] {
  const { speechDownload, setVoiceRequested } = model.voiceState;
  return shownModels(model).flatMap(({ kind, model: download }) => {
    const text = voiceModelAction(kind, download);
    if (!text) return [];
    const isFailed = download.status === 'failed';
    return [{
      id: `download-${kind}`,
      text,
      state: isFailed ? 'failed' : 'running',
      progress: download.progress == null ? undefined : download.progress / 100,
      // The toolbar of hands-free voice already announces its own download.
      isAnnounced: kind !== speechDownload?.kind,
      onDismiss: isFailed ? () => setVoiceRequested(false) : undefined,
    } satisfies StatusLine];
  });
}
