import { CloseButton } from '@/components/ui/button';
import { ProgressMeter } from '../../components/ProgressMeter';
import { keepKeyboard } from '../../lib/keyboard';
import { voiceModelAction, type VoiceModelKind, type VoiceModelState } from '../../lib/live-voice-model';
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

function ModelProgress({ kind, model, isAnnounced, onDismiss }: ShownModel & { isAnnounced: boolean; onDismiss: () => void }) {
  const action = voiceModelAction(kind, model);
  if (!action) return null;
  const { progress } = model;
  const isFailed = model.status === 'failed';
  const hasMeter = !isFailed && progress != null;
  return (
    <div data-voice-download={kind} className={`flex min-w-0 items-center gap-(--layout-xs) ${isFailed ? 'text-err-ink' : 'text-dialog-hint'}`}>
      <span role={isAnnounced ? 'status' : undefined} title={action} className="min-w-0 truncate">
        {action}{!isFailed && !hasMeter && '…'}
      </span>
      {hasMeter && (
        <>
          <span className="w-12 shrink-0"><ProgressMeter value={progress / 100} label={action} /></span>
          <span aria-hidden="true" className="shrink-0 figures-table">{Math.round(progress)}%</span>
        </>
      )}
      {isFailed && <CloseButton type="button" size="sm" aria-label="Dismiss notice" onMouseDown={keepKeyboard} onClick={onDismiss} />}
    </div>
  );
}

/** The downloads of local speech models, in one small row. The draft below stays free for writing. */
export function VoiceDownloadRow({ model }: { model: SessionViewModel }) {
  const { speechDownload, setVoiceRequested } = model.voiceState;
  const shown = shownModels(model);
  if (!shown.length) return null;
  return (
    <div className="w-full min-w-0 border-b border-edge max-sm:bg-ink sm:border sm:border-b-0 sm:border-field-edge edge-inner">
      <div className="flex flex-wrap items-center gap-x-(--layout-md) py-(--layout-hairline) face-app type-session-badge">
        {shown.map((item) => (
          // The toolbar of hands-free voice already announces its own download.
          <ModelProgress key={item.kind} {...item} isAnnounced={item.kind !== speechDownload?.kind} onDismiss={() => setVoiceRequested(false)} />
        ))}
      </div>
    </div>
  );
}
