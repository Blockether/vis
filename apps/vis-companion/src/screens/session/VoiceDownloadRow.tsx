import { CloseButton } from '@/components/ui/button';
import { FOOTER_TITLE } from '@/components/ui/classes';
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
    <div
      data-voice-download={kind}
      className={`col-span-full grid grid-cols-subgrid items-center border-b border-edge footer-row-height edge-inner sm:border-field-edge sm:last:border-b-0 ${FOOTER_TITLE} ${isFailed ? 'text-err-ink' : 'text-vis-message'}`}
    >
      <span role={isAnnounced ? 'status' : undefined} title={action} className={`min-w-0 truncate ${hasMeter ? '' : 'col-span-2'}`}>
        {action}{!isFailed && !hasMeter && '...'}
      </span>
      {hasMeter && (
        <>
          <ProgressMeter value={progress / 100} label={action} />
          <span aria-hidden="true" className="text-right figures-table">{Math.round(progress)}%</span>
        </>
      )}
      {isFailed && <CloseButton type="button" size="sm" aria-label="Dismiss notice" onMouseDown={keepKeyboard} onClick={onDismiss} />}
    </div>
  );
}

/** The downloads of local speech models, one line each, like the phase line above. The bars share their start and end. */
export function VoiceDownloadRow({ model }: { model: SessionViewModel }) {
  const { speechDownload, setVoiceRequested } = model.voiceState;
  const shown = shownModels(model);
  if (!shown.length) return null;
  return (
    <div className="grid w-full min-w-0 grid-cols-[auto_minmax(0,1fr)_auto] gap-x-(--layout-gap) max-sm:bg-ink sm:border sm:border-b-0 sm:border-field-edge">
      {shown.map((item) => (
        // The toolbar of hands-free voice already announces its own download.
        <ModelProgress key={item.kind} {...item} isAnnounced={item.kind !== speechDownload?.kind} onDismiss={() => setVoiceRequested(false)} />
      ))}
    </div>
  );
}
