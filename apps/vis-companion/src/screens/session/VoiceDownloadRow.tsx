import { CloseButton } from '@/components/ui/button';
import { ProgressMeter } from '../../components/ProgressMeter';
import { keepKeyboard } from '../../lib/keyboard';
import { voiceModelAction, type VoiceModelKind, type VoiceModelState } from '../../lib/live-voice-model';
import type { SessionViewModel } from './model';

/** The model to show above the composer: one that hands-free waits for, or the one of dictation. */
function shownModel(model: SessionViewModel): { kind: VoiceModelKind; model: VoiceModelState } | null {
  const { securePage, voiceRequested, speechDownload } = model.voiceState;
  const { voiceModel } = model.voiceCapabilities;
  if (speechDownload) return speechDownload;
  if (!voiceModel) return null;
  const isShown = voiceModel.status === 'downloading' ? securePage : voiceRequested && voiceModel.status === 'failed';
  return isShown ? { kind: 'transcription', model: voiceModel } : null;
}

/** The download of a local speech model, in its own row. The draft below stays free for writing. */
export function VoiceDownloadRow({ model }: { model: SessionViewModel }) {
  const shown = shownModel(model);
  const action = shown && voiceModelAction(shown.kind, shown.model);
  if (!shown || !action) return null;
  const { progress } = shown.model;
  const isFailed = shown.model.status === 'failed';
  const hasMeter = !isFailed && progress != null;
  return (
    <div data-voice-download className="w-full min-w-0 border-b border-edge max-sm:bg-ink sm:border sm:border-b-0 sm:border-field-edge edge-inner">
      <div className={`footer-row-height flex items-center gap-(--layout-gap) face-app type-turn-meta emphasis-regular ${isFailed ? 'text-err-ink' : 'text-vis-message'}`}>
        {/* The toolbar of hands-free voice already announces its own download. */}
        <span role={model.voiceState.speechDownload ? undefined : 'status'} title={action} className={`min-w-0 truncate ${isFailed ? 'flex-1' : 'shrink-0'}`}>
          {action}{!isFailed && !hasMeter && '…'}
        </span>
        {hasMeter && (
          <>
            <span className="min-w-0 flex-1"><ProgressMeter value={progress / 100} label={action} /></span>
            <span aria-hidden="true" className="shrink-0 figures-table text-code-duration">{Math.round(progress)}%</span>
          </>
        )}
        {isFailed && (
          <CloseButton type="button" size="sm" aria-label="Dismiss notice" onMouseDown={keepKeyboard}
            onClick={() => model.voiceState.setVoiceRequested(false)} />
        )}
      </div>
    </div>
  );
}
