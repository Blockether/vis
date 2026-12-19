import { useContext, useState, type ReactNode, type RefObject } from 'react';
import { DraftVoiceContext } from '../../lib/draft-voice';
import { keepKeyboard } from '../../lib/keyboard';
import { CheckIcon, CloseIcon } from '../icons';
import { Button } from './button';
import { DictateButton } from './dictate-button';

interface DraftActionsProps {
  field: RefObject<HTMLTextAreaElement | null>;
  onChange: (value: string) => void;
  onBusy: (busy: boolean) => void;
  action?: ReactNode;
  cancelLabel?: string;
  onCancel: () => void;
  submitLabel: string;
  disabled: boolean;
  saving?: boolean;
  onSave?: () => void;
}

export function DraftActions({
  field, onChange, onBusy, action, cancelLabel = 'Cancel', onCancel, submitLabel, disabled, saving, onSave,
}: DraftActionsProps) {
  const voice = useContext(DraftVoiceContext);
  const [error, setError] = useState('');
  const insert = (text: string) => {
    const node = field.current;
    if (!node || !text) return;
    node.setRangeText(text, node.selectionStart, node.selectionEnd, 'end');
    onChange(node.value);
    node.focus();
  };
  return (
    <div className="shrink-0 border-t border-edge">
      <div className="flex min-h-11 items-center justify-between text-muted mouse:min-h-8">
        {action || (
          <Button nativeClick type="button" variant="ghost" size="icon" className="size-8 after:size-8"
            aria-label={cancelLabel} title={cancelLabel} onClick={onCancel}>
            <CloseIcon className="size-3.5" />
          </Button>
        )}
        <div className="flex items-center gap-(--layout-lg)">
          {voice?.client.transcribeVoice && (
            <DictateButton client={voice.client} sid={voice.sid} disabled={saving}
              onBusy={active => {
                if (active) setError('');
                onBusy(active);
              }}
              onError={setError} onText={insert}
            />
          )}
          <Button nativeClick type={onSave ? undefined : 'submit'} variant="ghost" size="icon"
            className="size-8 text-accent-ink after:size-8" disabled={saving || disabled}
            aria-label={submitLabel} title={submitLabel} onMouseDown={keepKeyboard} onClick={onSave}>
            <CheckIcon className="size-4" />
          </Button>
        </div>
      </div>
      {error && <p role="alert" className="break-words type-detail text-err-ink">{error}</p>}
    </div>
  );
}
