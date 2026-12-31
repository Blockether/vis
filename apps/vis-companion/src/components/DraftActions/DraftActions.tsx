import { useContext, useState, type RefObject } from 'react';
import { DraftVoiceContext } from '@/lib/draft-voice';
import { keepKeyboard } from '@/lib/keyboard';
import { CheckIcon, CloseIcon, SendIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { useDictation } from '@/hooks/use-dictation';

interface DraftActionsProps {
  field: RefObject<HTMLTextAreaElement | null>;
  onChange: (value: string) => void;
  onBusy: (busy: boolean) => void;
  submitLabel: string;
  disabled: boolean;
  saving?: boolean;
}

type Actions = DraftActionsProps & (
  | { onSave: () => void; onCancel: () => void; cancelLabel: string }
  | { onSave?: never; onCancel?: never; cancelLabel?: never }
);

export function DraftActions({
  field, onChange, onBusy, cancelLabel, onCancel, submitLabel, disabled, saving, onSave,
}: Actions) {
  const voice = useContext(DraftVoiceContext);
  const [error, setError] = useState('');
  const insert = (text: string) => {
    const node = field.current;
    if (!node || !text) return;
    node.setRangeText(text, node.selectionStart, node.selectionEnd, 'end');
    onChange(node.value);
    node.focus();
  };
  const microphone = useDictation({
    client: voice?.client.transcribeVoice ? voice.client : undefined,
    sid: voice?.sid ?? null,
    disabled: saving,
    onBusy: active => {
      if (active) setError('');
      onBusy(active);
    },
    onError: setError,
    onText: insert,
  });
  const mic = microphone && <Button {...microphone} />;
  const alert = error && <p role="alert" className="break-words type-detail text-err-ink">{error}</p>;
  if (!onCancel) {
    return (
      <>
        {mic}
        <Button nativeClick type="submit" variant="composer-send" disabled={saving || disabled}
          aria-label={submitLabel} title={submitLabel} onMouseDown={keepKeyboard}>
          <SendIcon />
        </Button>
        {alert}
      </>
    );
  }
  return (
    <div data-slot="draft-actions" className="shrink-0 border-t border-edge">
      <div className="flex min-h-(--layout-touch-target) items-center justify-between text-muted mouse:min-h-(--layout-touch-target)">
        <Button nativeClick type="button" variant="ghost" size="icon" className="size-(--layout-touch-target) mouse:size-(--layout-touch-target)"
          aria-label={cancelLabel} title={cancelLabel} onClick={onCancel}>
          <CloseIcon className="size-(--icon-action)" />
        </Button>
        <div className="flex items-center icon-row">
          {mic}
          <Button nativeClick type="button" variant="ghost" size="icon"
            className="size-(--layout-touch-target) text-accent-ink" disabled={saving || disabled}
            aria-label={submitLabel} title={submitLabel} onMouseDown={keepKeyboard} onClick={onSave}>
            <CheckIcon className="size-(--icon-action)" />
          </Button>
        </div>
      </div>
      {alert}
    </div>
  );
}
