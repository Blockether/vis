import { Input } from '@/components/Input/Input';
import { useContext, useState, type ReactNode, type RefObject } from 'react';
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

function useDraftVoice({ field, onChange, onBusy, saving }: DraftActionsProps) {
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
  return { mic, alert };
}

export function DraftSubmit(props: DraftActionsProps & { submitIcon?: ReactNode }) {
  const { mic, alert } = useDraftVoice(props);
  const { disabled, saving, submitLabel } = props;
  return (
    <>
      {mic}
      {props.submitIcon !== null && <Button nativeClick type="submit" variant="composer-send" disabled={saving || disabled}
        aria-label={submitLabel} title={submitLabel} onMouseDown={keepKeyboard}>
        {props.submitIcon ?? <SendIcon />}
      </Button>}
      {alert}
    </>
  );
}

export function DraftActions(props: DraftActionsProps & {
  label: string;
  value: string;
  cancelLabel: string;
  onCancel: () => void;
  onSave: () => void;
}) {
  const { mic, alert } = useDraftVoice(props);
  const { label, value, field, onChange, cancelLabel, onCancel, submitLabel, disabled, saving, onSave } = props;
  return (
    <div className="draft-frame flex min-h-0 flex-1 flex-col">
      <Input multiline bare
        ref={field}
        value={value}
        onChange={event => onChange(event.target.value)}
        spellCheck={false}
        autoCapitalize="off"
        autoCorrect="off"
        className="min-h-0 flex-1 resize-none touch-pan-y overflow-y-auto overscroll-contain bg-input px-(--layout-gutter) py-(--layout-section) face-app type-copy text-dialog-foreground outline-none"
        aria-label={label}
      />
      <div data-slot="draft-actions" className="shrink-0 border-t border-edge bg-panel">
        <div className="flex min-h-(--layout-touch-target) items-center justify-between text-muted mouse:min-h-(--layout-touch-target)">
          <Button nativeClick type="button" variant="plain" size="icon" className="size-(--layout-touch-target) mouse:size-(--layout-touch-target)"
            aria-label={cancelLabel} title={cancelLabel} onClick={onCancel}>
            <CloseIcon className="size-(--icon-action)" />
          </Button>
          <div className="flex items-center icon-row">
            {mic}
            <Button nativeClick type="button" variant="plain" size="icon"
              className="size-(--layout-touch-target) text-accent-ink" disabled={saving || disabled}
              aria-label={submitLabel} title={submitLabel} onMouseDown={keepKeyboard} onClick={onSave}>
              <CheckIcon className="size-(--icon-action)" />
            </Button>
          </div>
        </div>
        {alert}
      </div>
    </div>
  );
}
