import { useRef, useState, type KeyboardEvent, type ReactNode } from 'react';
import { APP_ACTION_WORDS, isRetryable, type AppActionResult, type AppActionStatus } from '../lib/app-actions';
import { LIVE_MESSAGE_CHARS, isBlankDraft } from '../lib/live-view';
import { useReviewState } from '../lib/review-memory';
import { CloseIcon, EnterIcon } from './icons';
import { Button } from './ui/button';
import { Textarea } from './ui/textarea';

const STATUS_INK: Record<AppActionStatus, string> = {
  idle: 'text-dialog-hint',
  saving: 'text-dialog-hint',
  saved: 'text-ok',
  offline: 'text-warn',
  conflict: 'text-warn',
  stale: 'text-warn',
  closed: 'text-dialog-hint',
  invalid: 'text-err',
  unbound: 'text-warn',
  disconnected: 'text-warn',
  failed: 'text-err',
};

interface ActionStatusProps {
  status: AppActionStatus;
  isOnBand?: boolean;
}

/**
 * The state word of a Save or a Send. Nothing shows while it is idle. On a dialog
 * band the word takes the band's ink: a warning amber on the amber band is unreadable.
 */
export function ActionStatus({ status, isOnBand = false }: ActionStatusProps) {
  if (status === 'idle') return null;
  return (
    <span
      role="status"
      className={`face-app type-detail ${isOnBand ? 'emphasis-strong text-inherit' : STATUS_INK[status]}`}
    >
      {APP_ACTION_WORDS[status]}
    </span>
  );
}

function isSaveShortcut(event: KeyboardEvent<HTMLTextAreaElement>) {
  return event.key === 'Enter' && (event.metaKey || event.ctrlKey)
    && !event.nativeEvent.isComposing && event.keyCode !== 229;
}

interface DraftEditorProps {
  label: string;
  action?: ReactNode;
  saved: string;
  memoryId: string;
  submitLabel?: string;
  placeholder?: string;
  /** Blank text saves an empty draft: a finding added without a note. */
  isBlankAllowed?: boolean;
  /** The longest text. A thread on a board holds less than a thread of a diff. */
  maxLength?: number;
  showFailureReason?: boolean;
  /** Wait for the read after a conflict, then let the person save against that version. */
  canRetryConflict?: boolean;
  onSave: (body: string) => Promise<AppActionResult>;
  onClose: () => void;
  onCancel?: () => void;
}

/**
 * The editor of one draft. Save keeps the draft on the host, and the next message
 * of the session adds it. Cancel closes the editor and keeps the saved draft. A
 * blank Save on a new line creates nothing.
 */
export function DraftEditor({
  label,
  action,
  saved,
  memoryId,
  submitLabel = 'Save',
  placeholder = 'Add a comment…',
  isBlankAllowed = false,
  maxLength = LIVE_MESSAGE_CHARS,
  showFailureReason = false,
  canRetryConflict,
  onSave,
  onClose,
  onCancel = onClose,
}: DraftEditorProps) {
  const [text, setText] = useReviewState(`${memoryId}:text`, saved);
  // A diff mounts an open editor again when it scrolls back: only the first open takes the focus.
  const [wasFocused, setFocused] = useReviewState(`${memoryId}:focused`, false);
  const close = (finish: () => void) => {
    setText(saved);
    setFocused(false);
    finish();
  };
  const [outcome, setOutcome] = useState<Pick<AppActionResult, 'status' | 'message'>>({ status: 'idle' });
  const { status } = outcome;
  const failureReason = showFailureReason && status === 'failed' ? outcome.message : undefined;
  const isBusy = status === 'saving';
  const isConflict = canRetryConflict !== undefined && status === 'conflict';
  const isWaiting = isConflict && !canRetryConflict;
  const saving = useRef(false);
  const isBlank = isBlankDraft(text);
  const isTooLong = text.length > maxLength && Array.from(text).length > maxLength;
  const save = async () => {
    if (saving.current || isTooLong || isWaiting) return;
    if (isBlank && saved === '' && !isBlankAllowed) {
      close(onCancel);
      return;
    }
    saving.current = true;
    setOutcome({ status: 'saving' });
    const draft = isBlank ? '' : text;
    try {
      const result = await onSave(draft);
      setOutcome(result);
      if (result.status === 'saved') close(onClose);
    } catch {
      setOutcome({ status: 'failed' });
    }
    saving.current = false;
  };
  return (
    <form
      className="diff-draft min-w-0"
      onSubmit={(event) => {
        event.preventDefault();
        void save();
      }}
      onKeyDown={(event) => {
        if (event.key === 'Escape') {
          event.preventDefault();
          event.stopPropagation();
          close(onCancel);
        }
      }}
    >
      <div className="flex min-w-0 items-center border-l border-edge-strong bg-input focus-within:border-accent">
        {action}
        <Button nativeClick type="button" variant="ghost" size="icon" className="size-8 after:size-8"
          aria-label="Cancel" title="Cancel (Esc)" onClick={() => close(onCancel)}>
          <CloseIcon className="size-3.5" />
        </Button>
        <Textarea
          autoFocus={!wasFocused}
          onFocus={() => setFocused(true)}
          rows={1}
          placeholder={placeholder}
          className="field-sizing-content min-h-0 min-w-0 flex-1 max-h-40 resize-none rounded-none border-0 bg-transparent px-(--layout-xs) py-(--layout-sm) face-app type-detail transition-none focus:ring-0 disabled:text-muted"
          value={text}
          aria-invalid={isTooLong || Boolean(failureReason) || undefined}
          aria-label={label}
          aria-keyshortcuts="Meta+Enter Control+Enter Escape"
          disabled={isBusy}
          onChange={(event) => {
            setText(event.target.value);
            if (!isBusy && !isConflict) setOutcome({ status: 'idle' });
          }}
          onKeyDown={(event) => {
            if (isSaveShortcut(event) && (!isBlank || isBlankAllowed) && !isTooLong && !saving.current) {
              event.preventDefault();
              void save();
            }
          }}
        />
        <DraftSubmit
          label={submitLabel} status={status} isConflict={isConflict}
          disabled={isBusy || isWaiting || isTooLong || (submitLabel === 'Comment' && isBlank)}
        />
      </div>
      {isTooLong && (
        <p role="status" className="text-err-ink">Use at most {maxLength} characters.</p>
      )}
      {failureReason ? (
        <p role="alert" className="break-words face-app type-detail text-err-ink">{failureReason}</p>
      ) : <ActionStatus status={status} />}
    </form>
  );
}

function DraftSubmit({ label, status, isConflict, disabled }: {
  label: string;
  status: AppActionStatus;
  isConflict: boolean;
  disabled: boolean;
}) {
  const name = isConflict ? 'Retry save' : isRetryable(status) ? 'Retry' : label;
  return (
    <Button type="submit" variant="ghost" size="icon" disabled={disabled}
      className="size-8 text-accent-ink after:size-8" aria-label={name} title={`${name} (⌘/Ctrl Enter)`}>
      <EnterIcon className="size-3.5" />
    </Button>
  );
}
