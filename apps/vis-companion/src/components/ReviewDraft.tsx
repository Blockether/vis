import { useRef, useState, type KeyboardEvent, type ReactNode } from 'react';
import { APP_ACTION_WORDS, isRetryable, type AppActionResult, type AppActionStatus } from '../lib/app-actions';
import { LIVE_MESSAGE_CHARS, isBlankDraft } from '../lib/live-view';
import { useReviewState } from '../lib/review-memory';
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
      className={`font-mono text-ui ${isOnBand ? 'font-bold text-inherit' : STATUS_INK[status]}`}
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
}: DraftEditorProps) {
  const [text, setText] = useReviewState(`${memoryId}:text`, saved);
  // A diff mounts an open editor again when it scrolls back: only the first open takes the focus.
  const [wasFocused, setFocused] = useReviewState(`${memoryId}:focused`, false);
  const close = () => {
    setText(saved);
    setFocused(false);
    onClose();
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
      onClose();
      return;
    }
    saving.current = true;
    setOutcome({ status: 'saving' });
    const draft = isBlank ? '' : text;
    try {
      const result = await onSave(draft);
      setOutcome(result);
      if (result.status === 'saved') close();
    } catch {
      setOutcome({ status: 'failed' });
    }
    saving.current = false;
  };
  return (
    <form
      className="diff-draft space-y-2"
      onSubmit={(event) => {
        event.preventDefault();
        void save();
      }}
      onKeyDown={(event) => {
        if (event.key === 'Escape') {
          event.preventDefault();
          event.stopPropagation();
          close();
        }
      }}
    >
      <Textarea
        autoFocus={!wasFocused}
        onFocus={() => setFocused(true)}
        rows={3}
        placeholder={placeholder}
        // The row count sets the initial height.
        className="min-h-0 px-2.5 py-1 font-mono text-body transition-none disabled:text-muted"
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
      <DraftActions
        action={action} submitLabel={submitLabel} close={close} status={status}
        isConflict={isConflict} failureReason={failureReason} maxLength={maxLength} isTooLong={isTooLong}
        disabled={isBusy || isWaiting || isTooLong || (submitLabel === 'Comment' && isBlank)}
      />
    </form>
  );
}

function DraftActions({ action, submitLabel, close, status, isConflict, failureReason, maxLength, isTooLong, disabled }: {
  action?: ReactNode;
  submitLabel: string;
  close: () => void;
  status: AppActionStatus;
  isConflict: boolean;
  failureReason?: string;
  maxLength: number;
  isTooLong: boolean;
  disabled: boolean;
}) {
  return (
    <>
      {isTooLong && (
        <p role="status" className="text-err-ink">Use at most {maxLength} characters.</p>
      )}
      {failureReason && (
        <p role="alert" className="break-words font-mono text-ui text-err-ink">{failureReason}</p>
      )}
      <div className="diff-draft-actions flex flex-wrap items-center gap-2">
        {action}
        <span className="flex-1 font-mono text-chip text-dialog-hint">⌘/Ctrl Enter to save</span>
        <Button type="button" variant="outline" onClick={close}>
          Cancel
        </Button>
        <Button
          type="submit"
          variant="default"
          disabled={disabled}
        >
          {isConflict ? 'Retry save' : isRetryable(status) ? 'Retry' : submitLabel}
        </Button>
        {!failureReason && <ActionStatus status={status} />}
      </div>
    </>
  );
}
