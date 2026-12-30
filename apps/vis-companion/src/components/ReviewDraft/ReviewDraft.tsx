import { useContext, useEffect, useEffectEvent, useRef, useState, type ReactNode } from 'react';
import { APP_ACTION_WORDS, isRetryable, type AppActionResult, type AppActionStatus } from '@/lib/app-actions';
import { LIVE_MESSAGE_CHARS, isBlankDraft } from '@/lib/live-view';
import { isSubmitEnter } from '@/lib/keyboard';
import { ReviewEditorContext, useReviewState } from '@/lib/review-memory';
import { DraftActions } from '@/components/DraftActions/DraftActions';
import { Textarea } from '@/components/Textarea/Textarea';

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

function saveLabel(label: string, status: AppActionStatus, conflict: boolean) {
  return conflict ? 'Retry save' : isRetryable(status) ? 'Retry' : label;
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
  /** Take the focus when the editor opens. On a touch screen this raises the keyboard. */
  isFocusedOnOpen?: boolean;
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
  isFocusedOnOpen = true,
}: DraftEditorProps) {
  const editor = useContext(ReviewEditorContext);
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
  const field = useRef<HTMLTextAreaElement>(null);
  const [voiceBusy, setVoiceBusy] = useState(false);
  const change = (value: string) => {
    setText(value);
    if (!isBusy && !isConflict) setOutcome({ status: 'idle' });
  };
  const saving = useRef(false);
  const dismissOutside = useEffectEvent((event: MouseEvent) => {
    const form = field.current?.form;
    if (!form || saving.current || event.composedPath().includes(form)) return;
    // A hidden source view keeps its draft. The preview popover owns its scrim.
    if (form.closest('[hidden], .comment-panel[data-slot="popover-content"]')) return;
    if (event.target instanceof Element) {
      if (event.target.closest('[data-keep-draft]')) return;
      if (event.shiftKey && event.target.closest('[data-line]')) return;
    }
    close(onCancel);
  });
  useEffect(() => {
    // Capture before the target handles the click. A swipe never clicks.
    const outside = (event: MouseEvent) => dismissOutside(event);
    document.addEventListener('click', outside, true);
    return () => document.removeEventListener('click', outside, true);
  }, []);
  const isBlank = isBlankDraft(text);
  const isTooLong = text.length > maxLength && Array.from(text).length > maxLength;
  const save = async () => {
    if (voiceBusy || saving.current || isTooLong || isWaiting) return;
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
      ref={editor}
      className="diff-draft draft-row flex min-w-0 flex-wrap items-center icon-row bg-input px-(--layout-field-inset) text-muted [&>p]:basis-full [&>span]:basis-full"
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
      {action}
      <Textarea
        ref={field}
        autoFocus={isFocusedOnOpen && !wasFocused}
        onFocus={() => setFocused(true)}
        rows={1}
        placeholder={placeholder}
        className="field-sizing-content min-h-0 flex-1 max-h-40 resize-none rounded-none border-0 bg-transparent px-0 py-(--layout-field-block) transition-none focus:ring-0 disabled:text-muted"
        value={text}
        aria-invalid={isTooLong || Boolean(failureReason) || undefined}
        aria-label={label}
        enterKeyHint="enter"
        aria-keyshortcuts="Meta+Enter Control+Enter Escape"
        disabled={isBusy}
        onChange={event => change(event.target.value)}
        onKeyDown={(event) => {
          if (!isSubmitEnter(event.nativeEvent)) return;
          event.preventDefault();
          if (!isBlank || isBlankAllowed) void save();
        }}
      />
      <DraftActions
        field={field}
        onChange={change}
        onBusy={setVoiceBusy}
        submitLabel={saveLabel(submitLabel, status, isConflict)}
        saving={isBusy}
        disabled={voiceBusy || isWaiting || isTooLong || (submitLabel === 'Comment' && isBlank)}
      />
      {isTooLong && (
        <p role="status" className="text-err-ink">Use at most {maxLength} characters.</p>
      )}
      {failureReason ? (
        <p role="alert" className="break-words face-app type-detail text-err-ink">{failureReason}</p>
      ) : <ActionStatus status={status} />}
    </form>
  );
}
