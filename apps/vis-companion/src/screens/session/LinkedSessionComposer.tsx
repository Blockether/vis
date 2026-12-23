import { useLayoutEffect, useRef, type MouseEvent } from 'react';
import { ComposerEditor, type ComposerEditorElement } from '../../components/ComposerEditor';
import { ComposerPayloadShelf } from '../../components/ComposerPayloadShelf';
import { SendIcon } from '../../components/icons';
import { Button } from '../../components/ui/button';
import type { PendingAttachment } from '../../lib/attachments';
import { keepKeyboard } from '../../lib/keyboard';
import { OpenPathContext } from '../../lib/open-path';
import { OpenSessionContext, SessionLinksContext } from '../../lib/open-session';

type Props = {
  attachment: PendingAttachment;
  draft: string;
  busy: boolean;
  /** The draft stays editable, but this read cannot send it. */
  blocked?: boolean;
  update: (text: string) => void;
  remove: () => void;
  send: () => void;
};

const limit = 2000;
const noop = () => {};
const commands = { openPaste: noop, removePaste: noop, editAttachment: noop, removeAttachment: noop };

function blockLink(event: MouseEvent) {
  if (event.target instanceof Element && event.target.closest('a')) {
    event.preventDefault();
    event.stopPropagation();
  }
}

/** The caller owns the protected draft and authorizes Send for this session. */
export function LinkedSessionComposer({ attachment, draft, busy, blocked, update, remove, send }: Props) {
  const ref = useRef<ComposerEditorElement>(null);
  useLayoutEffect(() => {
    if (ref.current) ref.current.value = draft;
  }, [draft]);

  const canSend = !busy && !blocked && !!draft.trim() && draft.length <= limit;

  return (
    <SessionLinksContext.Provider value={null}>
      <OpenSessionContext.Provider value={null}>
        <OpenPathContext.Provider value={null}>
          <div className="relative border border-edge bg-input" aria-busy={busy}
            onDrop={event => { event.preventDefault(); event.stopPropagation(); }}
            onClickCapture={blockLink} onAuxClickCapture={blockLink}>
            <div inert={busy}>
              <ComposerPayloadShelf attachments={[attachment]} commands={{ removeAttachment: busy ? noop : remove }} />
            </div>
            <div className="flex flex-col gap-(--layout-compact) px-(--layout-control) py-(--layout-compact) sm:gap-(--layout-gap) sm:px-(--layout-md) sm:py-(--layout-sm)">
              <ComposerEditor
                editorRef={ref} marks={[]} commands={commands} disabled={busy}
                aria-label="Message to agent" placeholder="Message to agent"
                className="block min-h-8 max-h-[calc(4lh+1rem)] w-full cursor-text overflow-y-auto overscroll-y-contain whitespace-pre-wrap break-words py-(--layout-sm) type-composer text-dialog-foreground outline-none empty:before:text-dialog-hint empty:before:content-[attr(data-placeholder)] aria-disabled:text-cancelled-foreground"
                onCaret={noop} onFocus={noop}
                onCopy={event => { if (busy) event.preventDefault(); }}
                onKeyDown={event => event.stopPropagation()}
                onEdit={editor => {
                  const value = editor.value;
                  if (busy || value.length > limit) editor.value = draft;
                  else update(value);
                }}
                onPaste={event => {
                  // Skip the regular composer's clipboard HTML and URL title lookup.
                  event.preventDefault();
                  event.stopPropagation();
                  if (busy) return;
                  const text = event.clipboardData.getData('text/plain').replace(/\r\n?/g, '\n');
                  if (!text) return;
                  const editor = event.currentTarget;
                  const { value, selectionStart: start, selectionEnd: end } = editor;
                  const next = value.slice(0, start) + text + value.slice(end);
                  if (next.length > limit) return;
                  editor.value = next;
                  editor.setSelectionRange(start + text.length, start + text.length);
                  update(next);
                }}
              />
              <div className="flex justify-end icon-row">
                <Button type="button" variant="composer-send" aria-label="Send to agent" title="Send to agent"
                  className="text-accent-ink enabled:hover:text-white disabled:text-muted"
                  onMouseDown={keepKeyboard} disabled={!canSend}
                  onClick={() => { if (canSend && ref.current?.value === draft) send(); }}>
                  <SendIcon />
                </Button>
              </div>
            </div>
          </div>
        </OpenPathContext.Provider>
      </OpenSessionContext.Provider>
    </SessionLinksContext.Provider>
  );
}
