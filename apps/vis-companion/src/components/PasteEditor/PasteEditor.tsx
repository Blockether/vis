import { Input } from '@/components/Input/Input';
import { useLayoutEffect, useRef, useState } from 'react';

import { designLabel, type ComposerPaste } from '@/lib/paste';
import { useSafeBottomStyle } from '@/lib/viewport';
import { ButtonBase } from '@/components/Button/Button';
import { DraftActions } from '@/components/DraftActions/DraftActions';
import { useDialogFocus } from '@/lib/ui/use-dialog-focus';
import { useEdgeBack } from '@/lib/edge-back';

export function PasteEditor({
  paste,
  onDismiss,
  onSave,
}: {
  paste: ComposerPaste;
  onDismiss: () => void;
  onSave: (content: string) => void;
}) {
  // The draft belongs to the dialog. Its caller owns only the selected domain
  // object and the persistence boundary, so typing does not rerender the screen.
  const design = designLabel(paste.token);
  const [draft, setDraft] = useState(paste.content);
  // `--safe-bottom` rides in on this element instead of the document root: it
  // changes with every keyboard movement, and a root-scoped custom property is
  // a whole-document style recalculation (see `useSafeBottomStyle`).
  const safeBottomStyle = useSafeBottomStyle();
  const field = useRef<HTMLTextAreaElement>(null);
  const [voiceBusy, setVoiceBusy] = useState(false);
  const save = () => {
    if (!voiceBusy) onSave(draft);
  };
  const frame = useRef<HTMLDialogElement>(null);
  const { pane } = useEdgeBack(onDismiss, { isLayer: true });
  const dialogKey = useDialogFocus(frame, onDismiss, (event) => {
    if (event.key === 'Enter' && (event.metaKey || event.ctrlKey)) {
      event.preventDefault();
      save();
    }
  });
  // Capture the opener before moving focus to the textarea.
  useLayoutEffect(() => field.current?.focus({ preventScroll: true }), []);

  // This overlay lives inside SessionScreen's positioned root, so it follows
  // the app shell without creating its own fixed WebKit layer.
  return (
    <div
      ref={pane}
      className="absolute inset-0 z-50 flex h-full items-stretch justify-center p-0 pl-(--layout-safe-left) pr-(--layout-safe-right) transition-opacity duration-(--panel-duration) starting:opacity-0 motion-reduce:transition-none sm:items-center sm:p-(--layout-xl)"
    >
      <ButtonBase
        type="button"
        aria-label="Dismiss paste editor"
        tabIndex={-1}
        className="absolute inset-0"
        onClick={onDismiss}
      />
      <dialog open data-shadow="dialog" ref={frame} tabIndex={-1}
        className="relative flex h-full min-h-0 w-full max-w-3xl flex-col overflow-hidden border-dialog-edge bg-panel pt-(--layout-safe-top) sm:pt-0 pb-layout-bottom outline-none transition-[opacity,transform,translate,scale,rotate] duration-(--panel-duration) starting:translate-y-6 starting:opacity-0 motion-reduce:transition-none sm:max-h-(--layout-dialog-height) sm:border sm:shadow-float sm:starting:translate-y-2"
        aria-modal="true"
        aria-label={design ?? 'Edit paste'}
        style={safeBottomStyle}
        onKeyDown={(event) => {
          if (event.keyCode !== 229) dialogKey(event);
        }}
      >
        <Input multiline bare
          ref={field}
          value={draft}
          onChange={(event) => setDraft(event.target.value)}
          spellCheck={false}
          autoCapitalize="off"
          autoCorrect="off"
          className="min-h-0 flex-1 resize-none touch-pan-y overflow-y-auto overscroll-contain bg-input px-(--layout-gutter) py-(--layout-section) face-app type-copy text-dialog-foreground outline-none"
          aria-label={design ?? 'Content of pasted block'}
        />

        <DraftActions
          field={field}
          onChange={setDraft}
          onBusy={setVoiceBusy}
          onCancel={onDismiss}
          cancelLabel="Close paste editor"
          submitLabel="Save"
          disabled={voiceBusy}
          onSave={save}
        />
      </dialog>
    </div>
  );
}
