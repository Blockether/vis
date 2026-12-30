import {
  useContext,
  useLayoutEffect,
  useRef,
  useState,
  type ClipboardEvent as ReactClipboardEvent,
  type FocusEvent as ReactFocusEvent,
  type KeyboardEvent as ReactKeyboardEvent,
  type RefObject,
} from 'react';
import { createPortal } from 'react-dom';

import { pastedPageTitle } from '@/lib/page-titles';
import { returnFocus } from '@/lib/keyboard';
import { useOpenPath } from '@/lib/open-path';
import { LinkedText } from '@/components/LinkedText/LinkedText';
import { ImageViewer } from '@/components/ImageViewer/ImageViewer';
import { commandFor, SlashCatalog } from '@/lib/slash-catalog';
import { CommandChip } from '@/components/CommandChip/CommandChip';
import { ComposerBox, type ChipHost, type ComposerEdit, type ComposerEditorElement } from './composer-box';
import { MarkChip, type ComposerMark, type ComposerMarkCommands } from '@/components/MarkChip/MarkChip';
import { PROSE } from '@/components/Text/Text';

/**
 * The message box: Markdown that shows its look while somebody writes it, justified like the
 * message that it becomes. A textarea cannot draw this, so it is an editable box whose markers
 * are chips the caret steps over. Its text is a plain string with the markers and the Markdown
 * marks in it, so the screen, the drafts and the wire still see `[IMAGE:abcdefghijkl]` and `**now**`.
 */
export function ComposerEditor({
  editorRef,
  marks = [],
  slashCompleted = false,
  commands,
  disabled,
  placeholder,
  className,
  onEdit,
  onCaret = () => {},
  onKeyDown,
  onPaste,
  onCopy,
  onFocus,
  ...aria
}: {
  editorRef: RefObject<ComposerEditorElement | null>;
  marks?: ComposerMark[];
  slashCompleted?: boolean;
  commands?: ComposerMarkCommands;
  disabled: boolean;
  placeholder: string;
  className: string;
  /** The person changed the text. */
  onEdit: ComposerEdit;
  /** The caret or the selection moved. */
  onCaret?: (editor: ComposerEditorElement) => void;
  onKeyDown?: (event: ReactKeyboardEvent<ComposerEditorElement>) => void;
  /** Runs first; the box inserts plain text unless it prevents the default. */
  onPaste?: (event: ReactClipboardEvent<ComposerEditorElement>) => void;
  /** Runs first for copy and cut; the box copies its text unless it prevents the default. */
  onCopy?: (event: ReactClipboardEvent<ComposerEditorElement>) => void;
  onFocus?: (event: ReactFocusEvent<ComposerEditorElement>) => void;
  onBlur?: () => void;
  dir?: 'auto';
  'aria-activedescendant'?: string;
  'aria-label': string;
  'aria-invalid'?: boolean;
  'aria-describedby'?: string;
  'aria-controls'?: string;
  'aria-autocomplete'?: 'list';
  'aria-haspopup'?: 'listbox';
}) {
  const openPath = useOpenPath();
  const [chips, setChips] = useState<ChipHost[]>([]);
  const [viewing, setViewing] = useState<string | null>(null);
  const boxRef = useRef<ComposerBox | null>(null);
  const catalog = useContext(SlashCatalog);
  const session = Boolean(commands);
  const latest = useRef({ session, marks, catalog, slashCompleted, onEdit, onCaret, setChips });
  // First of the layout effects: the box reads the newest marks and handlers.
  useLayoutEffect(() => {
    latest.current = { session, marks, catalog, slashCompleted, onEdit, onCaret, setChips };
  });
  const markKey = marks.map((mark) => mark.token).join('\n');

  useLayoutEffect(() => {
    const element = editorRef.current;
    if (!element) return;
    const box = new ComposerBox(element, latest);
    boxRef.current = box;
    return () => {
      box.dispose();
      boxRef.current = null;
    };
  }, [editorRef]);

  // A marker typed before its chip is known turns into the chip once it is.
  useLayoutEffect(() => {
    boxRef.current?.normalize();
  }, [markKey, catalog, slashCompleted]);

  // The portal gives the chip its width after selection placement. Reveal a new
  // last row once, not on selection changes or renders during a finger scroll.
  useLayoutEffect(() => {
    const last = chips.at(-1);
    if (last) boxRef.current?.reveal(last.host);
  }, [chips]);

  const byToken = new Map(marks.map((mark) => [mark.token, mark]));
  const viewed = viewing ? byToken.get(viewing) : undefined;
  return (
    <>
      <div
        ref={editorRef as RefObject<HTMLDivElement | null>}
        role="textbox"
        aria-multiline="true"
        enterKeyHint="enter"
        aria-disabled={disabled || undefined}
        aria-placeholder={placeholder}
        data-placeholder={placeholder}
        contentEditable={!disabled}
        // WebKit also disables smart quotes and dashes when spellcheck is off.
        spellCheck={false}
        autoCorrect="off"
        autoCapitalize="none"
        tabIndex={disabled ? -1 : 0}
        className={`${className} ${PROSE} caret-primary block max-h-(--layout-composer-max) min-h-(--layout-composer-min) w-full cursor-text overflow-y-auto overscroll-y-contain whitespace-pre-wrap break-words border-0 bg-transparent pr-(--layout-xs) pl-0 py-(--layout-composer-line-padding) type-composer outline-none empty:before:pointer-events-none empty:before:relative empty:before:-top-px mouse:empty:before:-top-[0.5px] empty:before:whitespace-nowrap empty:before:text-dialog-hint empty:before:content-[attr(data-placeholder)]`}
        onKeyDown={onKeyDown}
        onFocus={onFocus}
        onPaste={(event) => {
          if (disabled) return event.preventDefault();
          onPaste?.(asEditor(event));
          if (event.defaultPrevented) return;
          event.preventDefault();
          const text = event.clipboardData.getData('text/plain').replace(/\r\n?/g, '\n');
          if (text) {
            if (session) pastedPageTitle(text, event.clipboardData);
            boxRef.current?.paste(text);
          }
        }}
        onCopy={(event) => {
          onCopy?.(asEditor(event));
          if (!event.defaultPrevented) boxRef.current?.copy(event.clipboardData, false) && event.preventDefault();
        }}
        onCut={(event) => {
          if (disabled) return event.preventDefault();
          onCopy?.(asEditor(event));
          if (!event.defaultPrevented) boxRef.current?.copy(event.clipboardData, true) && event.preventDefault();
        }}
        {...aria}
      />
      {commands && chips.map((chip) => {
        const command = chip.token.startsWith('/') && commandFor(chip.token, catalog);
        if (command) return createPortal(<CommandChip command={command} editing />, chip.host, chip.key);
        const mark = byToken.get(chip.token);
        return mark
          ? createPortal(
              <MarkChip mark={mark} commands={commands} onView={() => setViewing(mark.token)} />,
              chip.host,
              chip.key,
            )
          : createPortal(<LinkedText text={chip.token} openPath={openPath} />, chip.host, chip.key);
      })}
      {commands && viewed?.kind === 'image' && (
        <ImageViewer
          src={viewed.src}
          name={viewed.name}
          onApply={(edited) => commands.editAttachment(viewed.id, edited)}
          onClose={() => {
            setViewing(null);
            returnFocus(editorRef.current);
          }}
        />
      )}
    </>
  );
}

/** The box's events carry the box: its element is the editor the screen reads. */
function asEditor(event: ReactClipboardEvent<HTMLDivElement>): ReactClipboardEvent<ComposerEditorElement> {
  return event as ReactClipboardEvent<ComposerEditorElement>;
}
