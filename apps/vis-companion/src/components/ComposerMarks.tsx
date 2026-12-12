import { useEffect, useState, type RefObject } from 'react';

import { keepKeyboard } from '../lib/keyboard';
import { ImageIcon, PasteIcon } from './icons';
import { ImageViewer } from './ImageViewer';

/** One composer marker that stands for staged content: a picture or a long paste. */
export type ComposerMark = {
  /** The exact text of the marker in the composer, e.g. `[IMAGE #1]`. */
  token: string;
  /** The name the chip's buttons use, e.g. `photo.png` or `pasted block 1`. */
  name: string;
} & ({ kind: 'image'; id: string; src: string } | { kind: 'paste'; id: number });

/** What the chips do with the content they stand for. */
export type ComposerMarkCommands = {
  openPaste: (id: number) => void;
  removePaste: (id: number) => void;
  editAttachment: (id: string, edited: Blob) => void | Promise<void>;
  removeAttachment: (id: string) => void;
};

/**
 * The composer text drawn over a textarea whose own text is transparent, with each marker
 * drawn as a chip that opens and removes its content. A textarea cannot style a range, so
 * this layer paints the words; the textarea keeps the caret, the selection and every edit.
 * The font is monospaced and the marker's own characters stay in place, unseen, so the two
 * layers line up; the chip looks as it does in a sent message and stands centred on them.
 */
export function ComposerMarks({
  editor,
  text,
  marks,
  commands,
  className,
}: {
  editor: RefObject<HTMLTextAreaElement | null>;
  /** The composer text the screen knows; typing updates the layer before it does. */
  text: string;
  marks: ComposerMark[];
  commands: ComposerMarkCommands;
  /** The box and type classes of the textarea, so text wraps at the same places. */
  className: string;
}) {
  const [typed, setTyped] = useState(text);
  const [scroll, setScroll] = useState(0);
  const [viewing, setViewing] = useState<string | null>(null);
  if (typed !== text && editor.current?.value === text) setTyped(text);
  const byToken = new Map(marks.map((mark) => [mark.token, mark]));
  const pattern = byToken.size ? new RegExp([...byToken.keys()].map(escape).join('|'), 'g') : null;
  const isShown = pattern !== null && typed.search(pattern) >= 0;
  const viewed = viewing ? byToken.get(viewing) : undefined;

  // A passive effect: this layer comes before the textarea, so in the layout phase its ref is
  // still empty and the layer would never follow a scroll.
  useEffect(() => {
    const textarea = editor.current;
    if (!textarea) return;
    // Typing reaches this layer at once: the screen's own copy follows at transition priority.
    const input = () => setTyped(textarea.value);
    const scrolled = () => setScroll(textarea.scrollTop);
    scrolled();
    textarea.addEventListener('input', input);
    textarea.addEventListener('scroll', scrolled);
    return () => {
      textarea.removeEventListener('input', input);
      textarea.removeEventListener('scroll', scrolled);
    };
  }, [editor]);

  const pieces = isShown && pattern ? markPieces(typed, pattern, byToken) : [];
  return (
    <>
      {isShown && (
        <div
          data-composer-marks
          className={`pointer-events-none absolute inset-0 overflow-hidden whitespace-pre-wrap break-words ${className}`}
        >
          <div style={{ transform: `translateY(${-scroll}px)` }}>
            {pieces.map((piece, index) =>
              typeof piece === 'string' ? (
                <span key={`t${index}`} aria-hidden>
                  {piece}
                </span>
              ) : (
                <MarkChip key={piece.at} mark={piece.mark} commands={commands} onView={() => setViewing(piece.mark.token)} />
              ),
            )}
            {/* A trailing newline needs one more line to keep the textarea's height. */}
            <span aria-hidden>{'\u200b'}</span>
          </div>
        </div>
      )}
      {viewed?.kind === 'image' && (
        <ImageViewer
          src={viewed.src}
          name={viewed.name}
          onApply={(edited) => commands.editAttachment(viewed.id, edited)}
          onClose={() => {
            setViewing(null);
            editor.current?.focus({ preventScroll: true });
          }}
        />
      )}
    </>
  );
}

function MarkChip({
  mark, commands, onView,
}: {
  mark: ComposerMark;
  commands: ComposerMarkCommands;
  onView: () => void;
}) {
  const Icon = mark.kind === 'image' ? ImageIcon : PasteIcon;
  const label = mark.kind === 'image' ? mark.token.slice(1, -1).replace(/^IMAGE/, 'Image') : `Pasted #${mark.id}`;
  return (
    <span className="relative">
      {/* The marker's own characters keep its width and its wraps in both layers. */}
      {/* Split, so no element in this unseen layer reads as the marker itself. */}
      <span aria-hidden className="opacity-0">
        <span>{mark.token.slice(0, 1)}</span>
        {mark.token.slice(1)}
      </span>
      {/* The chip of a sent message, centred on them: the label opens, × removes. */}
      <span className="pointer-events-auto absolute left-1/2 top-1/2 inline-flex -translate-x-1/2 -translate-y-1/2 items-center whitespace-nowrap border border-field-edge bg-code font-mono text-meta font-semibold leading-[12px] text-accent-ink">
        <button
          type="button"
          aria-label={mark.kind === 'image' ? `Open ${mark.name} full screen` : `Edit ${mark.name}`}
          title={mark.kind === 'image' ? 'Open and edit this picture' : 'Edit this paste'}
          onMouseDown={keepKeyboard}
          onClick={mark.kind === 'image' ? onView : () => commands.openPaste(mark.id)}
          className="inline-flex cursor-pointer items-center py-px pl-1 hover:text-dialog-foreground"
        >
          <Icon className="mr-1 size-3 text-dialog-hint" />
          {label}
        </button>
        <button
          type="button"
          aria-label={`Remove ${mark.name}`}
          title="Remove"
          onMouseDown={keepKeyboard}
          onClick={() => (mark.kind === 'image' ? commands.removeAttachment(mark.id) : commands.removePaste(mark.id))}
          className="cursor-pointer px-1 py-px text-dialog-hint hover:text-err"
        >
          ×
        </button>
      </span>
    </span>
  );
}

type Piece = string | { mark: ComposerMark; at: number };

/** The composer text cut into plain runs and the marks that stand in it. */
function markPieces(text: string, pattern: RegExp, byToken: Map<string, ComposerMark>): Piece[] {
  const pieces: Piece[] = [];
  let offset = 0;
  for (const match of text.matchAll(pattern)) {
    const at = match.index ?? 0;
    const mark = byToken.get(match[0]);
    if (!mark) continue;
    if (at > offset) pieces.push(text.slice(offset, at));
    pieces.push({ mark, at });
    offset = at + match[0].length;
  }
  pieces.push(text.slice(offset));
  return pieces;
}

function escape(text: string): string {
  return text.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
}
