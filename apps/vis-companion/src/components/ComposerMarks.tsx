import { useLayoutEffect, useState, type RefObject } from 'react';

import { ImageIcon } from './icons';

/**
 * The composer text drawn under a transparent textarea, with each image marker such as
 * `[IMAGE #1]` drawn as a chip. A textarea cannot style a range, so this layer paints the
 * words and the textarea keeps the caret, the selection and every edit. The font is
 * monospaced and each chip keeps the marker's own characters, so the two layers line up.
 */
export function ComposerMarks({
  editor,
  text,
  markers,
  className,
}: {
  editor: RefObject<HTMLTextAreaElement | null>;
  /** The composer text the screen knows; typing updates the layer before it does. */
  text: string;
  /** The markers that a picture in the composer backs. */
  markers: string[];
  /** The box and type classes of the textarea, so text wraps at the same places. */
  className: string;
}) {
  const [typed, setTyped] = useState(text);
  const [scroll, setScroll] = useState(0);
  if (typed !== text && editor.current?.value === text) setTyped(text);
  const pattern = markers.length ? new RegExp(markers.map(escape).join('|'), 'g') : null;
  const isShown = pattern !== null && typed.search(pattern) >= 0;

  useLayoutEffect(() => {
    const textarea = editor.current;
    if (!textarea) return;
    // Typing reaches this layer at once: the screen's own copy follows at transition priority.
    const input = () => setTyped(textarea.value);
    const scrolled = () => setScroll(textarea.scrollTop);
    textarea.addEventListener('input', input);
    textarea.addEventListener('scroll', scrolled);
    return () => {
      textarea.removeEventListener('input', input);
      textarea.removeEventListener('scroll', scrolled);
    };
  }, [editor]);

  if (!isShown || !pattern) return null;
  const pieces: Array<string | { marker: string; at: number }> = [];
  let offset = 0;
  for (const match of typed.matchAll(pattern)) {
    const at = match.index ?? 0;
    if (at > offset) pieces.push(typed.slice(offset, at));
    pieces.push({ marker: match[0], at });
    offset = at + match[0].length;
  }
  pieces.push(typed.slice(offset));
  return (
    <div
      aria-hidden
      data-composer-marks
      className={`pointer-events-none absolute inset-0 overflow-hidden whitespace-pre-wrap break-words ${className}`}
    >
      <div style={{ transform: `translateY(${-scroll}px)` }}>
        {pieces.map((piece) =>
          typeof piece === 'string' ? (
            piece
          ) : (
            <span
              key={piece.at}
              className="relative bg-code font-semibold text-accent-ink outline outline-1 -outline-offset-1 outline-field-edge"
            >
              {/* The icon stands on the opening bracket, so the chip keeps the marker's width. */}
              <ImageIcon className="absolute left-0 top-1/2 size-[1ch] -translate-y-1/2" />
              <span className="opacity-0">[</span>
              {piece.marker.slice(1, -1).replace('IMAGE', 'Image')}
              <span className="opacity-0">]</span>
            </span>
          ),
        )}
        {/* A trailing newline needs one more line to keep the same height as the textarea. */}
        {'\u200b'}
      </div>
    </div>
  );
}

function escape(text: string): string {
  return text.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
}
