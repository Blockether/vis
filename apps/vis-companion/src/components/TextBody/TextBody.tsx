import { keyed } from '@/lib/keyed';
import { memo } from 'react';
import { isMarkdownMedia, isSubtitleMedia } from '@/lib/artifacts';
import { parseSubtitles, type SubtitleCue } from '@/lib/subtitles';
import { MarkdownDocument } from '@/components/MarkdownDocument/MarkdownDocument';
import { clockTime } from '@/lib/media-info';

/**
 * The rendered document, given text that is already in hand — pure, so the
 * decision "prose or verbatim" is testable without a network or a DOM.
 */
export const TextBody = memo(function TextBody({
  text,
  mime,
  name,
  raw = false,
}: {
  text: string;
  mime?: string;
  name?: string;
  /**
   * Show the SOURCE, not the document. A note sitting inline in the session is a
   * plan someone is still writing: rendering it there turns the turn that made it
   * into a wall of headings. Inline is the source; opening it is what renders.
   */
  raw?: boolean;
}) {
  const cues = !raw && isSubtitleMedia(mime, name) ? parseSubtitles(text) : [];
  if (cues.length > 0) return <SubtitleBody cues={cues} name={name} />;
  if (!raw && isMarkdownMedia(mime, name)) {
    return <MarkdownDocument>{text}</MarkdownDocument>;
  }
  return (
    <pre
      role="region"
      tabIndex={0}
      aria-label={name ?? 'Artifact text'}
      className="min-w-0 overflow-x-auto bg-code px-(--layout-gutter) py-(--layout-md) face-app type-document-caption whitespace-pre-wrap text-foreground"
    >
      {text}
    </pre>
  );
});

/**
 * Subtitles as a transcript: the start time of each cue, then its words. A speaker
 * name shows once, at the first cue of each turn, so a dialogue reads as a script.
 */
export const SubtitleBody = memo(function SubtitleBody({
  cues,
  name,
}: {
  cues: SubtitleCue[];
  name?: string;
}) {
  return (
    <ol
      aria-label={name ?? 'Subtitles'}
      className="min-w-0 list-none bg-panel px-(--layout-gutter) py-(--layout-sm) face-interface type-document-copy text-foreground"
    >
      {keyed(cues, (cue) => String(cue.start)).map(({ item: cue, key }, index) => {
        const isTurn = Boolean(cue.speaker) && cue.speaker !== cues[index - 1]?.speaker;
        return (
          <li
            key={key}
            className={`flex min-w-0 gap-(--layout-md) ${isTurn && index > 0 ? 'mt-(--layout-md)' : 'mt-(--layout-xs)'} first:mt-0`}
          >
            <span className="w-10 shrink-0 pt-(--layout-hairline) face-app type-document-badge figures-table text-dialog-hint">
              {clockTime(cue.start)}
            </span>
            <div className="min-w-0 flex-1">
              {isTurn ? (
                <span className="block face-app type-document-badge emphasis-strong casing-heading spacing-caps text-accent-ink">
                  {cue.speaker}
                </span>
              ) : null}
              {/* Ragged right: a short cue in a phone column opens wide gaps when justified. */}
              <p className="min-w-0 whitespace-pre-wrap break-words text-left text-pretty hyphens-auto [hyphenate-limit-chars:6_3_3]">
                {cue.text}
              </p>
            </div>
          </li>
        );
      })}
    </ol>
  );
});
