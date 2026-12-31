import { Separator } from '@/components/Separator/Separator';
import { BAND_NAME } from '@/lib/ui/classes';
import { useRef, useState, type ReactNode } from 'react';
import type { TranscriptionSegment, TranscriptionStatus } from '@/lib/wire.generated';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { Button } from '@/components/Button/Button';
import { PROSE } from '@/components/Text/Text';
import { cn } from '@/lib/utils';
import { RecordingTimelineContext } from '@/components/RecordingPlayer/recording-timeline';

// The current transcript line uses the accent fill.
const TRANSCRIPT_LINE_CLASS =
  'block w-full min-w-0 whitespace-pre-wrap break-words border-0 bg-transparent py-(--layout-hairline) text-left type-media-caption slant-aside text-dialog-hint mouse:hover:text-accent aria-[current=true]:bg-accent aria-[current=true]:text-accent-foreground mouse:aria-[current=true]:hover:text-accent-foreground';

/**
 * What a recording's row says when it has NO words — the app's spelling of the
 * gateway's `transcription_status`.
 *
 * A memo that nothing could read and a memo that nobody spoke into are two facts, and
 * the reader is owed which one it is. The gateway sends no status until it has read one.
 */
const TRANSCRIPTION_STATUS_LABEL: Record<TranscriptionStatus, string> = {
  unavailable: 'NO TRANSCRIPTION',
  silent: 'NO SPEECH',
};

/**
 * ONE recording as a ROW: the platform's own player, the file name under it, and —
 * when something could read the audio — its TRANSCRIPTION, folded away.
 *
 * A voice memo has no picture, so the reserved 4:3 box a still or a clip stands in
 * would be a frame around silence — and a poster frame that cannot be started is a
 * picture that lies. What identifies a recording is its NAME; what the reader wants
 * is the control that starts it, at the width of the column and at a height a thumb
 * can hit.
 *
 * The transcript is FOLDED because of what it is: the same words the reader can hear,
 * and the same words the model was given. Open, it answers "what does this say?"
 * without a playback; shut, a two-minute memo stays one row. It is a `Disclosure` at
 * band weight, so it opens exactly like the THINKING band and the tool step above it
 * rather than inventing a fourth chevron for the same question.
 *
 * The words are painted as SPEECH QUOTED, not as code: curly quotes around them,
 * italic, and wrapped to the column. A memo is somebody talking, and what the row
 * owes the reader is that it is a quotation of the audio directly above it — the mono
 * code face said "machine output" about a sentence a person said. There is no mic
 * beside the player either: the control already announces itself as audio, and a glyph
 * that repeats the widget next to it only takes column width from the scrubber.
 *
 * When the words arrive as TIMED LINES, the band FOLLOWS the audio: the line being
 * spoken is lit as the needle reaches it, and pressing a line jumps the recording
 * there and plays on from it. It is the same question asked in both directions —
 * "where am I in these words?" and "play me this sentence" — and it costs nothing
 * beyond the timestamps the speech engine already produced.
 */
export function MediaRecording({
  name,
  meta,
  transcription,
  transcriptionSegments,
  transcriptionStatus,
  action,
  children,
}: {
  /** The caption's file name. Without one the row carries no caption at all. */
  name?: string;
  /** The caption's right half, e.g. `M4A · 412KB`. */
  meta?: string;
  /**
   * What the recording SAYS, transcribed once by the gateway's own speech engine on
   * the turn that carried it. Absent means nothing read it — no engine, or audio it
   * could not decode — and the row shows the player alone rather than an empty band.
   */
  transcription?: string;
  /**
   * The same words CUT INTO TIMED LINES, when the engine could place them in the
   * audio. The band then follows playback instead of standing still, and each line
   * is somewhere to jump to.
   */
  transcriptionSegments?: TranscriptionSegment[];
  /**
   * WHY there are none, once the gateway tried: `unavailable` when this machine could not read the recording,
   * `silent` when it read the whole thing and nobody spoke.
   */
  transcriptionStatus?: TranscriptionStatus;
  /** A control docked at the caption's end, e.g. a `FileActionCells`. */
  action?: ReactNode;
  children: ReactNode;
}) {
  const playFromRef = useRef<((seconds: number) => void) | null>(null);
  const [position, setPosition] = useState(0);
  const [isTranscriptOpen, setIsTranscriptOpen] = useState(false);
  const transcript = transcription?.trim() ?? '';
  const lines = (transcriptionSegments ?? []).filter((line) => line.text.trim().length > 0);
  const spoken = transcript.length > 0 || lines.length > 0;
  const statusLabel = spoken ? '' : (transcriptionStatus ? TRANSCRIPTION_STATUS_LABEL[transcriptionStatus] : '');
  // The line being SPOKEN is the last one that has STARTED: a needle caught in the
  // breath between two sentences keeps the sentence it just finished lit rather
  // than blinking off, and a player parked before the first word lights nothing.
  const activeLine = lines.reduce(
    (found, line, index) => (line.start <= position ? index : found),
    -1,
  );

  return (
    <figure className="mt-(--layout-control) min-w-0 first:mt-0">
      {/* ONE card: the player, and the name strip DOCKED under it on the same
          paper. `mediaCaptionClass` cuts its own top border away because a
          plate's caption sits straight on the picture frame — a recording has a
          transcription band between the two, so borrowing it left the name
          floating in a three-sided box under a second box. */}
      <div className="min-w-0 border border-edge-strong bg-code">
        <div className="min-w-0 p-(--layout-sm)">
          <RecordingTimelineContext.Provider
            value={{ position, playFromRef, onPosition: setPosition }}
          >
            {children}
          </RecordingTimelineContext.Provider>
        </div>
        {name || meta || statusLabel || action ? (
          <figcaption className="flex min-w-0 items-center gap-(--layout-gap) border-t border-edge bg-thinking-surface px-(--layout-sm) py-(--layout-xs) face-app type-media-badge text-footer-muted">
            <span className="min-w-0 flex-1 truncate">{name}</span>
            {/* Its OWN word beside the format, never joined to it: what the
                reader is waiting for is not a property of the container. */}
            {statusLabel ? (
              <span className="shrink-0 casing-heading spacing-caps text-dialog-hint">
                {statusLabel}
              </span>
            ) : null}
            {meta ? <span className="shrink-0 casing-heading spacing-caps">{meta}</span> : null}
            {meta && action ? <Separator decorative data-caption-rule /> : null}
            {action}
          </figcaption>
        ) : null}
      </div>
      {spoken ? (
        <div className="mt-(--layout-compact) min-w-0">
          <CollapsibleTrigger className={`${BAND_NAME} text-white`}
            open={isTranscriptOpen}
            bleed
            onClick={() => setIsTranscriptOpen(!isTranscriptOpen)}
          >
            TRANSCRIPTION
          </CollapsibleTrigger>
          <CollapsibleContent open={isTranscriptOpen}>
            {lines.length > 0 ? (
              <div className="min-w-0 border-l border-edge-strong bg-code px-(--layout-md) py-(--layout-sm)">
                {lines.map((line, index) => (
                  <Button
                    key={`${line.start}:${line.end}:${line.text}`}
                    type="button"
                    onClick={() => playFromRef.current?.(line.start)}
                    aria-current={index === activeLine ? 'true' : undefined}
                    variant="plain"
                    nativeClick
                    className={cn(TRANSCRIPT_LINE_CLASS, PROSE)}
                  >
                    {line.text}
                  </Button>
                ))}
              </div>
            ) : (
              <p
                className={`min-w-0 whitespace-pre-wrap break-words border-l border-edge-strong bg-code px-(--layout-md) py-(--layout-sm) type-media-caption slant-aside text-dialog-hint ${PROSE}`}
              >
                {`“${transcript}”`}
              </p>
            )}
          </CollapsibleContent>
        </div>
      ) : null}
    </figure>
  );
}
