import {
  createContext,
  useContext,
  useEffect,
  useImperativeHandle,
  useRef,
  useState,
  type PointerEvent,
  type ReactNode,
  type RefObject,
  type VideoHTMLAttributes,
} from 'react';
import { fetchArtifact } from '../lib/artifact-fetch';
import { archiveOpenVerb, keepArchive } from '../lib/artifact-open';
import { artifactShareVerb, shareArtifact } from '../lib/artifact-share';
import { isZipMedia } from '../lib/artifacts';
import {
  mediaCaptionClass,
  mediaFrameClass,
  mediaLineClass,
  mediaCarouselClass,
  mediaTileFrameClass,
  plateFit,
  type PictureSize,
} from '../lib/media-frame';
import { itemStarts, useDragScroll } from '../lib/drag-scroll';
import { ImageGallery } from '../lib/gallery';
import type { TranscriptionSegment, TurnAttachment } from '@/lib/wire.generated';
import { ArrowOutIcon, ChevronIcon, DownloadIcon, PauseIcon, PlayIcon, ShareIcon } from './icons';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/ui/collapsible';
import { Button } from '@/components/ui/button';
import { Spinner } from '@/components/ui/spinner';
import { PROSE } from '@/components/ui/text';
import { cn } from '@/lib/utils';
import { clipTeaserSrc, clockTime } from './media-info';

// The current transcript line uses the accent fill.
const TRANSCRIPT_LINE_CLASS =
  'block w-full min-w-0 whitespace-pre-wrap break-words border-0 bg-transparent py-(--layout-hairline) text-left type-media-caption slant-aside text-dialog-hint mouse:hover:text-accent aria-[current=true]:bg-accent aria-[current=true]:text-accent-foreground mouse:aria-[current=true]:hover:text-accent-foreground';

/**
 * ONE picture on its own plate: the reserved frame from `lib/media-frame` with
 * the caption strip docked under it.
 *
 * The frame is a WRAPPER, never a class list handed to whatever paints inside
 * it. `ExpandableImage`'s trigger spells `border-0 bg-transparent` on itself,
 * so the rail that put `border border-code-edge bg-code` on that same element
 * lost its border to Tailwind's emission order — which is why a picture the
 * human sent had no frame while the artifact the model produced two rows below
 * it did. The face lives here and at no call site.
 */
export function MediaPlate({
  name,
  meta,
  action,
  size,
  children,
}: {
  /** The caption's file name. Without one or an `action` the plate carries no caption at all. */
  name?: string;
  /** The caption's right half, e.g. `PNG · 287KB`. */
  meta?: string;
  /** A control docked at the caption's end, e.g. a clip's `MediaShareButton`. */
  action?: ReactNode;
  /** Only for a picture: its own size, or `null` until it is known. See `plateFit`. */
  size?: PictureSize | null;
  children: ReactNode;
}) {
  const fit = plateFit(size);
  return (
    // The gap over a picture is the transcript's own rhythm, spelled ONCE: the
    // block that opens a step takes the stack's gap and adds none of its own,
    // or the whitespace above a gallery and the whitespace below it stop
    // matching.
    <figure className="mt-(--layout-control) min-w-0 first:mt-0">
      <div className={mediaFrameClass} style={fit}>
        {children}
      </div>
      {name || action ? (
        // A picture can be narrower than its name, so its caption is a line and not a docked strip.
        <figcaption className={size === undefined ? mediaCaptionClass : mediaLineClass}>
          <span className={cn('min-w-0 truncate', size === undefined && 'flex-1')}>{name}</span>
          {meta ? <span className="shrink-0 casing-heading spacing-caps">{meta}</span> : null}
          {meta && action ? <CaptionRule /> : null}
          {action}
        </figcaption>
      ) : null}
    </figure>
  );
}

/** Separates the facts of a caption from its control. */
function CaptionRule() {
  return <span aria-hidden="true" data-caption-rule className="h-3.5 shrink-0 border-l border-field-edge" />;
}

/**
 * The address a `ClipVideo` plays. A `data:` clip plays from an object URL of its
 * own bytes instead, so it opens on its first frame too; that URL belongs to this
 * clip alone and is revoked with it. Nothing loads before the URL exists, and a
 * clip that cannot have one still plays from its `data:` address.
 */
function useClipSrc(src: string): string | undefined {
  const inline = src.startsWith('data:');
  const [local, setLocal] = useState<{ from: string; url: string } | null>(null);
  useEffect(() => {
    if (!inline) return;
    let alive = true;
    let made = '';
    void (async () => {
      try {
        const blob = await (await fetchArtifact(src)).blob();
        if (!alive) return;
        made = URL.createObjectURL(blob);
        setLocal({ from: src, url: made });
      } catch {
        if (alive) setLocal({ from: src, url: src });
      }
    })();
    return () => {
      alive = false;
      if (made) URL.revokeObjectURL(made);
    };
  }, [inline, src]);
  if (!inline) return clipTeaserSrc(src);
  return local?.from === src ? clipTeaserSrc(local.url) : undefined;
}

/**
 * A `<video>` that opens on its first frame; see `clipTeaserSrc`. It always plays
 * inline and preloads, because desktop Safari also stops at `metadata` on a grey
 * plate. Everything else a `<video>` takes passes through.
 */
export function ClipVideo({
  src,
  ...props
}: Omit<VideoHTMLAttributes<HTMLVideoElement>, 'src'> & { src: string }) {
  const shown = useClipSrc(src);
  return <video {...props} src={shown} playsInline preload="auto" />;
}

/**
 * A file's share control, docked in its caption or row. A `<video>`'s own
 * controls offer no way to send a clip on, so one the model produced could be
 * watched and never shared. The bytes are asked for on each press, and the
 * outcome is said beside the button.
 */
export function MediaShareButton({
  name,
  mediaType = '',
  noun = 'File',
  load,
}: {
  name: string;
  mediaType?: string;
  /** What the outcome and the share sheet call this file, e.g. `Video`. */
  noun?: string;
  /** Resolves the file's original bytes. */
  load: () => Promise<Blob>;
}) {
  // Probed once: the share sheet cannot appear or disappear under a mounted file.
  const [archive] = useState(() => isZipMedia(mediaType, name));
  const [verb] = useState(() => (archive ? archiveOpenVerb() : artifactShareVerb(name, mediaType)));
  const [busy, setBusy] = useState(false);
  const [notice, setNotice] = useState('');
  const share = async () => {
    setBusy(true);
    setNotice('');
    try {
      const blob = await load();
      if (archive) setNotice(await keepArchive(blob, name, mediaType));
      else setNotice(await shareArtifact(blob, name, mediaType, {
        dialogTitle: `Share ${noun.toLowerCase()}`,
        noun,
      }));
    } catch {
      setNotice(archive ? 'Could not save archive. Try again.' : `Could not share ${noun.toLowerCase()}. Try again.`);
    }
    setBusy(false);
  };
  return (
    <>
      <span role="status" className="shrink-0 empty:hidden">
        {notice}
      </span>
      {/* The glyph sits on the name's inset, and its touch reach stays off the
          clip's own controls above the caption. */}
      <Button
        size="icon"
        variant="ghost"
        aria-label={`${verb} ${name}`}
        title={`${verb} ${name}`}
        disabled={busy}
        className="-my-(--layout-xs) after:top-0"
        onClick={() => void share()}
      >
        {verb === 'Share' ? <ShareIcon /> : verb.startsWith('Show in') ? <ArrowOutIcon /> : <DownloadIcon />}
      </Button>
    </>
  );
}

/**
 * What a recording's row says when it has NO words — the app's spelling of the
 * gateway's `transcription_status`.
 *
 * A memo that nothing could read and a memo that nobody spoke into are two facts, and
 * the reader is owed which one it is. The gateway sends no status until it has read one.
 */
type TranscriptionStatus = NonNullable<TurnAttachment['transcription_status']>;
const TRANSCRIPTION_STATUS_LABEL: Record<TranscriptionStatus, string> = {
  unavailable: 'NO TRANSCRIPTION',
  silent: 'NO SPEECH',
};

/** The player reports the current position to the transcript and starts playback when a line is pressed. */
type RecordingTimeline = {
  /** Where the needle is, in seconds. */
  position: number;
  playFromRef: RefObject<((seconds: number) => void) | null> | null;
  /** The player's report that the needle moved. */
  onPosition: (seconds: number) => void;
};

const RecordingTimelineContext = createContext<RecordingTimeline>({
  position: 0,
  playFromRef: null,
  onPosition: () => undefined,
});

const WAVE_BOX = 40;
const WAVE_PITCH = 3;
const WAVE_BAR = 2;
const WAVE_FLOOR = 2;
const WAVE_STEP = 0.05;
const WAVE_FLAT = Array<number>(64).fill(0);
const WAVE_ROOM = 3;

/** Keep the loudest sample of each group when the speech rail narrows. */
const cutWaveTo = (source: number[], count: number) =>
  Array.from({ length: count }, (_, index) => {
    const from = Math.floor((index * source.length) / count);
    const to = Math.max(from + 1, Math.floor(((index + 1) * source.length) / count));
    let peak = 0;
    for (let at = from; at < to; at += 1) peak = Math.max(peak, source[at]);
    return peak;
  });

/** The waveform is also the scrubber. Its value is a fraction of the recording. */
export function AudioWaveform({
  peaks,
  value,
  label,
  onSeek,
  valueText,
  isDisabled = false,
  className = '',
}: {
  peaks?: number[];
  value: number;
  label: string;
  onSeek: (value: number) => void;
  valueText?: string;
  isDisabled?: boolean;
  className?: string;
}) {
  // Re-cut the same peaks to the available rail, preserving the wave's rhythm
  // instead of stretching a handful of bars across a wide transcript.
  const [room, setRoom] = useState(0);
  const frame = useRef<HTMLSpanElement | null>(null);
  useEffect(() => {
    const node = frame.current;
    if (!node || typeof ResizeObserver === 'undefined') return;
    const watch = new ResizeObserver(([entry]) => setRoom(entry.contentRect.width));
    watch.observe(node);
    return () => watch.disconnect();
  }, []);
  const source = peaks?.length ? peaks : WAVE_FLAT;
  const fits = room > 0 ? Math.max(8, Math.floor(room / WAVE_ROOM)) : source.length;
  const bars = fits >= source.length ? source : cutWaveTo(source, fits);
  const played = value * bars.length;
  const clamp = (next: number) => onSeek(Math.max(0, Math.min(1, next)));
  const seekAt = (event: PointerEvent<HTMLSpanElement>) => {
    const box = event.currentTarget.getBoundingClientRect();
    if (box.width <= 0) return;
    clamp((event.clientX - box.left) / box.width);
  };
  const release = (event: PointerEvent<HTMLSpanElement>) => {
    if (event.currentTarget.hasPointerCapture?.(event.pointerId)) {
      event.currentTarget.releasePointerCapture(event.pointerId);
    }
  };
  return (
    <span className={`flex min-h-11 min-w-0 items-center mouse:min-h-6 ${className}`}>
      <span
        ref={frame}
        role="slider"
        aria-label={label}
        aria-valuemin={0}
        aria-valuemax={1}
        aria-valuenow={Math.round(value * 1000) / 1000}
        aria-valuetext={valueText}
        aria-disabled={isDisabled || undefined}
        tabIndex={isDisabled ? -1 : 0}
        className="flex h-5 w-full min-w-0 touch-none items-center aria-disabled:cursor-default cursor-pointer focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-accent-edge"
        onPointerDown={(event) => {
          if (isDisabled) return;
          event.currentTarget.setPointerCapture?.(event.pointerId);
          seekAt(event);
        }}
        onPointerMove={(event) => {
          if (!isDisabled && event.currentTarget.hasPointerCapture?.(event.pointerId)) seekAt(event);
        }}
        onPointerUp={release}
        onPointerCancel={release}
        onKeyDown={(event) => {
          if (isDisabled) return;
          if (event.key === 'ArrowRight' || event.key === 'ArrowUp') clamp(value + WAVE_STEP);
          else if (event.key === 'ArrowLeft' || event.key === 'ArrowDown') clamp(value - WAVE_STEP);
          else if (event.key === 'Home') onSeek(0);
          else if (event.key === 'End') onSeek(1);
          else return;
          event.preventDefault();
        }}
      >
        <svg
          viewBox={`0 0 ${bars.length * WAVE_PITCH} ${WAVE_BOX}`}
          preserveAspectRatio="none"
          aria-hidden="true"
          className="h-full w-full"
        >
          {bars.map((peak, index) => {
            const height = Math.max(WAVE_FLOOR, Math.round(peak * WAVE_BOX));
            return (
              <rect
                key={index}
                x={index * WAVE_PITCH}
                y={(WAVE_BOX - height) / 2}
                width={WAVE_BAR}
                height={height}
                className={index < played ? 'fill-accent-ink' : 'meter-rest fill-footer-muted'}
              />
            );
          })}
        </svg>
      </span>
    </span>
  );
}

type ResolveRecordingSource = (signal: AbortSignal) => Promise<string>;

function positiveDuration(seconds = 0): number {
  return Number.isFinite(seconds) && seconds > 0 ? seconds : 0;
}

async function playRecording(audio: HTMLAudioElement, onFailure: () => void) {
  try {
    await audio.play();
  } catch (error) {
    // If the browser requires a second press after a link request, keep the link.
    if (!(error instanceof DOMException && error.name === 'NotAllowedError')) onFailure();
  }
}

function useRecordingPlayback({
  audioRef, resolveSrc, hasError, setHasError, seek, elapsed,
}: {
  audioRef: RefObject<HTMLAudioElement | null>;
  resolveSrc?: ResolveRecordingSource;
  hasError: boolean;
  setHasError: (hasError: boolean) => void;
  seek: (seconds: number) => void;
  elapsed: number;
}) {
  const request = useRef<AbortController | null>(null);
  const [isLoading, setIsLoading] = useState(false);
  useEffect(() => () => request.current?.abort(), []);

  const playFrom = (seconds?: number) => {
    const audio = audioRef.current;
    if (!audio || request.current) return;
    setHasError(false);
    if (!resolveSrc || (audio.hasAttribute('src') && !hasError)) {
      if (seconds !== undefined || audio.ended) seek(seconds ?? 0);
      void playRecording(audio, () => setHasError(true));
      return;
    }

    const controller = new AbortController();
    request.current = controller;
    setIsLoading(true);
    const failed = () => {
      if (!controller.signal.aborted) setHasError(true);
    };
    void resolveSrc(controller.signal).then((url) => {
      if (controller.signal.aborted) return;
      audio.src = url;
      seek(seconds ?? elapsed);
      void playRecording(audio, failed);
    }).catch(failed).finally(() => {
      request.current = null;
      if (!controller.signal.aborted) setIsLoading(false);
    });
  };
  return { playFrom, isLoading };
}

function RecordingPlayButton({
  onClick, isDisabled, isLoading, hasError, isPlaying,
}: {
  onClick: () => void;
  isDisabled: boolean;
  isLoading: boolean;
  hasError: boolean;
  isPlaying: boolean;
}) {
  return (
    <Button
      size="icon"
      onClick={onClick}
      variant="default"
      disabled={isLoading || isDisabled}
      aria-busy={isLoading}
      aria-label={isLoading ? 'Loading recording' : hasError ? 'Retry playback' : isPlaying ? 'Pause' : 'Play'}
    >
      {isLoading ? <Spinner variant="accent" /> : isPlaying ? <PauseIcon className="size-(--vis-icon-action)" /> : <PlayIcon className="size-(--vis-icon-action)" />}
    </Button>
  );
}

/** Play and seek a recording without loading its audio until playback starts. */
export function RecordingPlayer({
  src,
  resolveSrc,
  durationMs,
  peaks,
  onError,
}: {
  src?: string;
  /** Get the audio source on demand, including on retry. */
  resolveSrc?: ResolveRecordingSource;
  /** Length and peaks from 0 to 100, known before the audio loads. */
  durationMs?: number;
  peaks?: number[];
  onError?: () => void;
}) {
  const timeline = useContext(RecordingTimelineContext);
  const audioRef = useRef<HTMLAudioElement>(null);
  const [isPlaying, setIsPlaying] = useState(false);
  const [hasError, setHasError] = useState(false);
  const [ownElapsed, setOwnElapsed] = useState(0);
  const [mediaDuration, setMediaDuration] = useState(0);
  const elapsed = timeline.playFromRef ? timeline.position : ownElapsed;
  const total = positiveDuration((durationMs ?? 0) / 1000) || positiveDuration(mediaDuration);
  const position = total > 0 ? Math.min(elapsed, total) : 0;
  const clock = `${clockTime(position)} / ${total > 0 ? clockTime(total) : '–:––'}`;

  const moveTo = (seconds: number) => {
    if (timeline.playFromRef) timeline.onPosition(seconds);
    else setOwnElapsed(seconds);
  };

  const seek = (seconds: number) => {
    const audio = audioRef.current;
    if (audio?.hasAttribute('src')) audio.currentTime = seconds;
    moveTo(seconds);
  };

  const { playFrom, isLoading } = useRecordingPlayback({
    audioRef, resolveSrc, hasError, setHasError, seek, elapsed,
  });
  useImperativeHandle(timeline.playFromRef, () => playFrom);

  const toggle = () => {
    if (audioRef.current?.paused === false) audioRef.current.pause();
    else playFrom();
  };

  return (
    <>
      <div className="flex min-w-0 items-center gap-(--layout-md)">
        <audio
          ref={audioRef}
          src={src}
          preload={src?.startsWith('blob:') && !durationMs ? 'metadata' : 'none'}
          className="hidden"
          onLoadedMetadata={(event) => setMediaDuration(event.currentTarget.duration)}
          onDurationChange={(event) => setMediaDuration(event.currentTarget.duration)}
          onTimeUpdate={(event) => moveTo(event.currentTarget.currentTime)}
          onPlay={() => setIsPlaying(true)}
          onPause={() => setIsPlaying(false)}
          onEnded={() => {
            setIsPlaying(false);
            moveTo(0);
          }}
          onError={() => {
            setIsPlaying(false);
            setHasError(true);
            onError?.();
          }}
        />
        <RecordingPlayButton
          onClick={toggle}
          isDisabled={!src && !resolveSrc}
          isLoading={isLoading}
          hasError={hasError}
          isPlaying={isPlaying}
        />
        <AudioWaveform
          peaks={peaks?.map((peak) => peak / 100)}
          value={total > 0 ? position / total : 0}
          valueText={clock}
          label="Seek"
          isDisabled={total <= 0}
          onSeek={(fraction) => seek(fraction * total)}
          className="flex-1"
        />
        <span className="shrink-0 face-app type-media-badge figures-table text-footer-muted">{clock}</span>
      </div>
      {hasError ? (
        <p role="status" className="face-app type-media-badge text-err-ink">Could not play the recording.</p>
      ) : null}
    </>
  );
}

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
  /** A control docked at the caption's end, e.g. a `MediaShareButton`. */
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
            {meta && action ? <CaptionRule /> : null}
            {action}
          </figcaption>
        ) : null}
      </div>
      {spoken ? (
        <div className="mt-(--layout-compact) min-w-0">
          <CollapsibleTrigger
            open={isTranscriptOpen}
            variant="step"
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

/**
 * Several pictures as one row that scrolls sideways.
 *
 * The name of each picture is in the viewer that a tap opens. The line under the
 * row says what the whole group is — `3 images · 1.2MB` — and holds the arrows.
 *
 * The carousel is also the GALLERY: every picture in it registers with
 * {@link ImageGallery}, so opening one tile can walk to the others with the
 * arrow keys instead of closing the viewer once per picture.
 */
export function MediaCarousel({ summary, children }: { summary: string; children: ReactNode }) {
  const stripRef = useRef<HTMLDivElement>(null);
  useDragScroll(stripRef);
  const [room, setRoom] = useState({ back: false, forward: false });
  const measure = () => {
    const strip = stripRef.current;
    if (!strip) return;
    const back = strip.scrollLeft > 1;
    const forward = strip.scrollLeft + strip.clientWidth < strip.scrollWidth - 1;
    setRoom((old) => (old.back === back && old.forward === forward ? old : { back, forward }));
  };
  // A new picture or a new column width changes what is out of view.
  useEffect(() => {
    measure();
    const strip = stripRef.current;
    if (!strip || typeof ResizeObserver === 'undefined') return;
    const watch = new ResizeObserver(measure);
    watch.observe(strip);
    // A picture takes its own width when it loads.
    for (const tile of strip.children) watch.observe(tile);
    return () => watch.disconnect();
  }, [children]);
  const move = (direction: 1 | -1) => {
    const strip = stripRef.current;
    if (!strip) return;
    // Stop at the start of a picture: WebKit does not snap a scroll that a script made.
    const { scrollLeft: from, clientWidth: view } = strip;
    const starts = itemStarts(strip);
    const tiles = [...strip.children] as HTMLElement[];
    const left = direction > 0
      // The first picture that is cut or out of view on the right.
      ? starts.find((start, at) => start > from + 1 && start + tiles[at].offsetWidth > from + view + 1)
      // One view back, or one picture when the previous one is wider than the view.
      : starts.find((start) => start >= from - view && start < from - 1) ?? starts.filter((start) => start < from - 1).at(-1);
    strip.scrollTo({ left: left ?? (direction > 0 ? strip.scrollWidth : 0) });
  };

  return (
    <div className="mt-(--layout-control) min-w-0 first:mt-0">
      <div ref={stripRef} role="group" aria-label={summary} className={mediaCarouselClass} onScroll={measure}>
        <ImageGallery>{children}</ImageGallery>
      </div>
      <div className="mt-(--layout-xs) flex min-w-0 items-center gap-(--layout-gap)">
        <p className="min-w-0 flex-1 truncate face-app type-media-badge text-footer-muted">{summary}</p>
        {/* The arrows keep their place when all pictures fit, so the row keeps its height. */}
        <div className={cn('flex shrink-0 icon-row', !room.back && !room.forward && 'invisible')}>
          <Button variant="ghost" size="icon" aria-label="Previous images" title="Previous images" disabled={!room.back} onClick={() => move(-1)}>
            <ChevronIcon back />
          </Button>
          <Button variant="ghost" size="icon" aria-label="Next images" title="Next images" disabled={!room.forward} onClick={() => move(1)}>
            <ChevronIcon />
          </Button>
        </div>
      </div>
    </div>
  );
}

/** ONE picture of a {@link MediaCarousel}: the plate's own paper and edge, and
 *  reserved before its bytes land for exactly the same reason the plate is. */
export function MediaTile({ size, children }: { size?: PictureSize | null; children: ReactNode }) {
  return (
    <div className={mediaTileFrameClass} style={size ? { aspectRatio: `${size.width} / ${size.height}` } : undefined}>
      {children}
    </div>
  );
}
