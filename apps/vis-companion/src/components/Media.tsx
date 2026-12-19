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
import {
  archiveOpenVerb,
  keepArchive,
  openSpreadsheet,
} from '../lib/artifact-open';
import {
  artifactShareVerb,
  canShareArtifactFiles,
  downloadArtifact,
  shareArtifact,
} from '../lib/artifact-share';
import {
  fileHost,
  fileVerbs,
  saveArtifactAs,
  type FileKind,
  type FileVerb,
} from '../lib/artifact-save';
import { artifactMedia, attachmentBytes, isXlsxMedia, isZipMedia } from '../lib/artifacts';
import {
  mediaCaptionClass,
  mediaFrameClass,
  mediaGridClass,
  mediaTileFrameClass,
  plateFit,
  type PictureSize,
} from '../lib/media-frame';
import { ImageGallery } from '../lib/gallery';
import type { TranscriptionSegment } from '../lib/types';
import {
  ArrowOutIcon,
  CircleXIcon,
  DownloadIcon,
  PauseIcon,
  PlayIcon,
  ShareIcon,
} from './icons';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/ui/collapsible';
import { Button } from '@/components/ui/button';
import { Spinner } from '@/components/ui/spinner';
import { PROSE } from '@/components/ui/text';
import { cn } from '@/lib/utils';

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
  /** The picture's own size when it is known before its bytes decode; see `plateFit`. */
  size?: PictureSize | null;
  children: ReactNode;
}) {
  const fit = plateFit(size);
  return (
    // The gap over a picture is the transcript's own rhythm, spelled ONCE: the
    // block that opens a step takes the stack's gap and adds none of its own,
    // or the whitespace above a gallery and the whitespace below it stop
    // matching.
    // A fitted plate is as wide as its picture, so the caption under it is too.
    <figure className="mt-(--layout-control) min-w-0 first:mt-0" style={fit ? { width: fit.width } : undefined}>
      <div className={mediaFrameClass} style={fit ? { aspectRatio: fit.aspectRatio } : undefined}>
        {children}
      </div>
      {name || action ? (
        <figcaption className={mediaCaptionClass}>
          <span className="min-w-0 flex-1 truncate">{name}</span>
          {meta ? <span className="shrink-0 casing-heading spacing-caps">{meta}</span> : null}
          {action}
        </figcaption>
      ) : null}
    </figure>
  );
}

/**
 * Where a clip opens: on its FIRST FRAME, never on a grey plate. WebKit (iOS
 * Safari and the app's own web view) decodes nothing of a `blob:` clip before
 * play, `preload="auto"` included, but a media-fragment start makes it seek and
 * the seek paints that frame. `#t=0` is a no-op there, hence the millisecond. A
 * `data:` address cannot carry the fragment (WebKit then refuses the whole
 * source), and an address that already names a fragment keeps its own.
 */
export function clipTeaserSrc(src: string): string {
  if (src.startsWith('data:') || src.includes('#')) return src;
  return `${src}#t=0.001`;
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
        className="-my-(--layout-xs) -mr-(--layout-sm) after:top-0"
        onClick={() => void share()}
      >
        {verb === 'Share' ? <ShareIcon /> : verb.startsWith('Show in') ? <ArrowOutIcon /> : <DownloadIcon />}
      </Button>
    </>
  );
}

/** The original bytes that an opened artifact gives to the platform. */
export type ArtifactShareSource = {
  name: string;
  mediaType: string;
  load: () => Promise<Blob>;
  /** What the outcome and the share sheet call this file. */
  noun?: string;
};

/** The verb a running or failed press belongs to. */
type Press = { verb: FileVerb; isFailed: boolean } | null;

function verbIcon(verb: FileVerb): ReactNode {
  if (verb === 'Share') return <ShareIcon />;
  if (verb === 'Open in app') return <ArrowOutIcon />;
  return <DownloadIcon />;
}

/** What one verb does with the bytes. Resolves the sentence to announce. */
async function handOff(
  verb: FileVerb,
  blob: Blob,
  source: ArtifactShareSource,
  kind: FileKind,
): Promise<{ status: string }> {
  const noun = source.noun ?? 'Artifact';
  if (verb === 'Save…') {
    const file = await saveArtifactAs(blob, source.name);
    return { status: file ? `Saved to ${file.path}.` : '' };
  }
  if (verb === 'Open in app' || (verb === 'Download' && kind === 'workbook')) {
    return { status: await openSpreadsheet(blob, source.name, source.mediaType) };
  }
  if (verb === 'Save') return { status: await keepArchive(blob, source.name, source.mediaType) };
  if (verb === 'Download') return { status: downloadArtifact(blob, source.name, noun) };
  return {
    status: await shareArtifact(blob, source.name, source.mediaType, {
      dialogTitle: `Share ${noun.toLowerCase()}`,
      noun,
    }),
  };
}

function failure(verb: FileVerb, kind: FileKind, name: string, cause: unknown): string {
  if (verb === 'Save…') {
    const reason = cause instanceof Error ? cause.message : String(cause);
    return `Could not save ${name}: ${reason}. Choose another folder or try again.`;
  }
  if (kind === 'workbook') return 'Could not open workbook. Try again.';
  if (kind === 'archive') return 'Could not save archive. Try again.';
  return 'Could not share artifact.';
}

/**
 * The file cells of an opened artifact's band, and their outcome.
 *
 * The desktop offers `Save…` as the primary verb, as a PDF reader does, and the
 * share sheet beside it. A phone offers one Share. See `fileVerbs`.
 *
 * The outcome is never a header line of its own. A success is announced only; the
 * save panel, the share sheet or the download is its visible result. A failure
 * floats over the body, which must be the `relative` box that `notice` is
 * rendered in.
 */
export function useFileActions(source: ArtifactShareSource | null, layout: 'band' | 'icon' = 'band'): {
  cells: ReactNode;
  notice: ReactNode;
} {
  const [press, setPress] = useState<Press>(null);
  const [isBusy, setBusy] = useState(false);
  const [status, setStatus] = useState('');
  const [error, setError] = useState('');
  if (!source) return { cells: null, notice: null };
  const kind: FileKind = isXlsxMedia(source.mediaType, source.name)
    ? 'workbook'
    : isZipMedia(source.mediaType, source.name)
      ? 'archive'
      : 'file';
  const verbs = fileVerbs(fileHost(), kind, canShareArtifactFiles(source.name, source.mediaType));
  const run = (verb: FileVerb) => {
    setBusy(true);
    setPress({ verb, isFailed: false });
    setStatus('');
    setError('');
    void source
      .load()
      .then((blob) => handOff(verb, blob, source, kind))
      .then((done) => {
        setStatus(done.status);
        setPress(null);
      })
      .catch((cause: unknown) => {
        setError(failure(verb, kind, source.name, cause));
        setPress({ verb, isFailed: true });
      })
      .finally(() => setBusy(false));
  };
  const cells = verbs.map((verb) => {
    const isPressed = press?.verb === verb;
    const isFailed = isPressed && press.isFailed;
    const text = isFailed
      ? 'Try again'
      : isPressed && isBusy
        ? verb === 'Save…'
          ? 'Saving…'
          : `${verb.replace(/…$/u, '')}…`
        : verb;
    return (
      <Button
        key={verb}
        variant={layout === 'icon' ? 'ghost' : 'band'}
        size={layout === 'icon' ? 'icon' : 'default'}
        disabled={isBusy}
        aria-busy={isPressed && isBusy}
        title={text}
        className={isFailed ? (layout === 'icon' ? 'text-err-ink' : 'bg-warn-surface') : undefined}
        onClick={() => run(verb)}
      >
        <span className="flex items-center gap-(--layout-gap)">
          {isFailed ? <CircleXIcon /> : verbIcon(verb)}
          <span className="sr-only">{text}</span>
        </span>
      </Button>
    );
  });
  const notice = (
    <>
      <span role="status" className="sr-only">
        {status}
      </span>
      {error ? (
        <div
          role="alert"
          className="absolute inset-x-4 top-3 z-20 mx-auto max-w-lg border border-dialog-edge bg-warn-surface px-(--layout-md) py-(--layout-sm) text-center face-app type-media-badge text-answer-foreground shadow-float"
        >
          {error}
        </div>
      ) : null}
    </>
  );
  return { cells: <>{cells}</>, notice };
}

/**
 * What a recording's row says when it has NO words — the app's spelling of the
 * gateway's `transcription_status`.
 *
 * A player with nothing under it is the one thing this must never mean twice: a memo
 * still being transcribed, a memo nothing could read, and a memo nobody spoke into
 * are three different facts, and the reader is owed which one it is.
 */
const TRANSCRIPTION_STATUS_LABEL: Record<string, string> = {
  pending: 'TRANSCRIBING…',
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

/**
 * `mm:ss`, or `h:mm:ss` once a recording passes the hour — a meeting is measured
 * in hours, and `72:14` is not a time anybody reads.
 */
export function clockTime(seconds: number): string {
  if (!Number.isFinite(seconds) || seconds <= 0) return '0:00';
  const whole = Math.floor(seconds);
  const secs = String(whole % 60).padStart(2, '0');
  const mins = Math.floor(whole / 60) % 60;
  const hours = Math.floor(whole / 3600);
  return hours > 0 ? `${hours}:${String(mins).padStart(2, '0')}:${secs}` : `${mins}:${secs}`;
}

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
        className="flex h-5 w-full min-w-0 touch-none items-center aria-disabled:cursor-default cursor-pointer focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60"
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
                rx={1}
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
      {isLoading ? <Spinner variant="accent" /> : isPlaying ? <PauseIcon className="size-3.5" /> : <PlayIcon className="size-3.5" />}
    </Button>
  );
}

/** Play and seek a recording without loading its audio until playback starts. */
export function RecordingPlayer({
  src,
  resolveSrc,
  duration,
  peaks,
  onError,
}: {
  src?: string;
  /** Get the audio source on demand, including on retry. */
  resolveSrc?: ResolveRecordingSource;
  /** Length in seconds and peaks from 0 to 100, known before the audio loads. */
  duration?: number;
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
  const total = positiveDuration(duration) || positiveDuration(mediaDuration);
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
          preload={src?.startsWith('blob:') && !duration ? 'metadata' : 'none'}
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
   * WHY there are none, when there are none: `pending` while the speech engine is
   * still working, `unavailable` when this machine could not read the recording,
   * `silent` when it read the whole thing and nobody spoke.
   */
  transcriptionStatus?: string;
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
  const statusLabel = spoken ? '' : (TRANSCRIPTION_STATUS_LABEL[transcriptionStatus ?? ''] ?? '');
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
 * Several pictures as a gallery.
 *
 * The names leave the tiles and come back as ONE line under the grid: a caption
 * per tile is two rows of chrome around a 183px thumbnail, and the name of each
 * picture is already in the viewer that a tap opens. The line says what the
 * whole group is instead — `3 images · 1.2MB`.
 *
 * The grid is also the GALLERY: every picture in it registers with
 * {@link ImageGallery}, so opening one tile can walk to the others with the
 * arrow keys instead of closing the viewer once per picture.
 */
export function MediaGrid({ summary, children }: { summary?: string; children: ReactNode }) {
  return (
    <div className="mt-(--layout-control) min-w-0 first:mt-0">
      <div className={mediaGridClass}>
        <ImageGallery>{children}</ImageGallery>
      </div>
      {summary ? (
        <p className="mt-(--layout-xs) min-w-0 truncate face-app type-media-badge text-footer-muted">{summary}</p>
      ) : null}
    </div>
  );
}

/** ONE cell of a {@link MediaGrid}: the plate's own paper and edge, square, and
 *  reserved before its bytes land for exactly the same reason the plate is. */
export function MediaTile({ children }: { children: ReactNode }) {
  return <div className={mediaTileFrameClass}>{children}</div>;
}

/**
 * `3 images · 1.2MB` — what a gallery is, said once under it.
 *
 * The weight is claimed only when every picture reported one: a partial total
 * is a wrong number, not a smaller one.
 */
export function mediaSummary(pictures: { size?: number }[]): string {
  const things = `${pictures.length} ${pictures.length === 1 ? 'image' : 'images'}`;
  const total = pictures.every((picture) => typeof picture.size === 'number')
    ? attachmentBytes(pictures.reduce((sum, picture) => sum + (picture.size ?? 0), 0))
    : '';
  return total ? `${things} · ${total}` : things;
}

/** `PNG · 287KB` — the right half of a plate's caption, spelled the same way
 *  for a picture the human sent and one the model produced. */
export function mediaMeta(item: { filename?: string; media_type?: string; size?: number; duration?: number }): string {
  const duration = item.duration;
  return [
    item.media_type === 'audio/mp4' ? 'M4A' : artifactMedia(item),
    attachmentBytes(item.size),
    duration !== undefined && Number.isFinite(duration) && duration > 0 ? clockTime(duration) : '',
  ].filter(Boolean).join(' · ');
}
