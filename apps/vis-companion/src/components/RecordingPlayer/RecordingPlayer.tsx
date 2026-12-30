import { useContext, useEffect, useImperativeHandle, useRef, useState, type RefObject } from 'react';
import { PauseIcon, PlayIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Spinner } from '@/components/Spinner/Spinner';
import { clockTime } from '@/lib/media-info';
import { RecordingTimelineContext } from '@/components/RecordingPlayer/recording-timeline';
import { AudioWaveform } from '@/components/AudioWaveform/AudioWaveform';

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
      {isLoading ? <Spinner variant="accent" /> : isPlaying ? <PauseIcon className="size-(--icon-action)" /> : <PlayIcon className="size-(--icon-action)" />}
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
