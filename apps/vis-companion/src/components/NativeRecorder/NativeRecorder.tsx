import { useCallback, useEffect, useImperativeHandle, useRef, useState } from 'react';

import { useSessionActive } from '@/lib/session-active';
import { recordMedia, type Capture, type CaptureKind } from '@/lib/native-recording';
import { StopIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';

export type AudioRecording = { phase: 'Starting audio' | 'Recording audio' | 'Review recording'; stop?: () => void };

type Props = {
  onAudio?: (audio: AudioRecording | null) => void;
  audio: boolean;
  compactAudio?: boolean;
  video: boolean;
  switchTo?: string;
  maxAudioBytes?: number;
  maxVideoBytes?: number;
  trigger: React.Ref<(kind: CaptureKind) => void>;
  disabled: boolean;
  onFile: (file: File) => Promise<string | null>;
  onError: (message: string) => void;
  onBusy: (busy: boolean) => void;
};

function Monitor({ capture, video, startedAt }: { capture: Capture; video: boolean; startedAt: number }) {
  const player = useRef<HTMLVideoElement>(null);
  const [seconds, setSeconds] = useState(0);
  const [levels, setLevels] = useState<number[]>(() => Array(48).fill(0));
  useEffect(() => {
    const element = player.current;
    if (element) element.srcObject = capture.stream;
    const samples = new Float32Array(capture.analyser.fftSize);
    const timer = window.setInterval(() => {
      capture.analyser.getFloatTimeDomainData(samples);
      let peak = 0;
      for (const sample of samples) peak = Math.max(peak, Math.abs(sample));
      const level = Math.min(1, Math.sqrt(peak));
      setLevels((previous) => [...previous.slice(1), level]);
      setSeconds(Math.floor((performance.now() - startedAt) / 1000));
    }, 75);
    return () => {
      window.clearInterval(timer);
      if (element) element.srcObject = null;
    };
  }, [capture, startedAt]);
  return (
    <>
      {video && <video ref={player} autoPlay muted playsInline className="max-h-[50dvh] w-full" />}
      <div className="flex items-center gap-(--layout-md) text-accent-ink">
        <svg aria-hidden="true" viewBox="0 0 192 40" preserveAspectRatio="none" className="h-12 min-w-0 flex-1 fill-current">
          {levels.map((level, index) => (
            <rect key={index} x={index * 4} y={19 - level * 19} width={3} height={2 + level * 38} />
          ))}
        </svg>
        <span role="timer" className="face-app figures-table">
          {String(Math.floor(seconds / 60)).padStart(2, '0')}:{String(seconds % 60).padStart(2, '0')}
        </span>
      </div>
    </>
  );
}

type Session = {
  controller: AbortController;
  url?: string;
  onBusy: Props['onBusy'];
  onAudio: Props['onAudio'];
};

function useRecording({ audio, compactAudio, video, maxAudioBytes, maxVideoBytes, trigger, disabled, onFile, onError, onBusy, onAudio }: Props) {
  const [minimized, setMinimized] = useState(false);
  const [startedAt, setStartedAt] = useState(0);
  const current = useRef<Session | null>(null);
  const [saving, setSaving] = useState(false);
  const [failure, setFailure] = useState<string | null>(null);
  const [source, setSource] = useState<CaptureKind | null>(null);
  const [capture, setCapture] = useState<Capture | null>(null);
  const [preview, setPreview] = useState<{ file: File; url: string } | null>(null);

  const release = useCallback(() => {
    const active = current.current;
    if (!active) return;
    current.current = null;
    active.controller.abort();
    if (active.url) URL.revokeObjectURL(active.url);
    active.onBusy(false);
    active.onAudio?.(null);
  }, []);
  useEffect(() => release, [release]);

  function cancel() {
    if (saving) return;
    release();
    setFailure(null);
    setSource(null);
    setCapture(null);
    setPreview(null);
  }

  async function start(kind: CaptureKind) {
    if (disabled || current.current) return;
    const next: Session = { controller: new AbortController(), onBusy, onAudio };
    current.current = next;
    setSource(kind);
    setMinimized(false);
    if (kind === 'audio') onAudio?.({ phase: 'Starting audio' });
    onBusy(true);
    const limit = kind === 'audio' ? maxAudioBytes : maxVideoBytes;
    await recordMedia(kind, next.controller.signal, (ready) => {
      if (current.current !== next) return;
      setStartedAt(performance.now());
      setCapture(ready);
      if (kind === 'audio') onAudio?.({ phase: 'Recording audio', stop: ready.stop });
    }, limit, compactAudio).then((blob) => {
      if (current.current !== next) return;
      const extension = blob.type === 'audio/mp4' ? 'm4a' : kind === 'audio' ? 'wav' : 'mp4';
      const file = new File([blob], `${kind}-${Date.now()}.${extension}`, { type: blob.type });
      next.url = URL.createObjectURL(file);
      setCapture(null);
      if (kind === 'audio') onAudio?.({ phase: 'Review recording' });
      setMinimized(false);
      setPreview({ file, url: next.url });
    }).catch((error) => {
      if (current.current !== next) return;
      cancel();
      // A denied prompt is the person's own answer: end quietly, with no notice.
      if (error instanceof Error && ['NotAllowedError', 'SecurityError'].includes(error.name)) return;
      onError(error instanceof Error ? error.message : 'Recording failed.');
    });
  }

  useImperativeHandle(trigger, () => (kind) => {
    if (kind === 'audio' ? audio : video) void start(kind);
  });

  async function attach(file: File) {
    setSaving(true);
    const message = await onFile(file)
      .catch((error: Error) => error.message)
      .finally(() => setSaving(false));
    if (message) setFailure(message);
    else cancel();
  }

  return { minimized, setMinimized, capture, source, preview, failure, saving, startedAt, cancel, attach };
}

function showSwitchNotice(preview: unknown, source: CaptureKind, switchTo?: string) {
  return preview != null && source !== 'audio' && !!switchTo;
}

export function NativeRecorder(props: Props) {
  const { switchTo } = props;
  const recording = useRecording(props);
  const { minimized, setMinimized, capture, source, preview, failure, startedAt, cancel } = recording;
  const active = useSessionActive();
  if (!active || !source || (!capture && !preview)) return null;
  if (minimized && capture) return (
    <Button type="button" size="inline" variant="outline" onClick={() => setMinimized(false)}>Recording audio</Button>
  );
  return (
    <Dialog variant="fit" paneClassName={source === 'audio' ? undefined : 'sm:max-w-2xl'} onOpenChange={cancel}>
      <DialogContent manageFocus title={preview ? 'Review recording' : `Recording ${source}`}
        onClose={cancel} closeLabel="Discard recording">
        <div className="flex flex-col gap-(--layout-md) p-(--layout-lg)">
          {preview ? (
            source === 'audio'
              ? <audio controls src={preview.url} className="w-full" />
              : <video controls playsInline src={preview.url} className="max-h-[50dvh] w-full" />
          ) : capture && (
            <Monitor startedAt={startedAt} capture={capture} video={source !== 'audio'} />
          )}
          {showSwitchNotice(preview, source, switchTo) && (
            <p>Attaching this video switches the session to {switchTo}.</p>
          )}
          {failure && <p role="alert">{failure}</p>}
          <RecordingActions recording={recording} options={props} />
        </div>
      </DialogContent>
    </Dialog>
  );
}

function RecordingActions({ recording, options }: { recording: ReturnType<typeof useRecording>; options: Props }) {
  const { audio, video, disabled } = options;
  const { setMinimized, capture, source, preview, saving, cancel, attach } = recording;
  return (
    <div className="flex flex-wrap items-center justify-end gap-(--layout-gap)">
      <Button type="button" variant="cancel" disabled={saving} onClick={cancel}>Cancel</Button>
      {capture && source === 'audio' && (
        <Button type="button" variant="outline" onClick={() => setMinimized(true)}>Minimize recording</Button>
      )}
      {capture && (
        <Button type="button" className="inline-flex items-center justify-center gap-(--layout-gap) whitespace-nowrap" onClick={capture.stop}>
          <StopIcon className="size-(--icon-row)" /> Stop recording
        </Button>
      )}
      {preview && (
        <Button type="button" disabled={saving || disabled || !(source === 'audio' ? audio : video)}
          onClick={() => void attach(preview.file)}>
          Attach recording
        </Button>
      )}
    </div>
  );
}
