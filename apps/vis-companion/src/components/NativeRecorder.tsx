import { useEffect, useImperativeHandle, useRef, useState } from 'react';

import { recordMedia, type Capture, type CaptureKind } from '../lib/native-recording';
import { CameraIcon, FullScreenIcon, MicIcon, StopIcon } from './icons';
import { Button } from './ui/button';
import { Dialog, DialogContent } from './ui/dialog';

type Props = {
  audio: boolean;
  compactAudio?: boolean;
  video: boolean;
  switchTo?: string;
  maxAudioBytes?: number;
  maxVideoBytes?: number;
  audioTrigger?: React.Ref<() => void>;
  disabled: boolean;
  onFile: (file: File) => Promise<string | null>;
  onError: (message: string) => void;
  onBusy: (busy: boolean) => void;
};

const sources = [
  { kind: 'audio', Icon: MicIcon, label: 'Record audio' },
  { kind: 'camera', Icon: CameraIcon, label: 'Record camera with microphone' },
  { kind: 'screen', Icon: FullScreenIcon, label: 'Record screen with microphone' },
] as const;

function Monitor({ capture, video }: { capture: Capture; video: boolean }) {
  const player = useRef<HTMLVideoElement>(null);
  const [seconds, setSeconds] = useState(0);
  const [levels, setLevels] = useState<number[]>(() => Array(48).fill(0));
  useEffect(() => {
    const element = player.current;
    if (element) element.srcObject = capture.stream;
    const samples = new Float32Array(capture.analyser.fftSize);
    const start = performance.now();
    const timer = window.setInterval(() => {
      capture.analyser.getFloatTimeDomainData(samples);
      let peak = 0;
      for (const sample of samples) peak = Math.max(peak, Math.abs(sample));
      const level = Math.min(1, Math.sqrt(peak));
      setLevels((previous) => [...previous.slice(1), level]);
      setSeconds(Math.floor((performance.now() - start) / 1000));
    }, 75);
    return () => {
      window.clearInterval(timer);
      if (element) element.srcObject = null;
    };
  }, [capture]);
  return (
    <>
      {video && <video ref={player} autoPlay muted playsInline className="max-h-[45dvh] w-full" />}
      <div className="flex items-center gap-3 text-accent">
        <svg aria-hidden="true" viewBox="0 0 192 40" className="h-12 min-w-0 flex-1 fill-current">
          {levels.map((level, index) => (
            <rect key={index} x={index * 4} y={19 - level * 19} width={3} height={2 + level * 38} />
          ))}
        </svg>
        <span role="timer" className="font-mono tabular-nums">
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
};

export function NativeRecorder({ audio, compactAudio, video, switchTo, maxAudioBytes, maxVideoBytes, audioTrigger, disabled, onFile, onError, onBusy }: Props) {
  const current = useRef<Session | null>(null);
  const [saving, setSaving] = useState(false);
  const [failure, setFailure] = useState<string | null>(null);
  const [source, setSource] = useState<CaptureKind | null>(null);
  const [capture, setCapture] = useState<Capture | null>(null);
  const [preview, setPreview] = useState<{ file: File; url: string } | null>(null);

  function release() {
    const active = current.current;
    if (!active) return;
    current.current = null;
    active.controller.abort();
    if (active.url) URL.revokeObjectURL(active.url);
    active.onBusy(false);
  }
  useEffect(() => release, []);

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
    const next: Session = { controller: new AbortController(), onBusy };
    current.current = next;
    setSource(kind);
    onBusy(true);
    const limit = kind === 'audio' ? maxAudioBytes : maxVideoBytes;
    try {
      const blob = await recordMedia(kind, next.controller.signal, setCapture, limit, compactAudio);
      if (current.current !== next) return;
      const extension = blob.type === 'audio/mp4' ? 'm4a' : kind === 'audio' ? 'wav' : 'mp4';
      const file = new File([blob], `${kind}-${Date.now()}.${extension}`, { type: blob.type });
      next.url = URL.createObjectURL(file);
      setCapture(null);
      setPreview({ file, url: next.url });
    } catch (error) {
      if (current.current !== next) return;
      cancel();
      if (error instanceof Error && ['NotAllowedError', 'SecurityError'].includes(error.name)) {
        onError('Recording permission denied. Allow microphone and any requested camera or screen access.');
      } else {
        onError(error instanceof Error ? error.message : 'Recording failed.');
      }
    }
  }

  useImperativeHandle(audioTrigger, () => () => {
    if (audio) void start('audio');
  });

  async function attach(file: File) {
    setSaving(true);
    const message = await onFile(file)
      .catch((error: Error) => error.message)
      .finally(() => setSaving(false));
    if (message) setFailure(message);
    else cancel();
  }

  return (
    <>
      {sources.map(({ kind, label, Icon }) => (kind === 'audio' ? audio && !audioTrigger : video) &&
        (kind !== 'screen' || !!navigator.mediaDevices?.getDisplayMedia) && (
        <Button key={kind} type="button" variant="composer" nativeClick disabled={disabled || !!source}
          aria-label={label} title={label} onClick={() => void start(kind)}>
          <Icon className="size-3.5" />
        </Button>
      ))}
      {source && (
        <Dialog variant="fit" onOpenChange={cancel}>
          <DialogContent manageFocus title={preview ? 'Review recording' : `Recording ${source}`}
            onClose={cancel} closeLabel="Discard recording">
            <div className="flex flex-col gap-3 p-4">
              {preview ? (
                source === 'audio'
                  ? <audio controls src={preview.url} className="w-full" />
                  : <video controls playsInline src={preview.url} className="max-h-[50dvh] w-full" />
              ) : capture ? (
                <Monitor capture={capture} video={source !== 'audio'} />
              ) : <span role="status">Waiting for permission…</span>}
              {preview && source !== 'audio' && switchTo && (
                <p>Attaching this video switches the session to {switchTo}.</p>
              )}
              {failure && <p role="alert">{failure}</p>}
              <div className="flex justify-end gap-2">
                <Button type="button" variant="ghost" disabled={saving} onClick={cancel}>Cancel</Button>
                {capture && (
                  <Button type="button" onClick={capture.stop}>
                    <StopIcon className="size-3.5" /> Stop recording
                  </Button>
                )}
                {preview && (
                  <Button type="button" disabled={saving || disabled || !(source === 'audio' ? audio : video)}
                    onClick={() => void attach(preview.file)}>
                    Attach recording
                  </Button>
                )}
              </div>
            </div>
          </DialogContent>
        </Dialog>
      )}
    </>
  );
}
