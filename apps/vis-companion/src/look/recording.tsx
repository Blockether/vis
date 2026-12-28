import { useEffect, useState } from 'react';
import { MediaRecording, MediaShareButton, RecordingPlayer } from '../components/Media';
import { recordingPeaks } from '../lib/waveform';

/** One second of a voice-like tone that swells four times, as a WAV. */
function swell(): ArrayBuffer {
  const count = 8000;
  const view = new DataView(new ArrayBuffer(44 + count * 2));
  const words: [number, string][] = [[0, 'RIFF'], [8, 'WAVE'], [12, 'fmt '], [36, 'data']];
  for (const [at, word] of words) for (let i = 0; i < 4; i += 1) view.setUint8(at + i, word.charCodeAt(i));
  view.setUint32(4, 36 + count * 2, true);
  view.setUint32(16, 16, true);
  view.setUint16(20, 1, true);
  view.setUint16(22, 1, true);
  view.setUint32(24, count, true);
  view.setUint32(28, count * 2, true);
  view.setUint16(32, 2, true);
  view.setUint16(34, 16, true);
  view.setUint32(40, count * 2, true);
  for (let i = 0; i < count; i += 1) {
    view.setInt16(44 + i * 2, Math.sin(i) * Math.abs(Math.sin((i / count) * Math.PI * 4)) * 30000, true);
  }
  return view.buffer;
}

/** A recording card. `src` in the address draws a real file instead of the tone. States: card. */
export function RecordingScene({ ready }: { state: string; ready: () => void }) {
  const [src] = useState(() => new URLSearchParams(location.search).get('src'));
  const [peaks, setPeaks] = useState<number[] | null>(null);
  useEffect(() => {
    let alive = true;
    void (async () => {
      const bytes = src ? await (await fetch(src)).arrayBuffer() : swell();
      const bars = await recordingPeaks(bytes, 240);
      if (alive) setPeaks(bars.map((peak) => peak * 100));
    })();
    return () => {
      alive = false;
    };
  }, [src]);
  useEffect(() => {
    if (peaks) ready();
  }, [peaks, ready]);
  return (
    <div className="mx-auto max-w-3xl p-(--layout-lg)">
      <MediaRecording
        name="pokka-pl.mp3"
        meta="MP3 · 117.9KB"
        action={<MediaShareButton name="pokka-pl.mp3" mediaType="audio/mpeg" noun="Recording" load={async () => new Blob()} />}
      >
        <RecordingPlayer durationMs={10_000} peaks={peaks ?? []} resolveSrc={async () => src ?? ''} />
      </MediaRecording>
    </div>
  );
}
