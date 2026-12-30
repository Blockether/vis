import { useState } from 'react';
import { ExpandableImage } from '@/components/ImageViewer/ImageViewer';
import { Example, Row } from '@/design/Example';
import { mediaContentClass, mediaTileContentClass } from '@/lib/media-frame';
import {
  AudioWaveform, ClipVideo, MediaCarousel, MediaPlate, MediaRecording, MediaShareButton, MediaTile, RecordingPlayer,
} from './Media';

export const group = 'Files and media';

// Two seconds of video, and three seconds of a soft tone: a WAV header, then one wave many times.
const clip = 'data:video/webm;base64,GkXfo59ChoEBQveBAULygQRC84EIQoKEd2VibUKHgQJChYECGFOAZwEAAAAAAAJdEU2bdLpNu4tTq4QVSalmU6yBoU27i1OrhBZUrmtTrIHGTbuMU6uEElTDZ1OsggEiTbuMU6uEHFO7a1OsggJH7AEAAAAAAABZAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAVSalmoCrXsYMPQkBNgIRMYXZmV0GETGF2ZkSJiECfQAAAAAAAFlSua9euAQAAAAAAAE7XgQFzxYgAAAAAAAAAAZyBACK1nIN1bmSIgQCGhVZfVlA4g4EBI+ODhB3NZQDgkLCBYLqBNpqBAlWwhFW5gQFV7oEA7AEAAAAAAAACAAASVMNn0HNzzWPAi2PFiAAAAAAAAAABZ8iYRaOHRU5DT0RFUkSHi0xhdmMgbGlidnB4Z8ihRaOIRFVSQVRJT05Eh5MwMDowMDowMi4wMDAwMDAwMDAAH0O2dUDK54EAo+uBAACAMAYAnQEqYAA2AABHCIWFiIWEiAICAnXVC/gPEVMR4D+QH6A8YGGd5HlCVLKZx/hrhEGBRcE05OQVOCD+/SEyCAebIUVD6a///e5gNGPaMeoEigS7+J//m2CgSP/5iYBMzK7UU/b/0KOggQH0ANECAAcQ7AAYCY/2/UgedewYE+0Gm9sZwrgTp2CjmoED6ABRAgAHEOwAGAAYWQf0ACH40xiFOSAAo5qBBdwAUQIABxDsABgAGFgu9+gIveD4j8SgABxTu2uRu4+zgQC3iveBAfGCAXfwgQM=';
const tone = 'data:audio/wav;base64,UklGRuRdAABXQVZFZm10IBAAAAABAAEAQB8AAEAfAAABAAgAZGF0YcBdAACA' + 'gIaLkJOVlpWTkIuGgHp1cG1ramttcHV6'.repeat(1000);
const peaks = Array.from({ length: 64 }, (_, at) => 12 + ((at * 37) % 71));
const colors = ['steelblue', 'rosybrown', 'darkseagreen', 'slategray', 'tan'];
const size = { width: 320, height: 200 };
const pictures = colors.map((color, at) => ({
  name: `Picture ${at + 1}`,
  src: `data:image/svg+xml,${encodeURIComponent(`<svg xmlns="http://www.w3.org/2000/svg" width="320" height="200"><rect width="320" height="200" fill="${color}"/><path d="M0 200 90 80l60 60 60-50 110 110z" fill="darkslategray"/></svg>`)}`,
}));
const words = [
  { start: 0, end: 1, text: 'Start the build again.' },
  { start: 1, end: 2, text: 'Then open the preview.' },
  { start: 2, end: 3, text: 'Send me the result.' },
];
const readTone = async () => tone;

export default function MediaExample() {
  const [seek, setSeek] = useState(0.4);
  const share = <MediaShareButton name="notes.txt" load={async () => new Blob(['An example file'])} />;
  return (
    <Example component="Media" summary="Pictures, clips and recordings of a session, each in its frame.">
      <Row label="picture">
        <div className="w-full max-w-sm">
          <MediaPlate name="picture-1.svg" meta="SVG" size={size}>
            <ExpandableImage src={pictures[0].src} alt={pictures[0].name} frameClassName="h-full w-full" className={mediaContentClass} />
          </MediaPlate>
        </div>
      </Row>
      <Row label="clip">
        <div className="w-full max-w-sm">
          <MediaPlate name="clip.webm" meta="WEBM" action={share}><ClipVideo src={clip} controls aria-label="A moving square" className={mediaContentClass} /></MediaPlate>
        </div>
      </Row>
      <Row label="several pictures">
        <div className="w-full min-w-0">
          <MediaCarousel summary="5 images">
            {pictures.map(({ name, src }, at) => (
              <MediaTile key={name} size={size}>
                <ExpandableImage src={src} alt={name} galleryAt={at} frameClassName="h-full w-full" className={mediaTileContentClass} />
              </MediaTile>
            ))}
          </MediaCarousel>
        </div>
      </Row>
      <Row label="recording">
        <div className="grid w-full min-w-0 max-w-lg gap-(--layout-md)">
          <MediaRecording name="note.wav" meta="WAV" transcriptionSegments={words}>
            <RecordingPlayer resolveSrc={readTone} durationMs={3000} peaks={peaks} />
          </MediaRecording>
          <MediaRecording name="quiet.wav" meta="WAV" transcriptionStatus="silent"><RecordingPlayer /></MediaRecording>
        </div>
      </Row>
      <Row label="waveform"><AudioWaveform peaks={peaks.map(peak => peak / 100)} value={seek} label="Position" onSeek={setSeek} className="w-full max-w-lg" /></Row>
    </Example>
  );
}
