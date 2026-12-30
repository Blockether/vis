import { Example, Row } from '@/design/Example';
import type { LiveMediaSource } from '@/lib/live-view';
import { MediaNodeView } from './MediaNodeView';

export const group = 'Files and media';

// A WAV header, then one wave many times: three seconds of a soft tone.
const head = 'UklGRuRdAABXQVZFZm10IBAAAAABAAEAQB8AAEAfAAABAAgAZGF0YcBdAACA';
const low: LiveMediaSource = { media_type: 'audio/wav', data: head + 'gIaLkJOVlpWTkIuGgHp1cG1ramttcHV6'.repeat(1000) };
const high: LiveMediaSource = { media_type: 'audio/wav', data: head + 'gIuTlpOLgHVta211'.repeat(2000) };
const clip: LiveMediaSource = {
  media_type: 'video/webm',
  data: 'GkXfo59ChoEBQveBAULygQRC84EIQoKEd2VibUKHgQJChYECGFOAZwEAAAAAAAJdEU2bdLpNu4tTq4QVSalmU6yBoU27i1OrhBZUrmtTrIHGTbuMU6uEElTDZ1OsggEiTbuMU6uEHFO7a1OsggJH7AEAAAAAAABZAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAVSalmoCrXsYMPQkBNgIRMYXZmV0GETGF2ZkSJiECfQAAAAAAAFlSua9euAQAAAAAAAE7XgQFzxYgAAAAAAAAAAZyBACK1nIN1bmSIgQCGhVZfVlA4g4EBI+ODhB3NZQDgkLCBYLqBNpqBAlWwhFW5gQFV7oEA7AEAAAAAAAACAAASVMNn0HNzzWPAi2PFiAAAAAAAAAABZ8iYRaOHRU5DT0RFUkSHi0xhdmMgbGlidnB4Z8ihRaOIRFVSQVRJT05Eh5MwMDowMDowMi4wMDAwMDAwMDAAH0O2dUDK54EAo+uBAACAMAYAnQEqYAA2AABHCIWFiIWEiAICAnXVC/gPEVMR4D+QH6A8YGGd5HlCVLKZx/hrhEGBRcE05OQVOCD+/SEyCAebIUVD6a///e5gNGPaMeoEigS7+J//m2CgSP/5iYBMzK7UU/b/0KOggQH0ANECAAcQ7AAYCY/2/UgedewYE+0Gm9sZwrgTp2CjmoED6ABRAgAHEOwAGAAYWQf0ACH40xiFOSAAo5qBBdwAUQIABxDsABgAGFgu9+gIveD4j8SgABxTu2uRu4+zgQC3iveBAfGCAXfwgQM=',
};

export default function MediaNodeViewExample() {
  return (
    <Example component="MediaNodeView" summary="A sound or a video of an app, alone or with its old version.">
      <Row label="sound">
        <div className="w-full max-w-sm"><MediaNodeView node={{ id: 'sound', type: 'media', kind: 'audio', alt: 'Start tone', ...low }} /></div>
      </Row>
      <Row label="before and after">
        <div className="w-full"><MediaNodeView node={{ id: 'tones', type: 'media', kind: 'audio', alt: 'Start tone', ...high, before: low }} /></div>
      </Row>
      <Row label="video">
        <div className="w-full max-w-sm"><MediaNodeView node={{ id: 'clip', type: 'media', kind: 'video', alt: 'A moving square', ...clip }} /></div>
      </Row>
      <Row label="too large">
        <div className="w-full max-w-sm"><MediaNodeView node={{ id: 'facts', type: 'media', kind: 'video', alt: 'Screen recording', media_type: 'video/mp4', bytes: 48_000_000 }} /></div>
      </Row>
    </Example>
  );
}
