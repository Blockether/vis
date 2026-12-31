import { Example, Row } from '@/design/Example';
import type { LiveMediaSource } from '@/lib/live-view';
import { CLIP, HIGH_TONE, TONE } from '@/test-data/media-sample';
import { MediaNodeView } from './MediaNodeView';

export const group = 'Files and media';

const low: LiveMediaSource = { media_type: 'audio/wav', url: TONE };
const high: LiveMediaSource = { media_type: 'audio/wav', url: HIGH_TONE };
const clip: LiveMediaSource = { media_type: 'video/webm', url: CLIP };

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
