import { Example, Row } from '@/design/Example';
import { PEAKS, TONE } from '@/test-data/media-sample';
import { RecordingPlayer } from './RecordingPlayer';

export const group = 'Files and media';

const readTone = async () => TONE;

export default function RecordingPlayerExample() {
  return (
    <Example component="RecordingPlayer" summary="Plays one recording. It reads the sound at the first press.">
      <Row label="ready"><div className="w-full max-w-lg"><RecordingPlayer resolveSrc={readTone} durationMs={3000} peaks={PEAKS} /></div></Row>
      <Row label="no sound"><div className="w-full max-w-lg"><RecordingPlayer /></div></Row>
    </Example>
  );
}
