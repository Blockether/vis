import { RecordingPlayer } from '@/components/RecordingPlayer/RecordingPlayer';
import { Example, Row } from '@/design/Example';
import { PEAKS, TONE } from '@/test-data/media-sample';
import { MediaRecording } from './MediaRecording';

export const group = 'Files and media';

const words = [
  { start: 0, end: 1, text: 'Start the build again.' },
  { start: 1, end: 2, text: 'Then open the preview.' },
  { start: 2, end: 3, text: 'Send me the result.' },
];
const readTone = async () => TONE;

export default function MediaRecordingExample() {
  return (
    <Example component="MediaRecording" summary="A recording with its name and its words. The spoken words follow the sound.">
      <Row label="with words">
        <div className="w-full min-w-0 max-w-lg">
          <MediaRecording name="note.wav" meta="WAV" transcriptionSegments={words}>
            <RecordingPlayer resolveSrc={readTone} durationMs={3000} peaks={PEAKS} />
          </MediaRecording>
        </div>
      </Row>
      <Row label="silent">
        <div className="w-full min-w-0 max-w-lg"><MediaRecording name="quiet.wav" meta="WAV" transcriptionStatus="silent"><RecordingPlayer /></MediaRecording></div>
      </Row>
    </Example>
  );
}
