import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { PEAKS } from '@/test-data/media-sample';
import { AudioWaveform } from './AudioWaveform';

export const group = 'Files and media';

const peaks = PEAKS.map((peak) => peak / 100);

export default function AudioWaveformExample() {
  const [seek, setSeek] = useState(0.4);
  return (
    <Example component="AudioWaveform" summary="The sound of a recording. Drag or press to move in it.">
      <Row label="move"><AudioWaveform peaks={peaks} value={seek} label="Position" onSeek={setSeek} className="w-full max-w-lg" /></Row>
    </Example>
  );
}
