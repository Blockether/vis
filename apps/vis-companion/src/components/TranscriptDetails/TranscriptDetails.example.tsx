import { Button } from '@/components/Button/Button';
import { MoreIcon } from '@/components/Icons/Icons';
import { Example, Row } from '@/design/Example';
import { TranscriptDetails } from './TranscriptDetails';

export const group = 'Transcript';

export default function TranscriptDetailsExample() {
  return (
    <Example component="TranscriptDetails"
      summary="Hover for missing details. Press to keep them open. Escape closes the preview.">
      <Row label="Usage">
        <span className="face-app type-trace-caption text-footer-muted">openai/gpt-5, ~$0.02, 2s</span>
        <TranscriptDetails label="Usage details" trigger={
          <Button variant="plain" size="icon"><MoreIcon className="rotate-90" /></Button>
        }>
          100→20 ↺ 70, 42.6 tok/s
        </TranscriptDetails>
      </Row>
    </Example>
  );
}
