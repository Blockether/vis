import { Example } from '@/design/Example';
import { SaveIndicator } from './SaveIndicator';

export const group = 'Feedback';

const hint = 'type-ui text-dialog-hint';

export default function SaveIndicatorExample() {
  return (
    <Example component="SaveIndicator" summary="A mark beside a setting. A pencil marks changes. A check confirms a save.">
      {(['idle', 'dirty', 'saving', 'saved', 'error'] as const).map((status) => (
        <span key={status} className={`inline-flex items-center ${hint}`}>{status}<SaveIndicator status={status} label={status} /></span>
      ))}
    </Example>
  );
}
