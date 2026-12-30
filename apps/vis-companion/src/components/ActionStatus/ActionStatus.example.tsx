import { Example, Row } from '@/design/Example';
import { ActionStatus } from './ActionStatus';

export const group = 'Composer';

const states = ['saving', 'saved', 'offline', 'conflict', 'failed'] as const;

export default function ActionStatusExample() {
  return (
    <Example component="ActionStatus" summary="The word that tells if a change was saved.">
      {states.map((status) => <Row key={status} label={status}><ActionStatus status={status} /></Row>)}
    </Example>
  );
}
