import { Example, Row } from '@/design/Example';
import { StateIcon } from './StateIcon';

export const group = 'Transcript';

const states = [
  { state: 'waiting', ink: 'text-dialog-hint' },
  { state: 'queued', ink: 'text-dialog-hint' },
  { state: 'running', ink: 'text-accent-ink' },
  { state: 'paused', ink: 'text-warn' },
  { state: 'limited', ink: 'text-warn' },
  { state: 'blocked', ink: 'text-err-ink' },
  { state: 'cancelled', ink: 'text-warn' },
  { state: 'failed', ink: 'text-err-ink' },
  { state: 'done', ink: 'text-ok-ink' },
] as const;

export default function StateIconExample() {
  return (
    <Example component="StateIcon" summary="The icon of a work state, the same for an agent and for a goal.">
      <Row label="row size">
        <ul className="grid w-full grid-cols-2 gap-(--layout-sm) type-ui sm:grid-cols-3">
          {states.map(({ state, ink }) => (
            <li key={state} className="flex items-center gap-(--layout-gap)"><span className={ink}><StateIcon state={state} /></span>{state}</li>
          ))}
        </ul>
      </Row>
      <Row label="action size">
        {states.map(({ state, ink }) => <span key={state} title={state} className={ink}><StateIcon state={state} size="action" /></span>)}
      </Row>
    </Example>
  );
}
