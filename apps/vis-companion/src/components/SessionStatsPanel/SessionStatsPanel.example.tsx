import { Example, Row } from '@/design/Example';
import { STORY_HEALTH_USAGE } from '@/test-data/gateway-data';
import { sessionRow } from '@/test-wire';
import { SessionStatsPanel } from './SessionStatsPanel';

export const group = 'Sessions';

const session = sessionRow({ id: 'metrics', title: 'Fix the sticky header' });

export default function SessionStatsPanelExample() {
  return (
    <Example component="SessionStatsPanel" summary="The totals of a session: tokens, cost, calls and cache.">
      {(['ready', 'loading', 'error'] as const).map((phase) => (
        <Row key={phase} label={phase}>
          <div className="w-full min-w-0 max-w-md border-x border-b border-edge">
            <SessionStatsPanel wide session={session} usage={phase === 'ready' ? STORY_HEALTH_USAGE : null} phase={phase} />
          </div>
        </Row>
      ))}
    </Example>
  );
}
