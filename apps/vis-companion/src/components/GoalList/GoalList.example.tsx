import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { STORY_GOAL } from '@/test-data/gateway-data';
import type { GoalStatus, SessionGoal } from '@/lib/wire.generated';
import { GoalList } from './GoalList';

export const group = 'Transcript';

function goal(turn: number, status: GoalStatus, objective: string, minutes: number): SessionGoal {
  return {
    ...STORY_GOAL, id: `goal-${turn}`, status, objective, time_used_ms: minutes * 60_000,
    history: [{ status: 'active', changed_at: STORY_GOAL.created_at, actor: 'user', reason: 'goal_set', turn_id: `turn ${turn}` }],
  };
}

const goals = [
  goal(1, 'complete', 'Read all turns in one query', 12),
  goal(3, 'cleared', 'Try a second cache', 2),
  goal(4, 'blocked', 'Publish the package', 6),
  goal(6, 'budget_limited', 'Remove all old settings', 48),
  goal(8, 'paused', 'Write the manual page of the new command and check each of its examples on a clean machine', 21),
  goal(9, 'active', 'Make all tests pass', 4),
];

export default function GoalListExample() {
  const [turn, setTurn] = useState<string>();
  return (
    <Example component="GoalList" summary="The goals of a session, newest first. A press goes to the message that set the goal.">
      <Row label="each status">
        <div className="w-full min-w-0 max-w-md border border-edge"><GoalList goals={goals} now={STORY_GOAL.updated_at} jump={setTurn} /></div>
      </Row>
      <Row label="cannot jump">
        <div className="w-full min-w-0 max-w-md border border-edge"><GoalList goals={goals.slice(0, 1)} now={STORY_GOAL.updated_at} /></div>
      </Row>
      <p role="status" className="type-ui text-dialog-hint">{turn ? `Went to ${turn}` : 'Press a goal.'}</p>
    </Example>
  );
}
