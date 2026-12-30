import { useState } from 'react';
import { Example } from '@/design/Example';
import type { RequestHealth } from '@/lib/wire.generated';
import { STORY_SESSION_HEALTH } from '@/test-data/gateway-data';
import { SessionHealth } from './SessionHealth';

export const group = 'Sessions';

const states: { id: string; label: string; snapshot?: RequestHealth }[] = [
  { id: 'within', label: 'Within budget', snapshot: STORY_SESSION_HEALTH },
  { id: 'reminder', label: 'Reminder', snapshot: {
    ...STORY_SESSION_HEALTH, budget_state: 'fold-reminder', last_request_tokens: 164_000, budget_used_percent: 82,
    budget_used_ratio: 0.82, budget_remaining_tokens: 36_000, projected_input_tokens: 71_000,
  } },
  { id: 'over', label: 'Over budget', snapshot: {
    ...STORY_SESSION_HEALTH, budget_state: 'over-budget', last_request_tokens: 212_000, budget_used_percent: 106,
    budget_used_ratio: 1.06, budget_remaining_tokens: undefined, budget_overage_tokens: 12_000, stale: true,
  } },
  { id: 'none', label: 'No data' },
];

export default function SessionHealthExample() {
  const [selected, setSelected] = useState(states[0].id);
  return (
    <Example component="SessionHealth" summary="How much of the context budget the session uses, and what fills it."
      variants={{ choices: states, selected, onSelect: setSelected }}>
      <div className="w-full max-w-md"><SessionHealth snapshot={states.find((state) => state.id === selected)?.snapshot} /></div>
    </Example>
  );
}
