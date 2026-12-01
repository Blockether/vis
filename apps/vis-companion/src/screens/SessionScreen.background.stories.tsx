import type { Meta, StoryObj } from '@storybook/react-vite';
import { fn } from 'storybook/test';
import {
  STORY_COMPOSER_CLIENT as baseClient,
  STORY_COMPOSER_SESSION as session,
  STORY_COMPOSER_SUBSCRIPTIONS as base,
} from '../dev/story-data';
import type { GatewayClient } from '../lib/gateway';
import type { SessionSubscriptionHub } from '../lib/subscriptions';
import type { Subagent as Agent } from '../lib/types';
import { SessionScreen } from './SessionScreen';

const now = Date.now();
const turn = 'bg-turn-22';
const agent = (id: string, ago: number, row: Partial<Agent>): Agent => ({
  session_id: id, parent_id: session.id, leader_id: session.id, team_id: turn, task: 'Do one bounded part of the work.',
  status: 'running', iteration_budget: 120, iterations_used: 14, provider: 'anthropic', model: 'claude-opus-5',
  created_at: now - ago, resumed_at: null, ...row,
});
const team: Agent[] = [
  agent('bg-review', 40_000, { role: 'verify', title: 'Review the background dock', activity: 'Read BackgroundTasks.tsx' }),
  agent('bg-tui', 95_000, { role: 'implement', title: 'Port the chip to the TUI', iterations_used: 31, activity: 'Patched footer.clj' }),
];
const client = new Proxy({}, {
  get(_, key) { return key === 'cachedAgents' ? () => team : Reflect.get(baseClient as object, key); },
}) as GatewayClient;
const tasks = [
  { id: 'a', session_id: session.id, name: 't22 shell', label: 'clojure -M:test', kind: 'shell', state: 'running', view_ids: [], started_at: now - 134_000 },
  { id: 'c', session_id: session.id, name: 't18 linear.list_issues', label: 'linear.list_issues', kind: 'mcp', state: 'running', view_ids: [], started_at: now - 410_000 },
  { id: 's1', session_id: session.id, name: 'bg-review', kind: 'subagent', state: 'running', view_ids: [], started_at: now - 40_000 },
  { id: 's2', session_id: session.id, name: 'bg-tui', kind: 'subagent', state: 'running', view_ids: [], started_at: now - 95_000 },
];
const subs = (rows: typeof tasks) => ({ ...(base as object), tasks: () => rows }) as unknown as SessionSubscriptionHub;

const meta = {
  title: 'Session/Background',
  component: SessionScreen,
  parameters: { layout: 'fullscreen' },
  decorators: [(Story) => (<div className="flex h-dvh w-full flex-col bg-page"><Story /></div>)],
  args: { client, subscriptions: subs(tasks.filter((t) => t.id !== 'c')), sid: session.id, onBack: fn(), onOpenSession: fn() },
} satisfies Meta<typeof SessionScreen>;
export default meta;
type Story = StoryObj<typeof meta>;
export const One: Story = {};
export const Two: Story = { args: { subscriptions: subs(tasks) } };
export const OnlyAgents: Story = { args: { subscriptions: subs(tasks.filter((t) => t.kind === 'subagent')) } };

const child = { ...session, id: 'bg-tui', title: 'Port the chip to the TUI', agent: { role: 'subagent' as const, parent_id: session.id, leader_id: session.id } };
const childClient = new Proxy({}, {
  get(_, key) {
    if (key === 'session') return async () => child;
    if (key === 'cachedSession') return () => child;
    return Reflect.get(client as object, key);
  },
}) as GatewayClient;
const childTasks = [
  { id: 'k1', session_id: child.id, name: 't3 shell', label: 'npx vitest run', kind: 'shell', state: 'running', view_ids: [], started_at: now - 52_000 },
  { id: 'k2', session_id: child.id, name: 't4 tool', label: 'spel.snapshot', kind: 'tool', state: 'running', view_ids: [], started_at: now - 9_000 },
];
export const Subagent: Story = { args: { client: childClient, sid: child.id, subscriptions: subs(childTasks) } };
