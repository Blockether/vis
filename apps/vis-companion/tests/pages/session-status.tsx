import { useEffect } from 'react';
import { SessionRow } from '@/components/SessionList/SessionList';
import { STORY_GATEWAYS, STORY_SESSION_ROW } from '@/test-data/gateway-data';
import { EMPTY_DRAFT_MESSAGE } from '@/lib/draft-messages';
import type { Session } from '@/lib/wire.generated';
import { sessionRow } from '@/test-wire';

const frame = () => new Promise<void>((resolve) => requestAnimationFrame(() => resolve()));
const noop = () => {};
const commands = { open: async () => {}, rename: async () => {}, requestDelete: noop, toggleStar: noop };
const idle = { status: 'idle', live: false, current_turn_id: null, is_awaiting_input: false, was_interrupted: false, is_unread: false, unread_answers: 0, favorite_rank: null } satisfies Partial<Session>;
const ago = (minutes: number) => new Date(Date.now() - minutes * 60_000).toISOString();

/** One row per status, so the status dots can be compared side by side in each theme. */
const ROWS: { id: string; title: string; minutes: number; session: Partial<Session>; draft?: string }[] = [
  { id: 's-idle', title: 'Idle, starred', minutes: 1440, session: { favorite_rank: 1 } },
  { id: 's-new-answer', title: 'New answer', minutes: 0, session: { is_unread: true, unread_answers: 1 } },
  { id: 's-live', title: 'Live turn', minutes: 60, session: { live: true, status: 'running', current_turn_id: 't-1' } },
  { id: 's-needs-input', title: 'Needs input', minutes: 60, session: { live: true, status: 'running', current_turn_id: 't-1', is_awaiting_input: true } },
  { id: 's-stopped', title: 'Stopped', minutes: 60, session: { was_interrupted: true, is_unread: true, unread_answers: 1 } },
  { id: 's-draft', title: '', minutes: 29, session: {}, draft: 'Unsent draft in the composer' },
  { id: 's-archived', title: 'Archived', minutes: 120, session: { archived_at: 1717 } },
  { id: 's-long-title', title: 'A long title that has to truncate before the age column', minutes: 660, session: {} },
];

export function SessionStatusPage({ ready }: { state: string; ready: () => void }) {
  useEffect(() => {
    void frame().then(frame).then(ready);
  }, [ready]);
  return (
    <div className="@container mx-auto w-full max-w-md border-x border-edge bg-panel">
      {ROWS.map((row) => (
        <SessionRow
          key={row.id}
          session={sessionRow({ ...STORY_SESSION_ROW, ...idle, ...row.session, id: row.id, title: row.title, modified_at: Date.parse(ago(row.minutes)) }) as Session}
          space={null}
          draft={row.draft ? { ...EMPTY_DRAFT_MESSAGE, text: row.draft } : EMPTY_DRAFT_MESSAGE}
          conn={STORY_GATEWAYS[0]}
          needle=""
          commands={commands}
          deletion={null}
        />
      ))}
    </div>
  );
}
