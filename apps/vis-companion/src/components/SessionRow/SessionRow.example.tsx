import { useState } from 'react';
import { Example } from '@/design/Example';
import { EMPTY_DRAFT_MESSAGE } from '@/lib/draft-messages';
import type { GatewayConn } from '@/lib/types';
import type { Session } from '@/lib/wire.generated';
import { sessionRow, spaceRow } from '@/test-wire';
import { SessionRow } from './SessionRow';

export const group = 'Sessions';

const conn: GatewayConn = { url: 'http://127.0.0.1:1', token: 'example', label: 'tower' };
const space = spaceRow({ id: 'design', name: 'Design', color: 'blue' });
const busy: Partial<Session> = { status: 'running', live: true, current_turn_id: 'turn' };
const start: Session[] = [
  { id: 'idle', title: 'Fix the sticky header', favorite_rank: 1 },
  { id: 'live', title: 'Write the release notes', ...busy },
  { id: 'input', title: 'Choose a color for the badge', ...busy, is_awaiting_input: true, awaiting_input_count: 1 },
  { id: 'new', title: 'Review the wire change', is_unread: true, unread_answers: 1, space_ids: ['design'] },
  { id: 'stopped', title: 'Clean the build folder', was_interrupted: true, is_unread: true, unread_answers: 1 },
  { id: 'draft', title: null },
  { id: 'long', title: 'A long title that has to end before the age of the session, also on a wide screen' },
].map((fields, index) => sessionRow({ ...fields, turn_count: index + 1, modified_at: Date.now() - index * 5_400_000 }));

export default function SessionRowExample() {
  const [rows, setRows] = useState(start);
  const [open, setOpen] = useState('idle');
  const [deleting, setDeleting] = useState<string>();
  const change = (id: string, fields: Partial<Session>) => setRows(rows.map((row) => row.id === id ? { ...row, ...fields } : row));
  const commands = {
    open: (_: GatewayConn, sid: string) => setOpen(sid),
    rename: async (session: Session, _: GatewayConn, title: string) => change(session.id, { title }),
    requestDelete: (session: Session) => setDeleting(session.id),
    toggleStar: (session: Session) => change(session.id, { favorite_rank: session.favorite_rank === null ? 1 : null }),
  };
  const deletion = {
    isBusy: false, error: null, cancel: () => setDeleting(undefined),
    confirm: () => { setRows(rows.filter((row) => row.id !== deleting)); setDeleting(undefined); },
  };
  return (
    <Example component="SessionRow" summary="One row for each session. The menu or a swipe shows its actions.">
      <div className="@container w-full min-w-0 max-w-md border border-edge bg-panel">
        {rows.map((session) => (
          <SessionRow key={session.id} session={session} conn={conn} needle="" commands={commands}
            space={session.space_ids.length ? space : null} isOpen={open === session.id}
            draft={session.id === 'draft' ? { ...EMPTY_DRAFT_MESSAGE, text: 'Words that nobody sent' } : EMPTY_DRAFT_MESSAGE}
            deletion={deleting === session.id ? deletion : null} />
        ))}
      </div>
    </Example>
  );
}
