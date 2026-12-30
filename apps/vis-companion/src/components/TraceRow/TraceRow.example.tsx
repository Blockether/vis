import { useState } from 'react';
import { StateIcon } from '@/components/StateIcon/StateIcon';
import { TimeLabel } from '@/components/TimeLabel/TimeLabel';
import { TraceProse } from '@/components/TraceProse/TraceProse';
import { Example } from '@/design/Example';
import { TraceRow, traceGrid } from './TraceRow';

export const group = 'Transcript';

const rows = [
  { id: 'a1', state: 'done', ink: 'text-ok-ink', title: 'Find the slow query', time: '1m 00s', reply: 'The session list reads the turns once for each row.' },
  { id: 'a2', state: 'failed', ink: 'text-err-ink', title: 'Check the old database, its indexes and the plan of each query that the session list runs', time: '3m 12s', reply: 'The old database has no index for this query.' },
  { id: 'a3', state: 'queued', ink: 'text-dialog-hint', title: 'Measure again', time: '' },
] as const;

export default function TraceRowExample() {
  const [open, setOpen] = useState<readonly string[]>(['a1']);
  const [source, setSource] = useState<string>();
  return (
    <Example component="TraceRow" summary="A row that opens its reply in place. The arrow at its end goes to the source.">
      <ul className="w-full min-w-0 divide-y divide-edge border border-edge face-app type-trace-copy">
        {rows.map((row) => (
          <li key={row.id} className={traceGrid}>
            <TraceRow agentId={row.id} open={open.includes(row.id)} action={`Open ${row.title}`}
              toggle={() => setOpen(open.includes(row.id) ? open.filter((id) => id !== row.id) : [...open, row.id])}
              preview={'reply' in row ? () => <TraceProse className="text-dialog-hint">{row.reply}</TraceProse> : undefined}
              onJump={'reply' in row ? () => setSource(row.title) : undefined}>
              <span className={row.ink}><StateIcon state={row.state} /></span>
              <span className="truncate text-white">{row.title}</span>
            </TraceRow>
            <span className="col-start-2 row-start-1 flex items-center text-dialog-hint"><TimeLabel inheritTypography>{row.time}</TimeLabel></span>
          </li>
        ))}
      </ul>
      <p role="status" className="type-ui text-dialog-hint">{source ? `Went to: ${source}` : 'Press a row or its arrow.'}</p>
    </Example>
  );
}
