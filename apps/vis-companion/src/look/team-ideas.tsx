import { useEffect, type ReactNode } from 'react';
import { ChevronIcon } from '../components/icons';
const frame = () => new Promise<void>((resolve) => requestAnimationFrame(() => resolve()));

const Prose = ({ children, bold }: { children: ReactNode; bold?: boolean }) => (
  <p className={`face-app type-pane-title rhythm-copy text-white ${bold ? 'emphasis-strong' : ''}`}>{children}</p>
);
// A digest-style row: chevron, words, the time at the right. 28px tall like the real digest row.
function Row({ open, children, time, indent = '' }: { open?: boolean; children: ReactNode; time?: string; indent?: string }) {
  return (
    <div className={`flex min-h-7 min-w-0 items-center gap-(--layout-compact) face-app ${indent}`}>
      <ChevronIcon open={open} className="size-3 shrink-0 text-dialog-hint" />
      <span className="min-w-0 truncate type-caption">{children}</span>
      {time && <span className="ml-auto shrink-0 pl-(--layout-sm) type-detail text-code-duration figures-table">{time}</span>}
    </div>
  );
}
const Ext = () => <span className="text-code-syntax-keyword">11 ext</span>;
const Done = () => <span className="text-ok-ink">done</span>;
const Hint = ({ children }: { children: ReactNode }) => <span className="text-dialog-hint">{children}</span>;
// The open team: one quiet line per agent, under the words of its row.
function Agents({ pad = 'pl-(--layout-fixed-18)' }: { pad?: string }) {
  return (
    <ul className={`grid gap-(--layout-hairline) pb-(--layout-xs) face-app type-caption ${pad}`}>
      <li className="grid grid-cols-[9ch_minmax(0,1fr)_auto_7ch] items-baseline gap-x-(--layout-md)">
        <span className="casing-heading text-role-leader">leader</span>
        <span className="truncate text-dialog-hint">Round 02 is live. Mathematics meets Open Intelligence.</span>
        <span className="casing-heading text-ok-ink">done</span>
        <span className="text-right text-dialog-hint figures-table">5m 50s</span>
      </li>
      <li className="grid grid-cols-[9ch_minmax(0,1fr)_auto_7ch] items-baseline gap-x-(--layout-md)">
        <span className="casing-heading text-role-implement">implement</span>
        <span className="truncate"><b className="text-white">Isolate round two votes</b> <span className="text-dialog-hint">Done: /api/math is live in code</span></span>
        <span className="casing-heading text-ok-ink">done</span>
        <span className="text-right text-dialog-hint figures-table">1m 37s</span>
      </li>
    </ul>
  );
}
const Steps = () => (
  <div className="border-l border-edge pl-(--layout-md) ml-(--layout-compact) py-(--layout-xs) face-app type-caption text-dialog-hint">… 11 steps: shell, read, edit …</div>
);

const Turn = ({ children }: { children: ReactNode }) => (
  <div className="grid gap-(--layout-lg)">
    <Prose>I also verified that each round saves votes independently.</Prose>
    <div>{children}</div>
    <Prose bold>Round 02 is live. Mathematics meets Open Intelligence.</Prose>
  </div>
);

// One idea: its name, why, then the closed and the open state in a transcript.
function Idea({ id, name, why, closed, open }: { id: string; name: string; why: string; closed: ReactNode; open: ReactNode }) {
  return (
    <section className="grid gap-(--layout-md) border-t border-edge-strong pt-(--layout-lg)" data-idea={id}>
      <h2 className="face-app type-detail emphasis-strong text-accent-ink">{id}. {name}</h2>
      <p className="face-app type-caption text-dialog-hint">{why}</p>
      <div className="grid gap-(--layout-xxl) sm:grid-cols-2">
        <div><p className="mb-(--layout-sm) face-app type-badge casing-heading text-dialog-hint">closed</p><Turn>{closed}</Turn></div>
        <div><p className="mb-(--layout-sm) face-app type-badge casing-heading text-dialog-hint">open</p><Turn>{open}</Turn></div>
      </div>
    </section>
  );
}

/** Ideas for a digest row and a team in one turn. States: all. */
export function TeamIdeasScene({ ready }: { state: string; ready: () => void }) {
  useEffect(() => { void frame().then(frame).then(ready); }, [ready]);
  return (
    <div className="mx-auto grid max-w-5xl gap-(--layout-action) p-(--layout-lg)">
      <Idea id="0" name="Now" why="Two rows, each in its own 16px gap: they read as two unrelated things, and TEAM shouts in bold capitals."
        closed={<><Row time="8.1s"><Ext /></Row><div className="my-(--layout-lg)"><Row time="1m 37s"><b className="text-white">TEAM</b></Row></div></>}
        open={<><Row time="8.1s"><Ext /></Row><div className="my-(--layout-lg)"><Row open time="1m 37s"><b className="text-white">TEAM</b></Row><Agents /></div></>} />
      <Idea id="A" name="One stack" why="Digest and team are rows of one list: no gap between them, 16px around the list. The team row talks like a digest: lowercase, a count, its outcome."
        closed={<><Row time="8.1s"><Ext /></Row><Row time="1m 37s"><span className="text-role-implement">1 agent</span> <Hint>·</Hint> <Done /></Row></>}
        open={<><Row time="8.1s"><Ext /></Row><Row open time="1m 37s"><span className="text-role-implement">1 agent</span> <Hint>·</Hint> <Done /></Row><Agents /></>} />
      <Idea id="B" name="Part of the digest" why="The team is one more count in the digest row. One row per step group; the open digest lists the steps and then the agents."
        closed={<Row time="8.1s"><Ext /> <Hint>·</Hint> <span className="text-role-implement">1 agent</span></Row>}
        open={<><Row open time="8.1s"><Ext /> <Hint>·</Hint> <span className="text-role-implement">1 agent</span></Row><Steps /><Agents /></>} />
      <Idea id="C" name="Agents as rows, no header" why="Skip the TEAM word. Each agent is its own row, like a step: role, title, status, time. Three at most, then +N more."
        closed={<><Row time="8.1s"><Ext /></Row><Row time="1m 37s"><span className="casing-heading text-role-implement">implement</span> <b className="text-white">Isolate round two votes</b> <Done /></Row></>}
        open={<><Row time="8.1s"><Ext /></Row><Row open time="1m 37s"><span className="casing-heading text-role-implement">implement</span> <b className="text-white">Isolate round two votes</b> <Done /></Row><p className="pb-(--layout-xs) pl-(--layout-fixed-18) face-app type-caption text-dialog-hint">Done: /api/math is live in code, backed by its own math_votes table.</p></>} />
      <Idea id="D" name="Child of the digest" why="The team hangs under the digest that spawned it, one step in. It says: these agents came from those steps."
        closed={<><Row time="8.1s"><Ext /></Row><Row indent="pl-(--layout-fixed-18)" time="1m 37s"><span className="text-role-implement">1 agent</span> <Hint>·</Hint> <Done /></Row></>}
        open={<><Row time="8.1s"><Ext /></Row><Row indent="pl-(--layout-fixed-18)" open time="1m 37s"><span className="text-role-implement">1 agent</span> <Hint>·</Hint> <Done /></Row><Agents pad="pl-(--layout-row)" /></>} />
      <Idea id="E" name="Result first" why="The row says what the team did, not that it existed: its title and outcome. The roles and times wait inside."
        closed={<><Row time="8.1s"><Ext /></Row><Row time="1m 37s"><b className="text-white">Isolate round two votes</b> <Hint>·</Hint> <Done /></Row></>}
        open={<><Row time="8.1s"><Ext /></Row><Row open time="1m 37s"><b className="text-white">Isolate round two votes</b> <Hint>·</Hint> <Done /></Row><Agents /></>} />
    </div>
  );
}
