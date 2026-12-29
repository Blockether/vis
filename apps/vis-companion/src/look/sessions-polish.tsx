import { useEffect, useRef } from 'react';
import { renderSessionsScreen } from '../screens/sessions-screen-harness';
import type { Session, Space } from '../lib/wire.generated';
import { projectTally, spaceRow, sessionRow } from '../test-wire';

/**
 * The Sessions list as it stands (`now`) and a proposed polish (`polish`) on the same components.
 * The polish is a style layer only, so both states paint the real DOM.
 */
const ROOT = '/Users/dev/vis';
const ago = (minutes: number) => Date.now() - minutes * 60_000;
const GROUPS: Space[] = [
  spaceRow({ id: 'g-ui', name: 'Refactor UI', color: 'blue', session_count: 3 }),
  spaceRow({ id: 'g-gw', name: 'Gateway', color: 'amber', session_count: 2 }),
];
const ROWS: Session[] = ([
  ['1fa3f991', 'Usuwanie napisów z interfejsu', 4, 3, 'g-ui'],
  ['06fe95b7', 'Delete or Not Provider Decision', 1, 55, 'g-ui'],
  ['215644cb', 'Casual Polish Greeting Chat', 7, 60, 'g-ui'],
  ['9c01ab42', 'Companion bulk actions', 12, 120, 'g-gw'],
  ['4e77d210', 'Gateway IPv6 bind', 3, 1500, 'g-gw'],
  ['b81f0c3e', 'Release notes v0.5.36', 2, 2900, null],
  ['c3d2e1f0', 'Fix flaky TUI test', 5, 4000, null],
] satisfies [string, string, number, number, string | null][]).map(([id, title, turns, minutes, group]) =>
  sessionRow({ id: `${id}-0000-4000-8000-000000000000`, title, turn_count: turns, modified_at: ago(minutes), root: ROOT, project_id: 'p-vis', space_ids: group ? [group] : [] }),
);

const TOWER: Session[] = ['Bench nightly', 'Index rebuild', 'Disk alert'].map((title, i) =>
  sessionRow({ id: `7${i}aa0000-0000-4000-8000-000000000000`, title, turn_count: 2, modified_at: ago(10 + i), root: '/home/dev/infra', is_unread: true }),
);

const POLISH = `
/* Machine strip: a name with a status dot, no frame, age without brackets. */
[role=group][aria-label=Machines] button { border-color: transparent; background: transparent; padding-inline: var(--layout-xs); }
[role=group][aria-label=Machines] button::before { content: ''; width: 6px; height: 6px; background: var(--color-ok, #16a34a); }
[role=group][aria-label=Machines] button span::before, [role=group][aria-label=Machines] button span::after { content: none; }
[role=group][aria-label=Machines] button span { font-style: var(--preview-upright); }
/* Project: one height, the count a plain number phrase, not spaced caps. */
section[data-project-root] > header { min-height: 2.75rem; }
section[data-project-root] > header [class*="spacing-"] { letter-spacing: var(--preview-spacing); text-transform: none; }
/* No Groups band: the coloured rails already say it. */
section[data-project-root] .bg-set-spaces.min-h-11 { display: none; }
/* Loose sessions: a quiet caption instead of a full band. */
section[data-project-root] .bg-set-sessions.min-h-11 { min-height: 1.75rem; background: transparent; border-bottom-color: transparent; }
section[data-project-root] .bg-set-sessions.min-h-11 > span:first-child { font-size: var(--preview-caption); letter-spacing: var(--preview-group-spacing); text-transform: uppercase; color: var(--vis-color-dialog-hint); font-weight: var(--preview-label); }
/* Group band: taller than its rows, the name one step heavier. */
section[data-project-root] .bg-set-spaces.items-stretch { min-height: 2.25rem; }
section[data-project-root] .bg-set-spaces.items-stretch [title] { font-weight: var(--preview-strong); }
/* Rows: no hash; the menu shows on hover or focus only. */
section[data-project-root] .truncate.figures-table { display: none; }
@media (hover: hover) {
  section[data-project-root] .bg-set-spaces button[aria-label^="Actions for"] { opacity: 0; }
  section[data-project-root] .bg-set-spaces:hover button[aria-label^="Actions for"],
  section[data-project-root] .bg-set-spaces:focus-within button[aria-label^="Actions for"] { opacity: 1; }
}
`;


const SEPARATE: Record<string, string> = {
  /* A strip of page paper cuts the groups from the loose sessions; the caption keeps its menu. */
  gap: `
section[data-project-root] .bg-set-sessions.min-h-11 { margin-top: var(--layout-md); min-height: 2rem; border-top: 1px solid var(--color-edge-strong); border-bottom: 1px solid var(--color-edge); box-shadow: 0 -0.75rem 0 0 var(--color-page); }
section[data-project-root] .bg-set-sessions.min-h-11 > span:first-child { font-weight: var(--preview-heading); color: var(--vis-color-fg); }
`,
  /* No gap: a band as tall as a group band, with a heavy top rule, in the project header's ink. */
  next: `
[role=group][aria-label=Machines] button .slant-aside { display: none; }
section[data-project-root] .bg-set-sessions.min-h-11 { min-height: 2.25rem; background: var(--color-project-header); border-top: 2px solid var(--color-edge-strong); border-bottom: 1px solid var(--color-edge-strong); }
section[data-project-root] .bg-set-sessions.min-h-11 > span:first-child { font-weight: var(--preview-strong); color: var(--vis-color-fg); }
`,
  /* Machine tab: square, solid paper, no frame. The chosen one is darker and bold; the others are
     a lighter paper, and their count is a pale yellow so only the chosen machine's news is loud. */
  chip: `
[role=group][aria-label=Machines] { gap: var(--layout-compact); }
[role=group][aria-label=Machines] button .slant-aside { display: none; }
[role=group][aria-label=Machines] button { border-radius: 0; border: 0; padding-inline: var(--layout-md); font-weight: var(--preview-label); color: var(--vis-color-dim); background: color-mix(in oklab, var(--vis-color-fg) 5%, var(--vis-color-surface)); }
[role=group][aria-label=Machines] button:hover { color: var(--vis-color-fg); background: color-mix(in oklab, var(--vis-color-fg) 9%, var(--vis-color-surface)); }
[role=group][aria-label=Machines] button::before { border-radius: 0; }
[role=group][aria-label=Machines] button[aria-pressed=true] { color: var(--vis-color-fg); background: color-mix(in oklab, var(--vis-color-fg) 14%, var(--vis-color-surface)); }
[role=group][aria-label=Machines] button[aria-pressed=false]::before { background: color-mix(in oklab, var(--vis-color-fg) 30%, var(--vis-color-surface)); }
[role=group][aria-label=Machines] button .bg-accent { border-radius: 0; height: 1rem; min-width: 1rem; padding-inline: var(--layout-xs); font-size: var(--preview-detail); line-height: var(--preview-badge-line); }
[role=group][aria-label=Machines] button[aria-pressed=false] .bg-accent { background: color-mix(in oklab, var(--vis-color-primary) 28%, var(--vis-color-surface)); color: var(--vis-color-fg); font-weight: var(--preview-heading); }
section[data-project-root] .bg-set-sessions.min-h-11 { min-height: 2.25rem; background: var(--color-project-header); border-top: 2px solid var(--color-edge-strong); border-bottom: 1px solid var(--color-edge-strong); }
section[data-project-root] .bg-set-sessions.min-h-11 > span:first-child { font-weight: var(--preview-strong); color: var(--vis-color-fg); }
`,
  /* Rows A: no Groups band, no hash, no turn count. Two lines stay; the second is the time only. */
  rowsA: `
section[data-project-root] .bg-set-spaces.min-h-11 { display: none; }
section[data-project-root] span.col-start-1.row-start-2 > span:nth-child(-n+3) { display: none; }
`,
  /* Rows B: the same, and the time moves up beside the status, so a row is one line. */
  rowsB: `
section[data-project-root] .bg-set-spaces.min-h-11 { display: none; }
section[data-project-root] span.col-start-1.row-start-2 > span:nth-child(-n+3) { display: none; }

section[data-project-root] span.col-start-1.row-start-2 { display: none; }
section[data-project-root] span.col-start-2.col-end-4.row-start-2 { grid-row-start: 1; grid-column: 2 / 3; align-self: center; margin-right: var(--layout-md); }
`,
  /* One line, like the thread lists of t3code or Zed: title, then a short age, muted, on the
     right. IDLE says nothing, so it is not drawn; a state that matters keeps its word. */
  line: `
section[data-project-root] .bg-set-spaces.min-h-11 { display: none; }
section[data-project-root] span.col-start-1.row-start-2 > span:nth-child(-n+3) { display: none; }

section[data-project-root] span.col-start-1.row-start-2 { display: none; }
section[data-project-root] span.grid.min-w-0.flex-1 { grid-template-columns: minmax(0,1fr) auto auto !important; row-gap: 0 !important; }
section[data-project-root] span.grid.min-w-0.flex-1 > span.col-start-3.row-start-1 { grid-column: 2 / 3 !important; grid-row: 1 !important; }
section[data-project-root] span.col-start-2.col-end-4.row-start-2 { grid-column: 3 / 4 !important; grid-row: 1 !important; align-self: center; min-width: 2.5rem; text-align: right; }
section[data-project-root] [data-idle] { display: none; }
`,
  /* Tight: the one-line row at 40px under a finger and 28px under a mouse; bands follow. */
  tight: `
section[data-project-root] .min-h-12 { min-height: 2.5rem; padding-block: var(--layout-xs); }
@media (hover: hover) and (pointer: fine) { section[data-project-root] .min-h-12 { min-height: 1.75rem; padding-block: 0; } }
section[data-project-root] .bg-set-spaces.items-stretch { min-height: 2.5rem; }
section[data-project-root] .bg-set-sessions.min-h-9 { min-height: 2rem; }
section[data-project-root] > header { min-height: 3rem; }
`,
  /* Rail: loose sessions and their band get a neutral rail, as groups get a coloured one.
     One machine: nothing to choose, so the tab is a plain name with its status mark. */
  rail: `
section[data-project-root] [class*="border-t-2"].bg-project-header { background: color-mix(in oklab, var(--vis-color-fg) 9%, var(--vis-color-surface)); box-shadow: inset 0.25rem 0 0 0 color-mix(in oklab, var(--vis-color-fg) 40%, var(--vis-color-surface)); }
section[data-project-root] .group.flex.items-stretch:not(:has(> span > span.w-1)) { box-shadow: inset 0.25rem 0 0 0 color-mix(in oklab, var(--vis-color-fg) 40%, var(--vis-color-surface)); }
`,
  /* Plain: the Sessions band is drawn as a group band (same paper, height and rule); loose rows have no rail. */
  plain: `
section[data-project-root] [class*="border-t-2"].bg-project-header { background: var(--color-set-spaces); border-top-width: 1px; border-top-color: var(--color-edge-strong); min-height: 2.5rem; }
section[data-project-root] [class*="border-t-2"].bg-project-header > span:first-child { font-weight: var(--preview-strong); }
`,
  /* Ink: the same band, and the loose set carries a rail in text ink, so it reads as the set without a colour. */
  ink: `
section[data-project-root] [class*="border-t-2"].bg-project-header { background: var(--color-set-spaces); border-top-width: 1px; border-top-color: var(--color-edge-strong); min-height: 2.5rem; box-shadow: inset 0.25rem 0 0 0 var(--vis-color-fg); }
section[data-project-root] [class*="border-t-2"].bg-project-header > span:first-child { font-weight: var(--preview-strong); }
section[data-project-root] .group.flex.items-stretch:not(:has(> span > span.w-1)) { box-shadow: inset 0.25rem 0 0 0 var(--vis-color-fg); }
`,
  /* Mark: the chosen machine wears the app's own "you are here" paper (--color-standing), not grey. */
  mark: `
[role=group][aria-label=Machines] button[aria-pressed=true] { background: var(--color-standing); }
`,
  band: `
section[data-project-root] .bg-set-sessions.min-h-11 { min-height: 2.25rem; background: var(--color-project-header); border-top: 2px solid var(--color-edge-strong); border-bottom: 1px solid var(--color-edge-strong); }
section[data-project-root] .bg-set-sessions.min-h-11 > span:first-child { font-weight: var(--preview-strong); color: var(--vis-color-fg); }
`,
};

const wait = (ms: number) => new Promise((done) => setTimeout(done, ms));

export function SessionsPolishScene({ state: asked, ready }: { state: string; ready: () => void }) {
  const once = useRef(false);
  useEffect(() => {
    const state = asked;
    if (once.current) return;
    once.current = true;
    void (async () => {
      await wait(0);
      // `real` paints the chip fixture with no style layer: only what the components draw.
      if (state !== 'now' && state !== 'real') {
        const style = document.createElement('style');
        style.textContent = state.startsWith('rows')
          ? SEPARATE.chip + SEPARATE[state]
          : ['line', 'tight', 'rail', 'plain', 'ink', 'mark'].includes(state)
          ? SEPARATE.chip + SEPARATE.line + (state === 'line' ? '' : SEPARATE.tight) + (state === 'mark' ? SEPARATE.plain + SEPARATE.mark : ['rail', 'plain', 'ink'].includes(state) ? SEPARATE[state] : '')
          : POLISH + (SEPARATE[state] ?? '');
        document.head.append(style);
      }
      // The chip state has answers nobody read, so the machine tabs show their count.
      const rows = ['line', 'tight', 'rail', 'plain', 'ink', 'mark'].includes(state)
        ? ROWS.map((row, i): Session =>
            i === 1 ? { ...row, live: true, current_turn_id: 't-1', status: 'running' }
            : i === 3 || i === 5 ? { ...row, is_unread: true, unread_answers: 1 }
            : row)
        : state === 'chip' || state === 'real' || state === 'line' || state.startsWith('rows') ? ROWS.map((row, i) => (i === 0 || i === 3 ? { ...row, is_unread: true } : row)) : ROWS;
      const view = renderSessionsScreen({
        onSearch: () => view.openSearch(),
        machines: [
          { label: 'mac', sessions: rows, spaces: GROUPS, projects: [projectTally({ root: ROOT, project_id: 'p-vis', name: 'vis', session_count: rows.length, live_count: 0, awaiting_count: 0, last_activity_ms: Date.now() })] },
          ...(state === 'chip' || state === 'mark' || state === 'real' || state === 'line' || state.startsWith('rows') ? [{ label: 'tower', sessions: TOWER }] : []),
        ],
      });
      Object.assign(view.container.style, { position: 'fixed', inset: '0', zIndex: '1' });
      for (let i = 0; i < 100 && !document.querySelector('button[aria-label="Actions for Refactor UI"]'); i++) await wait(50);
      for (const band of document.querySelectorAll<HTMLButtonElement>('button[aria-expanded="false"][aria-label^="Expand"]')) band.click();
      await wait(500);
      if (state === 'mark') {
        // Preview only: the real change swaps ProjectsIcon for PlusIcon in MachineProjectsButton.
        const verb = document.querySelector('button[aria-label^="New project on"] svg');
        if (verb) verb.innerHTML = '<path d="M12 5v14M5 12h14" stroke="currentColor" stroke-width="2" stroke-linecap="square" fill="none"/>';
      }
      if (['line', 'tight', 'rail', 'plain', 'ink', 'mark'].includes(state)) {
        // Preview only: the real change would shorten `timeLabel` and drop IDLE in SessionList.
        const short = (ms: number) => {
          const m = Math.round(ms / 60_000);
          return m < 1 ? 'now' : m < 60 ? `${m}m` : m < 1440 ? `${Math.round(m / 60)}h` : `${Math.round(m / 1440)}d`;
        };
        const byTitle = new Map(ROWS.map((row) => [row.title, row.modified_at ?? row.created_at]));
        for (const time of document.querySelectorAll<HTMLElement>('section[data-project-root] span.col-start-2.row-start-2')) {
          let row: HTMLElement | null = time;
          let at: number | undefined;
          for (let i = 0; i < 6 && row && at === undefined; i++) {
            row = row.parentElement;
            for (const name of row?.querySelectorAll<HTMLElement>('span[title]') ?? [])
              if (byTitle.has(name.title)) at = byTitle.get(name.title);
          }
          if (at !== undefined) time.textContent = short(Date.now() - at);
        }
        for (const status of document.querySelectorAll<HTMLElement>('[data-session-status]'))
          if (status.textContent?.trim() === 'IDLE') status.setAttribute('data-idle', '');
      }
      ready();
    })();
  }, [ready, asked]);
  return null;
}
