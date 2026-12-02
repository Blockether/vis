import { boardWord, type BoardGroup, type BoardIssue } from '../../lib/board';
import { columns, epics, people, projects } from './board-data';

/** The filters of the Board. `project` is the scope; the others narrow it. */
export type Filters = {
  project: string; query: string; assignees: string[]; epic: string; label: string;
  priority: string; kind: string; group: BoardGroup; flagged: boolean; recent: boolean; hideDone: boolean;
};

export const NO_FILTERS: Filters = {
  project: 'all', query: '', assignees: [], epic: 'any', label: 'any',
  priority: 'any', kind: 'any', group: 'none', flagged: false, recent: false, hideDone: false,
};

const WEEK_MS = 7 * 24 * 60 * 60 * 1000;



export function shown(issues: BoardIssue[], f: Filters, now: number) {
  const prefix = projects.find((one) => one.id === f.project)?.prefix;
  const query = f.query.trim().toLowerCase();
  const assignees = new Set(f.assignees);
  const done = new Set(columns.filter((one) => one.is_done).map((one) => one.id));
  return issues.filter((issue) =>
    (!prefix || issue.key?.startsWith(prefix))
    && (!query || `${issue.key} ${issue.title}`.toLowerCase().includes(query))
    && (assignees.size === 0 || assignees.has(issue.assignee ?? 'none'))
    && (f.epic === 'any' || issue.epic === f.epic)
    && (f.label === 'any' || new Set(issue.labels).has(f.label))
    && (f.priority === 'any' || issue.priority === f.priority)
    && (f.kind === 'any' || issue.kind === f.kind)
    && (!f.flagged || issue.is_flagged)
    && (!f.recent || (issue.updated_at ?? 0) > now - WEEK_MS)
    && (!f.hideDone || !done.has(issue.column)));
}

/** Each filter that narrows the board, as a chip label and the change that removes it. */
export function active(f: Filters): { id: string; label: string; clear: Partial<Filters> }[] {
  const name = (list: { id: string; name?: string; title?: string }[], id: string) => {
    const one = list.find((item) => item.id === id);
    return one?.name ?? one?.title ?? 'Unassigned';
  };
  return [
    ...f.assignees.map((id) => ({ id: `assignee-${id}`, label: name(people, id), clear: { assignees: f.assignees.filter((one) => one !== id) } })),
    ...(f.epic === 'any' ? [] : [{ id: 'epic', label: name(epics, f.epic), clear: { epic: 'any' } }]),
    ...(f.label === 'any' ? [] : [{ id: 'label', label: `#${f.label}`, clear: { label: 'any' } }]),
    ...(f.priority === 'any' ? [] : [{ id: 'priority', label: `${boardWord(f.priority)} priority`, clear: { priority: 'any' } }]),
    ...(f.kind === 'any' ? [] : [{ id: 'kind', label: boardWord(f.kind), clear: { kind: 'any' } }]),
    ...(f.flagged ? [{ id: 'flagged', label: 'Flagged', clear: { flagged: false } }] : []),
    ...(f.recent ? [{ id: 'recent', label: 'Updated this week', clear: { recent: false } }] : []),
    ...(f.hideDone ? [{ id: 'done', label: 'Done hidden', clear: { hideDone: false } }] : []),
  ];
}

/** The time of the sample. A fixed time keeps "Updated this week" the same in each run. */
export const NOW = Date.now();
