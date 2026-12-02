import { useLayoutEffect, useRef, useState, type ReactNode } from 'react';
import { Plus, Search, SlidersHorizontal, X } from 'lucide-react';

import { LiveBoard } from '../../components/LiveBoard';
import { Button, Checkbox, Chip, ChoiceSegments, DialogFrame, Field, IconButton, Input, Modal, Select, TextArea } from '../../components/ui';
import { BOARD_KINDS, BOARD_PRIORITIES, boardWord, moveBoardIssue, type BoardAction, type BoardGroup, type BoardIssue } from '../../lib/board';
import { NO_FILTERS, NOW, active, shown, type Filters } from './board-filters';
import { liveViewFromWire, type LiveBoardNode } from '../../lib/live-view';
import { BOARD_APP, columns, epics, issues as firstIssues, labels, people, projects } from './board-data';

const GROUP_WORDS: Record<BoardGroup, string> = { none: 'None', assignee: 'Assignee', epic: 'Epic', priority: 'Priority' };
/** Below this width of the app, the board shows one column at a time. */
const NARROW_PX = 720;
const parsed = liveViewFromWire({ id: 'board', title: 'Board', seq: 1, nodes: [BOARD_APP.nodes.find((node) => node.type === 'board')!] });
const BASE = parsed?.nodes[0] as LiveBoardNode;
const any = (label: string) => ({ value: 'any', label });
const words = (values: readonly string[]) => values.map((value) => ({ value, label: boardWord(value) }));

function useWidth() {
  const ref = useRef<HTMLDivElement>(null);
  const [width, setWidth] = useState(0);
  useLayoutEffect(() => {
    const element = ref.current;
    if (!element) return;
    const observer = new ResizeObserver(([entry]) => setWidth(entry.contentRect.width));
    observer.observe(element);
    return () => observer.disconnect();
  }, []);
  return [ref, width] as const;
}

function FilterPanel({ filters, count, onChange, onClose }: {
  filters: Filters; count: number; onChange: (next: Partial<Filters>) => void; onClose: () => void;
}) {
  return (
    <Modal size="fit" onDismiss={onClose}>
      <DialogFrame title="Filters" onClose={onClose} manageFocus
        footer={<div className="flex items-center justify-between gap-2 p-3">
          <Button variant="quiet" onClick={() => onChange({ ...NO_FILTERS, project: filters.project, query: filters.query })}>Clear filters</Button>
          <Button onClick={onClose}>Show {count} {count === 1 ? 'issue' : 'issues'}</Button>
        </div>}>
        <div className="grid gap-4 p-4 sm:grid-cols-2 sm:p-6">
          <Field label="Assignee">
            <Select aria-label="Assignee" className="w-full" noneLabel="Anyone" values={filters.assignees}
              options={[...people.map((one) => ({ value: one.id, label: one.name })), { value: 'none', label: 'Unassigned' }]}
              onValuesChange={(assignees) => onChange({ assignees })} />
          </Field>
          <Field label="Epic">
            <Select aria-label="Epic" className="w-full" value={filters.epic}
              options={[any('Any epic'), ...epics.map((one) => ({ value: one.id, label: one.title }))]} onValueChange={(epic) => onChange({ epic })} />
          </Field>
          <Field label="Priority">
            <Select aria-label="Priority" className="w-full" value={filters.priority}
              options={[any('Any priority'), ...words(BOARD_PRIORITIES)]} onValueChange={(priority) => onChange({ priority })} />
          </Field>
          <Field label="Type">
            <Select aria-label="Type" className="w-full" value={filters.kind}
              options={[any('Any type'), ...words(BOARD_KINDS)]} onValueChange={(kind) => onChange({ kind })} />
          </Field>
          <Field label="Label">
            <Select aria-label="Label" className="w-full" value={filters.label}
              options={[any('Any label'), ...labels.map((one) => ({ value: one, label: one }))]} onValueChange={(label) => onChange({ label })} />
          </Field>
          <div className="sm:col-span-2"><Field label="Rows">
            <ChoiceSegments aria-label="Rows" value={filters.group}
              options={(Object.keys(GROUP_WORDS) as BoardGroup[]).map((value) => ({ value, label: GROUP_WORDS[value] }))}
              onValueChange={(group) => onChange({ group: group as BoardGroup })} />
          </Field></div>
          <div className="grid gap-1 sm:col-span-2">
            <Checkbox isOn={filters.flagged} onClick={() => onChange({ flagged: !filters.flagged })}>Flagged only</Checkbox>
            <Checkbox isOn={filters.recent} onClick={() => onChange({ recent: !filters.recent })}>Updated this week</Checkbox>
            <Checkbox isOn={filters.hideDone} onClick={() => onChange({ hideDone: !filters.hideDone })}>Hide done</Checkbox>
          </div>
        </div>
      </DialogFrame>
    </Modal>
  );
}

function CreatePanel({ project, onClose, onCreate }: { project: string; onClose: () => void; onCreate: (values: Partial<BoardIssue>) => void }) {
  const [title, setTitle] = useState('');
  const [values, setValues] = useState({ project: project === 'all' ? projects[0].id : project, column: columns[0].id, assignee: 'none', priority: 'medium', kind: 'task' });
  const set = (next: Partial<typeof values>) => setValues((held) => ({ ...held, ...next }));
  return (
    <Modal size="fit" onDismiss={onClose}>
      <DialogFrame title="New issue" onClose={onClose} manageFocus
        footer={<div className="flex justify-end gap-2 p-3">
          <Button variant="secondary" onClick={onClose}>Cancel</Button>
          <Button disabled={!title.trim()} onClick={() => onCreate({ title, column: values.column, priority: values.priority as BoardIssue['priority'], kind: values.kind as BoardIssue['kind'], assignee: values.assignee === 'none' ? undefined : values.assignee })}>Create issue</Button>
        </div>}>
        <div className="grid gap-4 p-4 sm:grid-cols-2 sm:p-6">
          <div className="sm:col-span-2"><Field label="Title"><Input sizeMode="form" autoFocus value={title} onChange={(event) => setTitle(event.target.value)} placeholder="What needs to happen?" /></Field></div>
          <Field label="Project"><Select aria-label="Project" className="w-full" value={values.project} options={projects.map((one) => ({ value: one.id, label: one.name }))} onValueChange={(next) => set({ project: next })} /></Field>
          <Field label="Column"><Select aria-label="Column" className="w-full" value={values.column} options={columns.map((one) => ({ value: one.id, label: one.title }))} onValueChange={(column) => set({ column })} /></Field>
          <Field label="Assignee"><Select aria-label="Assignee" className="w-full" value={values.assignee} options={[{ value: 'none', label: 'Unassigned' }, ...people.map((one) => ({ value: one.id, label: one.name }))]} onValueChange={(assignee) => set({ assignee })} /></Field>
          <Field label="Priority"><Select aria-label="Priority" className="w-full" value={values.priority} options={words(BOARD_PRIORITIES)} onValueChange={(priority) => set({ priority })} /></Field>
          <Field label="Type"><Select aria-label="Type" className="w-full" value={values.kind} options={words(BOARD_KINDS)} onValueChange={(kind) => set({ kind })} /></Field>
          <div className="sm:col-span-2"><Field label="Description"><TextArea rows={4} placeholder="Optional" /></Field></div>
        </div>
      </DialogFrame>
    </Modal>
  );
}

function Toolbar({ children }: { children: ReactNode }) {
  return <div className="flex min-w-0 items-center gap-2 border-b border-edge px-3 py-2">{children}</div>;
}

/**
 * STEP 1 OF THE BOARD REDESIGN, MADE FROM THE SHIPPED CONTROLS ONLY.
 * One toolbar (search, project, filters, new issue), the filters in their own
 * panel, the active filters as chips, and the board under them. Below 720px the
 * board shows one column at a time.
 */
export function BoardPrototype({ initial = NO_FILTERS, panel = null, now = NOW }: {
  initial?: Filters; panel?: 'filters' | 'create' | null; now?: number;
}) {
  const [ref, width] = useWidth();
  const [filters, setFilters] = useState(initial);
  const [open, setOpen] = useState(panel);
  const [issues, setIssues] = useState(firstIssues);
  const [seq, setSeq] = useState(1);
  const [tab, setTab] = useState(columns[0].id);
  const [selected, setSelected] = useState<string[]>([]);
  const change = (next: Partial<Filters>) => setFilters((held) => ({ ...held, ...next }));
  const visible = shown(issues, filters, now);
  const chips = active(filters);
  const narrow = width > 0 && width < NARROW_PX;
  const totals = new Map(columns.map((column) => [column.id, visible.filter((issue) => issue.column === column.id).length]));
  const node: LiveBoardNode = {
    ...BASE, issues: visible, group_by: filters.group, selected_ids: selected,
    columns: narrow ? columns.filter((column) => column.id === tab) : columns,
  };
  const update = (next: BoardIssue[]) => { setIssues(next); setSeq((held) => held + 1); };
  const act = (action: BoardAction) => {
    if (action.action === 'move') update(moveBoardIssue(issues, action.item_id, action));
    else if (action.is_removed) update(issues.filter((issue) => issue.id !== action.item_id));
    else if (action.item_id) update(issues.map((issue) => issue.id === action.item_id ? { ...issue, ...action.values } as BoardIssue : issue));
    else update([...issues, { id: `new-${seq}`, key: `VIS-${100 + seq}`, rank: 1000, updated_at: now, ...action.values } as BoardIssue]);
    return true;
  };
  const create = (values: Partial<BoardIssue>) => {
    update([...issues, { id: `new-${seq}`, key: `VIS-${100 + seq}`, rank: 1000, updated_at: now, ...values } as BoardIssue]);
    setOpen(null);
  };

  return (
    <div ref={ref} className="flex h-full min-h-0 flex-col bg-panel text-fg">
      <Toolbar>
        <Input aria-label="Search issues" className="min-w-0 flex-1" icon={<Search size={16} aria-hidden="true" />} placeholder="Search issues"
          value={filters.query} onChange={(event) => change({ query: event.target.value })} />
        {!narrow && <Select aria-label="Project" className="w-44 shrink-0" value={filters.project}
          options={[{ value: 'all', label: 'All projects' }, ...projects.map((one) => ({ value: one.id, label: one.name }))]}
          onValueChange={(project) => change({ project })} />}
        {narrow
          ? <IconButton variant="secondary" label={`Filters${chips.length ? `, ${chips.length} on` : ''}`} onClick={() => setOpen('filters')}><SlidersHorizontal size={16} aria-hidden="true" /></IconButton>
          : <Button variant="secondary" className="inline-flex shrink-0 items-center gap-1.5 whitespace-nowrap" onClick={() => setOpen('filters')}>
            <SlidersHorizontal size={16} aria-hidden="true" />Filters{chips.length > 0 && <span className="font-mono tabular-nums">· {chips.length}</span>}
          </Button>}
        {narrow
          ? <IconButton label="New issue" onClick={() => setOpen('create')}><Plus size={16} aria-hidden="true" /></IconButton>
          : <Button className="inline-flex shrink-0 items-center gap-1.5 whitespace-nowrap" onClick={() => setOpen('create')}><Plus size={16} aria-hidden="true" />New issue</Button>}
      </Toolbar>
      {(narrow || chips.length > 0) && (
        <div className="flex min-w-0 flex-wrap items-center gap-2 border-b border-edge px-3 py-2">
          {narrow && <Select aria-label="Project" className="w-40" value={filters.project}
            options={[{ value: 'all', label: 'All projects' }, ...projects.map((one) => ({ value: one.id, label: one.name }))]}
            onValueChange={(project) => change({ project })} />}
          {chips.map((chip) => <Chip key={chip.id} isOn aria-label={`Remove ${chip.label}`} onClick={() => change(chip.clear)}>{chip.label}<X size={12} aria-hidden="true" /></Chip>)}
          {chips.length > 1 && <Button variant="quiet" density="inline" onClick={() => change({ ...NO_FILTERS, project: filters.project, query: filters.query })}>Clear all</Button>}
        </div>
      )}
      {narrow && (
        <div role="tablist" aria-label="Columns" className="flex min-w-0 gap-1 overflow-x-auto border-b border-edge px-3 py-2 [scrollbar-width:none]">
          {columns.map((column) => <Chip key={column.id} role="tab" aria-selected={tab === column.id} isOn={tab === column.id} onClick={() => setTab(column.id)}>
            {column.title}<span className="font-mono tabular-nums opacity-70">{totals.get(column.id)}</span>
          </Chip>)}
        </div>
      )}
      <div className="min-h-0 flex-1 overflow-auto px-3">
        <LiveBoard node={node} seq={seq} onAction={act} onSelect={(_id, ids) => setSelected(ids)} />
      </div>
      {open === 'filters' && <FilterPanel filters={filters} count={visible.length} onChange={change} onClose={() => setOpen(null)} />}
      {open === 'create' && <CreatePanel project={filters.project} onClose={() => setOpen(null)} onCreate={create} />}
    </div>
  );
}
