import { useState } from 'react';
import { CircleCheckIcon, CircleDashedIcon, CircleDotIcon, MoreIcon, PencilIcon, TrashIcon } from '../../components/icons';
import { Alert } from '../../components/ui/alert';
import { Button } from '../../components/ui/button';
import { iconSize } from '../../components/ui/classes';
import { Dialog, DialogContent } from '../../components/ui/dialog';
import { DropdownMenu } from '../../components/ui/dropdown-menu';
import { Input } from '../../components/ui/input';
import { theme } from '../sdk/theme';
import { columns, maxCards, maxTitleLength, type KanbanCard, type KanbanColumn, type KanbanViewProps } from './contract';

const lanes = {
  todo: { title: 'To do', move: 'Return to backlog', icon: CircleDashedIcon, color: 'text-dialog-hint' },
  doing: { title: 'In progress', move: 'Start task', icon: CircleDotIcon, color: 'text-accent-ink' },
  done: { title: 'Done', move: 'Mark done', icon: CircleCheckIcon, color: 'text-ok' },
} satisfies Record<KanbanColumn, { title: string; move: string; icon: typeof CircleCheckIcon; color: string }>;

type Controls = Pick<KanbanViewProps, 'dispatch' | 'busy'>;

// The host reports failures above the board. Preserve any draft for retry.
function showBoardError() {}

function Task({ card, dispatch, busy }: Controls & { card: KanbanCard }) {
  const [dialog, setDialog] = useState<'edit' | 'delete'>();
  const [title, setTitle] = useState('');
  const [problem, setProblem] = useState('');
  function choose(id: string) {
    if (id === 'edit' || id === 'delete') {
      setProblem('');
      setTitle(card.title);
      setDialog(id);
      return;
    }
    const column = columns.find(value => value === id);
    if (column) void dispatch({ kind: 'move', id: card.id, column }).catch(showBoardError);
  }
  const editing = dialog === 'edit';
  const close = () => { if (!busy) setDialog(undefined); };
  return <>
    <span className="min-w-0 flex-1 wrap-anywhere">{card.title}</span>
    <DropdownMenu align="end" label={'Actions for ' + card.title} icon={<MoreIcon />} disabled={busy}
      onSelect={choose} items={[
        ...columns.filter(column => column !== card.column).map(id => {
          const { icon: Icon, move } = lanes[id];
          return { id, label: move, icon: <Icon className={iconSize.row} /> };
        }),
        { id: 'separator', label: '', isSeparator: true },
        { id: 'edit', label: 'Edit task', icon: <PencilIcon className={iconSize.row} /> },
        { id: 'delete', label: 'Delete task', icon: <TrashIcon className={iconSize.row} />, variant: 'destructive' },
      ]} />
    {dialog && <Dialog variant="fit" onOpenChange={close}>
      <DialogContent title={editing ? 'Edit task' : 'Delete task?'} onClose={busy ? undefined : close} manageFocus>
        <form className="flex flex-col gap-(--layout-md) p-(--layout-gutter) type-control-detail" onSubmit={async event => {
          event.preventDefault();
          if (busy) return;
          const id = card.id;
          if (editing && !title.trim()) return;
          try {
            await dispatch(editing ? { kind: 'edit', id, title: title.trim() } : { kind: 'delete', id });
            setDialog(undefined);
          } catch (reason) {
            setProblem(reason instanceof Error ? reason.message : 'Could not save your changes.');
          }
        }}>
          {problem && <Alert role="alert" variant="destructive">{problem}</Alert>}
          {editing ? <Input aria-label="Task title" value={title} readOnly={busy} maxLength={maxTitleLength}
            onChange={event => setTitle(event.target.value)} /> : <p className="wrap-anywhere">{card.title}</p>}
          <div className="flex justify-end gap-(--layout-sm)">
            <Button type="button" variant="cancel" disabled={busy} onClick={close}>Cancel</Button>
            <Button type="submit" variant={editing ? 'default' : 'destructive'} disabled={busy || (editing && !title.trim())}>
              {editing ? 'Save' : 'Delete'}
            </Button>
          </div>
        </form>
      </DialogContent>
    </Dialog>}
  </>;
}

export default function Kanban({ state: board, dispatch, busy }: KanbanViewProps) {
  const [draft, setDraft] = useState('');
  const [drag, setDrag] = useState<KanbanCard>();
  const [over, setOver] = useState<KanbanColumn>();
  function reset() { setDrag(undefined); setOver(undefined); }
  const full = board.cards.length >= maxCards;
  return <section aria-label="Kanban board" className="@container flex min-h-0 flex-1 flex-col type-control-detail text-fg">
    <form className="flex items-center gap-(--layout-sm) edge-start edge-end py-(--layout-sm)" onSubmit={async event => {
      event.preventDefault();
      if (busy || full || !draft.trim()) return;
      await dispatch({ kind: 'add', title: draft.trim() }).then(() => setDraft(''), showBoardError);
    }}>
      <Input aria-label="New task" placeholder={full ? 'Board is full' : 'New task'} disabled={full} readOnly={busy}
        className="flex-1" maxLength={maxTitleLength} value={draft} onChange={event => setDraft(event.target.value)} />
      <Button type="submit" size="sm" disabled={busy || full || !draft.trim()}>Add</Button>
      <span className="type-control-caption whitespace-nowrap text-dialog-hint tabular-nums">
        {board.cards.filter(card => card.column === 'done').length}/{board.cards.length} done
      </span>
    </form>
    <div className="grid min-h-0 auto-rows-min grid-cols-1 gap-(--layout-md) overflow-auto edge-start edge-end pb-(--layout-safe-bottom-plus-md) @xl:grid-cols-3">
      {columns.map(column => {
        const { title, icon: Icon, color } = lanes[column];
        const cards = board.cards.filter(card => card.column === column);
        const accepts = drag && drag.column !== column && !busy;
        return <section key={column} aria-label={title} data-target={over === column}
          className="flex min-w-0 flex-col border border-edge bg-panel-2 p-(--layout-sm) data-[target=true]:border-accent-edge"
          style={{ gap: theme('space-sm') }}
          onDragOver={event => {
            if (!accepts) return;
            event.preventDefault();
            event.dataTransfer.dropEffect = 'move';
            setOver(column);
          }}
          onDragLeave={event => {
            if (!event.currentTarget.contains(event.relatedTarget instanceof Node ? event.relatedTarget : null)) setOver(undefined);
          }}
          onDrop={event => {
            if (!accepts) return;
            event.preventDefault();
            reset();
            void dispatch({ kind: 'move', id: drag.id, column }).catch(showBoardError);
          }}>
          <h3 className="flex items-center gap-(--layout-sm) emphasis-heading">
            <Icon className={iconSize.row + ' ' + color} />{title}
            <span className="ml-auto type-control-caption text-dialog-hint tabular-nums">{cards.length}</span>
          </h3>
          {!cards.length && <p className="flex min-h-(--layout-control-height) items-center justify-center border border-dashed border-edge type-control-caption text-dialog-hint">
            {accepts ? 'Drop here' : 'No tasks'}
          </p>}
          {cards.map(card => <article key={card.id} draggable={!busy}
            onDragStart={event => {
              event.dataTransfer.effectAllowed = 'move';
              event.dataTransfer.setData('text/plain', card.id);
              setDrag(card);
            }} onDragEnd={reset}
            className="flex min-h-(--layout-control-height) items-center gap-(--layout-icon-gap) border border-edge bg-panel px-(--layout-md) py-(--layout-sm) mouse:cursor-grab hover:border-edge-strong active:cursor-grabbing">
            <Task card={card} dispatch={dispatch} busy={busy} />
          </article>)}
        </section>;
      })}
    </div>
  </section>;
}
