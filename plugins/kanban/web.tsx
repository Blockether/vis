import { useEffect, useId, useLayoutEffect, useRef, useState, type KeyboardEvent, type ReactNode } from 'react';
import { columns, maxCards, maxTitleLength, type KanbanCard, type KanbanColumn, type KanbanViewProps } from './contract';

// The host passes the --vis-* theme values into the frame. Lengths have a fallback, colours do not.
const css = `
.kanban, .kanban *, .kanban *::before, .kanban *::after { box-sizing: border-box; }
.kanban {
  --kanban-xs: var(--vis-space-xs, 0.25rem);
  --kanban-sm: var(--vis-space-sm, 0.5rem);
  --kanban-md: var(--vis-space-md, 0.75rem);
  --kanban-edge: var(--vis-edge, var(--kanban-md));
  --kanban-control: var(--vis-control-height, 1.75rem);
  --kanban-icon: var(--vis-icon-row, 0.875rem);
  --kanban-line: 1px solid var(--vis-color-line);
  --kanban-strong-line: 1px solid var(--vis-color-line2);
  --kanban-accent-edge: color-mix(in oklab, var(--vis-color-primary) 55%, var(--vis-color-fg));
  --kanban-danger: color-mix(in oklab, var(--vis-color-err) 68%, var(--vis-color-fg));
  display: flex; flex: 1; flex-direction: column;
  min-width: 0; min-height: 0; height: 100%;
  color: var(--vis-color-fg);
  font-family: var(--vis-font-app, inherit);
  font-size: var(--vis-text-ui, 11px);
  font-size-adjust: var(--vis-font-size-adjust, none);
  font-weight: var(--vis-weight-regular, 400);
  line-height: var(--vis-leading-ui, 16px);
}
.kanban:focus { outline: none; }
.kanban h2, .kanban h3, .kanban p { margin: 0; font: inherit; }
.kanban svg { display: block; flex: none; width: var(--kanban-icon); height: var(--kanban-icon); }
.kanban button, .kanban input { margin: 0; color: inherit; font: inherit; font-size-adjust: inherit; }
.kanban button { cursor: pointer; touch-action: manipulation; }
.kanban :is(button, input):focus-visible {
  outline: var(--vis-focus-width, 2px) solid var(--kanban-accent-edge);
  outline-offset: 1px;
}
.kanban button:disabled, .kanban input:disabled, .kanban button[aria-disabled='true'] {
  cursor: default; opacity: var(--vis-disabled-action-opacity, 0.6);
}
.kanban-hint { color: var(--vis-color-dialog-hint); font-size: var(--vis-text-meta, 10px); font-variant-numeric: tabular-nums; }
.kanban-input {
  flex: 1; width: 100%; min-width: 0; min-height: var(--kanban-control);
  padding: 0 var(--kanban-sm);
  border: 1px solid var(--vis-color-field-edge);
  border-radius: var(--vis-field-radius, var(--vis-control-radius, 0px));
  background: var(--vis-color-input-field-bg);
}
.kanban-input::placeholder { color: var(--vis-color-dialog-hint); opacity: 1; }
.kanban-button {
  flex: none; min-height: var(--kanban-control); padding: 0 var(--kanban-md);
  border: 1px solid transparent;
  border-radius: var(--vis-button-radius, var(--vis-control-radius, 0px));
  background: var(--vis-color-primary);
}
.kanban .kanban-button { color: var(--vis-color-primary-fg); font-weight: var(--vis-weight-label, 500); }
.kanban .kanban-button[data-tone='plain'] {
  border-color: var(--vis-color-line2); background: transparent; color: var(--vis-color-fg);
}
.kanban .kanban-button[data-tone='danger'] {
  border-color: var(--kanban-danger); background: transparent; color: var(--kanban-danger);
}
.kanban-button[data-tone]:not(:disabled):hover { background: var(--vis-color-hover); }
.kanban-icon-button { position: relative; flex: none; padding: 0; border: 0; background: none; }
.kanban .kanban-icon-button { color: var(--vis-color-dialog-hint); }
.kanban .kanban-icon-button:is(:hover, :focus-visible, [aria-expanded='true']):not([aria-disabled='true']) { color: var(--vis-color-fg); }
.kanban-icon-button::after {
  content: ''; position: absolute; top: 50%; left: 50%;
  width: 28px; height: 28px; transform: translate(-50%, -50%);
}
.kanban-composer {
  display: flex; flex: none; align-items: center; gap: var(--kanban-sm); margin: 0;
  padding: var(--kanban-sm) max(var(--kanban-edge), env(safe-area-inset-right)) var(--kanban-sm) max(var(--kanban-edge), env(safe-area-inset-left));
}
.kanban-composer .kanban-hint { white-space: nowrap; }
.kanban-scroll { flex: 1; min-height: 0; overflow: auto; overscroll-behavior: contain; container-type: inline-size; }
.kanban-lanes {
  display: grid; grid-template-columns: minmax(0, 1fr); align-items: stretch; gap: var(--kanban-md);
  padding: 0 max(var(--kanban-edge), env(safe-area-inset-right)) calc(env(safe-area-inset-bottom) + var(--kanban-md)) max(var(--kanban-edge), env(safe-area-inset-left));
}
@container (min-width: 36rem) {
  .kanban-lanes { grid-template-columns: repeat(3, minmax(0, 1fr)); }
}
.kanban-lane {
  display: flex; flex-direction: column; gap: var(--kanban-sm); min-width: 0; padding: var(--kanban-sm);
  border: var(--kanban-line); border-radius: var(--vis-surface-radius, 0px);
  background: var(--vis-color-panel2);
}
.kanban-lane[data-target='true'] { border-color: var(--kanban-accent-edge); }
.kanban .kanban-lane-title { display: flex; align-items: center; gap: var(--kanban-sm); font-weight: var(--vis-weight-heading, 600); }
.kanban-lane-title .kanban-hint { margin-left: auto; font-weight: var(--vis-weight-regular, 400); }
.kanban-lane-title svg { color: var(--vis-color-dialog-hint); }
.kanban-lane-title[data-column='doing'] svg { color: var(--vis-color-warning); }
.kanban-lane-title[data-column='done'] svg { color: var(--vis-color-ok); }
.kanban .kanban-empty {
  display: flex; align-items: center; justify-content: center; min-height: var(--kanban-control);
  border: 1px dashed var(--vis-color-line); border-radius: var(--vis-control-radius, 0px);
  font-size: var(--vis-text-meta, 10px);
}
.kanban-card {
  display: flex; align-items: center; gap: var(--kanban-sm); min-height: var(--kanban-control);
  padding: var(--kanban-sm) var(--kanban-md);
  border: var(--kanban-line); border-radius: var(--vis-control-radius, 0px);
  background: var(--vis-color-surface);
}
.kanban-title { flex: 1; min-width: 0; overflow-wrap: anywhere; }
.kanban-backdrop { position: fixed; inset: 0; z-index: 1; }
.kanban-menu {
  position: fixed; z-index: 2; top: 0; left: 0;
  min-width: 10rem; max-width: calc(100vw - 1rem); max-height: calc(100vh - 1rem); overflow-y: auto;
  padding: var(--vis-menu-padding, 0.125rem) 0;
  border: var(--kanban-strong-line); border-radius: var(--vis-menu-radius, var(--vis-surface-radius, 0px));
  background: var(--vis-color-input-field-bg);
  box-shadow: var(--vis-menu-shadow, var(--vis-float-shadow, none));
}
.kanban-menu hr { margin: 0; border: 0; border-top: var(--kanban-strong-line); }
.kanban-menu button {
  display: flex; align-items: center; gap: var(--kanban-sm); width: 100%;
  min-height: var(--vis-menu-row-height, 1.5rem); padding: var(--kanban-xs) var(--kanban-md);
  border: 0; background: none; text-align: left;
}
.kanban-menu button:is(:hover, :focus-visible) { background: var(--vis-color-hover); }
.kanban .kanban-menu button:focus-visible { outline-offset: calc(-1 * var(--vis-focus-width, 2px)); }
.kanban .kanban-menu button[data-tone='danger'] { color: var(--kanban-danger); }
.kanban-dialog {
  width: min(24rem, calc(100vw - 2rem)); max-width: none; max-height: calc(100vh - 2rem);
  margin: auto; padding: 0; overflow: auto;
  border: 1px solid var(--vis-color-dialog-border); border-radius: var(--vis-dialog-radius, var(--vis-surface-radius, 0px));
  background: var(--vis-color-surface); color: var(--vis-color-fg);
  box-shadow: var(--vis-dialog-shadow, var(--vis-float-shadow, none));
}
.kanban-dialog::backdrop { background: color-mix(in oklab, var(--vis-color-bg) 80%, transparent); }
.kanban-dialog header {
  display: flex; align-items: center; justify-content: space-between; gap: var(--kanban-sm);
  min-height: 2.5rem; padding: var(--kanban-sm) var(--kanban-edge); border-bottom: var(--kanban-strong-line);
}
.kanban .kanban-dialog h2 { font-size: var(--vis-text-title, 13px); line-height: var(--vis-leading-title, 20px); font-weight: var(--vis-weight-heading, 600); }
.kanban-dialog form { display: flex; flex-direction: column; gap: var(--kanban-md); margin: 0; padding: var(--kanban-edge); }
.kanban-dialog form p { overflow-wrap: anywhere; }
.kanban .kanban-problem {
  padding: var(--kanban-sm); border: 1px solid var(--vis-color-err-edge);
  background: var(--vis-color-err-surface); color: var(--kanban-danger);
}
.kanban-actions { display: flex; justify-content: flex-end; gap: var(--kanban-sm); }
@media (hover: hover) and (pointer: fine) {
  .kanban-card[draggable='true'] { cursor: grab; }
  .kanban-card[draggable='true']:active { cursor: grabbing; }
  .kanban-card:hover { border-color: var(--vis-color-line2); }
}
@media (pointer: coarse) {
  .kanban-input, .kanban-button, .kanban-card, .kanban-menu button { min-height: 44px; }
  .kanban-icon-button::after { width: 44px; height: 44px; }
  /* iOS zooms into a focused field below 16px. */
  .kanban .kanban-input { font-size: 16px; line-height: 24px; }
}
`;

function Icon({ children }: { children: ReactNode }) {
  return <svg viewBox="0 0 24 24" fill="none" stroke="currentColor" strokeWidth="2" strokeLinecap="round"
    strokeLinejoin="round" aria-hidden="true" focusable="false">{children}</svg>;
}

const lanes = {
  todo: { title: 'To do', move: 'Return to backlog', icon: <Icon><circle cx="12" cy="12" r="10" strokeDasharray="4 3.85" /></Icon> },
  doing: { title: 'In progress', move: 'Start task', icon: <Icon><circle cx="12" cy="12" r="10" /><circle cx="12" cy="12" r="1" /></Icon> },
  done: { title: 'Done', move: 'Mark done', icon: <Icon><circle cx="12" cy="12" r="10" /><path d="m9 12 2 2 4-4" /></Icon> },
} satisfies Record<KanbanColumn, { title: string; move: string; icon: ReactNode }>;
const moreIcon = <Icon><circle cx="5" cy="12" r="1" /><circle cx="12" cy="12" r="1" /><circle cx="19" cy="12" r="1" /></Icon>;
const editIcon = <Icon><path d="M4 20h4L20 8l-4-4L4 16v4Z" /><path d="m14 6 4 4" /></Icon>;
const deleteIcon = <Icon><path d="M4 6h16M9 6V3h6v3M6 6l1 15h10l1-15M10 11v6M14 11v6" /></Icon>;
const closeIcon = <Icon><path d="M6 6l12 12M18 6 6 18" /></Icon>;

type DialogKind = 'edit' | 'delete';
type Command = KanbanColumn | DialogKind;

// The host reports failures above the board. Preserve any draft for retry.
function showBoardError() {}

// A sandbox without allow-forms drops the submit event. Handle Enter in the field instead.
function onEnter(run: () => void) {
  return (event: KeyboardEvent<HTMLInputElement>) => {
    if (event.key !== 'Enter' || event.nativeEvent.isComposing) return;
    event.preventDefault();
    if (!event.repeat) run();
  };
}

function TaskMenu({ card, anchor, onChoose, onClose }: {
  card: KanbanCard; anchor: HTMLElement; onChoose(command: Command): void; onClose(): void;
}) {
  const menu = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const element = menu.current;
    if (!element) return;
    // Keep the menu in the frame. Open upwards when the space below is too small.
    const margin = 8;
    const from = anchor.getBoundingClientRect();
    const size = element.getBoundingClientRect();
    const below = from.bottom + 4;
    const top = below + size.height <= window.innerHeight - margin ? below : from.top - size.height - 4;
    element.style.top = Math.max(margin, top) + 'px';
    element.style.left = Math.max(margin, Math.min(from.right, window.innerWidth - margin) - size.width) + 'px';
    element.querySelector('button')?.focus({ preventScroll: true });
  }, [anchor]);
  useEffect(() => {
    window.addEventListener('resize', onClose);
    return () => window.removeEventListener('resize', onClose);
  });
  function onKeyDown(event: KeyboardEvent<HTMLDivElement>) {
    if (event.key === 'Escape' || event.key === 'Tab') {
      event.preventDefault();
      onClose();
      return;
    }
    const items = [...event.currentTarget.querySelectorAll('button')];
    const index = items.findIndex(item => item === document.activeElement);
    let next: number;
    switch (event.key) {
      case 'ArrowDown': next = (index + 1) % items.length; break;
      case 'ArrowUp': next = index <= 0 ? items.length - 1 : index - 1; break;
      case 'Home': next = 0; break;
      case 'End': next = items.length - 1; break;
      default: return;
    }
    event.preventDefault();
    items[next].focus();
  }
  const item = (command: Command, label: string, icon: ReactNode) =>
    <button key={command} type="button" role="menuitem" tabIndex={-1} data-tone={command === 'delete' ? 'danger' : undefined}
      onClick={() => onChoose(command)}>{icon}{label}</button>;
  return <>
    <div className="kanban-backdrop" onClick={onClose} onContextMenu={event => { event.preventDefault(); onClose(); }} />
    <div ref={menu} role="menu" aria-label={'Actions for ' + card.title} className="kanban-menu" onKeyDown={onKeyDown}>
      {columns.filter(column => column !== card.column).map(column => item(column, lanes[column].move, lanes[column].icon))}
      <hr />
      {item('edit', 'Edit task', editIcon)}
      {item('delete', 'Delete task', deleteIcon)}
    </div>
  </>;
}

function TaskDialog({ card, kind, dispatch, busy, onClose, onDeleted }: Pick<KanbanViewProps, 'dispatch' | 'busy'> & {
  card: KanbanCard; kind: DialogKind; onClose(): void; onDeleted(): void;
}) {
  const [title, setTitle] = useState(card.title);
  const [problem, setProblem] = useState('');
  const dialog = useRef<HTMLDialogElement>(null);
  const field = useRef<HTMLInputElement>(null);
  const cancel = useRef<HTMLButtonElement>(null);
  const heading = useId();
  const editing = kind === 'edit';
  const blocked = busy || (editing && !title.trim());
  useLayoutEffect(() => {
    const element = dialog.current;
    if (!element) return;
    // The browser traps focus in a modal dialog and gives it back on close.
    element.showModal();
    (field.current ?? cancel.current)?.focus();
    return () => element.close();
  }, []);
  const close = () => { if (!busy) onClose(); };
  async function save() {
    if (blocked) return;
    setProblem('');
    try {
      await dispatch(editing ? { kind: 'edit', id: card.id, title: title.trim() } : { kind: 'delete', id: card.id });
    } catch (reason) {
      setProblem(reason instanceof Error ? reason.message : 'Could not save your changes.');
      return;
    }
    onClose();
    if (!editing) onDeleted();
  }
  return <dialog ref={dialog} className="kanban-dialog" aria-labelledby={heading}
    onCancel={event => { event.preventDefault(); close(); }}
    onClose={event => { if (!event.currentTarget.open) onClose(); }}>
    <header>
      <h2 id={heading}>{editing ? 'Edit task' : 'Delete task?'}</h2>
      <button type="button" className="kanban-icon-button" aria-label="Close" aria-disabled={busy} onClick={close}>{closeIcon}</button>
    </header>
    <form onSubmit={event => event.preventDefault()}>
      {problem && <p role="alert" className="kanban-problem">{problem}</p>}
      {editing ? <input ref={field} className="kanban-input" aria-label="Task title" value={title} readOnly={busy}
        maxLength={maxTitleLength} enterKeyHint="done" autoComplete="off"
        onChange={event => setTitle(event.target.value)} onKeyDown={onEnter(() => void save())} /> : <p>{card.title}</p>}
      <div className="kanban-actions">
        <button ref={cancel} type="button" className="kanban-button" data-tone="plain" disabled={busy} onClick={close}>Cancel</button>
        <button type="button" className="kanban-button" data-tone={editing ? undefined : 'danger'} disabled={blocked}
          onClick={() => void save()}>{editing ? 'Save' : 'Delete'}</button>
      </div>
    </form>
  </dialog>;
}

export default function Kanban({ state: board, dispatch, busy }: KanbanViewProps) {
  const [draft, setDraft] = useState('');
  const [drag, setDrag] = useState<KanbanCard>();
  const [over, setOver] = useState<KanbanColumn>();
  const [menu, setMenu] = useState<{ id: string; anchor: HTMLElement }>();
  const [dialog, setDialog] = useState<{ id: string; kind: DialogKind }>();
  const root = useRef<HTMLElement>(null);
  const composer = useRef<HTMLInputElement>(null);
  const moved = useRef<{ id: string; column: KanbanColumn }>(undefined);
  const full = board.cards.length >= maxCards;
  // Another device can remove the card while its menu or dialog is open.
  const menuCard = board.cards.find(card => card.id === menu?.id);
  const dialogCard = board.cards.find(card => card.id === dialog?.id);

  // A moved card renders in a new lane. Return the lost keyboard focus to its menu button.
  useEffect(() => {
    const target = moved.current;
    if (!target || !board.cards.some(card => card.id === target.id && card.column === target.column)) return;
    moved.current = undefined;
    if (document.activeElement !== document.body) return;
    root.current?.querySelector<HTMLButtonElement>(`button[data-card="${target.id}"]`)?.focus();
  }, [board]);

  function reset() { setDrag(undefined); setOver(undefined); }
  function closeMenu() {
    menu?.anchor.focus({ preventScroll: true });
    setMenu(undefined);
  }
  function choose(card: KanbanCard, command: Command) {
    closeMenu();
    if (busy) return;
    if (command === 'edit' || command === 'delete') {
      setDialog({ id: card.id, kind: command });
      return;
    }
    moved.current = { id: card.id, column: command };
    void dispatch({ kind: 'move', id: card.id, column: command }).catch(() => { moved.current = undefined; });
  }
  async function add() {
    const title = draft.trim();
    if (busy || full || !title) return;
    await dispatch({ kind: 'add', title }).then(() => {
      setDraft('');
      composer.current?.focus();
    }, showBoardError);
  }

  return <section ref={root} tabIndex={-1} aria-label="Kanban board" className="kanban">
    <style>{css}</style>
    <form className="kanban-composer" onSubmit={event => event.preventDefault()}>
      <input ref={composer} className="kanban-input" aria-label="New task" placeholder={full ? 'Board is full' : 'New task'}
        disabled={full} readOnly={busy} maxLength={maxTitleLength} enterKeyHint="done" autoComplete="off" value={draft}
        onChange={event => setDraft(event.target.value)} onKeyDown={onEnter(() => void add())} />
      <button type="button" className="kanban-button" disabled={busy || full || !draft.trim()} onClick={() => void add()}>Add</button>
      <span className="kanban-hint">
        {board.cards.filter(card => card.column === 'done').length}/{board.cards.length} done
      </span>
    </form>
    <div className="kanban-scroll">
      <div className="kanban-lanes">
        {columns.map(column => {
          const { title, icon } = lanes[column];
          const cards = board.cards.filter(card => card.column === column);
          const accepts = drag && drag.column !== column && !busy;
          return <section key={column} aria-label={title} data-target={over === column} className="kanban-lane"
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
            <h3 className="kanban-lane-title" data-column={column}>
              {icon}{title}<span className="kanban-hint">{cards.length}</span>
            </h3>
            {!cards.length && <p className="kanban-empty kanban-hint">{accepts ? 'Drop here' : 'No tasks'}</p>}
            {cards.map(card => <article key={card.id} draggable={!busy} className="kanban-card"
              onDragStart={event => {
                event.dataTransfer.effectAllowed = 'move';
                event.dataTransfer.setData('text/plain', card.id);
                setDrag(card);
              }} onDragEnd={reset}>
              <span className="kanban-title">{card.title}</span>
              <button type="button" className="kanban-icon-button" data-card={card.id} aria-label={'Actions for ' + card.title}
                aria-haspopup="menu" aria-expanded={menu?.id === card.id} aria-disabled={busy}
                onClick={event => { if (!busy) setMenu({ id: card.id, anchor: event.currentTarget }); }}
                onKeyDown={event => {
                  if (event.key !== 'ArrowDown' || busy) return;
                  event.preventDefault();
                  setMenu({ id: card.id, anchor: event.currentTarget });
                }}>{moreIcon}</button>
            </article>)}
          </section>;
        })}
      </div>
    </div>
    {menu && menuCard && <TaskMenu key={menu.id} card={menuCard} anchor={menu.anchor} onClose={closeMenu}
      onChoose={command => choose(menuCard, command)} />}
    {dialog && dialogCard && <TaskDialog key={dialog.kind + dialog.id} card={dialogCard} kind={dialog.kind} dispatch={dispatch}
      busy={busy} onClose={() => setDialog(undefined)} onDeleted={() => root.current?.focus()} />}
  </section>;
}
