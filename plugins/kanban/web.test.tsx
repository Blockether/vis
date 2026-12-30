// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { useState } from 'react';
import { afterEach, beforeAll, expect, it, vi } from 'vitest';
import type { KanbanAction } from './contract';
import { initial, reduce } from './server';
import Kanban from './web';

// jsdom has no modal dialogs.
beforeAll(() => {
  HTMLDialogElement.prototype.showModal = function () { this.open = true; };
  HTMLDialogElement.prototype.close = function () { this.open = false; };
});
afterEach(cleanup);

function Board() {
  const [board, setBoard] = useState(initial);
  return <Kanban state={board} busy={false} dispatch={async action => {
    setBoard(previous => reduce(previous, action));
  }} />;
}

function add(title: string) {
  fireEvent.change(screen.getByRole('textbox', { name: 'New task' }), { target: { value: title } });
  fireEvent.click(screen.getByRole('button', { name: 'Add' }));
}

function choose(task: string, command: string) {
  fireEvent.click(screen.getByRole('button', { name: 'Actions for ' + task }));
  fireEvent.click(screen.getByRole('menuitem', { name: command }));
}

it('can create, move, edit and delete cards without dragging', async () => {
  render(<Board />);
  add('  Test phone  ');
  const card = await screen.findByText('Test phone');
  expect(screen.getByRole('region', { name: 'To do' }).contains(card)).toBe(true);
  choose('Test phone', 'Start task');
  expect(within(screen.getByRole('region', { name: 'In progress' })).getByText('Test phone')).toBeTruthy();
  choose('Test phone', 'Edit task');
  fireEvent.change(screen.getByRole('textbox', { name: 'Task title' }), { target: { value: 'Test tablet' } });
  fireEvent.click(screen.getByRole('button', { name: 'Save' }));
  await waitFor(() => expect(screen.queryByRole('dialog')).toBeNull());
  choose('Test tablet', 'Mark done');
  expect(within(screen.getByRole('region', { name: 'Done' })).getByText('Test tablet')).toBeTruthy();
  choose('Test tablet', 'Delete task');
  fireEvent.click(screen.getByRole('button', { name: 'Cancel' }));
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(screen.getByText('Test tablet')).toBeTruthy();
  choose('Test tablet', 'Delete task');
  fireEvent.click(within(screen.getByRole('dialog', { name: 'Delete task?' })).getByRole('button', { name: 'Delete' }));
  await waitFor(() => expect(screen.queryByText('Test tablet')).toBeNull());
});

it('moves a dragged card between columns', async () => {
  render(<Board />);
  add('Test desktop');
  const source = (await screen.findByText('Test desktop')).closest('article')!;
  const target = screen.getByRole('region', { name: 'Done' });
  const dataTransfer = { setData() {} };
  fireEvent.dragStart(source, { dataTransfer });
  fireEvent.dragOver(target, { dataTransfer });
  fireEvent.drop(target, { dataTransfer });
  expect(within(target).getByText('Test desktop')).toBeTruthy();
});

it('preserves the draft when the server rejects an add', async () => {
  const dispatch = vi.fn((_action: KanbanAction) => Promise.reject<void>(new Error('Board changed')));
  render(<Kanban state={initial()} busy={false} dispatch={dispatch} />);
  add('Do not lose this');
  await waitFor(() => expect(dispatch).toHaveBeenCalledOnce());
  expect(screen.getByRole<HTMLInputElement>('textbox').value).toBe('Do not lose this');
});

it('adds and edits with Enter, without a form submission', async () => {
  render(<Board />);
  const field = screen.getByRole('textbox', { name: 'New task' });
  fireEvent.change(field, { target: { value: 'Typed' } });
  fireEvent.keyDown(field, { key: 'Enter' });
  await screen.findByText('Typed');
  choose('Typed', 'Edit task');
  const title = screen.getByRole('textbox', { name: 'Task title' });
  expect(document.activeElement).toBe(title);
  fireEvent.change(title, { target: { value: 'Retyped' } });
  fireEvent.keyDown(title, { key: 'Enter' });
  await screen.findByText('Retyped');
  await waitFor(() => expect(screen.queryByRole('dialog')).toBeNull());
});

it('operates the card menu from the keyboard and keeps focus on the moved card', async () => {
  render(<Board />);
  const trigger = screen.getByRole('button', { name: 'Actions for Plan the launch' });
  trigger.focus();
  fireEvent.keyDown(trigger, { key: 'ArrowDown' });
  const start = screen.getByRole('menuitem', { name: 'Start task' });
  expect(document.activeElement).toBe(start);
  fireEvent.keyDown(start, { key: 'ArrowUp' });
  expect(document.activeElement).toBe(screen.getByRole('menuitem', { name: 'Delete task' }));
  fireEvent.keyDown(document.activeElement!, { key: 'ArrowDown' });
  expect(document.activeElement).toBe(start);
  fireEvent.keyDown(start, { key: 'Escape' });
  expect(screen.queryByRole('menu')).toBeNull();
  expect(document.activeElement).toBe(trigger);
  choose('Plan the launch', 'Start task');
  await waitFor(() => expect(document.activeElement).toBe(
    within(screen.getByRole('region', { name: 'In progress' })).getByRole('button', { name: 'Actions for Plan the launch' }),
  ));
});

it('keeps a rejected edit open with its text and the reason', async () => {
  render(<Kanban state={initial()} busy={false} dispatch={() => Promise.reject(new Error('Board changed'))} />);
  choose('Plan the launch', 'Edit task');
  fireEvent.change(screen.getByRole('textbox', { name: 'Task title' }), { target: { value: 'Plan again' } });
  fireEvent.click(screen.getByRole('button', { name: 'Save' }));
  expect((await screen.findByRole('alert')).textContent).toBe('Board changed');
  expect(screen.getByRole<HTMLInputElement>('textbox', { name: 'Task title' }).value).toBe('Plan again');
});

it('does not open a menu or drag a card while busy', () => {
  render(<Kanban state={initial()} busy dispatch={() => Promise.resolve()} />);
  const trigger = screen.getByRole('button', { name: 'Actions for Plan the launch' });
  fireEvent.click(trigger);
  expect(screen.queryByRole('menu')).toBeNull();
  expect(trigger.closest('article')!.getAttribute('draggable')).toBe('false');
});

it('keeps task actions anchored when the panel changes width', () => {
  render(<Board />);
  const button = screen.getByRole('button', { name: 'Actions for Plan the launch' });
  const position = vi.spyOn(button, 'getBoundingClientRect').mockReturnValue(new DOMRect(100, 40, 20, 20));
  fireEvent.click(button);
  const menu = screen.getByRole('menu');
  expect(menu.style.left).toBe('120px');
  position.mockReturnValue(new DOMRect(200, 80, 20, 20));
  fireEvent(window, new Event('resize'));
  expect(screen.getByRole('menu')).toBe(menu);
  expect(menu.style.left).toBe('220px');
  expect(menu.style.top).toBe('104px');
  fireEvent.keyDown(menu, { key: 'Escape' });
  expect(screen.queryByRole('menu')).toBeNull();
});
