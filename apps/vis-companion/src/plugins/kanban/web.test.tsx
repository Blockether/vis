// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { useState } from 'react';
import { afterEach, expect, it } from 'vitest';
import { initial, reduce } from './server';
import Kanban from './web';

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
  expect(screen.getByRole('region', { name: 'To do' })).toContainElement(card);
  choose('Test phone', 'Start task');
  expect(screen.getByRole('region', { name: 'In progress' })).toHaveTextContent('Test phone');
  choose('Test phone', 'Edit task');
  fireEvent.change(screen.getByRole('textbox', { name: 'Task title' }), { target: { value: 'Test tablet' } });
  fireEvent.click(screen.getByRole('button', { name: 'Save' }));
  await waitFor(() => expect(screen.queryByRole('dialog')).toBeNull());
  choose('Test tablet', 'Mark done');
  expect(screen.getByRole('region', { name: 'Done' })).toHaveTextContent('Test tablet');
  choose('Test tablet', 'Delete task');
  fireEvent.click(screen.getByRole('button', { name: 'Cancel' }));
  expect(screen.getByText('Test tablet')).toBeVisible();
  choose('Test tablet', 'Delete task');
  fireEvent.click(within(screen.getByRole('dialog')).getByRole('button', { name: 'Delete' }));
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
  expect(target).toHaveTextContent('Test desktop');
});

it('preserves the draft when the server rejects an add', async () => {
  render(<Kanban state={initial()} busy={false} dispatch={() => Promise.reject(new Error('Board changed'))} />);
  add('Do not lose this');
  await waitFor(() => expect(screen.getByRole('textbox')).toHaveValue('Do not lose this'));
});
