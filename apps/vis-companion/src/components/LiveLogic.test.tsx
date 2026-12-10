// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import fixture from '../../../../contract/fixtures/live-logic.json';
import { LiveState, projectLiveNodes } from '../lib/live-logic';
import { liveViewFromWire, nestedLiveNodes, type LiveNode } from '../lib/live-view';
import { LiveViewPanel } from './LiveView';

const view = () => liveViewFromWire({ id: 'logic', ...fixture.view })!;
const ids = (nodes: readonly LiveNode[]): string[] => nodes.flatMap((node) => [node.id, ...ids(nestedLiveNodes(node))]);

afterEach(cleanup);

it('replays the shared live logic fixture', () => {
  const model = view();
  const store = new LiveState(model.state ?? {});
  const project = () => projectLiveNodes(model.nodes, store.get().state, store.get().tabs);
  let painted = project();
  for (const step of fixture.steps) {
    if (step.input?.press) store.press(painted.entries.get(step.input.press));
    if (step.input?.tab) {
      const [tabs, child] = step.input.tab;
      store.tab(painted.entries.get(tabs), child);
    }
    painted = project();
    expect(ids(painted.nodes), JSON.stringify(step.input)).toEqual(step.visible);
    if (step.state) expect(store.get().state).toMatchObject(step.state);
    for (const [id, fields] of Object.entries(step.fields)) {
      expect(painted.entries.get(id)?.node).toMatchObject(fields);
    }
  }
  expect(model.state).toEqual(fixture.view.state);
});

it('paints local changes and sends only the normal owner actions', () => {
  const onActivate = vi.fn();
  const onChange = vi.fn();
  render(<LiveViewPanel view={view()} onActivate={onActivate} onChange={onChange} />);
  const bob = screen.getByText('1. Bob');
  const toggle = screen.getByRole('button', { name: 'Show done' });
  expect(toggle).toHaveAttribute('title', 'Done rows');
  expect(screen.queryByText('0. Ada')).toBeNull();
  fireEvent.click(toggle);
  expect(screen.getByText('0. Ada')).toBeVisible();
  expect(screen.getByText('1. Bob')).toBe(bob);
  expect(onActivate).toHaveBeenLastCalledWith('toggle-done');

  fireEvent.click(screen.getByRole('button', { name: 'Details' }));
  const drawer = screen.getByRole('dialog', { name: 'Details' });
  expect(drawer.closest('[data-side]')).toHaveAttribute('data-side', 'right');
  fireEvent.click(within(drawer).getByRole('button', { name: /^Close$/ }));
  expect(screen.queryByRole('dialog')).toBeNull();

  const group = screen.getByRole('radiogroup', { name: 'Pick' });
  expect(within(group).getAllByRole('radio')).toHaveLength(2);
  fireEvent.click(screen.getByRole('tab', { name: 'People' }));
  expect(screen.queryByText('1. Bob')).toBeNull();
  expect(screen.getByRole('img', { name: 'Ada Lovelace' })).toHaveTextContent('AL');
  expect(document.querySelector('[data-slot="skeleton"]')?.childElementCount).toBe(2);
  expect(onActivate.mock.calls).toEqual([['toggle-done'], ['open-drawer'], ['close-drawer']]);
  expect(onChange).not.toHaveBeenCalled();
});

it('keeps state across equal definitions and resets it on a new initial state', () => {
  const model = view();
  const { rerender } = render(<LiveViewPanel view={model} />);
  fireEvent.click(screen.getByRole('button', { name: 'Show done' }));
  rerender(<LiveViewPanel view={{ ...view(), seq: 10 }} />);
  expect(screen.getByRole('button', { name: 'Hide done' })).toBeVisible();
  rerender(<LiveViewPanel view={{ ...model, state: { ...model.state, rows: [] } }} />);
  expect(screen.getByRole('button', { name: 'Show done' })).toBeVisible();
  expect(screen.getByText('No rows')).toBeVisible();
});

it('keeps the node value when a binding has the wrong type or enum member', () => {
  const model = liveViewFromWire({ id: 'fallback', title: 'Fallback', nodes: [{
    id: 'go', type: 'button', label: 'Go', variant: 'primary', is_disabled: true,
    bind: { label: 1, variant: 'missing', is_disabled: '', value: 1 },
  }] })!;
  const [node] = projectLiveNodes(model.nodes, {}, new Map()).nodes;
  expect(node).toMatchObject({ label: 'Go', variant: 'primary', is_disabled: true });
  expect(node).not.toHaveProperty('value');
});

it('activates a keyed copy with its item scope and keeps that copy on reorder', () => {
  const a = { id: 'a', name: 'Ada' };
  const b = { id: 'b', name: 'Bob' };
  const model = liveViewFromWire({ id: 'copies', title: 'Copies', state: { rows: [a, b], last: '' }, nodes: [
    { id: 'reverse', type: 'button', label: 'Reverse', on: [{ $set: ['/rows', { $lit: [b, a] }] }] },
    { id: 'rows', type: 'each', items: { $state: '/rows' }, key: '/id', children: [
      { id: 'pick', type: 'button', label: 'Pick', bind: { label: { $item: '/name' } }, on: [{ $set: ['/last', { $item: '/name' }] }] },
    ] },
    { id: 'last', type: 'paragraph', text: '-', bind: { text: { $text: ['Last: ', { $state: '/last' }] } } },
  ] })!;
  const onActivate = vi.fn();
  render(<LiveViewPanel view={model} onActivate={onActivate} />);
  const ada = screen.getByRole('button', { name: 'Ada' });
  fireEvent.click(screen.getByRole('button', { name: 'Reverse' }));
  expect(screen.getAllByRole('button').map((button) => button.textContent)).toEqual(['Reverse', 'Bob', 'Ada']);
  expect(screen.getByRole('button', { name: 'Ada' })).toBe(ada);
  fireEvent.click(ada);
  expect(screen.getByText('Last: Ada')).toBeVisible();
  expect(onActivate).toHaveBeenLastCalledWith('rows/a/pick');
});
