// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import fixture from '../../../../../contract/fixtures/live-logic.json';
import { LiveState, projectLiveNodes } from '@/lib/live-logic';
import type { GatewayClient } from '@/lib/gateway';
import { applyLivePatch, liveViewFromWire, nestedLiveNodes, type LiveNode } from '@/lib/live-view';
import { LiveView as LiveViewList, LiveViewPanel } from './LiveView';

const view = () => liveViewFromWire({ id: 'logic', ...fixture.view })!;
const ids = (nodes: readonly LiveNode[]): string[] => nodes.flatMap((node) => [node.id, ...ids(nestedLiveNodes(node))]);

afterEach(cleanup);

it('replays the shared live logic fixture', () => {
  const model = view();
  const store = new LiveState(model.state ?? {});
  const project = () => store.project(model.nodes);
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

it('keeps projected nodes and entries for unread writes and reuses copies on sort', () => {
  const model = liveViewFromWire({ id: 'reuse', title: 'Reuse', state: { prefs: { label: 'old' } }, nodes: [
    { id: 'flip', type: 'button', label: 'Flip', on: [{ $toggle: '/prefs/flag' }] },
    { id: 'rename', type: 'button', label: 'Rename', on: [{ $set: ['/prefs', { $lit: { label: 'new' } }] }] },
    { id: 'sort', type: 'button', label: 'Sort', on: [{ $sort: ['/order', 'name'] }] },
    { id: 'label', type: 'paragraph', text: '-', bind: { text: { $state: '/prefs/label' } } },
    { id: 'group', type: 'flex', children: [
      { id: 'rows', type: 'each', items: { $lit: [{ id: 'b' }, { id: 'a' }] }, key: '/id',
        sort: { state: '/order', keys: { name: { path: '/id' } } }, children: [
          { id: 'name', type: 'paragraph', text: '-', bind: { text: { $item: '/id' } } },
        ] },
    ] },
  ] })!;
  const store = new LiveState(model.state ?? {});
  const project = () => store.project(model.nodes);
  const before = project();
  store.press(before.entries.get('flip'));
  expect(store.get().state).toEqual({ prefs: { label: 'old', flag: true } });
  expect(project()).toBe(before);

  store.press(before.entries.get('rename'));
  const renamed = project();
  expect(renamed.entries.get('label')?.node).toMatchObject({ text: 'new' });
  expect(renamed.entries.get('group')).toBe(before.entries.get('group'));

  store.press(renamed.entries.get('sort'));
  const sorted = project();
  expect(nestedLiveNodes(sorted.entries.get('rows')!.node).map((child) => child.id)).toEqual([
    'rows/a/name', 'rows/b/name',
  ]);
  expect(sorted.entries.get('rows/a/name')).toBe(before.entries.get('rows/a/name'));
  expect(sorted.entries.get('rows/b/name')).toBe(before.entries.get('rows/b/name'));
});

it('paints local changes and sends only the normal owner actions', async () => {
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

  const sort = screen.getByRole('button', { name: 'Sort by name' });
  await act(async () => { fireEvent.click(sort); });
  await act(async () => { fireEvent.click(sort); });
  expect(screen.getByText('1. Bob').compareDocumentPosition(screen.getByText('0. Ada')))
    .toBe(Node.DOCUMENT_POSITION_FOLLOWING);
  expect(onActivate).toHaveBeenCalledTimes(1);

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

it('shows a divider only while its condition holds, with its hint', () => {
  render(<LiveViewPanel view={liveViewFromWire({ id: 'rule', title: 'Rule', state: { is_split: false }, nodes: [
    { id: 'flip', type: 'button', label: 'Flip', on: [{ $toggle: '/is_split' }] },
    { id: 'rule', type: 'divider', when: { $state: '/is_split' }, hint: 'Next group' },
  ] })!} />);
  expect(screen.queryByRole('separator')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Flip' }));
  expect(screen.getByRole('separator').closest('[title="Next group"]')).not.toBeNull();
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
  expect(onActivate).toHaveBeenLastCalledWith('pick', { each_id: 'rows', key: 'a' });
});


it('sorts each numerically, keeping ties and owner indexes, and leaves wrong kinds last', () => {
  const model = liveViewFromWire({ id: 'ranked', title: 'Ranked', state: { sort: { by: 'rank', dir: 'desc' } }, nodes: [
    { id: 'people', type: 'each', items: { $lit: [
      { id: 'a', rank: 2 }, { id: 'b' }, { id: 'c', rank: 10 }, { id: 'd', rank: 2 }, { id: 'e', rank: '20' },
    ] }, key: '/id', sort: { state: '/sort', keys: { rank: { path: '/rank', kind: 'number' } } }, children: [
      { id: 'rank', type: 'paragraph', text: '-', bind: { text: { $text: [{ $item: '/id' }, ':', { $index: true }] } } },
    ] },
  ] })!;
  const [people] = projectLiveNodes(model.nodes, model.state ?? {}, new Map()).nodes;
  expect(nestedLiveNodes(people).map((child) => child.type === 'paragraph' && child.text)).toEqual([
    'c:2', 'a:0', 'd:3', 'b:1', 'e:4',
  ]);
});

it('sends a copied press and a keyboard reorder, then waits for the owner patch', async () => {
  const a = { id: 'a/one', name: 'Ada' };
  const b = { id: 'b', name: 'Bob' };
  const model = liveViewFromWire({ id: 'list', title: 'List', seq: 4, nodes: [
    { id: 'rows', type: 'each', is_reorderable: true, items: { $lit: [a, b] }, key: '/id', children: [
      { id: 'pick', type: 'button', label: 'Pick', bind: { label: { $item: '/name' } } },
    ] },
  ] })!;
  const viewAction = vi.fn(async () => ({ is_accepted: true }));
  const client = { viewAction } as unknown as GatewayClient;
  const { rerender } = render(<LiveViewList views={[model]} client={client} sid="s" inPanel />);
  const ada = screen.getByRole('button', { name: 'Ada' });
  await act(async () => { fireEvent.click(ada); });
  expect(viewAction).toHaveBeenLastCalledWith('s', 'list', {
    action: 'activate', node_id: 'pick', copy: { each_id: 'rows', key: 'a/one' },
  });
  fireEvent.keyDown(screen.getByRole('button', { name: 'Bob' }), { altKey: true, key: 'ArrowUp' });
  expect(viewAction).toHaveBeenLastCalledWith('s', 'list', {
    action: 'reorder', node_id: 'rows', item_id: 'b', before_id: 'a/one', base_seq: 4,
  });
  const order = () => screen.getAllByRole('button', { name: /^(Ada|Bob)$/ }).map((button) => button.textContent);
  expect(order()).toEqual(['Ada', 'Bob']);
  const next = applyLivePatch(model, { patch: { seq: 5, ops: [{ op: 'set', node_id: 'rows', items: { $lit: [b, a] } }] } });
  rerender(<LiveViewList views={[next]} client={client} sid="s" inPanel />);
  expect(order()).toEqual(['Bob', 'Ada']);
  expect(screen.getByRole('button', { name: 'Ada' })).toBe(ada);
});

it('sorts a header with the gateway numbers, overriding the declared order', () => {
  const model = liveViewFromWire({ id: 'ranked', title: 'Ranked', nodes: [{
    id: 'scores', type: 'table', is_sortable: true, order: 'insertion',
    columns: [{ id: 'score', label: 'Score', is_numeric: true }],
    rows: [{ id: 'ten', cells: ['10'], numbers: [10] }, { id: 'two', cells: ['0x2'], numbers: [2] },
      { id: 'missing', cells: ['1'], numbers: [null] }],
  }] })!;
  render(<LiveViewPanel view={model} />);
  const order = () => screen.getAllByRole('row').slice(1).map((row) => row.textContent);
  const heading = screen.getByRole('button', { name: 'Score' });
  expect(order()).toEqual(['10', '0x2', '1']);
  fireEvent.click(heading);
  expect(order()).toEqual(['0x2', '10', '1']);
  fireEvent.click(heading);
  expect(order()).toEqual(['10', '0x2', '1']);
});

it('sorts a table locally and uses the sequence at the start of a drag', () => {
  const model = liveViewFromWire({ id: 'rows', title: 'Rows', seq: 5, nodes: [{
    id: 'list', type: 'table', is_sortable: true, is_reorderable: true, order: 'newest-first',
    columns: [{ id: 'name', label: 'Name' }],
    rows: [{ id: 'a', cells: ['Ada'] }, { id: 'b', cells: ['Bob'] }, { id: 'c', cells: ['Cam'] }],
  }] })!;
  const onReorder = vi.fn();
  const { rerender } = render(<LiveViewPanel view={model} onReorder={onReorder} />);
  const order = () => screen.getAllByRole('row').slice(1).map((row) => row.textContent);
  const heading = screen.getByRole('button', { name: 'Name' });
  expect(order()).toEqual(['Cam', 'Bob', 'Ada']);
  fireEvent.click(heading);
  expect(order()).toEqual(['Ada', 'Bob', 'Cam']);
  expect(screen.getByRole('columnheader')).toHaveAttribute('aria-sort', 'ascending');
  fireEvent.click(heading);
  expect(order()).toEqual(['Cam', 'Bob', 'Ada']);
  expect(onReorder).not.toHaveBeenCalled();
  const dataTransfer = { setData: vi.fn() };
  fireEvent.dragStart(screen.getByRole('row', { name: 'Ada' }), { dataTransfer });
  rerender(<LiveViewPanel view={{ ...model, seq: 6 }} onReorder={onReorder} />);
  fireEvent.drop(screen.getByRole('row', { name: 'Cam' }), { dataTransfer });
  expect(onReorder).toHaveBeenLastCalledWith({
    action: 'reorder', node_id: 'list', item_id: 'a', before_id: 'c', base_seq: 5,
  });
  fireEvent.keyDown(screen.getByRole('row', { name: 'Bob' }), { altKey: true, key: 'ArrowDown' });
  expect(onReorder).toHaveBeenLastCalledWith({
    action: 'reorder', node_id: 'list', item_id: 'b', before_id: null, base_seq: 6,
  });
});
