// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '../lib/gateway';
import { mockGateway } from '../test-gateway';
import { SessionSidebar } from './SessionSidebar';

afterEach(cleanup);

it('paints the docked sidebar in place while the file tree loads', async () => {
  const original = HTMLElement.prototype.animate;
  const animate = vi.fn(() => ({ cancel: vi.fn() } as unknown as Animation));
  HTMLElement.prototype.animate = animate;
  try {
    const client = { suggestFiles: async () => [{ name: 'ready.ts', size: '', status: 'clean' as const, age: '' }] };
    render(<SessionSidebar client={client} sid="cold" selected="files" onSelect={vi.fn()}
      onOpen={vi.fn()} onClose={vi.fn()} files={null} review={null} processes={null} live={null} />);
    const pane = screen.getByRole('complementary', { name: 'Session sidebar' });
    expect(animate.mock.contexts).not.toContain(pane);
    expect(pane.querySelector('[data-slot="skeleton"]')).toBeVisible();
    expect(await screen.findByText('ready.ts')).toBeVisible();
    expect(pane.querySelector('[data-slot="skeleton"]')).toBeNull();
  } finally {
    HTMLElement.prototype.animate = original;
  }
});

it('keeps the dock position of a temporarily unavailable Live tab', () => {
  const sidebar = (live: boolean) => <SessionSidebar client={{ suggestFiles: async () => [] }}
    sid="conditional" selected="files" onSelect={vi.fn()} onOpen={vi.fn()} onClose={vi.fn()}
    files={null} review={null} processes={null} live={live && <div>Session view</div>} />;
  const view = render(sidebar(true));
  // User request: no split button in the bar. A tab splits by a drag or from the menu.
  expect(screen.queryByRole('button', { name: 'Split right' })).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Group actions' }));
  fireEvent.click(screen.getByRole('menuitem', { name: 'Split right' }));
  fireEvent.click(screen.getAllByRole('button', { name: 'Group actions' })[1]);
  fireEvent.click(screen.getByRole('menuitem', { name: 'Live' }));
  view.rerender(sidebar(false));
  expect(screen.queryByRole('tab', { name: 'Live' })).toBeNull();
  view.rerender(sidebar(true));
  expect(screen.getAllByRole('tablist')[1]).toHaveTextContent('Live');
});

it('starts without a browser, adds browsers from the menu and closes any tab independently', () => {
  const close = vi.fn();
  const select = vi.fn();
  const sidebar = <SessionSidebar client={{ suggestFiles: async () => [] }}
    sid="optional-browser" selected="files" onSelect={select} onOpen={vi.fn()} onClose={close}
    files={null} review={<div>Changes</div>} processes={null} live={null} />;
  const view = render(sidebar);
  const click = (name: string) => fireEvent.click(screen.getByRole('button', { name }));
  expect(screen.queryByRole('tab', { name: 'Browser' })).toBeNull();
  click('Close Review tab');
  expect(screen.getByRole('tab', { name: 'Files' })).toHaveAttribute('aria-selected', 'true');
  // User request: one menu instead of a plus. Panels come first, then the actions with icons.
  expect(screen.queryByRole('button', { name: 'New browser' })).toBeNull();
  click('Group actions');
  const items = screen.getAllByRole('menuitem');
  for (const item of items) expect(item.querySelector('svg'), item.textContent!).not.toBeNull();
  // User request: Close tab stands alone behind its own divider, and no Maximize group.
  const rows = screen.getByRole('menu').querySelectorAll('[role=menuitem], [data-slot=dropdown-menu-separator]');
  expect([...rows].map((row) => row.textContent || '---')).toEqual([
    'Files', 'Review', 'Browser', '---', 'Split right', 'Split down', '---', 'Close tab',
  ]);
  fireEvent.click(items[2]);
  expect(screen.getAllByRole('tab', { name: 'Browser' })).toHaveLength(1);
  click('Group actions');
  fireEvent.click(screen.getByRole('menuitem', { name: 'Browser' }));
  expect(screen.getAllByRole('button', { name: 'Close Browser tab' })).toHaveLength(2);
  fireEvent.click(screen.getAllByRole('button', { name: 'Close Browser tab' })[0]);
  expect(screen.getByRole('tab', { name: 'Browser' })).toHaveAttribute('aria-selected', 'true');
  click('Close Files tab');
  click('Close Browser tab');
  expect(close).toHaveBeenCalledOnce();
  expect(select).toHaveBeenLastCalledWith('files');
  view.unmount();
  render(sidebar);
  expect(screen.queryByRole('tab', { name: 'Browser' })).toBeNull();
});

it('opens a named plugin tab from the group menu and persists it per session', async () => {
  const manifest = { id: 'notes', title: 'Notes', description: 'Take notes', version: '1', icon: 'notes',
    digest: 'abc', actions: [], surfaces: ['sidebar'] };
  const gateway = mockGateway({
    plugins: { plugins: [manifest] }, pluginPackage: { manifest, backend: '', web: 'init()' },
    runPlugin: { installed: true, state: { revision: 1 } },
  });
  const plugins = new GatewayClient({ url: 'https://gateway.test', token: 'test-token' });
  const sidebar = (sid: string) => <SessionSidebar client={{ suggestFiles: async () => [] }}
    sid={sid} selected="files" onSelect={vi.fn()} onOpen={vi.fn()} onClose={vi.fn()}
    files={null} review={null} processes={null} live={null} plugins={plugins} />;
  const view = render(sidebar('plugins-first'));
  const tab = () => screen.queryByRole('tab', { name: 'Notes' });
  const open = async () => {
    fireEvent.click(screen.getByRole('button', { name: 'Group actions' }));
    fireEvent.click(await screen.findByRole('menuitem', { name: 'Notes' }));
  };
  expect(tab()).toBeNull();
  await open();
  expect(screen.queryByRole('tab', { name: 'Apps' })).toBeNull();
  const frame = await screen.findByTitle('Notes');
  fireEvent.click(screen.getByRole('tab', { name: 'Files' }));
  expect(frame).not.toBeVisible();
  await open();
  expect(screen.getByTitle('Notes')).toBe(frame);
  expect(tab()).toHaveAttribute('aria-selected', 'true');
  view.rerender(sidebar('plugins-second'));
  expect(tab()).toBeNull();
  view.rerender(sidebar('plugins-first'));
  expect(await screen.findByRole('tab', { name: 'Notes' })).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Close Notes tab' }));
  expect(tab()).toBeNull();
  for (const request of gateway.to('runPlugin')) expect(request.body).toMatchObject({ operation: 'read' });
});
