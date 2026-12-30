// @vitest-environment jsdom
import { themeProperties } from '../sdk/theme.generated';
import { fireEvent, screen, waitFor } from '@testing-library/dom';
import { readFileSync } from 'node:fs';
import { expect, it, vi } from 'vitest';
import { initial } from './server';

it('mounts the distributed view on a private port, sends actions and keeps drafts while the theme changes', async () => {
  const file = 'kanban/kanban.visplugin';
  const pkg = JSON.parse(readFileSync(file, 'utf8'));
  const ready = vi.spyOn(window, 'postMessage').mockImplementation(() => {});
  document.body.innerHTML = '<div id="root"></div>';
  // Use only the local test build. This test never loads a user-supplied package.
  window.eval(pkg.web);
  const [message, target, ports]: readonly unknown[] = ready.mock.calls.at(-1)!;
  expect(message).toEqual({ kind: 'ready' });
  expect(target).toBe('*');
  if (!Array.isArray(ports)) throw Error('Missing ports');
  const port = ports[0];
  if (!(port instanceof MessagePort)) throw Error('Missing port');
  try {
    const render = (color: string) => port.postMessage({
      kind: 'render', state: initial(), busy: false, theme: { '--vis-color-fg': color },
    });
    render('black');
    const input = await screen.findByRole('textbox', { name: 'New task' });
    fireEvent.change(input, { target: { value: 'Ship' } });
    render('white');
    await waitFor(() => expect(document.documentElement.style.getPropertyValue('--palette-fg')).toBe('white'));
    const changed = vi.fn();
    port.onmessage = event => changed(event.data);
    fireEvent.click(screen.getByRole('button', { name: 'Add' }));
    await waitFor(() => expect(changed).toHaveBeenCalledWith({ kind: 'dispatch', id: 1, action: { kind: 'add', title: 'Ship' } }));
    port.postMessage({ kind: 'result', id: 1 });
    await waitFor(() => expect(screen.queryByDisplayValue('Ship')).toBeNull());
  } finally {
    port.close();
    ready.mockRestore();
  }
});

it('only reads shared theme properties and local Kanban values', () => {
  const view = readFileSync('kanban/web.tsx', 'utf8');
  const references = Array.from(view.matchAll(/var\((--[\w-]+)/g), match => match[1]);
  expect(references.length).toBeGreaterThan(0);
  for (const name of references) {
    if (!name.startsWith('--kanban-')) expect(themeProperties).toContain(name);
  }
});
