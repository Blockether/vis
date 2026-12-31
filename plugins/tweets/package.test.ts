// @vitest-environment jsdom
import { fireEvent, screen, waitFor } from '@testing-library/dom';
import { readFileSync } from 'node:fs';
import { runInNewContext } from 'node:vm';
import { expect, it, vi } from 'vitest';
import { manifest, type TweetsInvocation, type TweetsState } from './contract';

const pkg = JSON.parse(readFileSync('tweets/tweets.visplugin', 'utf8'));

it('ships the same manifest, working backend, shared CSS and inline fonts', () => {
  expect(pkg.manifest).toEqual(manifest);
  const input: TweetsInvocation = { id: 'tweets', state: null, request: { kind: 'add', text: 'First' } };
  const state = runInNewContext(pkg.backend + '\ninvoke(input)', { input });
  expect(state).toEqual({ revision: 1, drafts: [{ id: '1', version: '1', text: 'First' }] });
  expect(pkg.web).toContain('data:font/woff2');
  expect(pkg.web).toContain('JetBrains Mono Variable');
  expect(pkg.web).toContain('--layout-control-height');
  expect(Buffer.byteLength(pkg.web)).toBeLessThanOrEqual(2 * 1024 * 1024);
});

it('keeps unsaved text during remote edits, reviews it locally and saves a separate copy', async () => {
  const ready = vi.spyOn(window, 'postMessage').mockImplementation(() => {});
  document.body.innerHTML = '<div id="root"></div>';
  window.eval(pkg.web);
  const [, , ports]: readonly unknown[] = ready.mock.calls.at(-1)!;
  if (!Array.isArray(ports) || !(ports[0] instanceof MessagePort)) throw Error('Missing private port');
  const port = ports[0];
  const send = vi.fn();
  port.onmessage = event => send(event.data);
  const render = (state: TweetsState, style = 'classic') => port.postMessage({
    kind: 'render', state, busy: false, theme: {}, palette: 'blockether-dark', style,
  });
  const button = (name: string) => screen.getByRole('button', { name });
  try {
    render({ revision: 1, drafts: [{ id: '1', version: '1', text: 'First' }] });
    fireEvent.click(await screen.findByText('First'));
    const field = screen.getByRole('textbox', { name: 'Tweet text' });
    const text = '👨‍👩‍👧‍👦 https://example.com/long/path';
    fireEvent.input(field, { target: { value: text } });
    await screen.findByText('26 / 280');
    render({ revision: 2, drafts: [{ id: '1', version: '2', text: 'Changed' }] }, 'modern');
    await screen.findByText('Save a copy');
    expect(document.documentElement.dataset.style).toBe('modern');
    expect(screen.getByDisplayValue(text)).toBe(field);
    fireEvent.click(button('Preview'));
    await waitFor(() => expect(send).toHaveBeenCalledWith({ kind: 'review', text, destination: 'x' }));
    render({ revision: 3, drafts: [] });
    await screen.findByText(/This draft was removed/);
    fireEvent.click(button('Save a copy'));
    await waitFor(() => expect(send).toHaveBeenCalledWith({ kind: 'dispatch', id: 1, action: { kind: 'add', text } }));
    port.postMessage({ kind: 'result', id: 1, error: 'Try again' });
    await screen.findByText('Try again');
    expect(screen.getByDisplayValue(text)).toBe(field);
    fireEvent.input(field, { target: { value: 'a'.repeat(281) } });
    fireEvent.click(button('Preview'));
    await waitFor(() => expect(send).toHaveBeenLastCalledWith({ kind: 'review', text: 'a'.repeat(281), destination: 'copy' }));
  } finally {
    port.close();
    ready.mockRestore();
  }
});
