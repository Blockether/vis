// @vitest-environment jsdom
import { describe, expect, it, vi } from 'vitest';
import { act, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';

import { GatewayClient } from '../lib/gateway';
import { renderSessionScreen, sessionFixture } from './session-screen-harness';

// Regression, iOS keyboard on slash-command tap: completing a command set the
// prompt but left the native selection and the caret state where the original
// "/" was — inside the freshly written word. The iOS virtual keyboard then sat
// mid-word, fired autocorrect, and inserted at the wrong spot.
describe('slash-command completion caret', () => {
  it('parks the caret without refocusing the completed composer', async () => {
    const user = userEvent.setup();
    renderSessionScreen();

    const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
    await user.type(composer, '/relo');
    const refocus = vi.spyOn(composer, 'focus');
    await user.click(await screen.findByText('/reload'));

    // The caret is parked inside a frame the completion asks for.
    await act(async () => {
      await new Promise((resolve) => requestAnimationFrame(() => resolve(null)));
    });

    // Refocusing an already-visible composer makes WKWebView move the transcript.
    expect(refocus).not.toHaveBeenCalled();
    expect(document.activeElement).toBe(composer);
    expect(composer.value).toBe('/reload ');
    expect(composer.querySelector('[data-command]')?.textContent).toBe('RELOAD');
    expect(composer.selectionStart).toBe(composer.value.length);
    expect(composer.selectionEnd).toBe(composer.value.length);
  });
});

// Skills keep their canonical namespace while remaining discoverable both by
// unprefixed search and in the complete slash palette.
describe('skill slash search', () => {
  it('shows a prefixed skill by name and in the complete palette', async () => {
    const user = userEvent.setup();
    renderSessionScreen({
      session: sessionFixture({ id: 'skill-search' }),
      client: {
        slashes: () =>
          Promise.resolve([{ name: '/skill:create-extension', doc: 'Create an extension' }]),
      },
    });

    const composer = screen.getByLabelText('Message Vis');
    await user.type(composer, '/create-ext');

    expect(await screen.findByText('/skill:create-extension')).toBeVisible();

    await user.clear(composer);
    await user.type(composer, '/');
    expect(await screen.findByText('/skill:create-extension')).toBeVisible();
  });
});

it('shows /rename as a chip and omits help even from an older gateway', async () => {
  const user = userEvent.setup();
  renderSessionScreen({ session: sessionFixture({ id: 'rename-menu' }), client: { slashes: async () => [
    { name: '/help', doc: 'Legacy help' }, { name: '/rename', doc: 'Rename title' },
  ] } });
  const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
  await user.type(composer, '/');
  await screen.findByText('Rename title');
  expect(screen.queryByText('Legacy help')).toBeNull();
  const list = screen.getByRole('listbox', { name: 'Slash commands' });
  expect(list).not.toHaveTextContent('Slash commands');
  const chip = list.querySelector('[data-command="/rename"]');
  expect(chip).toHaveTextContent('/rename');
  await user.click(screen.getByText('/rename'));
  expect(composer.value).toBe('/rename ');
  expect(composer.querySelector('[data-command]')?.textContent).toBe('RENAME');
});

it('reads commands on slash intent, not on session open', async () => {
  const slashes = vi.fn(async () => [{ name: '/from-gateway', doc: 'Remote command' }]);
  renderSessionScreen({ session: sessionFixture({ id: 'slash-intent' }), client: { slashes } });
  const composer = screen.getByLabelText('Message Vis');
  expect(slashes).not.toHaveBeenCalled();
  await userEvent.type(composer, '/');
  expect(await screen.findByText('/from-gateway')).toBeVisible();
  expect(slashes).toHaveBeenCalledOnce();
});

it('refreshes commands on an extension reload without waiting for slash intent', async () => {
  const base = 'http://slash-reload.example.com';
  const client = new GatewayClient({ url: base });
  const router = vi.spyOn(client, 'router').mockResolvedValue([]);
  const slashes = vi.fn(async () => [{ name: '/from-reload', doc: 'Remote command' }]);
  renderSessionScreen({ session: sessionFixture({ id: 'slash-reload' }), client: { base, slashes } });
  expect(slashes).not.toHaveBeenCalled();
  await act(async () => {
    client.extensionsReloaded('slash-reload');
    client.extensionsReloaded('slash-reload');
  });
  expect(slashes).toHaveBeenCalledOnce();
  router.mockRestore();
});
