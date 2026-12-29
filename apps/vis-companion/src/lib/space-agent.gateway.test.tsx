// @vitest-environment jsdom
import { act, render, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { expect, it, vi } from 'vitest';
import { SpaceAgentPanel } from '../components/SpaceAgentPanel';
import { spaceAgentTransport } from './space-agent-transport';
import { spaceAgentWire, type SpaceAgentSnapshot } from './space-agent';

import { binary, gateway } from './space-agent-fixture';

// The two actors are authenticated by the Rust fixture. No identity or
// role is accepted from a UI action. Only the expected turn can write.
function panel(io: ReturnType<typeof gateway>, login: unknown, initial: SpaceAgentSnapshot, message?: number) {
  let current = initial;
  let connected = true;
  const listeners = new Set<() => void>();
  if (typeof login !== 'string') throw new Error('Missing fixture login');
  const channel = spaceAgentTransport({
    login: () => connected ? login : null,
    current: () => connected ? current : null,
    subscribe(listener) { listeners.add(listener); return () => { listeners.delete(listener); }; },
    async exchange(action, init) {
      const response = await io.post(action, init);
      expect(response.status).toBe(200);
      if (action === 'ask') {
        // A deliberate replay by the test, not a transport retry.
        expect((await io.post(action, init)).status).toBe(403);
      } else {
        const bytes = new Uint8Array(await response.clone().arrayBuffer());
        const { index } = JSON.parse(String(init.body)) as { index: number };
        if (index === 0) {
          expect(new TextDecoder().decode(bytes)).toMatch(/^%PDF-1\.7[\s\S]+%%EOF\n$/);
        } else {
          expect(Array.from(bytes)).toEqual(Array.from(atob('iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAIAAACQd1PeAAAADElEQVR4nGNgDT0BAAGFASOgl7CaAAAAAElFTkSuQmCC'), char => char.charCodeAt(0)));
        }
      }
      return response;
    },
  });
  const { space, scope } = initial.binding;
  const file = message === undefined ? undefined : { space, scope, message, label: 'notes.txt' };
  const view = render(<SpaceAgentPanel channel={channel} labels={new Map()} file={file} />);
  const ui = within(view.container);
  return { ui, close: view.unmount, retire() {
    act(() => {
      connected = false;
      for (const listener of listeners) listener();
    });
    expect(view.container).toBeEmptyDOMElement();
  }, async history(published: boolean) {
    const entries = await io.view(`${initial.role}-history`, login);
    if (!Array.isArray(entries) || !entries.every(spaceAgentWire.entry)) throw new Error('Invalid history');
    expect(entries).toHaveLength(published ? 1 : 0);
    act(() => {
      current = { ...current, entries };
      for (const listener of listeners) listener();
    });
    const list = ui.queryByRole('list', { name: 'Published agent history' });
    if (published) {
      expect(list).toBeVisible();
      expect(list).toHaveTextContent('answer');
      const files = within(ui.getByRole('list', { name: 'Reply attachments' }));
      const rows = files.getAllByRole('listitem');
      expect(rows).toHaveLength(2);
      expect(rows[0]).toHaveTextContent('document-1.pdf');
      expect(rows[1]).toHaveTextContent('image-1.png');
      expect(ui.queryByText('audio-2.bin')).toBeNull();
      const user = userEvent.setup();
      const downloads: string[] = [];
      const click = vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(function (this: HTMLAnchorElement) {
        downloads.push(this.download);
      });
      vi.stubGlobal('URL', class extends URL { static createObjectURL = () => 'blob:result'; static revokeObjectURL = vi.fn(); });
      try {
        await user.click(files.getByRole('button', { name: 'Preview image-1.png' }));
        expect(await ui.findByRole('img', { name: 'image-1.png' })).toBeVisible();
        await user.click(files.getByRole('button', { name: 'Hide preview of image-1.png' }));
        await user.click(files.getByRole('button', { name: 'Download document-1.pdf' }));
        await vi.waitFor(() => expect(downloads).toEqual(['document-1.pdf']));
        await vi.waitFor(() => expect(URL.revokeObjectURL).toHaveBeenCalledTimes(2), { timeout: 2000 });
      } finally {
        click.mockRestore();
        vi.unstubAllGlobals();
      }
    } else expect(list).toBeNull();
    return entries;
  } };
}

it.skipIf(!binary)('exchanges agent-published Space replies over isolated loopback HTTP with two logins', async () => {
  if (!binary) throw new Error('Missing test binary');
  const io = gateway(binary, 'http');
  const user = userEvent.setup();
  try {
    await io.connect();
    // EOF must come last. The read side remains available for the test assertions.
    for (const question of ['chat file', 'withhold reply', 'withdraw send', 'restart', 'logout', 'disconnect'] as const) {
      const selected = await io.next('selected');
      if (typeof selected !== 'number' || !Number.isSafeInteger(selected) || selected < 1) throw new Error('Invalid selection');
      const login = await io.next('login');
      const frame = await io.view('offer', login);
      if (!spaceAgentWire.offer(frame) || !frame.message) throw new Error('Expected file offer');
      const { message, ...binding } = frame;
      expect(message).toBe(selected);
      const member = panel(io, login, { role: 'member', binding, frame }, selected);
      expect(member.ui.queryByRole('textbox')).toBeNull();
      await user.click(member.ui.getByRole('button', { name: 'Address agent' }));
      await user.type(member.ui.getByRole('textbox'), question);
      const send = member.ui.getByRole('button', { name: 'Send question' });
      expect(send).toBeDisabled();
      await user.click(member.ui.getByRole('checkbox', { name: 'Include reviewed file: notes.txt' }));
      await user.click(send);
      await member.ui.findByText('Question accepted.');
      if (question !== 'chat file' && question !== 'withhold reply') {
        expect(await io.next('streaming')).toBe(question);
        member.retire();
        if (question === 'disconnect') io.disconnect();
        const reader = await (question === 'disconnect' ? io.next('member-history') : io.send(question, 'member-history'));
        expect(await io.view('member-history', reader)).toEqual([]);
        expect(await io.view('owner-history', await io.next('owner-history'))).toEqual([]);
        member.close();
        continue;
      }
      const ownerLogin = await io.next('owner-login');
      if (typeof login !== 'string') throw new Error('Missing member login');
      const denied = await io.post('owner-view', { method: 'POST', body: '{}',
        headers: { Authorization: login, 'Content-Type': 'application/json' } });
      expect(denied.status).toBe(403);
      expect(await denied.text()).toBe('');
      const ownerView = await io.view('owner-view', ownerLogin);
      if (!spaceAgentWire.ownerView(ownerView)) throw new Error('Expected owner history view');
      expect(ownerView.scope).not.toBe(frame.scope);
      expect(ownerView).toEqual({ ...binding, scope: ownerView.scope });
      const owner = panel(io, ownerLogin, { role: 'owner', binding: ownerView, frame: ownerView });
      expect(owner.ui.queryByRole('button')).toBeNull();
      const shouldPublish = question === 'chat file';
      const published = await member.history(shouldPublish);
      expect(await owner.history(shouldPublish)).toEqual(published);
      expect(owner.ui.queryByRole('button', { name: 'Address agent' })).toBeNull();
      owner.close();
      member.close();
    }
    await io.finish();
  } finally {
    await io.stop();
  }
});
