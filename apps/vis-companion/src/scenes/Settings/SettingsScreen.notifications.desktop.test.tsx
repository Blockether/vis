// @vitest-environment jsdom
// The desktop app is this bundle inside a Pake (Tauri) window, where Web Push does not exist:
// the browser panel could only tell the reader that this browser does not support it, which is
// a dead end on a machine that CAN alert. The desktop panel offers the local switch instead.
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { phone } from '@/test-phone';

vi.mock('@capacitor/preferences');

vi.mock('@capacitor/core');
vi.mock('@capacitor/push-notifications', () => ({ PushNotifications: {} }));

import { SettingsNested } from '@/components/SettingsLayout/settings-layout-context';
import { NotificationsPanel } from './NotificationSettings';
import { getGatewayNotify } from '@/lib/storage';
import type { GatewayClient } from '@/lib/gateway';

type DesktopWindow = Window & { __TAURI__?: { core: { invoke: ReturnType<typeof vi.fn> } } };

const MACHINE = 'http://10.0.0.5:7890';

/** The Pake desktop window, which answers every permission question with yes. */
function stubDesktopHost() {
  const invoke = vi.fn(async (command: string) =>
    command === 'plugin:notification|is_permission_granted' ? true : 'granted',
  );
  (window as DesktopWindow).__TAURI__ = { core: { invoke } };
  return invoke;
}

const panel = () => {
  stubDesktopHost();
  render(
    <SettingsNested.Provider value>
      <NotificationsPanel
        client={{} as GatewayClient}
        gateway={{ url: MACHINE, label: 'buildbox' }}
      />
    </SettingsNested.Provider>,
  );
};

beforeEach(() => {
  phone.store.clear();
  localStorage.clear();
});

afterEach(() => {
  delete (window as DesktopWindow).__TAURI__;
  document.body.innerHTML = '';
  vi.restoreAllMocks();
});

it('connects this machine from the desktop window', async () => {
  panel();
  const verb = await screen.findByRole('switch', { name: 'Notifications from buildbox: off' });

  expect(screen.getByText('Notifications')).toHaveClass('type-label', 'emphasis-label', 'casing-original');
  await waitFor(() => expect(verb).toBeEnabled());
  expect(screen.queryByRole('status', { name: /Notifications:/ })).toBeNull();
  fireEvent.click(verb);
  expect(screen.getByRole('status', { name: 'Notifications: Saving…' })).toBeVisible();
  expect(verb).toBeChecked();
  expect(verb).toBeDisabled();

  expect(await screen.findByRole('status', { name: 'Notifications: Saved' })).toBeVisible();
  expect(await getGatewayNotify(MACHINE)).toBe(true);
  fireEvent.click(verb);
  expect(verb).not.toBeChecked();
  expect(await screen.findByRole('status', { name: 'Notifications: Saved' })).toBeVisible();
  expect(await getGatewayNotify(MACHINE)).toBe(false);
});


it('rolls back the switch when desktop permission is refused', async () => {
  panel();
  const control = await screen.findByRole('switch', { name: 'Notifications from buildbox: off' });
  await waitFor(() => expect(control).toBeEnabled());
  (window as DesktopWindow).__TAURI__!.core.invoke.mockResolvedValueOnce('denied');
  fireEvent.click(control);
  expect(control).toBeChecked();
  expect(await screen.findByRole('status', { name: 'Notifications: Not saved' })).toBeVisible();
  expect(control).not.toBeChecked();
  expect(await getGatewayNotify(MACHINE)).toBe(false);
});
