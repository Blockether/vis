// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { getExistingWebPushSubscription } from './web-push';

afterEach(() => vi.unstubAllGlobals());

function browser(permission: NotificationPermission) {
  const subscription = { endpoint: 'https://push.example.com/1' };
  const getSubscription = vi.fn(async () => subscription);
  const register = vi.fn(async () => ({ pushManager: { getSubscription } }));
  vi.stubGlobal('Notification', { permission });
  vi.stubGlobal('PushManager', class {});
  vi.stubGlobal('navigator', { serviceWorker: { register } });
  return { subscription, getSubscription, register };
}

// Report: in the WebKit of Playwright the page stopped at `getSubscription()`, on each start.
it.each(['default', 'denied'] as const)('asks no push service when the permission is %s', async (permission) => {
  const { getSubscription, register } = browser(permission);
  expect(await getExistingWebPushSubscription('https://machine.example.com')).toBeNull();
  expect(register).not.toHaveBeenCalled();
  expect(getSubscription).not.toHaveBeenCalled();
});

it('reads the subscription when notifications are allowed', async () => {
  const { subscription } = browser('granted');
  expect(await getExistingWebPushSubscription('https://machine.example.com')).toBe(subscription);
});
