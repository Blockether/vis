// The blocked state's verb, and the one platform with a door to open.
//
// A permission turned off in the OS is the only notifications state this app
// cannot change from inside itself, so the panel offers the way out — but only
// where one exists. On iOS, Capacitor's navigation delegate hands a top-level
// navigation it cannot serve to `UIApplication.shared.open` (`@capacitor/ios`
// `WebViewDelegationHandler`), which lands on this app's own page in Settings.
// Android needs an Intent and has no URL for it, so nothing is offered there
// rather than a button that would quietly do nothing.
import { beforeEach, describe, expect, it, vi } from 'vitest';
import { phone } from '../test-phone';

import { canOpenSystemNotificationSettings, openSystemNotificationSettings } from './push';

vi.mock('@capacitor/core');
vi.mock('@capacitor/push-notifications', () => ({ PushNotifications: {} }));

/** Stands in for the webview's own address bar. */
const location = { href: '' };

beforeEach(() => {
  phone.platform = 'ios';
  phone.plugins = { PushNotifications: {} };
  location.href = '';
  vi.stubGlobal('window', { location });
});

describe('the door to system notification settings', () => {
  it('sends an iPhone to this app own page in Settings', () => {
    expect(canOpenSystemNotificationSettings()).toBe(true);
    openSystemNotificationSettings();
    expect(location.href).toBe('app-settings:');
  });
});
