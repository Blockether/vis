/**
 * The phone that the Capacitor mocks in `__mocks__/@capacitor/` answer for.
 *
 * A test names the plugin and sets what it needs:
 *
 *   vi.mock('@capacitor/core');
 *   phone.platform = 'ios';
 *
 * Each test file has its own phone. It starts as a browser with no plugins, and
 * it outlives `vi.resetModules()`, as a real phone outlives an app restart.
 */
const fresh = {
  platform: 'web' as 'web' | 'ios' | 'android',
  /** Plugins of the native shell by name. A missing one is unavailable. */
  plugins: {} as Record<string, object>,
  /** What `Preferences` holds. */
  store: new Map<string, string>(),
};

const held = globalThis as { visTestPhone?: typeof fresh };
export const phone = (held.visTestPhone ??= fresh);
