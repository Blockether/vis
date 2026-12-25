// @vitest-environment jsdom
// Regression for #381: the web app drew its shell like a desktop window. A browser tab must
// know that it is not the desktop app, so window styling never reaches it.
import { afterEach, describe, expect, it, vi } from 'vitest';

vi.mock('@capacitor/core');

type DesktopWindow = Window & { __TAURI__?: { core: { invoke: () => Promise<unknown> } } };

describe('the shell host', () => {
  afterEach(() => {
    delete (window as DesktopWindow).__TAURI__;
    delete document.documentElement.dataset.host;
  });

  it('marks the Pake window as the desktop app', async () => {
    (window as DesktopWindow).__TAURI__ = { core: { invoke: () => Promise.resolve() } };
    const { stampShellHost } = await import('./host');
    expect(stampShellHost()).toBe('desktop');
    expect(document.documentElement.dataset.host).toBe('desktop');
  });
});
