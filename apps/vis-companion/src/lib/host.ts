/**
 * THE HOST THE iOS BUILD IS RUNNING ON — the one fact a web view cannot measure.
 *
 * "Designed for iPad" on an Apple-silicon Mac is iOS WebKit in a Mac window: it
 * matches `(pointer: coarse)` under a trackpad, reports five touch points, and
 * UIKit still posts `keyboardWillShow` for a software keyboard it never draws.
 * Every heuristic the web layer has says "iPad, keys coming", and the shell
 * reserved a third of the window for keys nobody could see. `ProcessInfo`'s
 * `isiOSAppOnMac` is the truth, and only native code can read it, so the iOS
 * project carries a `VisHost` plugin (stamped by `scripts/ios-prepare.mjs`)
 * and this module asks it ONCE at launch. Readers ask synchronously afterwards:
 * a keyboard decision is made in a focus handler, not in a promise.
 */
import { Capacitor, registerPlugin } from '@capacitor/core';
import { desktopInvoke } from './desktop';

interface VisHostPlugin {
  info(): Promise<{ isMac: boolean }>;
  selection(): Promise<void>;
}

let host: VisHostPlugin | undefined;

function nativeHost(): VisHostPlugin {
  return host ??= registerPlugin<VisHostPlugin>('VisHost');
}

export function selectionHaptic() {
  if (Capacitor.isPluginAvailable('VisHost')) void nativeHost().selection().catch(() => undefined);
}

let isMac = false;

/** Is the native iOS app, whose status bar is hidden before the web view loads? */
export function isIosNativeApp(): boolean {
  return Capacitor.getPlatform() === 'ios' && Capacitor.isNativePlatform();
}

/** Is this iOS build a Mac window? `false` until `loadHost` has answered. */
export function isIosAppOnMac(): boolean {
  return isMac;
}

/** Ask the native host once; a build without the plugin, or any other platform, stays `false`. */
export async function loadHost(): Promise<void> {
  if (Capacitor.getPlatform() !== 'ios' || !Capacitor.isPluginAvailable('VisHost')) return;
  try {
    isMac = (await nativeHost().info()).isMac === true;
  } catch {
    /* an app stamped before the plugin existed answers "not implemented" */
  }
}

/**
 * Can the reader sit at the gateway host? A phone or a tablet never can, so it gets
 * no "open in" control: the app would open on a machine that nobody watches. An iPad
 * build in a Mac window can, and so can a desktop browser.
 */
export function canOpenOnHost(): boolean {
  const platform = Capacitor.getPlatform();
  if (platform === 'android') return false;
  if (platform === 'ios') return isMac;
  return !/iPhone|iPad|iPod|Android/i.test(navigator.userAgent);
}

/**
 * The window that holds this bundle: the Pake `desktop` app, a Capacitor `native` app, or a
 * browser tab on the `web`. Only the desktop app is a window of its own, so window-like
 * styling (a frame, rounded corners) uses the `desktop:` variant and never reaches a tab.
 */
export type ShellHost = 'desktop' | 'native' | 'web';

export function shellHost(): ShellHost {
  if (desktopInvoke()) return 'desktop';
  if (Capacitor.isNativePlatform()) return 'native';
  return 'web';
}

/** Mark the document with its host before the first render; `index.css` reads `data-host`. */
export function stampShellHost(root: HTMLElement = document.documentElement): ShellHost {
  const host = shellHost();
  if (root.dataset.host !== host) root.dataset.host = host;
  if (host === 'desktop' && hasOverlayTitleBar()) followTitleBar(root);
  return host;
}

/**
 * iOS zooms the page into a focused field under 16px. This limit stops that, and iOS
 * Safari still lets two fingers zoom. Android would block them, so only iOS gets it.
 */
export function stampViewport(): void {
  const isIos = /iPhone|iPad|iPod/.test(navigator.userAgent)
    || (/Macintosh/.test(navigator.userAgent) && navigator.maxTouchPoints > 1);
  const meta = document.querySelector<HTMLMetaElement>('meta[name="viewport"]');
  if (isIos && meta && !meta.content.includes('maximum-scale')) meta.content += ', maximum-scale=1';
}

type PakeHost = Window & { pakeConfig?: { hide_title_bar?: boolean } };

/** Is the macOS desktop window without its title bar, with the traffic lights over the page? */
function hasOverlayTitleBar(): boolean {
  return (window as PakeHost).pakeConfig?.hide_title_bar === true && /mac/i.test(navigator.platform);
}

/**
 * Stamp `data-titlebar` for `titlebar:` in `index.css`: the app bar makes room for the
 * traffic lights. A full-screen window has no traffic lights, so it has no such room.
 */
function followTitleBar(root: HTMLElement): void {
  const stamp = () => {
    const isFull = window.innerWidth === screen.width && window.innerHeight === screen.height;
    root.dataset.titlebar = isFull ? 'fullscreen' : 'overlay';
  };
  stamp();
  window.addEventListener('resize', stamp);
}
