import './perf-boot';
import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import { App } from './App';
import { ErrorBoundary } from '@/components/ErrorBoundary/ErrorBoundary';
import { loadBrand } from './lib/brand';
import { captureContextMenu, captureLinkClicks } from './lib/desktop';
import { installDiagnostics } from './lib/diagnostics';
import { loadHost, stampShellHost, stampViewport } from './lib/host';
import { perfActive } from './lib/perf';
import { watchThemePref } from './lib/storage';
import { followSystemTheme, paintStoredTheme, paintThemePref } from './lib/theme';
import { loadSigner } from './lib/identity-attach';
import { IDENTITY_HASH, takeIdentityLink } from './lib/identity-link';
import { LOGIN_BOUNDARY, loginBoundary, READER, ROLE, signedOut } from './lib/identity-transport';
import { takeWebLaunch } from './lib/web-launch';
import './index.css';

installDiagnostics();
// Pake reads every click for itself once the document is parsed. A module script runs before
// that, so this bundle decides first which links leave the app and which it draws itself.
captureLinkClicks();
// The desktop window is not a browser, so it does not offer a browser's right-click
// menu either. Rows drop their own menu there instead (`SwipeActions`).
captureContextMenu();
// The desktop app and a browser tab share this bundle. Name the host before the first
// paint, so window styling (`desktop:`) never shows in a tab (#381).
stampShellHost();
stampViewport();
// The palette is decided before the first render, never after it: `App` used to
// read the preference through the native bridge and repaint from an effect, so
// a dark-theme device painted the light default first — a white sheet under the
// splash on every launch and on every reload iOS performs after recycling the
// backgrounded webview. `index.html` already stamped the resolved palette id
// during parse; this settles it against the shipped catalog.
paintStoredTheme();
// The `auto` preference follows each later change of the system color scheme.
followSystemTheme();
// A choice in another tab or window of this origin paints here too, with no reload.
watchThemePref(paintThemePref);
// The gateway that serves this page can carry a white label. Its saved copy painted
// the frame above; a changed answer paints the brand theme again.
void loadBrand().then((isChanged) => {
  if (isChanged) paintStoredTheme();
});
// One native question, asked before any field can be focused: is this iOS build
// a Mac window? The keyboard driver reads the answer synchronously (`pointer.ts`).
void loadHost();
// A `vis-agent web` launch rides in the fragment. Take it out before the hash router
// reads the address, so the used code never stays in the address bar or the history.
const launch = typeof window === 'undefined' ? null : takeWebLaunch();
// An owner link or an invitation leaves the address bar the same way.
const invite = typeof window === 'undefined' ? null : takeIdentityLink();
if (typeof window !== 'undefined') {
  const initialBoundary = loginBoundary();
  window.addEventListener('pageshow', event => {
    if (event.persisted && initialBoundary !== loginBoundary()) location.reload();
  });
  // Another tab changed the person of this browser or the role of that person. This tab must not go on as the old one.
  window.addEventListener('storage', ({ key, newValue }) => {
    // Give the old channel time to answer the logout request. A crashed tab
    // must not leave the old view open indefinitely.
    if (key === LOGIN_BOUNDARY && newValue?.startsWith('closing:')) {
      setTimeout(() => { if (loginBoundary() === newValue) location.reload(); }, 1000);
      return;
    }
    if (key === READER || key === ROLE || key === LOGIN_BOUNDARY) location.reload();
  });
  // A link opened in this tab changes only the fragment. Load again, before the router reads it.
  window.addEventListener('hashchange', (event) => {
    if (location.hash !== IDENTITY_HASH && !location.hash.startsWith(`${IDENTITY_HASH}?`)) return;
    event.stopImmediatePropagation();
    location.reload();
  });
}
// Chosen once per page load. The two roots never replace each other.
const signedIn = typeof window !== 'undefined' && (location.hash === IDENTITY_HASH || signedOut());
const identity = { signer: loadSigner, invite };

const root = createRoot(document.getElementById('root')!);

root.render(
  <StrictMode>
    <ErrorBoundary>
      {signedIn ? <App identity={identity} /> : <App launch={launch} />}
    </ErrorBoundary>
  </StrictMode>,
);

// The memory overlay, when Settings, `?perf=1` or the `perf` build turned it on: in its
// own root, so the app's tree and layout stay exactly what a normal launch renders.
if (perfActive()) void import('@/lib/mount-perf').then((overlay) => overlay.mountPerfOverlay());
