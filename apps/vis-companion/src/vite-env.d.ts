/// <reference types="vite/client" />

/**
 * package.json `version`, injected by vite `define`. ONE source of truth for the
 * release string the compatibility screen shows — never hand-written.
 */
declare const __VIS_APP_VERSION__: string;
declare const __VIS_APP_BUILD_NUMBER__: string;
declare const __VIS_APP_BUILD_COMMIT__: string;

// Build-time inputs for the prerendered Start shell.
declare const __VIS_START_HEAD_SCRIPT__: string;
declare const __VIS_START_FAVICON__: string;
declare const __VIS_START_TITLE__: string;

interface Window {
  /** The brand of the build (`VIS_WEB_BRAND`), written into the page by the Vite config. */
  __VIS_BRAND__?: unknown;
}
