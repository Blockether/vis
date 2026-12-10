import { ClientOnly, createRootRoute, HeadContent, Scripts } from '@tanstack/react-router';
import { createContext, use, type ReactNode } from 'react';
import html from '../../index.html?raw';
import '../index.css';

// The standalone Vite dev page and the prerendered shell run the same first-frame
// theme and blank-page recovery scripts. Neither depends on React having loaded.
const [paintTheme, recoverBlankPage] = [...html.matchAll(/<script>([\s\S]*?)<\/script>/g)]
  .map(([, script]) => script);

// Only the client entry imports the native app and its browser-only modules.
export const StartAppContext = createContext<ReactNode>(null);

function AppRoot() {
  return use(StartAppContext);
}

function Document({ children }: { children: ReactNode }) {
  return (
    <html lang="en" suppressHydrationWarning>
      <head>
        <meta charSet="UTF-8" />
        <meta name="viewport" content="width=device-width, initial-scale=1.0, maximum-scale=1.0, user-scalable=no, viewport-fit=cover" />
        <meta name="color-scheme" content="dark light" />
        <meta name="theme-color" content="#faf3eb" suppressHydrationWarning />
        <link rel="icon" type="image/png" href={__VIS_START_FAVICON__} />
        <title>{__VIS_START_TITLE__}</title>
        {__VIS_START_HEAD_SCRIPT__ && <script dangerouslySetInnerHTML={{ __html: __VIS_START_HEAD_SCRIPT__ }} />}
        <script dangerouslySetInnerHTML={{ __html: paintTheme }} />
        <HeadContent />
      </head>
      <body>
        <div id="root"><ClientOnly>{children}</ClientOnly></div>
        <script dangerouslySetInnerHTML={{ __html: recoverBlankPage }} />
        <Scripts />
      </body>
    </html>
  );
}

export const Route = createRootRoute({ shellComponent: Document, component: AppRoot });
