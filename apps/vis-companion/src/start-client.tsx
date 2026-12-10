import './perf-boot';
import { StrictMode, startTransition, useEffect } from 'react';
import { hydrateRoot } from 'react-dom/client';
import { useRouter } from '@tanstack/react-router';
import { StartClient } from '@tanstack/react-start/client';
import { App } from './App';
import { bootCompanion, bootPerfOverlay } from './boot';
import { ErrorBoundary } from './components/ErrorBoundary';
import { StartAppContext } from './routes/__root';

const launch = bootCompanion();

function StartApp() {
  const router = useRouter();
  useEffect(bootPerfOverlay, []);
  return <ErrorBoundary><App launch={launch} router={router} /></ErrorBoundary>;
}

startTransition(() => {
  hydrateRoot(document, (
    <StrictMode>
      <StartAppContext.Provider value={<StartApp />}>
        <StartClient />
      </StartAppContext.Provider>
    </StrictMode>
  ));
});
