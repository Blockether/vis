import './perf-boot';
import { StrictMode } from 'react';
import { createRoot } from 'react-dom/client';
import { App } from './App';
import { ErrorBoundary } from './components/ErrorBoundary';
import { bootCompanion, bootPerfOverlay } from './boot';
import './index.css';

const launch = bootCompanion();

const root = createRoot(document.getElementById('root')!);

root.render(
  <StrictMode>
    <ErrorBoundary>
      <App launch={launch} />
    </ErrorBoundary>
  </StrictMode>,
);

bootPerfOverlay();
