import { useState } from 'react';
import { createPortal } from 'react-dom';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import type { PerfReport } from '@/lib/perf';
import { PerfOverlay } from './PerfOverlay';

export const group = 'Feedback';

const MB = 1024 * 1024;
const report: PerfReport = {
  at: 0,
  heap: { used: 48 * MB, total: 64 * MB, limit: 4096 * MB },
  domNodes: 1200,
  listeners: {
    live: 10, detached: 2, detachedByTarget: [],
    groups: [
      { target: 'Window', type: 'resize', site: 'useViewport @ viewport.ts:12', live: 6, added: 6 },
      { target: 'AbortSignal', type: 'abort', site: 'fetchJson @ gateway.ts:40', live: 4, added: 9 },
    ],
  },
  intervals: { live: 1, sites: [{ site: 'poll @ health.ts:8', live: 1 }] },
  timeouts: { pending: 2, sites: [] },
  observers: [{ kind: 'ResizeObserver', observers: 3, targets: 5, detached: 0 }],
  objectUrls: { live: 2, bytes: 2048 },
  cells: [
    { source: 'transcripts', session: 's1', title: 'Rename the settings page', bytes: 30 * MB, entries: 400 },
    { source: 'stream buffer', session: 's1', title: 'Rename the settings page', bytes: 2 * MB, entries: 800 },
    { source: 'transcripts', session: 's2', title: 'Release notes', bytes: MB / 2, entries: 20 },
    { source: 'snapshots', bytes: MB / 16, entries: 3 },
  ],
};
const read = () => report;

export default function PerfOverlayExample() {
  const [isOn, setOn] = useState(false);
  const turnOff = () => { setOn(false); return true; };
  return (
    <Example component="PerfOverlay" summary="What each session holds in memory, and what grew since a baseline. Only for development.">
      <Button aria-haspopup="dialog" onClick={() => setOn(true)}>Open overlay</Button>
      {isOn && createPortal(
        <div className="pointer-events-none fixed inset-0 z-50 flex items-center justify-end p-(--layout-sm)">
          <PerfOverlay read={read} refreshMs={0} startOpen turnOff={turnOff} />
        </div>, document.body)}
    </Example>
  );
}
