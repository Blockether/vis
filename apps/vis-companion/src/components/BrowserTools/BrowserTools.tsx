import { useEffect, useRef, useState } from 'react';
import { Button, CloseButton } from '@/components/Button/Button';
import { Tabs } from '@/components/Tabs/Tabs';
import { RefreshIcon } from '@/components/Icons/Icons';
import type { Diagnostic } from '@/lib/useBrowserPage';

const panels = [
  { id: 'snapshot', label: 'Snapshot' },
  { id: 'console', label: 'Console' },
  { id: 'network.list', label: 'Network' },
  { id: 'trace.analyze', label: 'Trace' },
  { id: 'heap.snapshot', label: 'Memory' },
] as const;
type Panel = typeof panels[number]['id'];
type Props = {
  inspect(kind: Diagnostic, signal: AbortSignal): Promise<string>;
  onClose(): void;
};

// A cooperating page owns this text. Render it as text only.
function report(panel: Panel, text: string) {
  if (panel === 'snapshot') return text;
  const data: unknown = JSON.parse(text);
  if (panel === 'network.list' && Array.isArray(data)) {
    if (!data.length) return 'No resources recorded.';
    return data.map((item: unknown) => {
      if (!item || typeof item !== 'object') return '';
      const status = 'status' in item && typeof item.status === 'number' ? item.status : '—';
      const type = 'type' in item && typeof item.type === 'string' ? item.type : 'other';
      const duration = 'durationMs' in item && typeof item.durationMs === 'number' ? item.durationMs : '—';
      const size = 'transferBytes' in item && typeof item.transferBytes === 'number' ? item.transferBytes : '—';
      const name = 'extension' in item && typeof item.extension === 'string' ? '.' + item.extension : '';
      return [status, (type + name).padEnd(14), duration + ' ms', size + ' B'].join('   ');
    }).join('\n');
  }
  if (!data || typeof data !== 'object') return 'No data available.';
  const metric = (name: string, value: unknown, unit = '') =>
    name.padEnd(19) + (typeof value === 'number' ? value.toLocaleString() + unit : 'Unavailable');
  if (panel === 'heap.snapshot') {
    const lines = [
      metric('DOM elements', 'elements' in data && data.elements),
      metric('Frames', 'frames' in data && data.frames),
      metric('JS heap used', 'usedJSHeapSize' in data && data.usedJSHeapSize, ' B'),
    ];
    if ('totalJSHeapSize' in data) lines.push(metric('Allocated', data.totalJSHeapSize, ' B'));
    if ('jsHeapSizeLimit' in data) lines.push(metric('Heap limit', data.jsHeapSizeLimit, ' B'));
    return lines.join('\n');
  }
  if (panel === 'console') {
    const lines = [
      metric('Runtime errors', 'errors' in data && data.errors),
      metric('Unhandled promises', 'unhandledRejections' in data && data.unhandledRejections),
    ];
    if ('entries' in data && Array.isArray(data.entries)) {
      for (const entry of data.entries) {
        if (typeof entry?.kind !== 'string' || typeof entry.atMs !== 'number') continue;
        const location = typeof entry.line === 'number' ? ' at line ' + entry.line + ', column ' + entry.column : '';
        lines.push(entry.atMs + ' ms  ' + entry.kind + location);
      }
    }
    return lines.join('\n');
  }
  if (panel === 'trace.analyze') {
    const lines = [
      metric('Elapsed', 'elapsedMs' in data && data.elapsedMs, ' ms'),
      metric('Clicks', 'clicks' in data && data.clicks),
      metric('Input events', 'inputs' in data && data.inputs),
      metric('Resources', 'resources' in data && data.resources),
      metric('Transferred', 'transferBytes' in data && data.transferBytes, ' B'),
      metric('Slowest resource', 'slowestResourceMs' in data && data.slowestResourceMs, ' ms'),
    ];
    if ('failedRequests' in data) lines.push(metric('Failed requests', data.failedRequests));
    if ('unknownStatuses' in data) lines.push(metric('Unknown statuses', data.unknownStatuses));
    if ('longTasks' in data) lines.push(metric('Long tasks', data.longTasks));
    if ('blockingMs' in data) lines.push(metric('Blocking time', data.blockingMs, ' ms'));
    return lines.join('\n');
  }
  return 'No data available.';
}

export function BrowserTools({ inspect, onClose }: Props) {
  const [panel, select] = useState<Panel>('snapshot');
  const [output, show] = useState('');
  const [recording, record] = useState(false);
  const [pending, setPending] = useState(false);
  const [refresh, reload] = useState(0);
  const request = useRef<AbortController | null>(null);
  useEffect(() => {
    const controller = new AbortController();
    request.current = controller;
    const { signal } = controller;
    const timer = setTimeout(async () => {
      setPending(true);
      try {
        const result = await inspect(panel, signal);
        if (!signal.aborted) show(report(panel, result));
      } catch (reason) {
        if (!signal.aborted) show(reason instanceof Error ? reason.message : 'Page diagnostics unavailable.');
      }
      if (!signal.aborted) setPending(false);
    }, 0);
    return () => { controller.abort(); clearTimeout(timer); };
  }, [inspect, panel, refresh]);

  async function toggleTrace() {
    const signal = request.current?.signal;
    if (!signal || signal.aborted) return;
    setPending(true);
    try {
      const result = await inspect(recording ? 'trace.stop' : 'trace.start', signal);
      if (signal.aborted) return;
      if (recording) reload(value => value + 1);
      else show(result);
      record(!recording);
    } catch (reason) {
      if (!signal.aborted) show(reason instanceof Error ? reason.message : 'Could not change tracing.');
    }
    if (!signal.aborted) setPending(false);
  }

  return <Tabs label="Page diagnostics" choices={panels} selected={panel} onSelect={id => {
    const next = panels.find(item => item.id === id);
    if (next && panel !== next.id) { show(''); select(next.id); }
  }} className="flex min-h-0 basis-2/5 flex-col space-y-0 border-t border-edge-strong bg-panel"
    panelClassName="flex min-h-0 flex-1 flex-col"
    bar={{ compact: true, tabClassName: 'picker-height touch-pan-x', className: 'flex shrink-0 items-stretch border-b border-edge bg-panel-2',
      actions: <div className="flex shrink-0 items-center icon-row pl-(--layout-icon-gap) edge-end">
      <Button variant="ghost" size="icon" aria-label="Refresh page diagnostics" title="Refresh" disabled={pending}
        onClick={() => reload(value => value + 1)}><RefreshIcon isBusy={pending} /></Button>
      <CloseButton aria-label="Close page diagnostics" onClick={onClose} />
    </div> }}>
    {panel === 'trace.analyze' && <div className="flex shrink-0 items-center border-b border-edge">
      <Button variant="ghost" disabled={pending} onClick={toggleTrace}>{recording ? 'Stop recording' : 'Record trace'}</Button>
    </div>}
    <pre aria-busy={pending} className="min-h-0 flex-1 overflow-auto whitespace-pre-wrap break-words edge-start edge-end py-(--layout-sm) face-code type-ui">{output}</pre>
  </Tabs>;
}
