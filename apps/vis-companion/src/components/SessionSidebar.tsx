import { useEffect, useState, type ReactNode } from 'react';
import type { GatewayClient } from '../lib/gateway';
import type { FileSuggestion } from '../lib/types';
import { CloseButton } from './ui/button';
import { Input } from './ui/input';
import { sessionBarClass } from './SessionHeader';
import { BandActionsContext } from './ui/band-slot';
import { Tabs } from './ui/tabs';

type Props = {
  client: Pick<GatewayClient, 'suggestFiles'>;
  sid: string;
  selected: string;
  onSelect: (id: string) => void;
  onOpen: (path: string) => void;
  onClose: () => void;
  files: ReactNode;
  review: ReactNode;
  processes: ReactNode;
  live: ReactNode;
};

export function SessionSidebar({ client, sid, selected, onSelect, onOpen, onClose, files, review, processes, live }: Props) {
  const [actions, setActions] = useState<HTMLDivElement | null>(null);
  const choices = [{ id: 'files', label: 'Files' }];
  if (review) choices.push({ id: 'review', label: 'Review' });
  if (processes) choices.push({ id: 'processes', label: 'Processes' });
  if (live) choices.push({ id: 'live', label: 'Live' });
  const active = choices.some((item) => item.id === selected) ? selected : 'files';
  return (
    <aside aria-label="Session sidebar" className="relative flex h-full min-h-0 min-w-0 flex-col bg-panel text-fg">
      <Tabs label="Session sidebar" choices={choices} selected={active} onSelect={onSelect}
        className="flex min-h-0 flex-1 flex-col space-y-0"
        bar={{ className: sessionBarClass(), actions: (
          <div className="flex shrink-0 items-center gap-1 pr-1">
            <div className="contents" ref={setActions} />
            <CloseButton aria-label="Close right sidebar" onClick={onClose} />
          </div>
        ) }}
        panelClassName="flex min-h-0 flex-1 flex-col">
        {active === 'processes' ? processes : active === 'live' ? live : active === 'review' ? <BandActionsContext value={actions}>{review}</BandActionsContext> : (
          <>
            <FileFinder key={sid} client={client} sid={sid} onOpen={onOpen} hasFiles={!!files} />
            {files && <div className="min-h-0 flex-1">{files}</div>}
          </>
        )}
      </Tabs>
    </aside>
  );
}

function FileFinder({ client, sid, onOpen, hasFiles }: Pick<Props, 'client' | 'sid' | 'onOpen'> & { hasFiles: boolean }) {
  const [query, setQuery] = useState('');
  const [rows, setRows] = useState<FileSuggestion[]>();
  const [error, setError] = useState('');
  const show = !hasFiles || !!query;
  useEffect(() => {
    if (!show) return;
    const controller = new AbortController();
    const timer = setTimeout(async () => {
      try {
        const results = await client.suggestFiles(sid, query, controller.signal);
        if (!controller.signal.aborted) setRows(results);
      } catch (cause) {
        if (!controller.signal.aborted) setError(cause instanceof Error ? cause.message : 'Cannot load files.');
      }
    }, 120);
    return () => { clearTimeout(timer); controller.abort(); };
  }, [client, sid, query, show]);
  return (
    <>
      <div className="border-b border-edge px-3 py-2">
        <Input aria-label="Find files" placeholder="Find files by path" value={query}
          onChange={(event) => { setRows(undefined); setError(''); setQuery(event.target.value); }} />
      </div>
      {show && <div className="min-h-0 overflow-y-auto font-mono text-ui">
        {error ? <p role="alert" className="p-3 text-err">{error}</p> : !rows || !rows.length ? (
          <p className="p-3 text-dialog-hint">{rows ? 'No matching files.' : 'Loading files…'}</p>
        ) : rows.map((row) => (
          <button type="button" key={row.name} title={row.name}
            className="flex min-h-11 w-full items-center gap-2 border-b border-edge px-3 text-left hover:bg-hover mouse:min-h-9"
            onClick={() => { onOpen(row.name); setQuery(''); }}>
            <span className="min-w-0 flex-1 truncate">{row.name}</span>
            <span className="text-meta text-dialog-hint">{row.status} {row.size}</span>
          </button>
        ))}
      </div>}
    </>
  );
}
