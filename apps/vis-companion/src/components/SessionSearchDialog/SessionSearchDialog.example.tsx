import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { SearchHeading, SearchResultRows } from '@/components/SearchResultRows/SearchResultRows';
import { Example } from '@/design/Example';
import { SessionSearchDialog } from './SessionSearchDialog';

export const group = 'Sessions';

const sessions = ['Fix the sticky header', 'Review the wire change', 'Header colors in the dark theme', 'Release notes', 'Clean the build folder']
  .map((title) => ({ key: title, sessionId: title, title, project: 'companion', match: null }));

export default function SessionSearchDialogExample() {
  const [isOpen, setOpen] = useState(false);
  const [query, setQuery] = useState('');
  const [active, setActive] = useState(0);
  const [picked, setPicked] = useState('');
  const needle = query.trim();
  const found = sessions.filter(({ title }) => title.toLowerCase().includes(needle.toLowerCase()));
  function search(next: string) {
    setQuery(next);
    setActive(0);
  }
  function close() {
    setOpen(false);
    search('');
  }
  function pick(title?: string) {
    if (!title) return;
    setPicked(title);
    close();
  }
  return (
    <Example component="SessionSearchDialog" summary="Search over the session list. Arrow keys move, Enter opens, Escape closes.">
      <Button aria-haspopup="dialog" onClick={() => setOpen(true)}>Search sessions</Button>
      <p role="status" className="type-ui text-dialog-hint">{picked ? `Opened: ${picked}` : 'No session opened'}</p>
      <div className="w-full">
        <div className="relative h-64 max-w-sm overflow-hidden border border-edge">
          <SearchHeading label="The session list" />
          <SearchResultRows results={sessions} needle="" activeKey={picked} onOpen={({ title }) => setPicked(title)} />
          {isOpen && (
            <SessionSearchDialog query={query} onQuery={search} onClose={close} activeId={found[active]?.key}
              onMove={(step) => setActive(Math.max(0, Math.min(found.length - 1, active + step)))}
              onPick={() => pick(found[active]?.title)}
              results={
                <>
                  <SearchHeading label={needle ? 'Sessions' : 'Recent'} notes={[String(found.length)]} />
                  {found.length
                    ? <SearchResultRows results={found} needle={needle} activeKey={found[active]?.key} onOpen={({ title }) => pick(title)} />
                    : <p className="px-(--layout-gutter) type-ui text-dialog-hint">No session matches.</p>}
                </>
              } />
          )}
        </div>
      </div>
    </Example>
  );
}
