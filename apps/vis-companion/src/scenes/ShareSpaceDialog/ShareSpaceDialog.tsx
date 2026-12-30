import { useCallback, useEffect, useRef, useState } from 'react';
import { changeSpaceAccess, spaceAccess, type SpaceAccess, type SpacePerson } from '@/lib/identity-chat';
import { readerAt, ROLE } from '@/lib/identity-transport';
import { refreshSharedSpaces } from '@/lib/use-shared-spaces';
import { Button } from '@/components/Button/Button';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';

export function ShareSpaceDialog({ local, owner, onClose }: { local: string; owner: string; onClose: () => void }) {
  const [access, setAccess] = useState<SpaceAccess | 'failed'>();
  const [choice, setChoice] = useState<SpacePerson>();
  const [failure, setFailure] = useState(false);
  const [saving, setSaving] = useState(false);
  const heading = useRef<HTMLHeadingElement>(null);
  const active = useRef<AbortController | null>(null);
  const isOwner = useCallback(() => readerAt(location.origin) === owner && localStorage.getItem(ROLE) === 'owner', [owner]);

  const load = useCallback(async () => {
    active.current?.abort();
    const request = new AbortController();
    active.current = request;
    setAccess(undefined);
    if (!isOwner()) {
      active.current = null;
      setAccess('failed');
      return;
    }
    try {
      const next = await spaceAccess(local, request.signal);
      if (!request.signal.aborted) setAccess(isOwner() ? next : 'failed');
    } catch {
      if (!request.signal.aborted) setAccess('failed');
    }
    if (active.current === request) active.current = null;
  }, [isOwner, local]);

  useEffect(() => {
    let disposed = false;
    queueMicrotask(() => { if (!disposed) void load(); });
    return () => { disposed = true; active.current?.abort(); };
  }, [load]);
  useEffect(() => { heading.current?.focus(); }, [choice, access]);

  async function confirm(person: SpacePerson) {
    if (active.current || !isOwner()) return;
    const request = new AbortController();
    active.current = request;
    setSaving(true);
    setFailure(false);
    try {
      await changeSpaceAccess(local, person, request.signal);
    } catch {
      if (!request.signal.aborted) setFailure(true);
    }
    if (request.signal.aborted) return;
    setSaving(false);
    setChoice(undefined);
    // A missing reply does not tell us whether access changed. Read it again before another choice.
    refreshSharedSpaces();
    void load();
  }

  function close() { if (!saving) onClose(); }

  return <Dialog onOpenChange={close}>
    <DialogContent title="Share Space" onClose={saving ? undefined : close} manageFocus>
      <div className="flex min-w-0 flex-col gap-(--layout-sm) px-(--layout-gutter) py-(--layout-sm) wrap-anywhere">
        {failure && <p role="alert">Could not confirm the change. Check the current access before trying again.</p>}
        {!access ? <p role="status">Loading Space access…</p> : access === 'failed' ? <>
          <p role="alert">Could not load Space access.</p>
          <Button className="self-start" variant="outline" onClick={() => void load()}>Try again</Button>
        </> : choice ? <>
          <h3 ref={heading} tabIndex={-1} className="emphasis-strong">
            {choice.shared ? <>Revoke <bdi>{choice.name}</bdi>’s access to <bdi>{access.name}</bdi>?</>
              : <>Share <bdi>{access.name}</bdi> with <bdi>{choice.name}</bdi>?</>}
          </h3>
          <p>{choice.shared ? 'This removes access to this Space chat and its shared files. Previously downloaded copies remain.'
            : 'This only gives access to the Space chat and files shared with them there. Sessions stay private.'}</p>
          <div className="flex flex-wrap gap-(--layout-sm)">
            <Button disabled={saving} onClick={() => void confirm(choice)}>
              {saving ? 'Saving…' : choice.shared ? 'Confirm revoke' : 'Confirm share'}
            </Button>
            <Button variant="cancel" disabled={saving} onClick={() => setChoice(undefined)}>Cancel</Button>
          </div>
        </> : <>
          <h3 ref={heading} tabIndex={-1} className="emphasis-strong">Chat access for <bdi>{access.name}</bdi></h3>
          {access.people.length === 0 ? <p>No people available to share with.</p> :
            <ul className="divide-y divide-edge">{access.people.map(person => <li key={person.id}
              className="flex flex-wrap items-center justify-between gap-(--layout-sm) py-(--layout-xs)">
              <bdi>{person.name}</bdi>
              <Button variant="outline" aria-label={`${person.shared ? 'Revoke access for' : 'Share with'} ${person.name}`}
                disabled={access.archived && !person.shared} onClick={() => setChoice(person)}>{person.shared ? 'Revoke access…' : 'Share…'}</Button>
            </li>)}</ul>}
        </>}
      </div>
    </DialogContent>
  </Dialog>;
}
