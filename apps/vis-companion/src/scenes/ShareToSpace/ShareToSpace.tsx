import { useEffect, useRef, useState } from 'react';
import { reviewShare, sendShare, type SharedSpace, type ShareReview, type ShareSource } from '@/lib/identity-chat';
import { clearPendingShare, getPendingShare, listPendingShares, pendingShareScope, persistPendingShare, type PendingShare } from '@/scenes/SessionAttachments/pending-space-share';
import { useSharedSpaces } from '@/lib/use-shared-spaces';
import { Button } from '@/components/Button/Button';

/** Names can repeat because the host sends display strings, not identity keys. */
function audienceCounts(names: string[]) {
  const counts = new Map<string, number>();
  for (const name of names) counts.set(name, (counts.get(name) ?? 0) + 1);
  return [...counts];
}

type Review =
  | { step: 'reviewing'; space: SharedSpace }
  | { step: 'confirm'; space: SharedSpace; review: ShareReview }
  | { step: 'sending'; space: SharedSpace }
  | { step: 'refused'; space: SharedSpace }
  | ({ step: 'uncertain' } & PendingShare)
  | ({ step: 'discard' } & PendingShare);

type Props = {
  source: ShareSource;
  name: string;
  onBack: () => void;
  onSent: (space: SharedSpace, id: number) => void;
};

export function ShareToSpace(props: Props) {
  const scope = pendingShareScope(props.source);
  if (!scope) return <>
    <p role="alert">Could not identify the signed-in reader. No share was sent.</p>
    <Button className="self-start" variant="outline" onClick={props.onBack}>Back to attachments</Button>
  </>;
  return <ScopedShare key={scope} {...props} scope={scope} />;
}

function loadPendingShares(scope: string): PendingShare[] | 'failed' {
  try { return listPendingShares(scope); }
  catch { return 'failed'; }
}

function ScopedShare({ source, name, scope, onBack, onSent }: Props & { scope: string }) {
  const { spaces, refresh } = useSharedSpaces();
  const [view, setView] = useState<Review>();
  const [pending, setPending] = useState(() => loadPendingShares(scope));
  const [localError, setLocalError] = useState(false);
  const heading = useRef<HTMLHeadingElement>(null);
  const step = view?.step;
  useEffect(() => { heading.current?.focus(); }, [step]);
  const request = useRef<AbortController | null>(null);
  useEffect(() => () => request.current?.abort(), []);

  function scopeIsCurrent() { return pendingShareScope(source) === scope; }

  async function review(space: SharedSpace, resume = false) {
    if (request.current) return;
    setLocalError(false);
    if (!scopeIsCurrent()) { setLocalError(true); return; }
    try {
      const saved = getPendingShare(scope, space.id);
      if (saved) { setView({ ...saved, step: 'uncertain' }); return; }
      if (resume) { setLocalError(true); return; }
    } catch {
      setLocalError(true);
      return;
    }
    const abort = new AbortController();
    request.current = abort;
    setView({ step: 'reviewing', space });
    try {
      const reviewed = await reviewShare(space.id, source, abort.signal);
      if (!abort.signal.aborted) setView(scopeIsCurrent()
        ? { step: 'confirm', space, review: reviewed } : { step: 'refused', space });
    } catch {
      if (!abort.signal.aborted) setView({ step: 'refused', space });
    }
    request.current = null;
  }

  async function send(share: PendingShare, retry: boolean) {
    if (request.current) return;
    setLocalError(false);
    const { space, ticket } = share;
    if (!scopeIsCurrent()) { setLocalError(true); return; }
    try {
      const saved = getPendingShare(scope, space.id);
      if (!retry && saved) { setView({ ...saved, step: 'uncertain' }); return; }
      if (retry && saved?.ticket !== ticket) { setLocalError(true); return; }
      // Record the attempt before the network call. Abort and reload do not undo a commit.
      if (!retry) persistPendingShare(scope, share);
    } catch {
      setLocalError(true);
      return;
    }
    const abort = new AbortController();
    request.current = abort;
    setView({ step: 'sending', space });
    let id: number;
    try {
      id = await sendShare(ticket, abort.signal);
    } catch {
      // Even a 403 with a live login does not identify the outcome of this ticket.
      if (!abort.signal.aborted) setView({ ...share, step: 'uncertain' });
      request.current = null;
      return;
    }
    request.current = null;
    try { clearPendingShare(scope, share); }
    catch { /* An extra retry of the confirmed ticket is safer than losing it. */ }
    if (!abort.signal.aborted && pendingShareScope(source) === scope) onSent(space, id);
  }

  function discard(share: PendingShare) {
    setLocalError(false);
    if (!scopeIsCurrent()) { setLocalError(true); return; }
    try {
      clearPendingShare(scope, share);
    } catch { setLocalError(true); return; }
    void review(share.space);
  }

  const saved = pending === 'failed' ? [] : pending;
  const publishable = spaces && spaces !== 'failed' ? spaces.filter(({ publish, id }) =>
    publish && !saved.some(share => share.space.id === id)) : [];
  return <section aria-label="Share attachment to Space" className="flex min-w-0 flex-col gap-(--layout-sm) wrap-anywhere">
    {localError && <p role="alert">Could not use the saved share on this device. No new request was sent.</p>}
    {!view ? <>
      <h3 ref={heading} tabIndex={-1} className="emphasis-strong">Choose a Shared Space</h3>
      <p>Only <bdi>{name}</bdi> will be shared.</p>
      {saved.length > 0 && <ul className="divide-y divide-edge">
        {saved.map(share => <li key={share.space.id}><Button variant="outline" onClick={() => void review(share.space, true)}>
          Resume share for <bdi>{share.space.name}</bdi>
        </Button></li>)}
      </ul>}
      {pending === 'failed' ? <p role="alert">Could not read saved shares. Sharing is unavailable.</p> :
        !spaces ? <p role="status">Loading Shared Spaces…</p> : spaces === 'failed' ? <>
          <p role="alert">Could not load Shared Spaces.</p>
          <Button className="self-start" variant="outline" onClick={refresh}>Try again</Button>
        </> : publishable.length ? <ul className="divide-y divide-edge">
          {publishable.map(space => <li key={space.id}><Button variant="outline" onClick={() => void review(space)}>
            Review for <bdi>{space.name}</bdi>
          </Button></li>)}
        </ul> : saved.length === 0 && <p>No Shared Spaces where you can share a file.</p>}
      <Button className="self-start" variant="outline" onClick={onBack}>Back to attachments</Button>
    </> : <>
      <h3 ref={heading} tabIndex={-1} className="emphasis-strong">Share to <bdi>{view.space.name}</bdi></h3>
      {view.step === 'reviewing' ? <p role="status">Checking the file and audience…</p> :
        view.step === 'refused' ? <>
          <p role="alert">Could not review the file and audience. No share was sent.</p>
          <Button className="self-start" onClick={() => void review(view.space)}>Review again</Button>
        </> : view.step === 'sending' ? <p role="status">Sharing…</p> : view.step === 'uncertain' ? <>
          <p role="alert">Could not confirm whether the file was shared. Retry this same share or check the chat before starting a new share.</p>
          <p>Retrying <bdi>{name}</bdi> uses the original ticket and audience.</p>
          <Button className="self-start" onClick={() => void send(view, true)}>Retry same share</Button>
          <Button className="self-start" variant="outline" onClick={() => setView({ ...view, step: 'discard' })}>Start a new review…</Button>
        </> : view.step === 'discard' ? <>
          <p role="alert">The previous share may already be in the chat. Discarding the saved retry does not withdraw it. Confirming a new share may create a duplicate.</p>
          <Button className="self-start" onClick={() => setView({ ...view, step: 'uncertain' })}>Keep saved retry</Button>
          <Button className="self-start" variant="outline" onClick={() => discard(view)}>Discard saved retry and review again</Button>
        </> : <>
          <dl>
            <dt className="emphasis-strong">File</dt>
            <dd><bdi>{view.review.name}</bdi></dd>
            <dd>{view.review.size.toLocaleString()} bytes · <bdi>{view.review.media_type}</bdi></dd>
          </dl>
          <div>
            <h4 className="emphasis-strong">Audience</h4>
            <ul>{audienceCounts(view.review.audience).map(([person, count]) => <li key={person}>
              <bdi>{person}</bdi>{count > 1 && ` · ${count} people with this name`}
            </li>)}</ul>
          </div>
          <p>Only these people can open the file while they still have access. People who join later won’t get it.</p>
          <Button className="self-start" onClick={() => void send({ space: view.space, ticket: view.review.ticket }, false)}>Confirm and share file</Button>
        </>}
      {view.step !== 'reviewing' && view.step !== 'sending' &&
        <Button className="self-start" variant="outline" onClick={() => {
          setLocalError(false);
          setPending(loadPendingShares(scope));
          setView(undefined);
          refresh();
        }}>Choose another Space</Button>}
    </>}
  </section>;
}
