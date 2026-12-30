import { useEffect, useRef, useState } from 'react';
import { normalizeBase } from '@/lib/gateway-base';
import { loadSigner } from '@/lib/identity-attach';
import { type Call, pinnedGateway, Refused, signIn } from '@/lib/identity-client';
import { councilFiles, councilLinks, councilShare, fitsShare } from '@/lib/identity-council';
import { people } from '@/lib/identity-people';
import { ShareIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';

type Target = { session: string; name: string };
type State =
  | { step: 'loading' | 'closed' | 'busy' }
  | { step: 'choose'; targets: Target[]; notice?: string }
  | { step: 'review'; targets: Target[]; target: Target; ticket: string; text: string }
  | { step: 'sent'; target: Target };

/** The joined links, with the name of their member. The gateway refuses the others. */
async function joined(call: Call): Promise<Target[]> {
  const [everyone, links] = await Promise.all([people(call), councilLinks(call)]);
  const rows = await Promise.all(links.map(async ({ session, human }) => {
    try {
      await councilFiles(call, session);
    } catch (error) {
      if (error instanceof Refused) return [];
      throw error;
    }
    return [{ session, human, name: everyone.find(person => person.human === human)?.name ?? `Member ${human.slice(0, 8)}` }];
  }));
  const found = rows.flat();
  // Two people can use one name, and one person can have more than one Council.
  return found.map(({ session, human, name }) => {
    const same = found.filter(row => row.name === name);
    const person = same.some(row => row.human !== human) ? ` · ${human.slice(0, 8)}` : '';
    const council = same.filter(row => row.human === human);
    const number = council.length > 1 ? ` · Council ${council.findIndex(row => row.session === session) + 1}` : '';
    return { session, name: `${name}${person}${number}` };
  });
}

function Share({ text, onClose }: { text: string; onClose: () => void }) {
  const [state, setState] = useState<State>({ step: 'loading' });
  const call = useRef<Call | null>(null);
  // The copy that waits in the gateway. A closed dialog must not leave it there.
  const waiting = useRef<{ session: string; ticket: string } | null>(null);
  useEffect(() => {
    const controller = new AbortController();
    void loadSigner().then(signer => signIn(signer, controller.signal)).then(async (next) => {
      call.current = next;
      const targets = await joined(next);
      if (!controller.signal.aborted) setState({ step: 'choose', targets });
    }).catch(() => { if (!controller.signal.aborted) setState({ step: 'closed' }); });
    return () => {
      const left = waiting.current;
      waiting.current = null;
      // The signal also ends the calls of this login, so discard first.
      const done = left && call.current ? councilShare(call.current, left.session).discard(left.ticket) : Promise.resolve();
      void done.catch(() => {}).then(() => controller.abort());
    };
  }, []);

  async function choose(targets: Target[], target: Target) {
    if (!call.current) return;
    setState({ step: 'busy' });
    try {
      const ready = await councilShare(call.current, target.session).prepare(text);
      waiting.current = { session: target.session, ticket: ready.ticket };
      setState({ step: 'review', targets, target, ...ready });
    } catch {
      setState({ step: 'choose', targets, notice: 'Could not prepare the preview. Try again.' });
    }
  }

  async function send(targets: Target[], target: Target, ticket: string) {
    if (!call.current) return;
    // The gateway takes one ticket once, so a failed send needs a new preview.
    waiting.current = null;
    setState({ step: 'busy' });
    try {
      await councilShare(call.current, target.session).send(ticket);
      setState({ step: 'sent', target });
    } catch {
      setState({ step: 'choose', targets, notice: 'Could not confirm the send. Choose the person again.' });
    }
  }

  return (
    <Dialog variant="fit" onOpenChange={onClose}>
      <DialogContent title="Share to Council" manageFocus onClose={onClose}>
        <div className="flex min-h-0 flex-col gap-(--layout-md) overflow-y-auto p-(--layout-md) [overflow-wrap:anywhere]" aria-busy={state.step === 'busy'}>
          {(state.step === 'loading' || state.step === 'busy') && <output>Loading…</output>}
          {state.step === 'closed' && <output>Could not sign in as the owner of this gateway.</output>}
          {state.step === 'choose' && <>
            {state.notice && <output>{state.notice}</output>}
            {state.targets.length
              ? <p>Choose who gets this answer. You see the exact copy before it is sent.</p>
              : <p>No joined Council yet. Accept an invitation in People first.</p>}
            {state.targets.map(target => (
              <Button key={target.session} variant="outline" onClick={() => void choose(state.targets, target)}>
                <bdi>{target.name}</bdi>
              </Button>
            ))}
          </>}
          {state.step === 'review' && <>
            <p><bdi>{state.target.name}</bdi> gets exactly this text, and nothing else of the session:</p>
            <pre aria-label="Preview" className="whitespace-pre-wrap">{state.text}</pre>
            <Button onClick={() => void send(state.targets, state.target, state.ticket)}>Send to {state.target.name}</Button>
          </>}
          {state.step === 'sent' && <output>Sent to <bdi>{state.target.name}</bdi></output>}
        </div>
      </DialogContent>
    </Dialog>
  );
}

/** Only for the gateway that serves this page, in a browser that has joined or claimed it. */
export function ShareToCouncil({ text, base, className }: { text: string; base: string; className?: string }) {
  const [open, setOpen] = useState(false);
  if (normalizeBase(base) !== location.origin || !pinnedGateway() || !fitsShare(text)) return null;
  return <>
    <Button variant="ghost" size="icon" className={className} aria-label="Share to Council" title="Share to Council"
      onClick={() => setOpen(true)}>
      <ShareIcon />
    </Button>
    {open && <Share text={text} onClose={() => setOpen(false)} />}
  </>;
}
