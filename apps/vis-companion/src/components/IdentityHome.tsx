import { type FormEvent, useEffect, useRef, useState } from 'react';
import { isPersonInvitation, type EnrollmentPrompt } from '../lib/enrollment';
import { type Call, claimGateway, joinGateway, pinnedGateway, Refused, saveRole, signIn } from '../lib/identity-client';
import type { Attach } from '../lib/identity-council';
import { identityLink } from '../lib/identity-link';
import { people } from '../lib/identity-people';
import { Enrollment } from './Enrollment';
import { MemberHome } from './MemberHome';
import { OwnerHome } from './OwnerHome';
import { Button } from './ui/button';
import { Input } from './ui/input';

type Signer = () => Promise<WebAssembly.Module>;
type View =
  | { phase: 'busy' | 'link' | 'refused' | 'failed' }
  | { phase: 'invited'; prompt: EnrollmentPrompt }
  | { phase: 'owner' | 'member'; call: Call };

/** Log in with the keys of this browser. Only the owner may list people. */
async function enter(signer: Signer, signal: AbortSignal): Promise<View> {
  if (!pinnedGateway()) return { phase: 'link' };
  const call = await signIn(await signer(), signal);
  try {
    await people(call);
    saveRole('owner');
    return { phase: 'owner', call };
  } catch (error) {
    if (!(error instanceof Refused)) throw error;
  }
  // The same refusal also means a dead login. Only a live one is a member.
  await call('session', {});
  saveRole('member');
  return { phase: 'member', call };
}

/** The link is a secret. Keep it out of the address bar and of every message. */
async function follow(link: string, signer: Signer, signal: AbortSignal): Promise<View> {
  if (isPersonInvitation(link)) {
    const prompt = await joinGateway(await signer(), link, signal);
    return prompt ? { phase: 'invited', prompt } : { phase: 'failed' };
  }
  await claimGateway(await signer(), link, signal);
  return enter(signer, signal);
}

/** The signed-in page of one activated gateway. It never opens the paired fleet. */
export function IdentityHome({ signer, attach, invite = null }: { signer: Signer; attach: Attach; invite?: string | null }) {
  const [view, setView] = useState<View>({ phase: 'busy' });
  const [round, setRound] = useState(0);
  // An owner link works once, so it waits in the field for the person.
  const [link, setLink] = useState(invite && !isPersonInvitation(invite) ? invite : '');
  const lease = useRef<AbortController | null>(null);
  useEffect(() => {
    const controller = new AbortController();
    lease.current = controller;
    const invited = round === 0 && invite && isPersonInvitation(invite) ? invite : null;
    (invited ? follow(invited, signer, controller.signal) : enter(signer, controller.signal))
      .then(next => { if (!controller.signal.aborted) setView(next); })
      .catch(() => { if (!controller.signal.aborted) setView({ phase: invited ? 'failed' : 'refused' }); });
    return () => controller.abort();
  }, [signer, round, invite]);

  function retry() {
    setView({ phase: 'busy' });
    setRound(round + 1);
  }
  function submit(event: FormEvent) {
    event.preventDefault();
    const signal = lease.current?.signal;
    const text = link.trim();
    if (!signal || !text) return;
    setLink('');
    setView({ phase: 'busy' });
    void follow(identityLink(text) ?? text, signer, signal).catch((): View => ({ phase: 'failed' }))
      .then(next => { if (!signal.aborted) setView(next); });
  }

  if (view.phase === 'owner' && 'call' in view) {
    return <OwnerHome call={view.call} machine={location.host} attach={attach} />;
  }
  if (view.phase === 'member' && 'call' in view) return <MemberHome call={view.call} />;
  if ('prompt' in view) return <Enrollment prompt={view.prompt} onClose={retry} />;
  if (view.phase === 'busy') return <output>Connecting…</output>;
  return <main className="mx-auto flex min-w-0 max-w-2xl flex-col gap-(--layout-md) [overflow-wrap:anywhere]">
    <h1 className="type-navigation-title"><bdi>{location.host}</bdi></h1>
    {view.phase === 'refused' && <>
      <output>Could not sign in. The owner may not have approved this browser yet.</output>
      <Button nativeClick variant="outline" onClick={retry}>Try again</Button>
    </>}
    {view.phase === 'failed' && <output>Could not use this link. Ask for a new one.</output>}
    <form className="flex flex-col gap-(--layout-gap)" onSubmit={submit}>
      <label htmlFor="identity-link">Owner link or invitation</label>
      <Input id="identity-link" type="password" autoComplete="off" value={link}
        onChange={event => setLink(event.target.value)} />
      <Button type="submit" disabled={!link.trim()}>Continue</Button>
    </form>
  </main>;
}
