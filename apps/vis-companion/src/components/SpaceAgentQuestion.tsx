import { useMemo, useRef, useState, useSyncExternalStore } from 'react';
import { bindSpaceAgent, isSpaceAgentQuestion } from '../lib/space-agent';
import type { AgentChoice } from '../lib/space-agent-choices';
import { Button } from './ui/button';
import { audienceClass, composerClass } from './space-composer';
import { Textarea } from './ui/textarea';

const disconnected = () => null;

export function SpaceAgentQuestion({ choice, current, close }: {
  choice: AgentChoice;
  current: boolean;
  close: (used: boolean) => void;
}) {
  const { address: { channel, pin }, name } = choice;
  const [question, setQuestion] = useState('');
  const [status, setStatus] = useState<'pending' | 'accepted' | 'unknown'>();
  const lock = useRef(false);
  const store = useMemo(() => ({
    subscribe: (listener: () => void) => channel.subscribe(listener), current: () => channel.current(),
  }), [channel]);
  const active = useSyncExternalStore(store.subscribe, store.current, disconnected);
  const valid = current && active === pin;
  const ready = valid && !status && isSpaceAgentQuestion(question);
  async function send() {
    if (!ready || lock.current) return;
    const view = bindSpaceAgent(channel, pin);
    if (view?.role !== 'member' || view.sent() || view.offer.message !== undefined) return;
    const { scope, space, agent } = view.offer;
    lock.current = true;
    setStatus('pending');
    try {
      await view.port.ask({ scope, space, agent, question });
      setStatus('accepted');
      setQuestion('');
    } catch { setStatus('unknown'); }
  }
  return <form className={composerClass}
    onSubmit={event => { event.preventDefault(); void send(); }}>
    <label className="flex min-w-0 flex-col gap-(--layout-xs)">
      <bdi className="type-label-compact text-accent-ink">Question for @{name}</bdi>
      <Textarea placeholder="Ask a question" dir="auto" autoGrow autoFocus disabled={!valid || !!status} value={question} onChange={event => setQuestion(event.target.value)} />
    </label>
    <p className={audienceClass}>Only the agent gets your question. Everyone in this Space can see replies it publishes.</p>
    {!valid && !status && <p role="alert">Agent access changed. Choose the agent again.</p>}
    {status === 'accepted' && <p role="status">Question accepted.</p>}
    {status === 'unknown' && <p role="alert">Delivery unknown. Check before sending another question.</p>}
    <div className="flex flex-wrap gap-(--layout-sm)">
      <Button type="submit" disabled={!ready}>{status === 'pending' ? 'Sending…' : 'Send question'}</Button>
      <Button type="button" variant="ghost" disabled={status === 'pending'} onClick={() => close(lock.current)}>Back to chat</Button>
    </div>
  </form>;
}
