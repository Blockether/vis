import { useMemo, useSyncExternalStore } from 'react';
import { bindSpaceAgent, type AuthenticatedSpaceAgentChannel } from '../lib/space-agent';
import { SpaceAgent, type SpaceAgentProps } from './SpaceAgent';

interface SpaceAgentPanelProps {
  channel: AuthenticatedSpaceAgentChannel;
  // Labels are local data keyed by IDs, never taken from an offer or review.
  labels: ReadonlyMap<string, string>;
  file?: NonNullable<SpaceAgentProps['file']> & { space: string };
}

const disconnected = () => null;

export function SpaceAgentPanel({ channel, labels, file }: SpaceAgentPanelProps) {
  const { current, subscribe } = useMemo(() => ({
    current: () => channel.current(),
    subscribe: (listener: () => void) => channel.subscribe(listener),
  }), [channel]);
  const pin = useSyncExternalStore(subscribe, current, disconnected);
  const view = bindSpaceAgent(channel, pin);
  if (!view) return null;

  const bound = view.role === 'member' ? view.offer : view.review;
  const { scope, space, agent } = bound;
  const audience = bound.audience.map(id => ({ id, label: labels.get(id) ?? id }));
  const context = { scope, space, agent, audience, agentLabel: labels.get(agent) ?? agent };
  const entries = view.entries.map(entry => ({ ...entry, kind: 'agent' as const }));
  const ownerReview = view.role === 'owner' ? { ...context, ticket: view.review.ticket, body: view.review.body } : undefined;
  const message = view.role === 'member' ? view.offer.message : undefined;
  const reviewedFile = message !== undefined && file?.scope === scope && file.space === space &&
    file.message === message && file.label.trim() !== '' ? file : undefined;

  return <SpaceAgent key={view.revision} context={context} port={view.port}
    access={view.role === 'member'
      ? { role: 'member', fileRequired: message !== undefined, sent: view.sent() }
      : { role: 'owner', sent: view.sent() }}
    file={reviewedFile} ownerReview={ownerReview} history={{ scope, entries }} />;
}
