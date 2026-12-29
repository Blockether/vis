import { useMemo, useSyncExternalStore } from 'react';
import type { SpaceAudience } from './identity-chat';
import { bindSpaceAgent } from './space-agent';
import type { AgentAddress, AgentDirectory, AgentRoster } from './space-agent-directory';

const disconnected = () => null;

export function useRoster(directory: AgentDirectory | undefined, space: string, audience?: string) {
  const store = useMemo(() => ({
    subscribe: (listener: () => void) => directory?.subscribe(listener) ?? (() => {}),
    current: () => directory?.current() ?? null,
  }), [directory]);
  const roster = useSyncExternalStore(store.subscribe, store.current, disconnected);
  return roster?.space === space && roster.audience === audience ? roster : undefined;
}

export interface AgentChoice {
  name: string;
  address: AgentAddress;
  roster: AgentRoster;
}

export function choices(roster?: AgentRoster, members?: SpaceAudience): AgentChoice[] {
  if (!members || !roster) return [];
  const candidates = roster.agents.flatMap(address => {
    const { channel, pin, person, alias } = address;
    const owner = members.people.find(member => !member.mine && member.id === person);
    if (!owner || pin.binding.space !== roster.space || pin.binding.audience.length !== members.people.length) return [];
    const view = bindSpaceAgent(channel, pin);
    if (view?.role !== 'member' || view.offer.message !== undefined || view.sent()) return [];
    return [{ name: `${owner.name}/${alias}`, address, roster }];
  });
  return candidates.filter(({ name }) => candidates.filter(item => item.name.toLowerCase() === name.toLowerCase()).length === 1 &&
    members.people.every(person => person.name.toLowerCase() !== name.toLowerCase()));
}