import { type ComponentProps, useEffect, useState } from 'react';
import type { Call } from '../lib/identity-client';
import { councilAccess, councilLinks, type Attach } from '../lib/identity-council';
import { ownerDevices } from '../lib/identity-devices';
import type { Decide } from '../lib/people-decisions';
import { invitations, people, projects, projectShare, removePerson } from '../lib/identity-people';
import { CouncilAttachments } from './CouncilAttachments';
import { InvitePerson } from './InvitePerson';
import { OwnerDevices } from './OwnerDevices';
import { ProjectSharing } from './ProjectSharing';
import { RemoveMember } from './RemoveMember';
import { Button } from './ui/button';

type Props = {
  call: Call;
  machine: string;
  attach: Attach;
  module: WebAssembly.Module;
  decide?: Decide;
  decisionPending?: boolean;
  lastDecision?: object;
};
type Member = {
  human: string;
  name: string;
  removal: ComponentProps<typeof RemoveMember>['access'];
  shares: { project: string; access: ComponentProps<typeof ProjectSharing>['access'] }[];
  links: { session: string; access: ComponentProps<typeof CouncilAttachments>['access'] }[];
};

/** Each access keeps its identity until the next load, because its view keeps state. */
async function load({ call, attach }: Pick<Props, 'call' | 'attach'>): Promise<Member[]> {
  const [everyone, { projects: owned, shares }, links] = await Promise.all([
    people(call), projects(call), councilLinks(call),
  ]);
  return Promise.all(everyone.filter(({ role }) => role === 'Member').map(async ({ human, name: signed }) => {
    const name = signed ?? `Member ${human.slice(0, 8)}`;
    return {
      human, name,
      removal: { person: signed, human, role: 'Member', surface: 'Browser', remove: id => removePerson(call, id) },
      shares: owned.map(project => ({
        project: project.id,
        access: {
          project: project.name, person: name,
          shared: shares.some(share => share.human === human && share.project === project.id),
          files: shares.some(share => share.human === human && share.project === project.id && share.files),
          ...projectShare(call, human, project.id),
        },
      })),
      links: await Promise.all(links.filter(link => link.human === human).map(async link => {
        const access = councilAccess(call, link, name, attach);
        return { session: link.session, access: { ...access, joined: await access.resume() } };
      })),
    };
  }));
}

/** What the gateway owner manages: people, their read-only projects and Council links. */
export function OwnerHome(props: Props) {
  const { call, machine, attach, module, decide, decisionPending, lastDecision } = props;
  const [invite, setInvite] = useState<ComponentProps<typeof InvitePerson>['access'] | null>(null);
  const [devices, setDevices] = useState<ComponentProps<typeof OwnerDevices>['access'] | null>(null);
  const [round, setRound] = useState(0);
  const [members, setMembers] = useState<Member[] | 'failed'>();
  useEffect(() => {
    let current = true;
    void load({ call, attach }).then(
      next => { if (current) setMembers(next); },
      () => { if (current) setMembers('failed'); },
    );
    return () => { current = false; };
  }, [call, attach, round, lastDecision]);
  function refresh() {
    setMembers(undefined);
    setRound(round + 1);
  }
  function invitePerson() {
    const access = invitations(call, machine);
    setInvite(decide ? { ...access, decide: (request, allow) => decide(allow ? 'member approval' : 'member decline',
      next => invitations(next, machine).decide(request, allow)) } : access);
  }
  function manageDevices() {
    const access = ownerDevices(call, module);
    setDevices(decide ? { ...access, approve: shown => decide('device approval',
      next => ownerDevices(next, module).approve(shown)) } : access);
  }
  if (invite) return <InvitePerson access={invite} onBack={() => { setInvite(null); refresh(); }} />;
  if (devices) return <OwnerDevices access={devices} decisionPending={decisionPending} onBack={() => setDevices(null)} />;
  return <div className="flex min-w-0 flex-col gap-(--layout-lg) [overflow-wrap:anywhere]">
    <h2 className="type-navigation-title"><bdi>{machine}</bdi></h2>
    <div className="flex flex-wrap gap-(--layout-gap)">
      <Button nativeClick disabled={decisionPending} onClick={invitePerson}>Invite person</Button>
      <Button nativeClick variant="outline" disabled={decisionPending} onClick={manageDevices}>My devices</Button>
      <Button nativeClick variant="outline" disabled={!members} onClick={refresh}>Refresh</Button>
    </div>
    {!members && <output>Loading people…</output>}
    {members === 'failed' && <output>Could not load people. Try Refresh.</output>}
    {Array.isArray(members) && !members.length && <p>No other people yet</p>}
    {Array.isArray(members) && members.map(member => (
      <section key={member.human} aria-label={member.name} className="flex flex-col gap-(--layout-gap) border-t border-edge pt-(--layout-md)">
        <RemoveMember access={member.removal} />
        {member.shares.map(({ project, access }) => <ProjectSharing key={project} access={access} />)}
        {member.links.map(({ session, access }) => <CouncilAttachments key={session} access={access} />)}
      </section>
    ))}
  </div>;
}
