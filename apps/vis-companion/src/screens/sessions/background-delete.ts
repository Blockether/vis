import { useEffect, useSyncExternalStore } from 'react';
import { projectPath, type ProjectGroupView } from '../../lib/fleet';
import { GatewayError } from '../../lib/gateway';
import type { SessionNotice } from '../../lib/notification';
import type { Session } from '../../lib/wire.generated';
import type { Notices } from '../../lib/use-notices';
import { deleteInOrder } from './delete-in-order';

type Project = Pick<ProjectGroupView, 'projectId' | 'root'>;
type Removal = {
  base: string;
  sessions: Set<string>;
  projects: Project[];
};

// The list can unmount while a request is running. Keep only the identities here.
// The gateway drops saved rows and drafts only after it accepts a delete.
let active: Removal[] = [];
const listeners = new Set<() => void>();
const notices: SessionNotice[] = [];
let nextNotice = 0;

function publish(next: Removal[]) {
  active = next;
  for (const listener of listeners) listener();
}

function subscribe(listener: () => void) {
  listeners.add(listener);
  return () => { listeners.delete(listener); };
}

export function useRemovals() {
  return useSyncExternalStore(subscribe, () => active);
}

export function useRemovalNotices({ push }: Notices) {
  useEffect(() => {
    const deliver = () => {
      for (const notice of notices.splice(0)) push(notice);
    };
    deliver();
    return subscribe(deliver);
  }, [push]);
}

export function hidesSession(removals: Removal[], base: string, row: Session) {
  return removals.some((job) => job.base === base && (
    job.sessions.has(row.id) || job.projects.some(({ projectId, root }) =>
      projectId && row.project_id ? projectId === row.project_id : root === projectPath(row),
    )
  ));
}

export function hidesProject(removals: Removal[], base: string, group: Project) {
  return removals.some((job) => job.base === base && job.projects.some(({ projectId, root }) =>
    projectId ? projectId === group.projectId : root === group.root,
  ));
}

export function removeInBackground<T extends string | Project>(
  base: string,
  items: T[],
  remove: (item: T) => Promise<unknown>,
  title?: string | null,
) {
  const job: Removal = { base, sessions: new Set(), projects: [] };
  for (const item of items) {
    if (typeof item === 'string') job.sessions.add(item);
    else job.projects.push({ root: item.root, projectId: item.projectId });
  }
  publish([...active, job]);
  const noun = job.projects.length ? 'project' : 'session';
  const target = items.length > 1 ? `${items.length} ${noun}s` : title ? `${noun} “${title}”` : noun;
  void deleteInOrder(items, remove).then(({ kept, firstError }) => {
    const busy = firstError instanceof GatewayError &&
      (firstError.body as { error?: { type?: string } } | null)?.error?.type === 'session-busy';
    const failure = items.length === 1
      ? `Could not delete ${target}.`
      : `${kept.length} of ${target} could not be deleted.`;
    notices.push({
      id: `delete-${++nextNotice}`,
      kind: kept.length ? 'err' : 'ok',
      text: kept.length
        ? failure + (busy ? ' A session is still active.' : '')
        : `Deleted ${target}.`,
    });
    publish(active.filter((other) => other !== job));
  });
}
