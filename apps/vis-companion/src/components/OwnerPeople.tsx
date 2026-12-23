import { type ComponentProps, useState, useSyncExternalStore } from 'react';
import { InvitePerson } from './InvitePerson';
import { AppIcon, ChevronIcon, MachineIcon } from './icons';
import { Button } from './ui/button';

type Props = ComponentProps<typeof InvitePerson> & { signal: AbortSignal };

export function OwnerPeople({ access, signal }: Props) {
  const closed = useSyncExternalStore(notify => {
    signal.addEventListener('abort', notify);
    return () => signal.removeEventListener('abort', notify);
  }, () => signal.aborted);
  const [open, setOpen] = useState<Props | null>(null);
  if (open && (closed || open.access !== access || open.signal !== signal)) {
    setOpen(null);
    return null;
  }
  if (closed) return <output>Session unavailable</output>;
  return <div className="mx-auto flex min-w-0 max-w-2xl flex-col gap-(--layout-gap) [overflow-wrap:anywhere]">
    {open ? <InvitePerson access={access} onBack={() => setOpen(null)} /> : <>
      <h1 className="flex items-center gap-(--layout-gap) border-b border-edge px-(--layout-gutter) py-(--layout-md) type-navigation-title">
        <MachineIcon className="size-(--layout-icon)" />
        <bdi>{access.machine}</bdi>
      </h1>
      <Button nativeClick variant="plain" className="rail-list-row session-row-height w-full text-left type-navigation-detail emphasis-label"
        onClick={() => setOpen({ access, signal })}>
        <AppIcon name="users" className="size-(--layout-icon)" />
        People
        <ChevronIcon className="ml-auto size-(--layout-icon)" />
      </Button>
    </>}
  </div>;
}
