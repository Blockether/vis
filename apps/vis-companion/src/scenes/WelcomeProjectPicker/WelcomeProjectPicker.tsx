import { Separator } from '@/components/Separator/Separator';
import { useRef, useState } from 'react';
import { menuPosition } from '@/lib/anchored-menu';
import type { GatewayClient } from '@/lib/gateway';
import { homeifyPath, projectName } from '@/lib/path';
import type { Session } from '@/lib/wire.generated';
import { CheckIcon, CloseIcon, PlusIcon } from '@/components/Icons/Icons';
import { ProjectList, type ProjectChoice } from '@/scenes/ProjectList/ProjectList';
import { ProjectFolderSheet } from '@/scenes/ProjectFolderSheet/ProjectFolderSheet';
import { DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';
import { dropdownSurface } from '@/components/DropdownMenu/dropdown-menu-variants';
import { COMPACT_MENU, PANEL_SIZES } from '@/lib/ui/menu-sizes';
import { Popover, PopoverContent } from '@/components/Popover/Popover';
import { ButtonBase } from '@/components/Button/Button';

function headingName(session: Session) {
  if (session.project_id === null) return '';
  return session.project_name || projectName(session.root);
}

export function WelcomeProjectPicker({ client, session, onChange }: {
  client: GatewayClient;
  session: Session;
  onChange: (session: Session) => void;
}) {
  const trigger = useRef<HTMLButtonElement>(null);
  const [panel, setPanel] = useState<'menu' | 'add' | null>(null);
  const [anchor, setAnchor] = useState<DOMRect | null>(null);
  const [projects, setProjects] = useState<ProjectChoice[] | null>(null);
  const [error, setError] = useState('');
  const [saving, setSaving] = useState(false);
  const root = session.root?.replace(/\/+$/, '');
  const name = headingName(session);
  const loose = !name;

  function close() {
    setPanel(null);
    trigger.current?.focus();
  }

  async function select(project: ProjectChoice | null) {
    setSaving(true);
    await client.switchSessionProject(session.id, project?.root ?? null, project?.id ?? null)
      .then((updated) => {
        onChange(updated);
        close();
      }, (cause: Error) => {
        const updated = client.cachedSession(session.id);
        if (updated) onChange(updated);
        setError(cause.message);
      }).finally(() => setSaving(false));
  }

  const menuAnchor = anchor && {
    top: anchor.top, bottom: anchor.bottom, right: anchor.left + PANEL_SIZES.menu.width / 2,
  };
  const current = (p: ProjectChoice) => session.project_id === p.id ||
    (session.project_id === undefined && root === p.root);
  return (
    <>
      <h2 className="type-head emphasis-heading text-balance text-dialog-foreground"
        aria-label={loose ? "What's next?" : `What's next in ${name}?`}>
        {!loose && "What's next in "}
        <ButtonBase ref={trigger} type="button" aria-haspopup="dialog" aria-expanded={!!panel}
          data-project-name=""
          className="cursor-pointer underline decoration-brand-yellow decoration-4 underline-offset-4 [text-decoration-skip-ink:none] hover:text-accent-ink"
          onClick={(event) => {
            setAnchor(event.currentTarget.getBoundingClientRect());
            setProjects(null);
            setError('');
            setPanel('menu');
          }}>
          {loose ? "What's next?" : name}
        </ButtonBase>{!loose && '?'}
      </h2>
      <Popover open={panel === 'menu'} onOpenChange={() => { if (!saving) close(); }}>
        <PopoverContent size="menu" label="Switch project" className={dropdownSurface}
          at={menuPosition(menuAnchor, PANEL_SIZES.menu.width)}
          onKeyDown={(event) => {
            if (event.key === 'Escape' && !saving) {
              event.stopPropagation();
              close();
            }
          }}>
          <ProjectList client={client} error={error} isCurrent={current} isDisabled={() => saving}
            onLoad={setProjects} onSelect={(p) => current(p) ? close() : void select(p)} />
          <Separator orientation="horizontal" />
          <DropdownMenuItem className={COMPACT_MENU.item} title="New project" icon={<PlusIcon />}
            disabled={saving} onSelect={() => setPanel('add')} />
          <DropdownMenuItem className={COMPACT_MENU.item} title="Don't work in a project"
            hint={root ? `Keep working in ${homeifyPath(root)}` : undefined}
            icon={loose ? <CheckIcon /> : <CloseIcon />} disabled={saving}
            onSelect={() => loose ? close() : void select(null)} />
        </PopoverContent>
      </Popover>
      {panel === 'add' && (
        <ProjectFolderSheet label={new URL(client.base, window.location.href).hostname} mode="add"
          at={menuPosition(anchor, PANEL_SIZES.browse.width)} client={client}
          startAt={session.root ?? null} knownRoots={new Set(projects?.map((p) => p.root))}
          onCancel={close} onChoose={async (path) => {
            const project = await client.ensureProject(path);
            onChange(await client.switchSessionProject(session.id, path, project.id));
            close();
          }} />
      )}
    </>
  );
}
