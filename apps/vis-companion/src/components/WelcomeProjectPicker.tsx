import { useEffect, useRef, useState } from 'react';
import { menuPosition } from '../lib/anchored-menu';
import type { GatewayClient } from '../lib/gateway';
import { homeifyPath, projectName } from '../lib/path';
import type { Project, Session } from '../lib/types';
import { CheckIcon, CloseIcon, PlusIcon, ProjectsIcon } from './icons';
import { ProjectFolderSheet } from './ProjectFolderSheet';
import { DropdownMenuItem, DropdownMenuNote, DropdownMenuSeparator } from './ui/dropdown-menu';
import { dropdownSurface } from './ui/dropdown-menu-variants';
import { COMPACT_MENU, PANEL_SIZES } from './ui/menu-sizes';
import { Popover, PopoverContent } from './ui/popover';
import { ButtonBase } from './ui/button';
import { SearchInput } from './ui/search-input';

type Choice = { id: string; name: string; root: string; note?: string };

function projectChoices(projects: Project[]) {
  const choices = projects.flatMap((p) =>
    typeof p.root === 'string' && p.root && !p.archived_at && !p.archived
      ? [{ id: p.id, name: p.name || projectName(p.root), root: p.root }] : []);
  const names = new Set<string>();
  const duplicates = new Set<string>();
  for (const { name } of choices) {
    if (names.has(name)) duplicates.add(name);
    names.add(name);
  }
  return choices.map((p) => ({ ...p, note: duplicates.has(p.name) ? homeifyPath(p.root) : undefined }));
}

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
  const [query, setQuery] = useState('');
  const [projects, setProjects] = useState<Choice[] | null>(null);
  const [error, setError] = useState('');
  const [saving, setSaving] = useState(false);
  const root = session.root?.replace(/\/+$/, '');
  const name = headingName(session);
  const loose = !name;

  useEffect(() => {
    if (panel !== 'menu') return;
    const controller = new AbortController();
    const { signal } = controller;
    void client.listProjectCatalog(signal).then(({ projects }) => {
      if (signal.aborted) return;
      setProjects(projectChoices(projects));
    }).catch((cause: Error) => {
      if (!signal.aborted) setError(cause.message);
    });
    return () => controller.abort();
  }, [client, panel]);

  function close() {
    setPanel(null);
    trigger.current?.focus();
  }

  async function select(project: Choice | null) {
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
  const matches = projects?.filter((p) =>
    `${p.name} ${p.root}`.toLowerCase().includes(query.trim().toLowerCase()));
  const current = (p: Choice) => session.project_id === p.id ||
    (session.project_id === undefined && root === p.root);
  return (
    <>
      <h2 className="type-page emphasis-heading text-balance text-dialog-foreground"
        aria-label={loose ? "What's next?" : `What's next in ${name}?`}>
        {!loose && "What's next in "}
        <ButtonBase ref={trigger} type="button" aria-haspopup="dialog" aria-expanded={!!panel}
          data-project-name=""
          className="cursor-pointer underline decoration-brand-yellow decoration-4 underline-offset-4 [text-decoration-skip-ink:none] hover:text-accent-ink"
          onClick={(event) => {
            setAnchor(event.currentTarget.getBoundingClientRect());
            setQuery('');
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
          <SearchInput autoFocus aria-label="Search projects" placeholder="Search projects"
            value={query} onChange={(event) => setQuery(event.target.value)} onClear={() => setQuery('')} />
          <DropdownMenuSeparator className={COMPACT_MENU.separator} />
          <div className="flex min-h-0 flex-col overflow-y-auto overscroll-contain">
            {error && <DropdownMenuNote role="alert">{error}</DropdownMenuNote>}
            {!error && !matches && <DropdownMenuNote>Loading projects…</DropdownMenuNote>}
            {matches?.length === 0 && <DropdownMenuNote>No projects found</DropdownMenuNote>}
            {matches?.map((p) => (
              <DropdownMenuItem key={p.id} title={p.name} tooltip={p.root}
                note={p.note} aria-label={[p.name, p.note].filter(Boolean).join(' ')}
                className={COMPACT_MENU.item} icon={<ProjectsIcon />} isCurrent={current(p)}
                badge={current(p) ? '✓' : undefined}
                disabled={saving} onSelect={() => current(p) ? close() : void select(p)} />
            ))}
          </div>
          <DropdownMenuSeparator className={COMPACT_MENU.separator} />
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
