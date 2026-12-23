import { useEffect, useState } from 'react';
import type { GatewayClient } from '../lib/gateway';
import { homeifyPath, projectName } from '../lib/path';
import type { Project } from '../lib/wire.generated';
import { ProjectsIcon } from './icons';
import { DropdownMenuItem, DropdownMenuNote, DropdownMenuSeparator } from './ui/dropdown-menu';
import { COMPACT_MENU } from './ui/menu-sizes';
import { SearchInput } from './ui/search-input';

export type ProjectChoice = { id: string; name: string; root: string; note?: string };

function projectChoices(projects: Project[]): ProjectChoice[] {
  const choices = projects.flatMap((p) =>
    typeof p.root === 'string' && p.root && !p.archived_at
      ? [{ id: p.id, name: p.name || projectName(p.root), root: p.root }] : []);
  const names = new Set<string>();
  const duplicates = new Set<string>();
  for (const { name } of choices) {
    if (names.has(name)) duplicates.add(name);
    names.add(name);
  }
  return choices.map((p) => ({ ...p, note: duplicates.has(p.name) ? homeifyPath(p.root) : undefined }));
}

/** The projects of one machine with a search field, as the rows of an open menu. */
export function ProjectList({ client, error, isCurrent, isDisabled, onLoad, onSelect }: {
  client: GatewayClient;
  /** Why the last choice failed. */
  error?: string;
  isCurrent?: (project: ProjectChoice) => boolean;
  isDisabled?: (project: ProjectChoice) => boolean;
  onLoad?: (projects: ProjectChoice[]) => void;
  onSelect: (project: ProjectChoice) => void;
}) {
  const [query, setQuery] = useState('');
  const [projects, setProjects] = useState<ProjectChoice[] | null>(null);
  const [loadError, setLoadError] = useState('');

  useEffect(() => {
    const controller = new AbortController();
    const { signal } = controller;
    void client.listProjectCatalog(signal).then(({ projects }) => {
      if (signal.aborted) return;
      const choices = projectChoices(projects);
      setProjects(choices);
      onLoad?.(choices);
    }).catch((cause: Error) => {
      if (!signal.aborted) setLoadError(cause.message);
    });
    return () => controller.abort();
  }, [client, onLoad]);

  const failure = error || loadError;
  const matches = projects?.filter((p) =>
    `${p.name} ${p.root}`.toLowerCase().includes(query.trim().toLowerCase()));
  return (
    <>
      <SearchInput autoFocus aria-label="Search projects" placeholder="Search projects"
        value={query} onChange={(event) => setQuery(event.target.value)} onClear={() => setQuery('')} />
      <DropdownMenuSeparator className={COMPACT_MENU.separator} />
      <div className="flex min-h-0 flex-col overflow-y-auto overscroll-contain">
        {failure && <DropdownMenuNote role="alert">{failure}</DropdownMenuNote>}
        {!failure && !matches && <DropdownMenuNote>Loading projects…</DropdownMenuNote>}
        {matches?.length === 0 && (
          <DropdownMenuNote>{projects?.length ? 'No projects found' : 'No projects yet. Add a project first.'}</DropdownMenuNote>
        )}
        {matches?.map((p) => (
          <DropdownMenuItem key={p.id} title={p.name} tooltip={p.root}
            note={p.note} aria-label={[p.name, p.note].filter(Boolean).join(' ')}
            className={COMPACT_MENU.item} icon={<ProjectsIcon />} isCurrent={isCurrent?.(p)}
            badge={isCurrent?.(p) ? '✓' : undefined}
            disabled={isDisabled?.(p)} onSelect={() => onSelect(p)} />
        ))}
      </div>
    </>
  );
}
