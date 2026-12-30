import { useEffect, useRef, useState } from 'react';

import { artifactShareVerb, shareArtifact } from '@/lib/artifact-share';
import { Refused, type Call } from '@/lib/identity-client';
import { projectFiles } from '@/lib/identity-people';
import { Button } from '@/components/Button/Button';
import { SearchInput } from '@/components/SearchInput/SearchInput';

/** Find, read and save files of a project that is shared read-only. */
export function ProjectFiles({ call, project }: { call: Call; project: string }) {
  const [query, setQuery] = useState('');
  const [found, setFound] = useState<{ paths: string[]; more: boolean } | null>();
  const [open, setOpen] = useState<{ path: string; text: string | null }>();
  const [notice, setNotice] = useState('');
  // Only the last request can change the screen.
  const last = useRef(0);
  const asked = useRef('');
  const files = projectFiles(call, project);

  useEffect(() => () => { last.current += 1; }, []);

  function start() {
    const id = last.current + 1;
    last.current = id;
    setNotice('');
    return () => id === last.current;
  }

  async function list(text: string, live: () => boolean) {
    // The old count may not hold any more.
    setFound(old => old && { ...old, more: false });
    const next = await files.search(text).catch((error: unknown) => {
      if (live()) setNotice(error instanceof Refused
        ? 'File access denied. Ask the owner to check “Share files…” for this project. File access expires when the gateway restarts.'
        : 'Could not search files. Check your connection and try again.');
      return null;
    });
    if (live()) setFound(next);
    return next;
  }

  function search() {
    const text = query.trim();
    if (!text) return;
    asked.current = text;
    setFound(undefined);
    setOpen(undefined);
    void list(text, start());
  }

  // A refusal can mean that the share ended, so each one reads the list again.
  async function show(path: string) {
    const live = start();
    setOpen(undefined);
    const text = await files.preview(path).catch(() => null);
    if (!live()) return;
    if (text === null && !(await list(asked.current, live))?.paths.includes(path)) return;
    if (live()) setOpen({ path, text });
  }

  async function save(path: string) {
    const live = start();
    const blob = await files.download(path).catch(() => null);
    if (!live()) return;
    if (!blob) {
      setOpen(undefined);
      if (await list(asked.current, live) && live()) setNotice('File unavailable');
      return;
    }
    const name = path.slice(path.lastIndexOf('/') + 1);
    const result = await shareArtifact(blob, name, blob.type, { noun: 'File', dialogTitle: 'Share file' })
      .catch(() => 'Could not save the file');
    if (live()) setNotice(result);
  }

  return <section aria-label="Files" className="grid min-w-0 content-start gap-(--layout-md)">
    <h2 className="type-navigation-title">Files</h2>
    <form onSubmit={event => { event.preventDefault(); search(); }}>
      <SearchInput aria-label="Find files" placeholder="Find files" value={query}
        onChange={event => setQuery(event.target.value)} onClear={() => setQuery('')} />
    </form>
    {found?.paths.length === 0 && <p>No files found</p>}
    {!!found?.paths.length && <ul>
      {found.paths.map(path => (
        <li key={path}>
          <Button variant="plain" aria-pressed={open?.path === path}
            className="min-h-11 w-full text-left mouse:min-h-8 mouse:hover:bg-hover" onClick={() => { void show(path); }}>
            <bdi className="truncate">{path}</bdi>
          </Button>
        </li>
      ))}
    </ul>}
    {found?.more && <p>More files match. Narrow your search.</p>}
    {open && <section aria-label="File" className="grid min-w-0 gap-(--layout-gap)">
      <h3><bdi>{open.path}</bdi></h3>
      {open.text === null
        ? <output>No preview</output>
        : <pre aria-label="File preview" className="overflow-x-auto whitespace-pre-wrap">{open.text}</pre>}
      <Button onClick={() => { void save(open.path); }}>{artifactShareVerb(open.path)}</Button>
    </section>}
    {notice && <output>{notice}</output>}
  </section>;
}
