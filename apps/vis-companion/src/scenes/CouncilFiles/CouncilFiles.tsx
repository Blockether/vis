import { useEffect, useState } from 'react';
import type { Call } from '@/lib/identity-client';
import { councilFile, councilFiles, type SentFile } from '@/lib/identity-council';
import { Button } from '@/components/Button';

const stamp = new Intl.DateTimeFormat('en-GB', { dateStyle: 'medium', timeStyle: 'short', hourCycle: 'h23' });

/** The files that both people of one joined link sent. */
export function CouncilFiles({ call, session }: { call: Call; session: string }) {
  const [files, setFiles] = useState<SentFile[] | null>();
  const [open, setOpen] = useState<{ id: number; text: string | null }>();
  useEffect(() => {
    let live = true;
    councilFiles(call, session).then(
      next => { if (live) setFiles(next); },
      () => { if (live) setFiles(null); },
    );
    return () => { live = false; };
  }, [call, session]);

  function show(id: number) {
    if (open?.id === id) return setOpen(undefined);
    void councilFile(call, session, id).catch(() => null).then(text => setOpen({ id, text }));
  }

  if (files === null) return <output>Files unavailable</output>;
  if (!files?.length) return null;
  return <section aria-label="Files" className="grid gap-(--layout-gap)">
    <h4>Files</h4>
    <ul>
      {files.map(({ id, name, sentAt, mine }) => (
        <li key={id}>
          <Button variant="plain" aria-expanded={open?.id === id} className="min-h-(--layout-touch-target) w-full text-left"
            onClick={() => show(id)}>
            {mine ? 'Sent' : 'Received'} · {stamp.format(sentAt)} · <bdi>{name}</bdi>
          </Button>
          {open?.id === id && (open.text === null
            ? <output>File unavailable</output>
            : <pre aria-label={name} className="overflow-x-auto whitespace-pre-wrap">{open.text}</pre>)}
        </li>
      ))}
    </ul>
  </section>;
}
