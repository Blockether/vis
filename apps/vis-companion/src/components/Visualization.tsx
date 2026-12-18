import { useEffect, useRef, useState } from 'react';
import { fetchArtifact } from '../lib/artifact-fetch';
import { VISUALIZATION_SHELL } from '../lib/visualization';

/** Local controls only. The frame can ask for space but has no app bridge. */
export function Visualization({ name, url, fill = false }: { name: string; url: string; fill?: boolean }) {
  const frame = useRef<HTMLIFrameElement>(null);
  const [page, setPage] = useState<string>();
  const [height, setHeight] = useState(320);

  useEffect(() => {
    let alive = true;
    void fetchArtifact(url)
      .then((response) => response.text())
      .then((html) => {
        if (alive) setPage(VISUALIZATION_SHELL + html);
      })
      .catch(() => {
        if (alive) setPage('');
      });
    const resize = (event: MessageEvent) => {
      if (!frame.current?.contentWindow || event.source !== frame.current.contentWindow) return;
      const next = event.data?.visualHeight;
      if (Number.isFinite(next)) setHeight(Math.max(80, Math.min(720, Math.ceil(next))));
    };
    window.addEventListener('message', resize);
    return () => {
      alive = false;
      window.removeEventListener('message', resize);
    };
  }, [url]);

  if (page === '') return <p role="alert">Could not load preview.</p>;
  return page ? (
    <iframe
      ref={frame}
      title={name}
      sandbox="allow-scripts"
      referrerPolicy="no-referrer"
      loading="lazy"
      srcDoc={page}
      height={height}
      className={fill ? 'min-h-0 w-full flex-1 border-0' : 'block max-h-[75dvh] w-full border-0'}
    />
  ) : null;
}
