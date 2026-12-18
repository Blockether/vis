import { useEffect, useRef, useState } from 'react';
import { fetchArtifact } from '../lib/artifact-fetch';
import { VISUALIZATION_SHELL } from '../lib/visualization';

import { Button } from '@/components/ui/button';
import { Text } from '@/components/ui/text';
import { isVisualControls, type VisualControls } from '../lib/visualization-settings';
import { VisualizationControls } from './VisualizationControls';
import { FullScreenIcon } from './icons';

export function VisualizationPreview({ url, failed, open }: {
  url: string | null;
  failed: boolean;
  open: () => void;
}) {
  return (
    <div className="relative min-w-0">
      {failed || !url ? (
        <Text as="p" variant="description" className="p-3">
          {failed ? 'Cannot load visualization.' : 'Loading visualization…'}
        </Text>
      ) : (
        <Visualization key={url} name="Visualization" url={url} />
      )}
      <Button
        variant="ghost"
        size="icon"
        className="absolute right-0 top-0 flex size-11 items-center justify-center"
        aria-label="Expand visualization"
        title="Expand visualization"
        onClick={open}
      >
        <FullScreenIcon className="size-4" />
      </Button>
    </div>
  );
}

/** Only preview height and local design controls cross the sandbox boundary. */
export function Visualization({ name, url, fill = false }: { name: string; url: string; fill?: boolean }) {
  const frame = useRef<HTMLIFrameElement>(null);
  const [page, setPage] = useState<string>();
  const [controls, setControls] = useState<VisualControls>();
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
    const receive = (event: MessageEvent) => {
      if (!frame.current?.contentWindow || event.source !== frame.current.contentWindow) return;
      if (isVisualControls(event.data?.visualControls)) setControls(event.data.visualControls);
      const next = event.data?.visualHeight;
      if (Number.isFinite(next)) setHeight(Math.max(80, Math.min(720, Math.ceil(next))));
    };
    window.addEventListener('message', receive);
    return () => {
      alive = false;
      window.removeEventListener('message', receive);
    };
  }, [url]);

  if (page === '') return <p role="alert">Could not load preview.</p>;
  return page ? (
    <>
      {controls && <VisualizationControls view={controls} inline={!fill}
        edit={visualEdit => frame.current?.contentWindow?.postMessage({ visualEdit }, '*')} />}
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
    </>
  ) : null;
}
