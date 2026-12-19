import { useContext, useEffect, useMemo, useRef, useState } from 'react';
import { designPrompt, previewEdits, PreviewEdits, VisualizationPrompt } from '../lib/visualization-prompt';
import { useBackLayer } from '../lib/edge-back';
import { fetchArtifact } from '../lib/artifact-fetch';
import { VISUALIZATION_SHELL } from '../lib/visualization';

import { VisualizationComment } from './VisualizationComment';
import { isVisualPick, type VisualPick } from '../lib/visualization-selection';
import { Text } from '@/components/ui/text';
import { isVisualControls, type VisualControls } from '../lib/visualization-settings';
import { VisualizationControls } from './VisualizationControls';

const emptyView: VisualControls = { variants: [], active: 0, groups: [] };

export function VisualizationPreview({ url, failed, open, source }: {
  source: string;
  url: string | null;
  failed: boolean;
  open: () => void;
}) {
  return (
    <div className="min-w-0">
      {failed || !url ? (
        <Text as="p" variant="description" className="p-3">
          {failed ? 'Cannot load visualization.' : 'Loading visualization…'}
        </Text>
      ) : (
        <Visualization key={url} expand={open} source={source} name="Visualization" url={url} />
      )}
    </div>
  );
}

export function Visualization({ name, url, source = name, fill = false, expand, onClose }: {
  name: string;
  source?: string;
  url: string;
  fill?: boolean;
  expand?: () => void;
  onClose?: () => void;
}) {
  const prepare = useContext(VisualizationPrompt);
  const shared = useContext(PreviewEdits);
  const edits = useMemo(() => shared ?? previewEdits(), [shared]);
  const frame = useRef<HTMLIFrameElement>(null);
  const [page, setPage] = useState<string>();
  const [controls, setControls] = useState<VisualControls>();
  const [picking, setPicking] = useState(false);
  const [allPicks, setPicks] = useState<VisualPick[]>([]);
  const variant = controls?.active ?? 0;
  const picks = useMemo(() => allPicks.filter(pick => pick.variant === variant), [allPicks, variant]);
  const [editor, setEditor] = useState<{path: string; frame: HTMLIFrameElement; box: {left: number; top: number; bottom: number}}>();
  const current = picks.find(pick => pick.path === editor?.path);
  const [height, setHeight] = useState(320);
  useBackLayer(picking ? () => setPicking(false) : null);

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
      if (isVisualControls(event.data?.visualControls)) {
        setControls(event.data.visualControls);
      }
      const next = event.data?.visualHeight;
      if (Number.isFinite(next)) setHeight(Math.max(80, Math.min(fill ? 12000 : 720, Math.ceil(next))));
    };
    window.addEventListener('message', receive);
    return () => {
      alive = false;
      window.removeEventListener('message', receive);
    };
  }, [url, fill]);

  const ready = !!controls;
  useEffect(() => {
    const target = frame.current?.contentWindow;
    if (target && ready) return edits.connect(target, setPicks);
  }, [ready, edits]);

  useEffect(() => {
    const element = frame.current;
    if (!element || !ready) return;
    const accent = getComputedStyle(element).getPropertyValue('--color-accent-ink');
    element.contentWindow?.postMessage({
      visualPicking: picking, accent, paths: picks.map(pick => pick.path),
      limit: 12 - allPicks.length + picks.length,
    }, '*');
  }, [ready, picking, picks, allPicks.length]);

  useEffect(() => {
    const element = frame.current;
    const target = element?.contentWindow;
    if (!target || !ready || !picking) return;
    const receive = (event: MessageEvent) => {
      if (event.source !== target) return;
      if (event.data?.exitPicking === true) setPicking(false);
      if (event.data?.closeVisualComment === true) setEditor(undefined);
      const pick = event.data?.visualPick;
      if (!isVisualPick(pick)) return;
      const {label, path, box} = pick;
      if (!picks.some(item => item.path === path)) {
        if (allPicks.length >= 12) return;
        edits.edit({variant, label, path, comment: ''});
      }
      setEditor({path, frame: element, box});
    };
    window.addEventListener('message', receive);
    return () => {
      window.removeEventListener('message', receive);
    };
  }, [ready, picking, variant, picks, allPicks.length, edits]);

  useEffect(() => () => setEditor(undefined), [picking, variant]);

  if (page === '') return <p role="alert">Could not load preview.</p>;
  return page ? (
    <div className={fill ? 'flex min-h-0 flex-1 flex-col items-center overflow-hidden pb-[env(safe-area-inset-bottom)]' : 'contents'}>
      <div className={fill ? 'flex min-h-0 w-full flex-1 flex-col overflow-auto overscroll-contain' : 'contents'}>
        <iframe
          ref={frame}
          title={name}
          sandbox="allow-scripts"
          referrerPolicy="no-referrer"
          loading="lazy"
          srcDoc={page}
          height={height}
          className={fill ? 'my-auto block w-full shrink-0 border-0' : 'block max-h-[75dvh] w-full border-0'}
        />
      </div>
      {editor && current && (
        <VisualizationComment key={current.path} pick={current} frame={editor.frame} box={editor.box}
          close={() => setEditor(undefined)}
          change={comment => edits.edit({...current, comment})}
          remove={() => {
            edits.edit({variant, path: current.path, remove: true});
            setEditor(undefined);
          }} />
      )}
      <VisualizationControls view={controls ?? emptyView} expand={expand}
        picking={picking} picks={picks} togglePicking={() => setPicking(!picking)}
        edit={edits.edit}
        prepare={prepare && controls ? () => {
          const name = controls.variants[controls.active] || source.replace(/\.visualize\.html$/, '');
          const label = picks.length ? picks.map(pick => pick.label).join(', ') : name;
          prepare(designPrompt(source, controls, picks), label);
          setPicking(false);
          onClose?.();
        } : undefined} />
    </div>
  ) : null;
}
