import { useContext, useEffect, useRef, useState } from 'react';
import { designPrompt, PreviewEdits, VisualizationPrompt } from '../lib/visualization-prompt';
import { useBackLayer } from '../lib/edge-back';
import { fetchArtifact } from '../lib/artifact-fetch';
import { VISUALIZATION_SHELL } from '../lib/visualization';

import { menuPosition, type MenuPosition } from '../lib/anchored-menu';
import { MENU_WIDTH } from './ui/menu-sizes';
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
  const frame = useRef<HTMLIFrameElement>(null);
  const [page, setPage] = useState<string>();
  const [controls, setControls] = useState<VisualControls>();
  const [picking, setPicking] = useState(false);
  const [picks, setPicks] = useState<VisualPick[]>([]);
  const [editor, setEditor] = useState<{id: number; at: MenuPosition}>();
  const current = picks.find(pick => pick.id === editor?.id);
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
    if (target && ready) return shared?.connect(target);
  }, [ready, shared]);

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
      const {id, label, path, box} = pick;
      const rect = element.getBoundingClientRect();
      const clampY = (y: number) => Math.max(0, Math.min(window.innerHeight, rect.top + y));
      const at = menuPosition({
        top: clampY(box.top), bottom: clampY(box.bottom), right: rect.left + box.left + MENU_WIDTH,
      }, MENU_WIDTH, undefined, 132);
      setPicks(previous => previous.some(item => item.id === id) || previous.length >= 12
        ? previous : [...previous, {id, label, path, comment: ''}]);
      if (at) setEditor({id, at});
    };
    window.addEventListener('message', receive);
    const dismiss = (event: Event) => {
      if (event.target instanceof Element && event.target.contains(element)) setEditor(undefined);
    };
    window.addEventListener('scroll', dismiss, true);
    const accent = getComputedStyle(element).getPropertyValue('--color-accent-ink');
    target.postMessage({ visualPicking: true, accent }, '*');
    return () => {
      window.removeEventListener('message', receive);
      window.removeEventListener('scroll', dismiss, true);
      setEditor(undefined);
      target.postMessage({ visualPicking: false }, '*');
      setPicks([]);
    };
  }, [ready, picking, controls?.active]);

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
        <VisualizationComment key={current.id} pick={current} at={editor.at}
          close={() => setEditor(undefined)}
          change={comment => setPicks(items => items.map(item => item.id === current.id ? {...item, comment} : item))}
          remove={() => {
            frame.current?.contentWindow?.postMessage({removeVisualPick: current.id}, '*');
            setPicks(items => items.filter(item => item.id !== current.id));
            setEditor(undefined);
          }} />
      )}
      <VisualizationControls view={controls ?? emptyView} expand={expand}
        picking={picking} picks={picks} togglePicking={() => setPicking(!picking)}
        edit={shared?.edit ?? (visualEdit => frame.current?.contentWindow?.postMessage({ visualEdit }, '*'))}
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
