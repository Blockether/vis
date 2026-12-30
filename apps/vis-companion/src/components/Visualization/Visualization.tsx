import { randomUuid } from '@/lib/uuid';
import { useContext, useEffect, useMemo, useRef, useState } from 'react';
import { designPrompt, previewEdits, PreviewEdits, VisualizationPrompt } from '@/lib/visualization-prompt';
import { useBackLayer } from '@/lib/edge-back';
import { fetchArtifact } from '@/lib/artifact-fetch';
import { visualizationPage } from '@/lib/visualization';
import { rememberVisualizationHeight, visualizationHeight } from '@/lib/visualization-height';

import { VisualizationComment } from '@/components/VisualizationComment/VisualizationComment';
import { isVisualPick, type VisualPick } from '@/lib/visualization-selection';
import { SessionEventsContext } from '@/lib/session-events';
import { useSandboxViewport } from '@/lib/sandbox-viewport';
import { onWake } from '@/lib/wake';
import { readerOwnsScroll, scrollInMotion, untilScrollRests } from '@/lib/reader-gesture';
import { needsScrollWrite } from '@/lib/viewport';
import { Button } from '@/components/Button/Button';
import { Text } from '@/components/Text/Text';
import { isVisualControls, type VisualControls } from '@/lib/visualization-settings';
import { VisualizationControls } from '@/components/VisualizationControls/VisualizationControls';

const emptyView: VisualControls = { variants: [], active: 0, groups: [] };

/** A height that holds this long is the real one, not a page that still draws. */
const SETTLED_MS = 500;

export function VisualizationPreview({ url, failed, open, source, retry, heightKey }: {
  /** Names these bytes for good. The object URL changes with each load. */
  heightKey?: string;
  retry?: () => void;
  source: string;
  url: string | null;
  failed: boolean;
  open: () => void;
}) {
  const hub = useContext(SessionEventsContext);
  useEffect(() => {
    if (!failed || !retry) return;
    if (!hub) return onWake(retry);
    // The hub reports its current state immediately. Only retry after a gap.
    let disconnected = false;
    return hub.subscribeConnection((connected) => {
      if (connected && disconnected) retry();
      disconnected = !connected;
    });
  }, [failed, retry, hub]);
  return (
    <div className="min-w-0">
      {failed ? (
        <Text as="p" variant="description" className="p-(--layout-md)">
          Cannot load visualization.
          {retry && (
            <Button variant="link" size="sm" aria-label="Retry visualization" onClick={retry}>Retry</Button>
          )}
        </Text>
      ) : (
        <Visualization key={url} heightKey={heightKey} expand={open} source={source} name="Visualization" url={url} />
      )}
    </div>
  );
}

const frameLayout = (fill: boolean) => fill ? 'shrink-0' : 'max-h-[75dvh]';

export function Visualization({ name, url, source = name, fill = false, expand, onClose, heightKey }: {
  name: string;
  source?: string;
  /** Null while the bytes load. The box already keeps their room. */
  url: string | null;
  heightKey?: string;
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
  const [editor, setEditor] = useState<{id: string; members: VisualPick[]; frame: HTMLIFrameElement; box: {left: number; top: number; bottom: number}}>();
  const current = editor?.members[0];
  const selected = useMemo(() => editor
    ? [...picks.filter(pick => !editor.members.some(item => item.path === pick.path)), ...editor.members]
    : picks, [picks, editor]);
  const viewport = useSandboxViewport();
  const [known] = useState(() => fill ? undefined : visualizationHeight(heightKey));
  const [height, setHeight] = useState(known ?? 320);
  useBackLayer(picking ? () => setPicking(false) : null);

  useEffect(() => {
    if (!url) return;
    let alive = true;
    let settling: ReturnType<typeof setTimeout> | undefined;
    // A page that still draws reports a short height first. Hold the known one until then.
    let held = known ?? 0;
    let waiting: AbortController | undefined;
    // Above the screen, a new height moves the scroller, and that stops a flick on iOS.
    // The reader cannot see the box there, so it waits until the scroll rests.
    const resize = (next: number) => {
      waiting?.abort();
      const box = frame.current?.parentElement;
      const isMoving = readerOwnsScroll() || scrollInMotion();
      if (!box || !isMoving || !needsScrollWrite(box, next - box.offsetHeight)) {
        setHeight(next);
        return;
      }
      const wait = waiting = new AbortController();
      void untilScrollRests(wait.signal).then(() => {
        if (!wait.signal.aborted) setHeight(next);
      });
    };
    void fetchArtifact(url)
      .then((response) => response.text())
      .then((html) => {
        if (alive) setPage(visualizationPage(html));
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
      if (!Number.isFinite(next)) return;
      const measured = Math.max(80, Math.min(fill ? 12000 : 720, Math.ceil(next)));
      if (measured >= held) resize(measured);
      clearTimeout(settling);
      settling = setTimeout(() => {
        held = 0;
        resize(measured);
        if (heightKey && !fill) rememberVisualizationHeight(heightKey, measured);
      }, SETTLED_MS);
    };
    window.addEventListener('message', receive);
    return () => {
      alive = false;
      clearTimeout(settling);
      waiting?.abort();
      window.removeEventListener('message', receive);
    };
  }, [url, fill, heightKey, known]);

  // In Chrome emulation a tap can land on the scaled frame itself. Clicks
  // handled inside its document never bubble to this element.
  useEffect(() => {
    const element = frame.current;
    if (!viewport || !element) return;
    const forward = (event: MouseEvent) => {
      const {left, top} = element.getBoundingClientRect();
      const visualClick = {x: event.clientX - left, y: event.clientY - top};
      element.contentWindow?.postMessage({visualClick}, '*');
    };
    element.addEventListener('click', forward);
    return () => element.removeEventListener('click', forward);
  }, [viewport, page]);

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
      visualPicking: picking, accent, paths: selected.map(pick => pick.path),
    }, '*');
  }, [ready, picking, selected]);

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
      const saved = picks.find(item => item.path === path);
      const id = saved?.comment_group ?? randomUuid();
      setEditor(open => {
        if (open?.members.some(item => item.path === path)) return open;
        if (open && !saved) {
          const member = {variant, label, path, comment: open.members[0].comment, comment_group: open.id};
          return {...open, members: [...open.members, member], box};
        }
        const members = saved?.comment_group ? picks.filter(item => item.comment_group === id)
          : [saved ?? {variant, label, path, comment: ''}];
        return {id, members, frame: element, box};
      });
    };
    window.addEventListener('message', receive);
    return () => {
      window.removeEventListener('message', receive);
    };
  }, [ready, picking, variant, picks, edits]);

  useEffect(() => () => setEditor(undefined), [picking, variant]);

  if (page === '') return <p role="alert">Could not load preview.</p>;
  return page || !fill ? (
    <div className={fill ? 'flex min-h-0 flex-1 flex-col items-center overflow-hidden bg-ink pb-(--layout-safe-bottom)' : 'contents'}>
      <div className={fill ? 'flex min-h-0 w-full flex-1 flex-col overflow-auto overscroll-contain' : 'contents'}>
        <div
          data-visualization-box
          className={`relative w-full overflow-clip ${frameLayout(fill)}`}
          style={{ height }}
        >
          {page ? <iframe
            ref={frame}
            title={name}
            sandbox="allow-scripts"
            referrerPolicy="no-referrer"
            // An unknown height is measured now, while the box is still far from the screen.
            loading={known === undefined ? 'eager' : 'lazy'}
            srcDoc={page}
            style={viewport}
            data-scaled-visualization={viewport ? true : undefined}
            className="absolute left-0 top-0 block size-full border-0"
          /> : <Text as="p" variant="description" className="p-(--layout-md)">Loading visualization…</Text>}
        </div>
      </div>
      {editor && current && (
        <VisualizationComment key={editor.id} pick={current} members={editor.members} frame={editor.frame} box={editor.box}
          close={() => setEditor(undefined)}
          unselect={path => {
            const members = editor.members.filter(item => item.path !== path);
            if (current.comment) edits.edit({variant, path, remove: true});
            setEditor(members.length ? {...editor, members} : undefined);
          }}
          change={comment => {
            for (const member of editor.members) {
              edits.edit({...member, comment, comment_group: editor.id});
            }
          }} />
      )}
      <VisualizationControls view={controls ?? emptyView} expand={expand} collapse={onClose}
        picking={picking} picks={selected} togglePicking={() => setPicking(!picking)}
        edit={edits.edit}
        prepare={prepare && controls ? () => {
          const name = controls.variants[controls.active] || source.replace(/\.visualize\.html$/, '');
          const label = selected.length ? selected.map(pick => pick.label).join(', ') : name;
          prepare(designPrompt(source, controls, selected), label);
          setPicking(false);
          onClose?.();
        } : undefined} />
    </div>
  ) : null;
}
