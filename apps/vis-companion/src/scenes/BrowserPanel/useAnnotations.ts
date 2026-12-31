import { useEffect, useEffectEvent, useMemo, useRef, useState, type RefObject } from 'react';
import type { BrowserComment } from '@/components/BrowserComments/BrowserComments';
import type { PageHandle } from '@/components/DesktopPage/DesktopPage';
import { pickerTheme, readSelection, type PagePin, type Selection } from '@/lib/browser-annotations';
import { record } from '@/lib/unchecked';

type Options = {
  enabled: boolean;
  url: string;
  proxy: string | null;
  native: RefObject<PageHandle | null>;
  frame: RefObject<HTMLIFrameElement | null>;
  notes: BrowserComment[];
  edit: BrowserComment | null;
  preview?: BrowserComment['changes'];
  hidden: boolean;
  select: (area: Selection) => void;
  cancel: () => void;
};

function markers(note: BrowserComment, index: number, changes = note.changes): PagePin[] {
  return [{ index, path: note.path, rect: note.rect, changes },
    ...(note.extra ?? []).map(({ path, rect }) => ({ index, path, rect }))];
}

export function useAnnotations({ enabled, native, frame, url, proxy, notes, edit, preview, hidden, select, cancel }: Options) {
  const [connected, setConnected] = useState(false);
  const channel = useRef<MessagePort | null>(null);
  const review = !!edit;
  const pins = useMemo(() => {
    const saved = hidden ? [] : notes.flatMap((note, i) =>
      note.url === url && note.id !== edit?.id ? markers(note, i + 1) : []);
    if (edit?.url === url) {
      const index = notes.findIndex(note => note.id === edit.id);
      saved.push(...markers(edit, (index < 0 ? notes.length : index) + 1, preview));
    }
    return saved;
  }, [notes, url, edit, preview, hidden]);
  const options = useMemo(() => ({ active: true, review, multiple: review, pins }), [review, pins]);
  const receive = useEffectEvent((data: unknown) => {
    if (!enabled) return;
    const kind = record<{ kind: string }>(data)?.kind;
    if (kind === 'cancel') cancel();
    if (kind === 'selection') {
      const area = readSelection(data);
      if (area) select(area);
    }
  });
  const start = useEffectEvent((port: MessagePort) => {
    port.postMessage({ ...options, theme: pickerTheme() });
  });

  // One channel per document. Editing and saving must never switch a DOM pick to an area pick.
  useEffect(() => {
    if (!enabled) return;
    const host = native.current;
    if (host) return () => host.send({ kind: 'annotate', active: false });
    const iframe = frame.current;
    const target = iframe?.contentWindow;
    if (!target || !iframe || typeof MessageChannel === 'undefined') return;
    // Only the child holding this port can answer. A sandboxed document has an opaque origin.
    const origin = iframe.sandbox?.contains('allow-same-origin') ? new URL(proxy ?? url).origin : '*';
    const { port1, port2 } = new MessageChannel();
    port1.onmessage = ({ data }: MessageEvent<unknown>) => {
      if (channel.current === port1) receive(data);
      else if (record<{ kind: string }>(data)?.kind === 'ready') {
        channel.current = port1;
        start(port1);
        setConnected(true);
      }
    };
    target.postMessage({ kind: 'vis.annotate' }, origin, [port2]);
    return () => {
      port1.onmessage = null;
      port1.postMessage({ active: false });
      port1.close();
      channel.current = null;
      setConnected(false);
    };
  }, [enabled, native, frame, proxy, url]);

  useEffect(() => {
    if (!enabled) return;
    const message = { ...options, theme: pickerTheme() };
    if (native.current) native.current.send({ kind: 'annotate', ...message });
    else channel.current?.postMessage(message);
  }, [enabled, native, options, url]);
  return { pins, connected };
}
