import { useEffect, useEffectEvent, useMemo, useRef, useState, type RefObject } from 'react';
import type { BrowserComment } from '@/components/BrowserComments/BrowserComments';
import type { PageHandle } from '@/components/DesktopPage/DesktopPage';
import { pickerTheme, readBounds, readSelection, type PickerPosition, type PagePin, type ParentAction, type Selection } from '@/lib/browser-annotations';
import { record } from '@/lib/unchecked';

type Options = {
  enabled: boolean;
  url: string;
  proxy: string | null;
  native: RefObject<PageHandle | null>;
  frame: RefObject<HTMLIFrameElement | null>;
  notes: BrowserComment[];
  edit: BrowserComment | null;
  parentAction?: ParentAction;
  select: (area: Selection) => void;
  cancel: () => void;
};

export function useAnnotations({ enabled, native, frame, url, proxy, notes, edit, parentAction, select, cancel }: Options) {
  const [connected, setConnected] = useState(false);
  const channel = useRef<MessagePort | null>(null);
  const [position, setPosition] = useState<PickerPosition>();
  const review = !!edit;
  const { id, url: page, path, rect, number } = edit ?? {};
  const pins = useMemo(() => {
    const saved: PagePin[] = notes.flatMap((note, i) =>
      note.url === url && note.id !== id ? [{ index: note.number ?? i + 1, path: note.path, rect: note.rect }] : []);
    if (page === url && path) {
      const index = notes.findIndex(note => note.id === id);
      saved.push({ index: number ?? (index < 0 ? notes.length : index) + 1, path, rect });
    }
    return saved;
  }, [notes, url, id, page, path, rect, number]);
  const options = useMemo(() => ({
    active: true, review, multiple: review, pins,
    ...(review && page === url && { currentPin: pins.at(-1)?.index, parentAction }),
  }), [review, page, url, pins, parentAction]);
  const receive = useEffectEvent((data: unknown) => {
    if (!enabled) return;
    const kind = record<{ kind: string }>(data)?.kind;
    if (kind === 'position') {
      const update = record<PickerPosition>(data);
      if (!path || update?.path !== path) return;
      const rect = update.rect === null ? null : readBounds(update.rect);
      if (rect !== undefined) setPosition({ kind, path, rect });
    }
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
  const anchor = connected && position && position.path === path && page === url ? position.rect : rect;
  return { pins, connected, anchor };
}
