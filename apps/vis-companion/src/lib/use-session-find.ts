import { useCallback, useEffect, useEffectEvent, useLayoutEffect, useMemo, useRef, useState, type RefObject } from 'react';
import type { GatewayClient, TranscriptSearchHit, TranscriptSearchPage, TranscriptSearchTarget } from '../lib/gateway';
import type { RunningTurn } from '../lib/running-turn';
import { isLayerUp } from '../lib/edge-back';

const DEBOUNCE_MS = 180;
const PAGE_SIZE = 100;
const NO_LIVE_HITS: TranscriptSearchHit[] = [];

type SearchClient = Pick<GatewayClient, 'transcriptSearch'>;

function findLive(turn: RunningTurn | null, query: string): TranscriptSearchHit[] {
  if (!turn?.id || !query) return NO_LIVE_HITS;
  const turnId = turn.id;
  const hits: TranscriptSearchHit[] = [];
  const needle = query.toLowerCase();
  const add = (side: TranscriptSearchHit['side'], text?: string, part?: string) => {
    if (!text) return;
    const start = text.toLowerCase().indexOf(needle);
    if (start < 0) return;
    hits.push({ turn_id: turnId, turn_position: turn.position ?? 0, side, part,
      snippet: text, offsets: [{ start, end: start + needle.length }] });
  };
  // The gateway already searches committed steps and the request. A step still
  // streaming, a partial one and streamed blocks exist only in this pane until then.
  // A stored step has an id; a streamed one is committed when it settles.
  for (const step of turn.iterations ?? []) {
    if (!step.partial && (step.id || step.settled)) continue;
    add('thinking', step.thinking, step.id);
    add('reply', step.assistant_prose, step.id);
    add('reply', step.code, step.id);
    for (const form of step.forms ?? []) {
      if (form.silent) continue;
      add('reply', form.stdout, step.id);
    }
  }
  if (!turn.content) add('reply', turn.answer, 'live-answer');
  for (const block of turn.content ?? []) {
    add(block.type === 'reasoning' ? 'thinking' : 'reply', block.markdown ?? block.text, block.id);
  }
  return hits;
}

function useFindKeys(surface: RefObject<HTMLElement | null>, isActive: boolean, isOpen: boolean, open: () => void, close: () => void) {
  useEffect(() => {
    if (!isActive) return;
    const keydown = (event: KeyboardEvent) => {
      if (event.defaultPrevented || isLayerUp() || !(event.target instanceof Node) || !surface.current?.contains(event.target)) return;
      if ((event.ctrlKey || event.metaKey) && !event.altKey && !event.shiftKey && event.key.toLowerCase() === 'f') {
        event.preventDefault();
        event.stopPropagation();
        open();
      } else if (isOpen && event.key === 'Escape') {
        event.preventDefault();
        event.stopPropagation();
        close();
      }
    };
    window.addEventListener('keydown', keydown, true);
    return () => window.removeEventListener('keydown', keydown, true);
  }, [close, isActive, isOpen, open, surface]);
}

function useMatchPage(client: SearchClient, sid: string, needle: string, live: RunningTurn | null, index: number) {
  const [answer, setAnswer] = useState<{ query: string; offset: number; page: TranscriptSearchPage } | null>(null);
  const [failedQuery, setFailedQuery] = useState<string | null>(null);
  const liveId = live?.id;
  const current = answer?.query === needle ? answer : null;
  const saved = current?.page.total ?? 0;
  const liveSearch = needle ? live : null;
  const liveHits = useMemo(() => findLive(liveSearch, needle), [liveSearch, needle]);
  const total = saved + liveHits.length;
  const picked = Math.max(0, Math.min(index, total - 1));
  const selected = current && picked < saved ? current.page.hits[picked - current.offset] : liveHits[picked - saved];
  const pageOffset = Math.floor(Math.min(picked, Math.max(0, saved - 1)) / PAGE_SIZE) * PAGE_SIZE;
  useEffect(() => {
    if (!needle) return;
    const controller = new AbortController();
    const timer = window.setTimeout(() => {
      setFailedQuery(null);
      void client.transcriptSearch(sid, needle, pageOffset, controller.signal).then((page) => {
        if (!controller.signal.aborted) setAnswer({ query: needle, offset: pageOffset, page });
      }).catch(() => {
        if (!controller.signal.aborted) setFailedQuery(needle);
      });
    }, pageOffset === 0 ? DEBOUNCE_MS : 0);
    return () => {
      window.clearTimeout(timer);
      controller.abort();
    };
  }, [client, liveId, needle, pageOffset, sid]);
  return { current, error: failedQuery === needle, index: picked, selected, saved, total };
}

function findStatus(query: string, error: boolean, ready: boolean, index: number, total: number) {
  if (!query) return '';
  if (error) return 'Could not search';
  if (total) return `${index + 1} of ${total}`;
  return ready ? 'No matches' : 'Searching…';
}

export function useSessionFind({ client, sid, surface, isActive, live, reveal, clearReveal }: {
  client: SearchClient;
  sid: string;
  surface: RefObject<HTMLElement | null>;
  isActive: boolean;
  live: RunningTurn | null;
  reveal: (hit: TranscriptSearchTarget) => Promise<boolean>;
  clearReveal?: () => void;
}) {
  const [isOpen, setOpen] = useState(false);
  const input = useRef<HTMLInputElement>(null);
  const restore = useRef<HTMLElement | null>(null);
  const [query, setQuery] = useState('');
  const [index, setIndex] = useState(0);
  const [landed, setLanded] = useState<string>();
  const needle = isOpen && isActive ? query.trim() : '';
  const { current, error, index: picked, selected, saved, total } = useMatchPage(client, sid, needle, live, index);
  const open = useCallback(() => {
    if (!isOpen) {
      restore.current = document.activeElement instanceof HTMLElement ? document.activeElement : null;
      setOpen(true);
    } else {
      input.current?.focus();
      input.current?.select();
    }
  }, [isOpen]);
  const close = useCallback(() => {
    clearReveal?.();
    setOpen(false);
    setLanded(undefined);
    restore.current?.focus({ preventScroll: true });
    restore.current = null;
  }, [clearReveal]);
  useLayoutEffect(() => {
    if (isOpen) input.current?.focus();
  }, [isOpen]);
  useFindKeys(surface, isActive, isOpen, open, close);
  const revealSelected = useEffectEvent(async (hit: TranscriptSearchTarget) => reveal(hit));
  const turn = selected?.turn_id;
  const side = selected?.side;
  const part = selected?.part;
  const position = picked < saved ? selected?.turn_position : undefined;
  const selectedKey = JSON.stringify([needle, picked, turn, side, part]);
  useEffect(() => {
    if (!isOpen || !isActive || !turn || !side) return;
    let waiting = true;
    // The effect reports whether the async reveal succeeded for this exact pick.
    // react-doctor-disable-next-line react-doctor/no-pass-live-state-to-parent
    void revealSelected({ turnId: turn, side, part, turnPosition: position, terms: [needle] }).then((ok) => {
      if (waiting && ok) setLanded(selectedKey);
    }, () => undefined);
    return () => { waiting = false; };
  }, [isOpen, isActive, needle, part, position, selectedKey, side, turn]);
  const move = (step: number) => {
    if (total === 0) return;
    setIndex((picked + step + total) % total);
  };
  const status = findStatus(needle, error, current !== null, picked, total);
  const change = (value: string) => {
    clearReveal?.();
    setIndex(0);
    setQuery(value);
  };
  return { isOpen, open, close, input, query, change, move, total, status, turn, visible: landed === selectedKey };
}
