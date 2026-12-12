import { useCallback, useEffect, useEffectEvent, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { GatewayError, type FindMode, type GatewayClient, type TranscriptSearchHit, type TranscriptSearchPage, type TranscriptSearchTarget } from '../lib/gateway';
import { findPattern, patternMatches } from '../lib/transcript-hit';
import type { RunningTurn } from '../lib/running-turn';
import { isLayerUp } from '../lib/edge-back';

const DEBOUNCE_MS = 180;
const PAGE_SIZE = 100;
const NO_LIVE_HITS: TranscriptSearchHit[] = [];

type SearchClient = Pick<GatewayClient, 'transcriptSearch'>;

function findLive(turn: RunningTurn | null, query: string, mode: FindMode): TranscriptSearchHit[] {
  const pattern = query ? findPattern(query, mode) : null;
  if (!turn?.id || !pattern) return NO_LIVE_HITS;
  const turnId = turn.id;
  const hits: TranscriptSearchHit[] = [];
  const add = (side: TranscriptSearchHit['side'], text?: string, part?: string) => {
    if (!text) return;
    patternMatches(text, pattern).forEach((match, occurrence) => {
      hits.push({ turn_id: turnId, turn_position: turn.position ?? 0, side, part, occurrence,
        snippet: text, offsets: [{ start: match.index, end: match.index + match[0].length }] });
    });
  };
  // The gateway already searches committed steps and the request. The partial
  // step and streamed blocks exist only in this pane until they are committed.
  // Like the gateway, find reads messages and answers, not thinking or tool output.
  for (const step of turn.iterations ?? []) {
    if (step.partial) add('reply', step.assistant_prose, step.id);
  }
  if (!turn.content) add('reply', turn.answer, 'live-answer');
  for (const block of turn.content ?? []) {
    if (block.type === 'prose') add('reply', block.markdown, block.id);
    else if (block.type === 'speech' || block.type === 'conversation') add('reply', block.text, block.id);
  }
  return hits;
}

function useFindKeys(isActive: boolean, isOpen: boolean, open: () => void, close: () => void) {
  useEffect(() => {
    if (!isActive) return;
    const keydown = (event: KeyboardEvent) => {
      if (event.defaultPrevented || isLayerUp()) return;
      // App views and diffs have their own find.
      if (event.target instanceof Element && event.target.closest('[data-app-surface], .app-diff')) return;
      // Cmd/Ctrl+F or Alt+F anywhere in the app, not only with focus in the session.
      // `code` because Option+F on a Mac types `ƒ`.
      const command = event.ctrlKey || event.metaKey;
      const key = event.code === 'KeyF' || event.key.toLowerCase() === 'f';
      if (command !== event.altKey && !event.shiftKey && key) {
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
  }, [close, isActive, isOpen, open]);
}

function useMatchPage(client: SearchClient, sid: string, needle: string, mode: FindMode, live: RunningTurn | null, index: number) {
  const [answer, setAnswer] = useState<{ key: string; offset: number; page: TranscriptSearchPage } | null>(null);
  const [failed, setFailed] = useState<{ key: string; invalid: boolean } | null>(null);
  const liveId = live?.id;
  const { matchCase, regex } = mode;
  // A page answers one query in one mode.
  const key = JSON.stringify([needle, matchCase, regex]);
  const current = answer?.key === key ? answer : null;
  const saved = current?.page.total ?? 0;
  const liveSearch = needle ? live : null;
  const liveHits = useMemo(() => findLive(liveSearch, needle, { matchCase, regex }), [liveSearch, needle, matchCase, regex]);
  const total = saved + liveHits.length;
  const picked = Math.max(0, Math.min(index, total - 1));
  const selected = current && picked < saved ? current.page.hits[picked - current.offset] : liveHits[picked - saved];
  const pageOffset = Math.floor(Math.min(picked, Math.max(0, saved - 1)) / PAGE_SIZE) * PAGE_SIZE;
  useEffect(() => {
    if (!needle) return;
    const controller = new AbortController();
    const timer = window.setTimeout(() => {
      setFailed(null);
      void client.transcriptSearch(sid, needle, { matchCase, regex }, pageOffset, controller.signal).then((page) => {
        if (!controller.signal.aborted) setAnswer({ key, offset: pageOffset, page });
      }).catch((cause: unknown) => {
        if (!controller.signal.aborted) setFailed({ key, invalid: regex && cause instanceof GatewayError && cause.status === 400 });
      });
    }, pageOffset === 0 ? DEBOUNCE_MS : 0);
    return () => {
      window.clearTimeout(timer);
      controller.abort();
    };
  }, [client, key, liveId, matchCase, needle, pageOffset, regex, sid]);
  const error = failed?.key === key ? failed : null;
  return { current, error, index: picked, selected, saved, total };
}

function findStatus(query: string, error: { invalid: boolean } | null, ready: boolean, index: number, total: number) {
  if (!query) return '';
  if (error) return error.invalid ? 'Invalid regex' : 'Could not search';
  if (total) return `${index + 1} of ${total}`;
  return ready ? 'No matches' : 'Searching…';
}

export function useSessionFind({ client, sid, isActive, live, reveal, clearReveal }: {
  client: SearchClient;
  sid: string;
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
  const [matchCase, setMatchCase] = useState(false);
  const [regex, setRegex] = useState(false);
  const needle = isOpen && isActive ? query.trim() : '';
  const mode = useMemo(() => ({ matchCase, regex }), [matchCase, regex]);
  const { current, error, index: picked, selected, saved, total } = useMatchPage(client, sid, needle, mode, live, index);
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
  useFindKeys(isActive, isOpen, open, close);
  const revealSelected = useEffectEvent(async (hit: TranscriptSearchTarget) => reveal(hit));
  const turn = selected?.turn_id;
  const side = selected?.side;
  const part = selected?.part;
  const occurrence = selected?.occurrence;
  const position = picked < saved ? selected?.turn_position : undefined;
  const selectedKey = JSON.stringify([needle, matchCase, regex, picked, turn, side, part, occurrence]);
  useEffect(() => {
    if (!isOpen || !isActive || !turn || !side) return;
    let waiting = true;
    // The effect reports whether the async reveal succeeded for this exact pick.
    // react-doctor-disable-next-line react-doctor/no-pass-live-state-to-parent
    void revealSelected({ turnId: turn, side, part, occurrence, turnPosition: position, terms: [needle], mode }).then((ok) => {
      if (waiting && ok) setLanded(selectedKey);
    }, () => undefined);
    return () => { waiting = false; };
  }, [isActive, isOpen, mode, needle, occurrence, part, position, selectedKey, side, turn]);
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
  const toggle = (set: (on: boolean) => void) => (on: boolean) => {
    clearReveal?.();
    setIndex(0);
    set(on);
    input.current?.focus();
  };
  return { isOpen, open, close, input, query, change, move, total, status, turn, visible: landed === selectedKey,
    matchCase, setMatchCase: toggle(setMatchCase), regex, setRegex: toggle(setRegex) };
}
