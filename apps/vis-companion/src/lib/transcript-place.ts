import { readParked, writeParked } from './parked';
import { transcriptRows } from './transcript-outline';

export type TranscriptPlace = { id: string; index: number; offset: number; step?: string; stepOffset?: number };

export function readPlace(key: string) {
  return readParked<TranscriptPlace>(key, (raw) => {
    const p = raw as TranscriptPlace;
    return p && typeof p.id === 'string' && p.id && Number.isSafeInteger(p.index) && p.index >= 0 &&
      Number.isFinite(p.offset) && (p.step === undefined || (typeof p.step === 'string' && Number.isFinite(p.stepOffset)))
      ? p : null;
  });
}

export function savePlace(key: string, viewport: HTMLElement, column: HTMLElement | null, anchor: unknown) {
  const fold = viewport.getBoundingClientRect().top;
  const element = anchor instanceof Element ? anchor : null;
  const row = element?.closest<HTMLElement>('[data-turn-id]') ??
    transcriptRows(column).find((item) => item.dataset.turnId && item.getBoundingClientRect().bottom > fold);
  if (!row?.dataset.turnId || !viewport.contains(row)) return;
  const step = element?.closest<HTMLElement>('[data-search-parts]');
  const place: TranscriptPlace = {
    id: row.dataset.turnId,
    index: Math.max(0, (Number(row.getAttribute('aria-posinset')) || 1) - 1),
    offset: row.getBoundingClientRect().top - fold,
    step: step?.dataset.searchParts?.split(' ')[0],
    stepOffset: step ? step.getBoundingClientRect().top - fold : undefined,
  };
  writeParked(key, place);
}

export function placeLine(row: HTMLElement, place: TranscriptPlace) {
  const step = place.step && Array.from(row.querySelectorAll<HTMLElement>('[data-search-parts]'))
    .find((item) => item.dataset.searchParts?.split(' ').includes(place.step!));
  return step ? { el: step, offset: place.stepOffset! } : { el: row, offset: place.offset };
}
