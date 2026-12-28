import type { VisualPick } from './visualization-selection';
import { createContext } from 'react';
import type { GatewayClient } from './gateway';
import type { VisualControls, VisualEdit, VisualField } from './visualization-settings';

export const VisualizationPrompt = createContext<((text: string, label: string) => void) | null>(null);

// Quote labels as data. The preview cannot add lines or hide text with direction marks.
function quote(text: string) {
  return JSON.stringify(text.replace(/[\u200b-\u200f\u2028-\u202e\u2066-\u2069]/g, ''));
}

function display(field: VisualField) {
  if (field.type === 'toggle') return field.value ? 'on' : 'off';
  if (field.type === 'range') return quote(field.value + field.unit);
  if (field.type === 'select') {
    const label = field.options.find(option => option.value === field.value)?.label;
    if (label && label !== field.value) return quote(label) + ' (' + quote(field.value) + ')';
  }
  return quote(field.value);
}

export function designPrompt(source: string, view: VisualControls, picks: VisualPick[] = []) {
  const name = source.replace(/\.visualize\.html$/, '');
  const lines = ['visualize ' + quote(name)];
  if (view.variants.length) lines.push('Variant ' + (view.active + 1) + ' of ' + view.variants.length + ' ' + quote(view.variants[view.active]));
  for (const group of view.groups) {
    if (group.label) lines.push(quote(group.label));
    for (const field of group.fields) lines.push('- ' + quote(field.label) + ' = ' + display(field));
  }
  if (picks.length) {
    lines.push('Selected elements:');
    const groups = new Map<string | VisualPick, VisualPick[]>();
    for (const pick of picks) {
      const key = pick.comment_group ?? pick;
      const members = groups.get(key) ?? [];
      members.push(pick);
      groups.set(key, members);
    }
    for (const members of groups.values()) {
      const comment = members[0].comment.trim();
      if (members.length > 1) lines.push('- Group:');
      for (const pick of members) {
        lines.push((members.length > 1 ? '  - ' : '- ') + quote(pick.label) + ' ' + quote(pick.path));
      }
      if (comment) lines.push('  Comment: ' + quote(comment));
    }
  }
  return lines.join('\n');
}

export const PreviewSession = createContext<{
  key: string;
  sid: string;
  client: Pick<GatewayClient, 'visualizationState'>;
} | null>(null);

type SavedEdit = Exclude<VisualEdit, { reset: true }> | VisualPick;
type Change = VisualEdit | VisualPick | {variant: number; path: string; remove: true};
type SelectionListener = (picks: VisualPick[]) => void;
type Remote = (edits?: SavedEdit[]) => Promise<{ edits?: unknown[] }>;
type PreviewState = {
  changes: Map<string, SavedEdit>;
  frames: Set<Window>;
  listeners: Set<SelectionListener>;
  loading?: Change[];
  dirty: boolean;
  busy: boolean;
  timer?: ReturnType<typeof setTimeout>;
};
const mounted = new Map<string, PreviewState>();

function editKey(edit: Exclude<Change, {reset: true}>) {
  if ('path' in edit) return 'pick/' + edit.variant + '/' + edit.path;
  return 'variant' in edit ? 'variant' : edit.group + '/' + edit.field;
}

function decode(saved: unknown) {
  const changes = new Map<string, SavedEdit>();
  if (!Array.isArray(saved)) return changes;
  for (const edit of saved) {
    if (!edit || typeof edit !== 'object') continue;
    const { variant, group, field, value } = edit;
    if (Number.isInteger(variant) && variant >= 0 && variant < 64) {
      if ('path' in edit) {
        const {path, label, comment, comment_group} = edit;
        if (typeof path === 'string' && path.length && path.length <= 320
          && typeof label === 'string' && label.length && label.length <= 80
          && typeof comment === 'string' && Array.from(comment).length <= 2000) {
          const grouped = typeof comment_group === 'string' && comment_group.length > 0 && comment_group.length <= 64;
          applyEdit(changes, {variant, path, label, comment, ...(grouped && {comment_group})});
        }
      } else changes.set('variant', { variant });
    } else if (Number.isSafeInteger(group) && group >= 0 && Number.isInteger(field) && field >= 0 && field < 12
      && (typeof value === 'boolean' || Number.isFinite(value) || (typeof value === 'string' && value.length <= 160))) {
      changes.set(editKey({ group, field, value }), { group, field, value });
    }
  }
  return changes;
}

function readCache(key: string) {
  try {
    const saved = JSON.parse(localStorage.getItem(key) ?? 'null');
    return { changes: decode(saved?.edits ?? saved), dirty: saved?.pending === true };
  } catch {
    return { changes: new Map<string, SavedEdit>(), dirty: false };
  }
}

function cache(key: string, state: PreviewState) {
  try {
    localStorage.setItem(key, JSON.stringify({ edits: [...state.changes.values()], pending: state.dirty }));
  } catch {
    // The gateway still works when browser storage is disabled.
  }
}

function selections(changes: PreviewState['changes']) {
  return [...changes.values()].filter((item): item is VisualPick => 'path' in item);
}

function notify(state: PreviewState) {
  const picks = selections(state.changes);
  state.listeners.forEach(listener => listener(picks));
}

function send(frame: Window, visualEdit: VisualEdit | VisualPick) {
  if ('path' in visualEdit) return;
  frame.postMessage({ visualEdit }, '*');
}

function applyEdit(changes: PreviewState['changes'], change: Change) {
  if ('path' in change) {
    const key = editKey(change);
    if ('remove' in change) changes.delete(key);
    else if (change.comment !== '' || !changes.has(key)) changes.set(key, change);
  } else if ('reset' in change) {
    for (const [id, previous] of changes) {
      if ('group' in previous && previous.group === change.group) changes.delete(id);
    }
  } else changes.set(editKey(change), change);
}

// Keep one write in flight. A slider move during a save schedules the latest snapshot.
async function sync(key: string, state: PreviewState, remote: Remote, load: boolean) {
  if (state.busy) return;
  state.busy = true;
  let failed = false;
  let writing = false;
  try {
    if (load && !state.dirty) {
      state.loading = [];
      const result = await remote();
      if (Array.isArray(result.edits)) {
        state.changes = decode(result.edits);
        for (const change of state.loading) applyEdit(state.changes, change);
        cache(key, state);
      } else if (!result.edits && state.changes.size) {
        // Migrate the first device's local choices only for a new gateway record.
        state.dirty = true;
      }
    }
    state.loading = undefined;
    if (load) state.frames.forEach(frame => state.changes.forEach(change => send(frame, change)));
    while (state.dirty) {
      writing = true;
      state.dirty = false;
      await remote([...state.changes.values()]);
      cache(key, state);
    }
  } catch {
    failed = true;
    if (writing) state.dirty = true;
    else state.frames.forEach(frame => state.changes.forEach(change => send(frame, change)));
    cache(key, state);
  } finally {
    state.loading = undefined;
    state.busy = false;
    if (load) notify(state);
    if (!state.frames.size && (!state.dirty || failed)) mounted.delete(key);
  }
}

export function previewEdits(revision?: string, remote?: Remote) {
  const key = revision && 'vis.visualization.' + revision;
  let state: PreviewState = { changes: new Map(), frames: new Set(), listeners: new Set(), busy: false, dirty: false };
  return {
    connect(frame: Window, listener?: SelectionListener) {
      const existing = key ? mounted.get(key) : undefined;
      if (key) {
        state = existing ?? { ...readCache(key), frames: new Set(), listeners: new Set(), busy: false };
        mounted.set(key, state);
      }
      const current = state;
      current.frames.add(frame);
      if (listener) {
        current.listeners.add(listener);
        listener(selections(current.changes));
      }
      if (key && remote && !existing) void sync(key, current, remote, true);
      if (!remote || existing) current.changes.forEach(change => send(frame, change));
      return () => {
        if (listener) current.listeners.delete(listener);
        current.frames.delete(frame);
        if (!key || current.frames.size || current.busy) return;
        clearTimeout(current.timer);
        if (remote && current.dirty) void sync(key, current, remote, false);
        else mounted.delete(key);
      };
    },
    edit(change: Change) {
      const { changes, frames } = state;
      applyEdit(changes, change);
      state.loading?.push(change);
      if ('path' in change) notify(state);
      else frames.forEach(frame => send(frame, change));
      if (!key) return;
      state.dirty = !!remote;
      cache(key, state);
      if (remote && !state.busy) {
        clearTimeout(state.timer);
        const current = state;
        state.timer = setTimeout(() => void sync(key, current, remote, false), 180);
      }
    },
  };
}

export const PreviewEdits = createContext<ReturnType<typeof previewEdits> | null>(null);
