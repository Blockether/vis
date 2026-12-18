import { createContext } from 'react';
import type { VisualControls, VisualEdit, VisualField } from './visualization-settings';

export const VisualizationPrompt = createContext<((text: string) => void) | null>(null);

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

export function designPrompt(source: string, view: VisualControls) {
  const name = source.replace(/\.visualize\.html$/, '');
  const lines = ['Implement the selected design from the ' + quote(name) + ' visualization.'];
  if (view.variants.length) lines.push('Variant ' + (view.active + 1) + ' of ' + view.variants.length + ' ' + quote(view.variants[view.active]));
  for (const group of view.groups) {
    if (group.label) lines.push(quote(group.label));
    for (const field of group.fields) lines.push('- ' + quote(field.label) + ' = ' + display(field));
  }
  return lines.join('\n');
}

export const PreviewSession = createContext<string | null>(null);

type SavedEdit = Exclude<VisualEdit, { reset: true }>;
type PreviewState = { changes: Map<string, SavedEdit>; frames: Set<Window> };
const mounted = new Map<string, PreviewState>();

function editKey(edit: SavedEdit) {
  return 'variant' in edit ? 'variant' : edit.group + '/' + edit.field;
}

function restore(key: string) {
  const changes = new Map<string, SavedEdit>();
  try {
    const saved: unknown = JSON.parse(localStorage.getItem(key) ?? '[]');
    if (!Array.isArray(saved) || saved.length > 1 + 64 * 24 * 12) return changes;
    for (const edit of saved) {
      if (!edit || typeof edit !== 'object') continue;
      const { variant, group, field, value } = edit;
      if (Number.isInteger(variant) && variant >= 0 && variant < 64) {
        changes.set('variant', { variant });
      } else if (Number.isSafeInteger(group) && group >= 0 && Number.isInteger(field) && field >= 0 && field < 12
        && (typeof value === 'boolean' || Number.isFinite(value) || (typeof value === 'string' && value.length <= 160))) {
        changes.set(editKey({ group, field, value }), { group, field, value });
      }
    }
  } catch {
    // A missing or unreadable preference leaves the preview at its defaults.
  }
  return changes;
}

// Share live frames only while mounted. Store user edits, never messages from the sandbox.
export function previewEdits(revision?: string) {
  const key = revision && 'vis.visualization.' + revision;
  let state: PreviewState = { changes: new Map(), frames: new Set() };
  function send(frame: Window, visualEdit: VisualEdit) {
    frame.postMessage({ visualEdit }, '*');
  }
  return {
    connect(frame: Window) {
      if (key) {
        state = mounted.get(key) ?? { changes: restore(key), frames: new Set() };
        mounted.set(key, state);
      }
      const { frames, changes } = state;
      frames.add(frame);
      changes.forEach(change => send(frame, change));
      return () => {
        frames.delete(frame);
        if (key && !frames.size) mounted.delete(key);
      };
    },
    edit(change: VisualEdit) {
      const { changes, frames } = state;
      if ('reset' in change) {
        for (const [key, previous] of changes) {
          if ('group' in previous && previous.group === change.group) changes.delete(key);
        }
      } else changes.set(editKey(change), change);
      if (key) {
        try {
          if (changes.size) localStorage.setItem(key, JSON.stringify([...changes.values()]));
          else localStorage.removeItem(key);
        } catch {
          // A full or disabled store must not block live controls.
        }
      }
      frames.forEach(frame => send(frame, change));
    },
  };
}

export const PreviewEdits = createContext<ReturnType<typeof previewEdits> | null>(null);
