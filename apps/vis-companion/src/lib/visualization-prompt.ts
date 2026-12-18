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

// The inline preview and its open overlay share only user edits for this revision.
export function previewEdits() {
  const changes = new Map<string, VisualEdit>();
  const frames = new Set<Window>();
  function send(frame: Window, visualEdit: VisualEdit) {
    frame.postMessage({ visualEdit }, '*');
  }
  return {
    connect(frame: Window) {
      frames.add(frame);
      changes.forEach(change => send(frame, change));
      return () => { frames.delete(frame); };
    },
    edit(change: VisualEdit) {
      if ('variant' in change) changes.set('variant', change);
      else if ('reset' in change) {
        for (const [key, previous] of changes) {
          if ('group' in previous && previous.group === change.group) changes.delete(key);
        }
      } else changes.set(change.group + '/' + change.field, change);
      frames.forEach(frame => send(frame, change));
    },
  };
}

export const PreviewEdits = createContext<ReturnType<typeof previewEdits> | null>(null);
