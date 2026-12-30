import { expect, it } from 'vitest';
import { collapsePastePlaceholders, designAnnotation, expandPastePlaceholders, pasteChipLabel, queuedPastes } from './paste';

it('keeps design choices in an editable chip and expands them only in the model request', () => {
  const content = 'Player\nTitle = 35px';
  const chip = designAnnotation(content, 'Full');
  const pastes = new Map([[chip.id, chip]]);
  const text = 'Build ' + chip.token;
  const request = expandPastePlaceholders(text, pastes);
  expect(request).toBe('Build ' + content);
  expect(pasteChipLabel(chip.token)).toBe('Design · Full');
  expect(queuedPastes(request, collapsePastePlaceholders(text, pastes))).toEqual({ text, pastes });
});

it('expands browser quotes in the model request and preserves the source label in the queue', () => {
  const content = 'Browser quote\n"Łódź"';
  const chip = designAnnotation(content, 'Łódź', 'Browser');
  const pastes = new Map([[chip.id, chip]]);
  expect(pasteChipLabel(chip.token)).toBe('Browser · Łódź');
  const request = expandPastePlaceholders(chip.token, pastes);
  expect(request).toBe(content);
  expect(queuedPastes(request, collapsePastePlaceholders(chip.token, pastes))).toEqual({ text: chip.token, pastes });
});
