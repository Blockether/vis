import { expect, it } from 'vitest';
import { collapsePastePlaceholders, designAnnotation, expandPastePlaceholders, pasteChipLabel, queuedPastes } from './paste';

it('keeps design choices in an editable chip and expands them only in the model request', () => {
  const content = 'Player\nTitle = 35px';
  const chip = designAnnotation(1, content, 'Full');
  const pastes = new Map([[1, chip]]);
  const text = 'Build ' + chip.token;
  const request = expandPastePlaceholders(text, pastes);
  expect(request).toBe('Build ' + content);
  expect(pasteChipLabel(chip.token)).toBe('Design · Full');
  expect(queuedPastes(request, collapsePastePlaceholders(text, pastes))).toEqual({ text, pastes });
});
