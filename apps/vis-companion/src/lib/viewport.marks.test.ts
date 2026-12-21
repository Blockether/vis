// @vitest-environment jsdom
import { expect, it, vi } from 'vitest';
import { scrollAnchorFor } from './viewport';

it('scans once while scrolling and sees changed marks even before mutation delivery', () => {
  const view = { scrollTop: 0, getBoundingClientRect: () => ({ top: 0, bottom: 500 }) };
  const transcript = document.createElement('div');
  const [header, body] = [document.createElement('div'), document.createElement('div')];
  transcript.append(header, body);
  header.getBoundingClientRect = () => new DOMRect(0, 0, 100, 50);
  body.getBoundingClientRect = () => new DOMRect(0, 50, 100, 500);
  const scan = vi.spyOn(transcript, 'querySelectorAll');
  const read = () => scrollAnchorFor(view, transcript)?.el;
  expect(read()).toBe(header);
  expect(read()).toBe(header);
  expect(scan).toHaveBeenCalledTimes(1);

  const mark = document.createElement('div');
  mark.dataset.anchor = 'skip';
  mark.getBoundingClientRect = () => new DOMRect(0, 50 - view.scrollTop, 100, 1);
  header.append(mark);
  expect(read()).toBe(body);
  view.scrollTop = 100;
  expect(read()).toBe(header);
  expect(scan).toHaveBeenCalledTimes(2);
  view.scrollTop = 0;
  delete mark.dataset.anchor;
  expect(read()).toBe(mark);
  mark.dataset.anchor = 'skip';
  expect(read()).toBe(body);
  mark.remove();
  expect(read()).toBe(header);
});

it('anchors a formula as a unit without measuring its glyphs', () => {
  const view = { scrollTop: 0, getBoundingClientRect: () => ({ top: 0, bottom: 500 }) };
  const transcript = document.createElement('div');
  const formula = document.createElement('span');
  formula.className = 'katex';
  const glyph = document.createElement('span');
  formula.append(glyph);
  transcript.append(formula);
  formula.getBoundingClientRect = () => new DOMRect(0, 0, 100, 50);
  glyph.getBoundingClientRect = vi.fn(() => new DOMRect(0, 0, 10, 10));
  expect(scrollAnchorFor(view, transcript)?.el).toBe(formula);
  expect(glyph.getBoundingClientRect).not.toHaveBeenCalled();
});
