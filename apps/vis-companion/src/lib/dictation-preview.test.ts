// @vitest-environment jsdom
import { expect, it } from 'vitest';
import { createReading, paintReading } from './dictation-preview';

it('keeps earlier words and reveals each addition in order', () => {
  const host = createReading();
  paintReading(host, ' Dobra, słu');
  const first = host.firstChild;
  const partial = host.lastChild;
  paintReading(host, ' Dobra, słuchaj teraz mnie');
  expect(host.firstChild).toBe(first);
  expect(host.children[1]).toBe(partial);
  expect(host.textContent).toBe(' Dobra, słuchaj teraz mnie');
  expect(host.querySelectorAll('[data-dictation-change]')).toHaveLength(3);
  expect(host.querySelector('[data-dictation-change]')?.textContent).toBe(' słuchaj');
  paintReading(host, ' Dobra, słuchaj');
  expect(host.textContent).toBe(' Dobra, słuchaj');
  expect(host.firstChild).toBe(first);
});
