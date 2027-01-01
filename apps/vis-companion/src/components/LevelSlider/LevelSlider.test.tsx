// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { LevelSlider } from './LevelSlider';

const LEVELS = ['quick', 'balanced', 'deep'];

function open(value = 'balanced', levels = LEVELS) {
  const onPick = vi.fn();
  render(<LevelSlider label="Effort" levels={levels} value={value} hint={(level) => (level === 'deep' ? 'Hard problems' : undefined)} onPick={onPick} />);
  const slider = screen.getByRole('slider', { name: 'Effort' });
  vi.spyOn(slider, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, 200, 24));
  return { slider, onPick };
}

it('follows the finger, names the level it asks for and saves once at the end', () => {
  const { slider, onPick } = open();
  fireEvent.pointerDown(slider, { clientX: 133, button: 0, pointerId: 1 });
  fireEvent.pointerMove(slider, { clientX: 30, pointerId: 1 });
  expect(slider).toHaveAttribute('aria-valuetext', 'quick');
  fireEvent.pointerMove(slider, { clientX: 170, pointerId: 1 });
  expect(slider).toHaveAttribute('aria-valuetext', 'deep');
  // The edge is under the finger, not on a level yet.
  expect(Number(slider.style.getPropertyValue('--level-at'))).toBeCloseTo(0.85, 4);
  expect(onPick).not.toHaveBeenCalled();
  fireEvent.pointerUp(slider, { clientX: 170, pointerId: 1 });
  expect(onPick).toHaveBeenCalledExactlyOnceWith('deep');
});

// Reported: a level changed only when the press was exactly on its mark. The marks are at 67,
// 133 and 200 px.
it.each([
  ['balanced', 58, 'quick'], // just before a mark
  ['balanced', 78, 'quick'], // just after a mark
  ['balanced', 110, 'quick'], // inside the light, clear of the edge
  ['balanced', 155, 'deep'], // past the edge
  ['quick', 90, 'balanced'], // a little past the edge
  ['deep', 180, 'balanced'], // a little before the edge
  ['deep', 5, 'quick'], // at the far end
  ['balanced', 126, null], // on the edge itself
  ['quick', 20, null], // below the lightest level
] as const)('from %s a tap at %i px picks %s', (value, clientX, picked) => {
  const { slider, onPick } = open(value);
  fireEvent.pointerDown(slider, { clientX, button: 0, pointerId: 1 });
  // A finger never holds quite still. The light goes to the level, not under the finger.
  fireEvent.pointerMove(slider, { clientX: clientX + 1, pointerId: 1 });
  const end = (LEVELS.indexOf(picked ?? value) + 1) / LEVELS.length;
  expect(Number(slider.style.getPropertyValue('--level-at'))).toBeCloseTo(end, 4);
  fireEvent.pointerUp(slider, { clientX: clientX + 1, pointerId: 1 });
  expect(onPick.mock.calls).toEqual(picked ? [[picked]] : []);
});

// Reported on a Mac: a drag of the slider also selected the text of the search field.
it('starts no text selection, and still takes the keyboard', () => {
  const { slider } = open();
  fireEvent.pointerDown(slider, { clientX: 133, button: 0, pointerId: 1 });
  // False: the browser must not run its own press, which starts the selection.
  expect(fireEvent.mouseDown(slider, { clientX: 133, button: 0 })).toBe(false);
  expect(slider).toHaveFocus();
});

it('does not commit a vertical swipe over a level', () => {
  const { slider, onPick } = open();
  fireEvent.pointerDown(slider, { clientX: 18, clientY: 72, button: 0, pointerType: 'touch' });
  fireEvent.pointerMove(slider, { clientX: 22, clientY: 42, pointerType: 'touch' });
  fireEvent.pointerUp(slider, { clientX: 22, clientY: 12, pointerType: 'touch' });
  expect(onPick).not.toHaveBeenCalled();
  expect(slider).toHaveAttribute('aria-valuetext', 'balanced');
});

it('takes a short pull of the edge as one step', () => {
  const { slider, onPick } = open();
  fireEvent.pointerDown(slider, { clientX: 133, button: 0, pointerId: 1 });
  fireEvent.pointerMove(slider, { clientX: 152, pointerId: 1 });
  fireEvent.pointerUp(slider, { clientX: 152, pointerId: 1 });
  expect(onPick).toHaveBeenCalledExactlyOnceWith('deep');
});

it('names the level and what it gives inside the row', () => {
  const { slider } = open('deep');
  expect(slider).toHaveTextContent('deepHard problems');
});

it('writes the words again inside the block, hidden from a reader', () => {
  const { slider } = open('deep');
  const front = slider.querySelector('[data-liquid="0"]')!;
  expect(front).toHaveTextContent('deepHard problems');
  expect(front).toHaveAttribute('aria-hidden', 'true');
  expect(slider).toHaveAttribute('aria-valuetext', 'deep');
});

it('paints the moving edge behind the hint on the filled part of the track', () => {
  const { slider } = open('deep', ['low', 'medium', 'high', 'deep', 'max']);
  const front = slider.querySelector('[data-liquid="0"]')!;
  const edge = front.querySelector('[data-liquid="edge"]');
  const hint = front.querySelector('.level-slider-hint')!;
  expect(hint).toHaveTextContent('Hard problems');
  expect(edge).toBeInTheDocument();
  expect(edge!.compareDocumentPosition(hint) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
});

// Reported twice: marks under the slider did not line up with it.
it('ends the light of a level where its tick was, and draws no tick beside the edge', () => {
  const read = (level: string) => {
    cleanup();
    const { slider } = open(level);
    const ticks = [...slider.querySelectorAll<HTMLElement>('.level-slider-stop')].map(({ style }) => parseFloat(style.left) / 100);
    return { ticks, end: Number(slider.style.getPropertyValue('--level-at')) };
  };
  const [quick, balanced, deep] = LEVELS.map(read);
  expect(deep!.ticks).toHaveLength(2);
  expect(deep!.end).toBe(1);
  expect(quick!.end).toBeCloseTo(deep!.ticks[0]!, 4);
  expect(balanced!.end).toBeCloseTo(deep!.ticks[1]!, 4);
  expect(quick!.ticks).toEqual([deep!.ticks[1]]);
  expect(balanced!.ticks).toEqual([deep!.ticks[0]]);
});

it('goes back when the system takes the finger away', () => {
  const { slider, onPick } = open();
  fireEvent.pointerDown(slider, { clientX: 190, button: 0, pointerId: 1 });
  fireEvent.pointerCancel(slider, { pointerId: 1 });
  expect(slider).toHaveAttribute('aria-valuetext', 'balanced');
  expect(onPick).not.toHaveBeenCalled();
});

it('steps with the arrows, Home and End, and stops at the ends', () => {
  const { slider, onPick } = open('deep');
  fireEvent.keyDown(slider, { key: 'ArrowRight' });
  expect(onPick).not.toHaveBeenCalled();
  fireEvent.keyDown(slider, { key: 'ArrowLeft' });
  fireEvent.keyDown(slider, { key: 'Home' });
  expect(onPick.mock.calls).toEqual([['balanced'], ['quick']]);
});

it('locks a model with one level', () => {
  const { slider, onPick } = open('high', ['high']);
  expect(slider).toHaveAttribute('aria-disabled', 'true');
  fireEvent.pointerDown(slider, { clientX: 10, button: 0, pointerId: 1 });
  fireEvent.pointerUp(slider, { clientX: 10, pointerId: 1 });
  expect(onPick).not.toHaveBeenCalled();
});
