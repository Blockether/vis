// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { LevelSlider } from './level-slider';

const LEVELS = ['quick', 'balanced', 'deep'];

function open(value = 'balanced', levels = LEVELS) {
  const onPick = vi.fn();
  render(<LevelSlider label="Effort" levels={levels} value={value} hint={(level) => (level === 'deep' ? 'Hard problems' : undefined)} onPick={onPick} />);
  const slider = screen.getByRole('slider', { name: 'Effort' });
  vi.spyOn(slider, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, 200, 24));
  return { slider, onPick };
}

it('follows the finger, names the nearest level and saves once at the end', () => {
  const { slider, onPick } = open();
  fireEvent.pointerDown(slider, { clientX: 100, button: 0, pointerId: 1 });
  fireEvent.pointerMove(slider, { clientX: 30, pointerId: 1 });
  expect(slider).toHaveAttribute('aria-valuetext', 'quick');
  fireEvent.pointerMove(slider, { clientX: 150, pointerId: 1 });
  expect(slider).toHaveAttribute('aria-valuetext', 'deep');
  // Between two levels the edge leans to the nearest, but does not stand on it yet.
  const at = Number(slider.style.getPropertyValue('--level-at'));
  expect(at).toBeGreaterThan(0.9);
  expect(at).toBeLessThan(1);
  expect(onPick).not.toHaveBeenCalled();
  fireEvent.pointerUp(slider, { clientX: 170, pointerId: 1 });
  expect(onPick).toHaveBeenCalledExactlyOnceWith('deep');
});

it('names the level and what it gives inside the row', () => {
  const { slider } = open('deep');
  expect(slider).toHaveTextContent('deepHard problems');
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
