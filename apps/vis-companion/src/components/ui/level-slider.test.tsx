// @vitest-environment jsdom
import { fireEvent, render, screen } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { LevelSlider } from './level-slider';

const LEVELS = ['quick', 'balanced', 'deep'];

function open(value = 'balanced', levels = LEVELS) {
  const onPick = vi.fn();
  render(<LevelSlider label="Effort" levels={levels} value={value} onPick={onPick} />);
  const slider = screen.getByRole('slider', { name: 'Effort' });
  vi.spyOn(slider.querySelector('.level-slider-track')!, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, 200, 24));
  return { slider, onPick };
}

it('follows the finger, names the nearest level and saves once at the end', () => {
  const { slider, onPick } = open();
  fireEvent.pointerDown(slider, { clientX: 100, button: 0, pointerId: 1 });
  fireEvent.pointerMove(slider, { clientX: 30, pointerId: 1 });
  expect(slider).toHaveAttribute('aria-valuetext', 'quick');
  fireEvent.pointerMove(slider, { clientX: 170, pointerId: 1 });
  expect(slider).toHaveAttribute('aria-valuetext', 'deep');
  // Between two levels the thumb leans to the nearest, but does not stand on it yet.
  const at = Number(slider.style.getPropertyValue('--level-at'));
  expect(at).toBeGreaterThan(0.85);
  expect(at).toBeLessThan(1);
  expect(onPick).not.toHaveBeenCalled();
  fireEvent.pointerUp(slider, { clientX: 170, pointerId: 1 });
  expect(onPick).toHaveBeenCalledExactlyOnceWith('deep');
});

it('names the level over the ramp and what each end buys', () => {
  open('deep');
  expect(screen.getByText('Effort').nextElementSibling).toHaveTextContent('deep');
  expect(screen.getByText('Faster').nextElementSibling).toHaveTextContent('Smarter');
});

// Reported: the end stops stuck out past the ramp and the words under them.
it('keeps the end stops flush with the ends of the ramp', () => {
  const { slider } = open();
  const stops = [...slider.querySelectorAll<HTMLElement>('.level-slider-stop')];
  expect(stops.map(({ style }) => [style.left, style.translate])).toEqual([['0%', '0%'], ['50%', '-50%'], ['100%', '-100%']]);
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
