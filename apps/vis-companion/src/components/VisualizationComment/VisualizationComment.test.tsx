// @vitest-environment jsdom
import { render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { VisualizationComment } from './VisualizationComment';

afterEach(() => vi.unstubAllGlobals());

// User report: a tap on an element of a preview raised the keyboard at once.
it.each([['touch', false], ['mouse', true]])('takes the focus for a new comment only with a mouse: %s', (_, fine) => {
  vi.stubGlobal('matchMedia', (query: string) => ({ matches: fine && query.includes('pointer: fine') }));
  const pick = { variant: 0, path: 'a', label: 'Goal', comment: '' };
  render(<VisualizationComment pick={pick} members={[pick]}
    frame={document.createElement('iframe')} box={{ left: 0, top: 0, bottom: 0 }}
    change={() => {}} close={() => {}} unselect={() => {}} />);
  expect(document.activeElement === screen.getByRole('textbox', { name: 'Element comment' })).toBe(fine);
});
