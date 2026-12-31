// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { BrowserRegion } from './BrowserRegion';

afterEach(cleanup);

it('anchors numbered area comments at the current zoom and reopens them without making another pick', () => {
  const select = vi.fn();
  const pin = { index: 2, path: 'viewport', rect: { x: 80, y: 120, width: 14, height: 6 } };
  render(<BrowserRegion select={select} scale={0.5} pins={[pin]} />);
  const button = screen.getByRole('button', { name: 'Edit comment 2' });
  expect(button.style.left).toContain('40px');
  expect(button.style.top).toContain('60px');
  fireEvent.click(button);
  expect(select).toHaveBeenCalledExactlyOnceWith(expect.objectContaining({ pin: 2 }));
});
