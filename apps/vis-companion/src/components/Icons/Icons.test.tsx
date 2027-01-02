// @vitest-environment jsdom
import { render } from '@testing-library/react';
import { expect, it } from 'vitest';
import { PluginIcon } from './Icons';

it('renders a package mark without loading plugin code or external URLs', () => {
  const shape = 'M0 0H32V32Z';
  const view = render(<PluginIcon name="example" path={shape} />);
  expect(view.container.querySelector('path')?.getAttribute('d')).toBe(shape);
  view.rerender(<PluginIcon name="example" path={'M1 1"/><image href="https://invalid">'} />);
  expect(view.container.innerHTML).not.toContain('https://invalid');
});
