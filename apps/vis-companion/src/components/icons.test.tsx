// @vitest-environment jsdom
import { cleanup, render } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';
import { FileTypeIcon } from './icons';

afterEach(cleanup);

it.each([
  ['media/photo.PNG', 'lucide-image'],
  ['clip.mp4', 'lucide-video'],
  ['voice.wav', 'lucide-music'],
  ['main.ts', 'lucide-file-code-2'],
])('shows a distinct mark for %s at the requested size', (path, mark) => {
  const { container } = render(<FileTypeIcon path={path} className="size-3" />);
  const icon = container.querySelector('svg');
  expect(icon).toHaveClass(mark, 'size-3', 'shrink-0');
  expect(icon).not.toHaveClass('size-3.5');
});
