// @vitest-environment jsdom
import { render } from '@testing-library/react';
import { expect, it } from 'vitest';
import { UserMessage } from './ChatContent';

const shot = {
  filename: 'image.png',
  media_type: 'image/png',
  base64: 'iVBORw0KGgo=',
  size: 8,
  reference: '[IMAGE #1]',
};

it('turns the composer marker of a sent picture into its chip in place', () => {
  const view = render(<UserMessage attachments={[shot]}>{'[IMAGE #1] look at this'}</UserMessage>);
  expect(view.queryByText(/\[IMAGE #1\]/)).not.toBeInTheDocument();
  const chips = view.getAllByRole('button', { name: /Image #1/ });
  expect(chips).toHaveLength(1);
  // The chip stands where the marker was, before the words.
  const text = view.container.querySelector('[data-transcript-message]')?.textContent ?? '';
  expect(text.indexOf('Image #1')).toBeLessThan(text.indexOf('look at this'));
});

it('keeps a marker that no sent picture backs as text', () => {
  const view = render(<UserMessage>{'Literal [IMAGE #4] here'}</UserMessage>);
  expect(view.getByText(/\[IMAGE #4\]/)).toBeInTheDocument();
});

// User report: the chip grew a size once the bytes came, so the line wrapped again.
it('names the picture without its size', () => {
  const view = render(<UserMessage attachments={[shot]}>{'[IMAGE #1] look'}</UserMessage>);
  const chip = view.getByRole('button', { name: /Image #1/ });
  expect(chip.textContent).toBe('Image #1 · image.png');
});
