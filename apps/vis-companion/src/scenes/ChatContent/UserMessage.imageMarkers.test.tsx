// @vitest-environment jsdom
import { render } from '@testing-library/react';
import { expect, it } from 'vitest';
import { UserMessage } from './ChatContent';

const shot = {
  filename: 'image.png',
  media_type: 'image/png',
  base64: 'iVBORw0KGgo=',
  size: 8,
  reference: '[IMAGE:aaaaaaaaaaaa]',
};

it('turns the composer marker of a sent picture into its chip in place', () => {
  const view = render(<UserMessage attachments={[shot]}>{'[IMAGE:aaaaaaaaaaaa] look at this'}</UserMessage>);
  expect(view.queryByText(/\[IMAGE:aaaaaaaaaaaa\]/)).not.toBeInTheDocument();
  const chips = view.getAllByRole('button', { name: /Image/ });
  expect(chips).toHaveLength(1);
  // The chip stands where the marker was, before the words.
  const text = view.container.querySelector('[data-transcript-message]')?.textContent ?? '';
  expect(text.indexOf('Image')).toBeLessThan(text.indexOf('look at this'));
});

it.each(['nie no', ', tekst'])('separates the image chip from %s', (suffix) => {
  const view = render(<UserMessage attachments={[shot]}>{`[IMAGE:aaaaaaaaaaaa]${suffix}`}</UserMessage>);
  expect(view.container.textContent).toContain(suffix.startsWith(',') ? 'Image, tekst' : 'Image nie no');
});

it('keeps a marker that no sent picture backs as text', () => {
  const view = render(<UserMessage>{'Literal [IMAGE:dddddddddddd] here'}</UserMessage>);
  expect(view.getByText(/\[IMAGE:dddddddddddd\]/)).toBeInTheDocument();
});

// User report: the chip grew a size once the bytes came, so the line wrapped again.
it('shows only the image label', () => {
  const view = render(<UserMessage attachments={[shot]}>{'[IMAGE:aaaaaaaaaaaa] look'}</UserMessage>);
  const chip = view.getByRole('button', { name: /Image/ });
  expect(chip.closest('label')?.textContent).toBe('Image');
});

it('uses the exact stored reference for a picture with an external key', () => {
  const reference = '[IMAGE external]';
  const view = render(<UserMessage attachments={[{ ...shot, reference }]}>{`${reference} saved`}</UserMessage>);
  expect(view.container.textContent).not.toContain(reference);
  expect(view.container.textContent).toContain('Image saved');
});
