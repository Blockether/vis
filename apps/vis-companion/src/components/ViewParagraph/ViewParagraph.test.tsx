// @vitest-environment jsdom
import { render } from '@testing-library/react';
import { expect, it } from 'vitest';
import { ViewParagraph } from '@/components/ViewParagraph/ViewParagraph';

it('renders paragraph text literally and rich text as given', () => {
  const { container } = render(
    <>
      <ViewParagraph>{'**Keep literal** & safe'}</ViewParagraph>
      <ViewParagraph>
        <strong>Rich text</strong>
      </ViewParagraph>
      <ViewParagraph as="div">
        <p>Block text</p>
      </ViewParagraph>
    </>,
  );

  expect(container).toHaveTextContent('**Keep literal** & safe');
  expect(container.querySelector('strong')).toHaveTextContent('Rich text');
  const block = container.children[2];
  expect(block.tagName).toBe('DIV');
  expect(block.querySelector('p')).toHaveTextContent('Block text');
});
