// @vitest-environment jsdom
import { cleanup, render } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';
import { NumberedCode } from '@/components/NumberedCode/NumberedCode';

afterEach(cleanup);

it('counts and marks source lines without putting the gutter in the code', () => {
  const { container, rerender } = render(<NumberedCode text={'before\ncheck\nafter'} start_line={99} marks={[100]} />);
  const numbers = [...container.querySelectorAll('[data-code-number]')];
  expect(numbers.map((node) => node.textContent)).toEqual(['99', '100', '101']);
  for (const number of numbers) expect(number).toHaveClass('text-right', 'select-none');
  expect(numbers[0]).not.toHaveClass('text-err');
  expect(numbers[1]).toHaveClass('text-err');
  expect(container.querySelector('[data-code-mark="100"]')).toHaveClass('bg-err-surface');
  rerender(<NumberedCode text={'10  before\n11  check'} marks={[2]} />);
  expect(container.querySelector('[data-code-number]')).toBeNull();
  expect(container.querySelector('[data-code-mark="2"]')).toHaveTextContent('11 check');
});
