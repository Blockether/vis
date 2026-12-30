// @vitest-environment jsdom
import { cleanup, render, screen } from '@testing-library/react';
import { createElement } from 'react';
import { afterEach, expect, it } from 'vitest';

import fixture from '../../../../contract/fixtures/web-link-labels.json';
import { LinkedText } from '@/components/LinkedText/LinkedText';
import { longUrlLabel } from './web-links';

afterEach(cleanup);

it.each(fixture.cases)('$name', ({ url, shown }) => {
  expect(longUrlLabel(url)).toBe(shown);
});

it.each(fixture.cases.filter((c) => c.url.startsWith('http')))(
  'a bare link shows its label and keeps its target: $name',
  ({ url, shown }) => {
    render(createElement('p', null, createElement(LinkedText, { text: `See ${url} now`, openPath: null })));
    const link = screen.getByRole('link', { name: shown ?? url });
    expect(link).toHaveAttribute('href', url);
    if (shown) expect(link).toHaveAttribute('title', url);
  },
);
