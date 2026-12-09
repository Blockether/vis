import { expect, it } from 'vitest';
import fixture from '../../../../contract/fixtures/file-links.json';
import { fileLinkLabel } from './file-links';

it.each(fixture.cases)('labels a link to a file: $name', ({ href, label, shown }) => {
  expect(fileLinkLabel(href, label)).toBe(shown);
});
