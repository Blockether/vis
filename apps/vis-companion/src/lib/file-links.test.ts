import { expect, it } from 'vitest';
import fixture from '../../../../contract/fixtures/file-links.json';
import { fileLinkLabel, fileLocation } from './file-links';

it('never treats an attachment id starting with a digit as a file and line', () => {
  expect(fileLocation('attachment:41ceb8c6-8980-4ed2-bef6-de49c66105d8')).toBeNull();
});

it.each(fixture.cases)('labels a link to a file: $name', ({ href, label, shown }) => {
  expect(fileLinkLabel(href, label)).toBe(shown);
});
