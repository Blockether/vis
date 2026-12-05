import { createHash } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { expect, it } from 'vitest';
import { highlightSegments, languageOfPath } from './syntax';
import { source } from './syntax.fixture.mjs';

it('keeps the recorded token paint for the display pack labels', () => {
  const registry = JSON.parse(readFileSync(new URL(
    '../../../../packages/vis-display/target/pack/registry.json', import.meta.url,
  ), 'utf8')) as {
    languages: {
      id: string;
      web?: { aliases: string[]; nativeAliases: string[] };
      public?: { aliases: string[] };
    }[];
  };
  const webIds = new Set(registry.languages.flatMap(({ id, web }) =>
    web ? [id, ...web.aliases, ...web.nativeAliases] : [],
  ));
  const ids = [...new Set([
    ...webIds,
    ...registry.languages.flatMap(({ id, public: page }) => page ? [id, ...page.aliases] : []),
  ])].sort();
  for (const id of ids) {
    const language = languageOfPath(`/dir/Example.${id.toUpperCase()}`);
    expect(Boolean(language)).toBe(webIds.has(id));
    expect(highlightSegments(source, language)).toEqual(highlightSegments(source, id));
  }
  expect(languageOfPath('/dir/.profile')).toBe('');
  expect(languageOfPath('/dir/Example.unknown-label')).toBe('');
  const labels = [...ids, ...ids.map((id) => id[0].toUpperCase() + id.slice(1)), '', 'unknown-label'];
  const rows = labels.flatMap((id) => [source, ''].map((value) => {
    const segments = highlightSegments(value, id);
    expect(segments.map(({ text }) => text).join('')).toBe(value);
    return { id, segments };
  }));
  const bytes = JSON.stringify(rows);
  expect(createHash('sha256').update(bytes).digest('hex')).toBe('bc59c6917262fb1b0d6711dac6ef5bbd0a586c112facab2dba01d70941ffc300');
});
