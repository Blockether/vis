import { expect, test } from 'vitest';
import { findings } from './audit.mjs';

const allowed = { 'GHSA-fc5q-39xc-vjpf': 'no fixed release' };

function report(id, severity, node = 'node_modules/picomatch') {
  const via = { url: `https://github.com/advisories/${id}`, severity, title: 'ReDoS' };
  return { vulnerabilities: { picomatch: { via: [via], nodes: [node] } } };
}

const lock = {
  packages: {
    'node_modules/picomatch': { dev: true },
    'node_modules/marked': {},
  },
};

const development = report('GHSA-fc5q-39xc-vjpf', 'high');
const runtime = report('GHSA-fc5q-39xc-vjpf', 'high', 'node_modules/marked');
const unlisted = report('GHSA-aaaa-bbbb-cccc', 'critical');

test.each([
  ['allowed development advisory', development, []],
  [
    'unlisted advisory',
    { vulnerabilities: { ...development.vulnerabilities, marked: unlisted.vulnerabilities.picomatch } },
    [expect.stringContaining('GHSA-aaaa-bbbb-cccc')],
  ],
  ['allowed runtime advisory', runtime, [expect.stringContaining('only in development packages')]],
  ['unused exception', { vulnerabilities: {} }, [expect.stringContaining('no longer occurs')]],
  ['failed request', { error: { code: 'ENOTFOUND' } }, [expect.stringContaining('ENOTFOUND')]],
])('reports audit findings for %s', (_case, audit, expected) => {
  expect(findings(audit, lock, allowed)).toEqual(expected);
});
