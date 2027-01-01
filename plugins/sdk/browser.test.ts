import { expect, it } from 'vitest';
import { createBrowser } from 'vis-sdk-ts/browser';
import { mkdtempSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';

it('restores profiles without a window and rejects the previous tab after a switch', () => {
  const root = mkdtempSync(join(tmpdir(), 'vis-browser-'));
  try {
    const browser = createBrowser({ root });
    browser.profiles.create('Work X');
    const first = browser.tabs.open();
    const next = browser.profiles.use(first.id, 'Work X');
    expect(browser.tabs.list()).toEqual([next]);
    expect(next.id).not.toBe(first.id);
    expect(() => browser.scanX(first.id)).toThrow('Unknown tab');
    expect(() => browser.profiles.use(next.id, 'Missing')).toThrow('Unknown profile');
    expect(() => browser.profiles.create('work x')).toThrow('already exists');
    expect(createBrowser({ root }).profiles.list()).toEqual(['Default', 'Work X']);
    browser.tabs.close(next.id);
    expect(browser.tabs.list()).toEqual([]);
  } finally { rmSync(root, { recursive: true }); }
});
