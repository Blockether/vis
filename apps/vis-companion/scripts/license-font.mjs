import { createHash } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';

// Only these unmodified font files, never a general OFL exception.
export const font = 'node_modules/@fontsource-variable/jetbrains-mono';
const integrity = 'sha512-F32xpS2NsGYoQi2ADSkKTgpJj7ozajsGgDJ8woTnqjmIB+dxDIqImjl4pXZVEExu8UFZ2ndhmX18EBS/hdz3Lw==';
const pins = {
  'files/jetbrains-mono-cyrillic-ext-wght-italic.woff2': '1b53536573e8f2e886848fee9a53c278a8f92b02ac794a83437ad9277120df47',
  'files/jetbrains-mono-cyrillic-ext-wght-normal.woff2': '593ccd6fe36e299e151aeae4521be9bfe83ac487d96d7cdb44f50be4a04041c7',
  'files/jetbrains-mono-cyrillic-wght-italic.woff2': '8df3ca627bd8e1cb0e5414f7429fe7a2cf82732b0fc43f2d05bc2c471b64fcfc',
  'files/jetbrains-mono-cyrillic-wght-normal.woff2': 'd274604c40757f98f07df623a8b8fb5194508a6fa4f5413a7a107f09e3b7452a',
  'files/jetbrains-mono-greek-wght-italic.woff2': '9e1c1dd086c8aac0cdaee04d370711ad062750250fbf249b8b4b83ede5bb839a',
  'files/jetbrains-mono-greek-wght-normal.woff2': 'ee863198077f3093ffa81c072581cc4bd608a04e60a8a9c0b846396ce4f14109',
  'files/jetbrains-mono-latin-ext-wght-italic.woff2': '60652c78382d7e5021ce4c3ed8985fc41d8f3d1b1a3bedcec2a44ed8979fe5eb',
  'files/jetbrains-mono-latin-ext-wght-normal.woff2': '79bfdab9ba467e26eea4122e6f2567e188dd8a09a8c730d501fc487c4ab99c6e',
  'files/jetbrains-mono-latin-wght-italic.woff2': 'a8afa085e9ca5e53434e2ee918ba6b65c7dd4dda56509976b36591478c99d62e',
  'files/jetbrains-mono-latin-wght-normal.woff2': '18be452724bfdc236c074ca94a249a7f41a86752c7d04ab258ce9ed5651f6a7e',
  'files/jetbrains-mono-vietnamese-wght-italic.woff2': 'b156cfa6a1ae7f2a55d324d859f6e6054fcf4655282f0478fcca56cc404324e5',
  'files/jetbrains-mono-vietnamese-wght-normal.woff2': '2288795da89dd97e648954b96e22b4501bd85dfc453264460b252f888b582ca2',
  'index.css': '80d90ee9a29b8673c4dffdaf5589e98814295218d371a6227a9a91d563250f6f',
  'wght-italic.css': '2a508604325cf9c2870bee66035735599efe8785d308563469e64fe38fe72cd6',
  'LICENSE': '403581b69dac5cff4079205e01c6b467e56af449ecbd7247693ddb1baafa005b',
};
const hash = (bytes) => createHash('sha256').update(bytes).digest('hex');

export function approvedInput(path) {
  return Object.hasOwn(pins, path.slice(font.length + 1));
}

export function approvedFont(root, entry) {
  return entry?.version === '5.3.0' && entry.license === 'OFL-1.1' && entry.integrity === integrity &&
    entry.resolved === 'https://registry.npmjs.org/@fontsource-variable/jetbrains-mono/-/jetbrains-mono-5.3.0.tgz' &&
    Object.entries(pins).every(([file, sha]) => hash(readFileSync(join(root, font, file))) === sha);
}

export function checkFonts(out, names) {
  const issues = [];
  const expected = new Set(Object.entries(pins).filter(([file]) => file.endsWith('.woff2')).map(([, sha]) => sha));
  const check = (name, bytes) => {
    const sha = hash(bytes);
    if (!expected.has(sha)) issues.push(`${name}: unapproved font bytes`);
  };
  for (const name of names) {
    const file = join(out, name);
    if (/\.(woff2?|ttf|otf)$/i.test(name)) check(name, readFileSync(file));
    if (!/\.(html|css)$/.test(name)) continue;
    const text = readFileSync(file, 'utf8');
    if (name.endsWith('.html') && !text.includes(`<pre>${readFileSync(join(import.meta.dirname, '..', font, 'LICENSE'), 'utf8')}</pre>`)) {
      issues.push(`${name}: missing JetBrains Mono notice`);
    }
    for (const match of text.matchAll(/data:font\/[^;]+;base64,([A-Za-z0-9+/=]+)/g)) check(name, Buffer.from(match[1], 'base64'));
  }
  return issues;
}
