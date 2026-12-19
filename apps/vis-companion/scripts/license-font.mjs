import { createHash } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';

// Only these unmodified font files, never a general OFL exception.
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

export const fonts = {
  'node_modules/@fontsource-variable/jetbrains-mono': {
    label: 'JetBrains Mono', version: '5.3.0', integrity, pins,
  },
  'node_modules/@fontsource-variable/inter': {
    label: 'Inter', version: '5.3.2',
    integrity: 'sha512-uCZvVMkXSHx/ZIfx4ahVFFH1iyI+Lm2utPI5X12NXXfoAjWBm50tC6N9clm5vBrAl0Fm0sa5Vrnr1qYGcEs67A==',
    pins: {
      'files/inter-cyrillic-ext-wght-italic.woff2': 'dfa9381011695d66bacda34c27d4d06ff0cb6cd4d3ce96a01fd7fbca79066b38',
      'files/inter-cyrillic-ext-wght-normal.woff2': '3dbdfc81234bd786067d769931f1d0906c68d28680f642b5a3f2de7b46abb0fe',
      'files/inter-cyrillic-wght-italic.woff2': 'afd287395ebe76e4d05ca731e1bd128f64375ae30b1bcd2fb0b26c3b793aa80f',
      'files/inter-cyrillic-wght-normal.woff2': '1edcfd00add24ab7d3d5615c581ebcfcb05f18490679092d25ed39551dba086c',
      'files/inter-greek-ext-wght-italic.woff2': '76ad34b01e090a033bdaa2f7e246c2973930d8a58339ad2472d5ae303fe7d8bd',
      'files/inter-greek-ext-wght-normal.woff2': '9f4d457df581f97116a801ebbb317f42fd18c15362ac63622dcd783d757de798',
      'files/inter-greek-wght-italic.woff2': 'b4dfbc2badd45224c9097bdf905c16c26955adf794b9987be57ba1f3741e5de3',
      'files/inter-greek-wght-normal.woff2': '3200c2fa36ae1ea9bf3090889e9c3fb97cab4422df551400eb46c2dca3c93ae3',
      'files/inter-latin-ext-wght-italic.woff2': '7ebe1c7b50e945491741592799c5bc6095217f8f683e125a7bdd1eda6021d1eb',
      'files/inter-latin-ext-wght-normal.woff2': '8bfb02595f5ea5b0869793008207c2b3cd9f8bebb4760c53f761c23c5d80b110',
      'files/inter-latin-wght-italic.woff2': '94073473b0d3759d87f0e7553950f69e296c6def2164c83967e3bce5ea404ade',
      'files/inter-latin-wght-normal.woff2': '7607354f1c7c3affaa83d5efbc70b35528d5f4a9d2976f5537c21a5ffc9caa90',
      'files/inter-vietnamese-wght-italic.woff2': '315fe9c5d336067e676e3dea23b01c715f52e124943c306fd14b4a3ed3a3e97a',
      'files/inter-vietnamese-wght-normal.woff2': 'b3d4ae8f6a279afbc6693def1554dfdd725aa35e3fef0ded09e227c644a858be',
      'index.css': '85daf1376862aed7ef45155866b3f6fa42c17a9f4ab6d9d7c68c2f66e5c3b8e3',
      'wght-italic.css': 'a6e38d2c175c9169debd1a10da8ca993a3dfcaed181ac6a86dd41e75d6d4d1bc',
      'LICENSE': '3b0a5fca3d17942cde889069889dedbbbd075e9b599968c82a95f4d944e9b345',
    },
  },
};

export function approvedInput(owner, path) {
  return Object.hasOwn(fonts[owner].pins, path.slice(owner.length + 1));
}

export function approvedFont(root, path, entry) {
  const spec = fonts[path];
  const name = path.split('/').at(-1);
  return entry?.version === spec.version && entry.license === 'OFL-1.1' && entry.integrity === spec.integrity &&
    entry.resolved === `https://registry.npmjs.org/@fontsource-variable/${name}/-/${name}-${spec.version}.tgz` &&
    Object.entries(spec.pins).every(([file, sha]) => hash(readFileSync(join(root, path, file))) === sha);
}

export function checkFonts(out, names) {
  const issues = [];
  const expected = new Set(Object.values(fonts).flatMap(({ pins }) =>
    Object.entries(pins).filter(([file]) => file.endsWith('.woff2')).map(([, sha]) => sha)));
  const check = (name, bytes) => {
    const sha = hash(bytes);
    if (!expected.has(sha)) issues.push(`${name}: unapproved font bytes`);
  };
  for (const name of names) {
    const file = join(out, name);
    if (/\.(woff2?|ttf|otf)$/i.test(name)) check(name, readFileSync(file));
    if (!/\.(html|css)$/.test(name)) continue;
    const text = readFileSync(file, 'utf8');
    if (name.endsWith('.html')) {
      for (const [path, { label }] of Object.entries(fonts)) {
        const notice = readFileSync(join(import.meta.dirname, '..', path, 'LICENSE'), 'utf8');
        if (!text.includes(`<pre>${notice}</pre>`)) issues.push(`${name}: missing ${label} notice`);
      }
    }
    for (const match of text.matchAll(/data:font\/[^;]+;base64,([A-Za-z0-9+/=]+)/g)) check(name, Buffer.from(match[1], 'base64'));
  }
  return issues;
}
