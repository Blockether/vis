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
  'node_modules/@fontsource-variable/fira-code': {
    label: 'Fira Code', version: '5.3.1',
    integrity: 'sha512-oAo260uOuppbU9jM3fHISk7EFMiV2Rl9s1Lfd5NGVS9yJIUAjdtraTTz1iCL/glrum7T8oWOuiqj2MnoSdBIrg==',
    pins: {
      'LICENSE': '126cd7bf732b86f42885f1fbf682e6aeea456672c7fdb99f2d557ec44e468a28',
      'files/fira-code-cyrillic-ext-wght-normal.woff2': '6d7c26d616350953ed751b3ba96aa1c2154b57e09effa463abb6005c2eb4b6ef',
      'files/fira-code-cyrillic-wght-normal.woff2': 'b0ea81e7827ccb1e8258b911e632b694e898fe15665fab3ed0d12bc565288a34',
      'files/fira-code-greek-ext-wght-normal.woff2': 'dc6cb5824a57bcf2be92811dfde22c8e3ad701a8f29bb1c9f82c7b2e64a52eb0',
      'files/fira-code-greek-wght-normal.woff2': '2f0318b51ce6418b00b597868aa877c93b272bfdbc419e404c2fece09f488cae',
      'files/fira-code-latin-ext-wght-normal.woff2': '801677342d1191c5e964719bbcb5834f5da3c39a00e1e1501f450b1379fcc116',
      'files/fira-code-latin-wght-normal.woff2': '771bf4b79a97fc005d12866168bd39d868a9dd3d5903008fe8b796723c8a56f4',
      'files/fira-code-symbols2-wght-normal.woff2': 'a0599035b56206d09bc1873c2a025c647f8fb5cd7c0921999aeff7435997eb7d',
      'index.css': '51a85c682740907af9af3c411ebc673211b91e66d2bf03032ec01f98798f57a6',
    },
  },
  'node_modules/@fontsource-variable/jetbrains-mono': {
    label: 'JetBrains Mono', version: '5.3.0', integrity, pins,
  },
};

export function approvedInput(owner, path) {
  return Object.hasOwn(fonts[owner].pins, path.slice(owner.length + 1));
}

export function approvedFont(root, path, entry) {
  const spec = fonts[path];
  const name = path.split('/').at(-1);
  return entry?.version === spec.version && entry.license === 'OFL-1.1' && entry.integrity === spec.integrity &&
    entry.resolved === `https://registry.npmjs.org/${path.slice('node_modules/'.length)}/-/${name}-${spec.version}.tgz` &&
    Object.entries(spec.pins).every(([file, sha]) => hash(readFileSync(join(root, path, file))) === sha);
}

// KaTeX 0.16.47 ships math fonts alongside its MIT-licensed renderer. Vis ships only the WOFF2
// files, so a TTF or WOFF file in a build is an error.
export const fontNotices = {
  ...fonts,
  'node_modules/katex': {
    label: 'KaTeX',
    pins: {
      'LICENSE': '766ccc1f306c885aa45542a9846bbd0a505b27a0374f146778171c2254ce18e3',
      'dist/fonts/KaTeX_AMS-Regular.woff2': '0cdd387c9590a1a9f9794560022dbb59654a7d86f187aa0c81495ad42d3a7308',
      'dist/fonts/KaTeX_Caligraphic-Bold.woff2': 'de7701e42cf1f4cf0b766c03fb27977207eee2f4fd5d76fa82188406da43ea4c',
      'dist/fonts/KaTeX_Caligraphic-Regular.woff2': '5d53e70ad607c2352162dec9e0923fb54ecdafaccbf604cd8dcf7d00facb989b',
      'dist/fonts/KaTeX_Fraktur-Bold.woff2': '74444efd593c005e3f4573b44524704c0af0a937fe911cca9e94068d0d140d3f',
      'dist/fonts/KaTeX_Fraktur-Regular.woff2': '51814d270d06ff0255dba0799994fa4d8c84d11f09951d47595f4abb1f3602dc',
      'dist/fonts/KaTeX_Main-Bold.woff2': '0f60d1b897938ec918c8ce073092411baf9438f6739465693ff18b0f9d20b021',
      'dist/fonts/KaTeX_Main-BoldItalic.woff2': '99cd42a3c072d918f2f44984a807cf7aa16e13545fd0875fc07c6c65f99e715b',
      'dist/fonts/KaTeX_Main-Italic.woff2': '97479ca6cce906abc961ecac96faa5f9ca2e61b8e7670d475826bcdee9a7c267',
      'dist/fonts/KaTeX_Main-Regular.woff2': 'c2342cd8b869e01752a9321dc17213fc40d4d04c79688c1d43f2cf316abd7866',
      'dist/fonts/KaTeX_Math-BoldItalic.woff2': 'dc47344dbb6cb5b655c8460d561f4df5f501b90c804ad3c6cec65fe322351ab1',
      'dist/fonts/KaTeX_Math-Italic.woff2': '7af58c5ec8f132a2ddde9027c6d7814decce4d3b822a11192a42a20e2e973264',
      'dist/fonts/KaTeX_SansSerif-Bold.woff2': 'e99ae51144bf1232efcc1bfe5add36262c6866b0faab24fa75740e1b98577a62',
      'dist/fonts/KaTeX_SansSerif-Italic.woff2': '00b26ac825e2095056396e0553b8ac26d3f8ad158c3826e28b4c45b385c4714a',
      'dist/fonts/KaTeX_SansSerif-Regular.woff2': '68e8c73ef42afd3ccec58bf0fba302cce448938e7fc020a5e31f8a952eee1342',
      'dist/fonts/KaTeX_Script-Regular.woff2': '036d4e95149b69ff9bcc0cd55771efeb25ffa3947293e69acd78d5ac328c684b',
      'dist/fonts/KaTeX_Size1-Regular.woff2': '6b47c40166b6dbe21a5dfca7718413f2147fd2399be1ba605d8ad39cedf25dfe',
      'dist/fonts/KaTeX_Size2-Regular.woff2': 'd04c54219f9eaec6d4d4fd42dfb28785975a4794d6b2fc71e566b9cd6db842dd',
      'dist/fonts/KaTeX_Size3-Regular.woff2': '73d591271b1604960cb10bb90fee021670af7297017e0e98480b332d11f51995',
      'dist/fonts/KaTeX_Size4-Regular.woff2': 'a4af7d414440a1c1790825cfb700cf9cf43b0f2c4b04f0ebc523011ad9853ec0',
      'dist/fonts/KaTeX_Typewriter-Regular.woff2': '71d517d67827787cfabdf186914cc3358eda539e37931941f2b2fd4a21f68c0b',
    },
  },
};

export function checkFonts(out, names) {
  const app = join(import.meta.dirname, '..');
  for (const [file, sha] of Object.entries(fontNotices['node_modules/katex'].pins)) {
    if (hash(readFileSync(join(app, 'node_modules/katex', file))) !== sha) {
      throw new Error(`KaTeX: changed ${file}`);
    }
  }
  const issues = [];
  const expected = new Set(Object.values(fontNotices).flatMap(({ pins }) =>
    Object.entries(pins).filter(([file]) => /\.(woff2?|ttf)$/.test(file)).map(([, sha]) => sha)));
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
      for (const [path, { label }] of Object.entries(fontNotices)) {
        const notice = readFileSync(join(import.meta.dirname, '..', path, 'LICENSE'), 'utf8');
        if (!text.includes(`<pre>${notice}</pre>`)) issues.push(`${name}: missing ${label} notice`);
      }
    }
    for (const match of text.matchAll(/data:font\/[^;]+;base64,([A-Za-z0-9+/=]+)/g)) check(name, Buffer.from(match[1], 'base64'));
  }
  return issues;
}
