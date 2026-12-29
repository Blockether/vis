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
  'node_modules/@fontsource-variable/hanken-grotesk': {
    label: 'Hanken Grotesk', version: '5.3.1',
    integrity: 'sha512-ySeVPck2WO9F12RQchVM102SIfKWVR7mnP0cMBMO9XN2hKduqluDJkZ3mCVKRcWP9YaZj4ZZ9gKNitzGc9izFA==',
    pins: {
      'LICENSE': 'f45f60ca871850c58d8dc9c973bd6fcad40c137e9d037172b961e8ca68c87ef7',
      'files/hanken-grotesk-cyrillic-ext-wght-italic.woff2': '39b6cc87d1b7b49f9d6e7b07cd33c1f5de92887327ac8952f95984ce91e24a76',
      'files/hanken-grotesk-cyrillic-ext-wght-normal.woff2': '7ba47c78279dc529afe577dc2476bc8fd3c0e32f78efa26dca9f9382d49a157d',
      'files/hanken-grotesk-latin-ext-wght-italic.woff2': '8f7c62f4f329d4f4316da96983f72c65a8aab99387f98d2efc0871f24580ba04',
      'files/hanken-grotesk-latin-ext-wght-normal.woff2': '768af2923e0ab1549f1dfba0a5c8ea749c4c01f01d8e77ffaf7fcd12f57a0a24',
      'files/hanken-grotesk-latin-wght-italic.woff2': 'bb432642d7e97d11bd8f7adbcb79dc69b772211c9b6eae5251a969496674d299',
      'files/hanken-grotesk-latin-wght-normal.woff2': 'e9201eddf1d41d0b62253295d869ce3cf65768f7102b797f02c7f8c876b4a9d5',
      'files/hanken-grotesk-vietnamese-wght-italic.woff2': '9cc0e526c305581eea460a98792973c3161c30051ca704a1eb7788906a2b330f',
      'files/hanken-grotesk-vietnamese-wght-normal.woff2': '992b5d147edde9d637ce22e7bb9cc9e6909c05410226b36a2e581ada9877eb4a',
      'index.css': 'd450d5dacc8088361bdab96394844a50606ad645af769cbfd1758c2cccd97400',
      'wght-italic.css': 'ed37ab91bc8673118da62e05fe4ed7dc660321e48c28117c9b1b7c00aa4f6a2f',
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

// KaTeX 0.16.47 ships math fonts alongside its MIT-licensed renderer.
export const fontNotices = {
  ...fonts,
  'node_modules/katex': {
    label: 'KaTeX',
    pins: {
      'LICENSE': '766ccc1f306c885aa45542a9846bbd0a505b27a0374f146778171c2254ce18e3',
      'dist/fonts/KaTeX_AMS-Regular.ttf': '68534840bcfdd2bffb6f0e8deb48684dd01e7f04ea2813267577afb906de1d13',
      'dist/fonts/KaTeX_AMS-Regular.woff': '30da91e84c893f875e252689faebdc590b2871145e8adc7f9a9d4dbd8ce0b251',
      'dist/fonts/KaTeX_AMS-Regular.woff2': '0cdd387c9590a1a9f9794560022dbb59654a7d86f187aa0c81495ad42d3a7308',
      'dist/fonts/KaTeX_Caligraphic-Bold.ttf': '07d8e303ce4fc12b4bb54f1004170dd190a1f3db45d400fe68060df3e0897268',
      'dist/fonts/KaTeX_Caligraphic-Bold.woff': '1ae6bd7475590e97e7f145a89e09ccde322f7a6bc0b91607b1c8b8ee28290fed',
      'dist/fonts/KaTeX_Caligraphic-Bold.woff2': 'de7701e42cf1f4cf0b766c03fb27977207eee2f4fd5d76fa82188406da43ea4c',
      'dist/fonts/KaTeX_Caligraphic-Regular.ttf': 'ed0b74372feefcbb9c0666b2e210da37b7e49fa7fbbf3eeb11db5f693dacfbb7',
      'dist/fonts/KaTeX_Caligraphic-Regular.woff': '3398dd02302557a793f2863f88e02d96ce10df2abffa07c8e9fa90775116e65c',
      'dist/fonts/KaTeX_Caligraphic-Regular.woff2': '5d53e70ad607c2352162dec9e0923fb54ecdafaccbf604cd8dcf7d00facb989b',
      'dist/fonts/KaTeX_Fraktur-Bold.ttf': '9163df9c7122432e6495b4229fa9071cf9ae86a758ae5efc4924ec2e1a6dbce1',
      'dist/fonts/KaTeX_Fraktur-Bold.woff': '9be7ceb88004ab8ad124082246fbfcca4091e36385d4ec6ed1df67375dad50fb',
      'dist/fonts/KaTeX_Fraktur-Bold.woff2': '74444efd593c005e3f4573b44524704c0af0a937fe911cca9e94068d0d140d3f',
      'dist/fonts/KaTeX_Fraktur-Regular.ttf': '1e6f9579e90e2cac37f8f60a597c436e075c114385652b7cbeb0dec0421291b3',
      'dist/fonts/KaTeX_Fraktur-Regular.woff': '5e28753be717dac97f559f49bc10be9cf3c124ddcabda6659d11cb68febc6463',
      'dist/fonts/KaTeX_Fraktur-Regular.woff2': '51814d270d06ff0255dba0799994fa4d8c84d11f09951d47595f4abb1f3602dc',
      'dist/fonts/KaTeX_Main-Bold.ttf': '138ac28d1663b3037e9c5f52371fa5c63d8324f4a38d22cd573e6ea3a3fd0cf8',
      'dist/fonts/KaTeX_Main-Bold.woff': 'c76c5d696297d51b9cb1639c7da4334f0e7dec81b42b11213b5e25ef671bb822',
      'dist/fonts/KaTeX_Main-Bold.woff2': '0f60d1b897938ec918c8ce073092411baf9438f6739465693ff18b0f9d20b021',
      'dist/fonts/KaTeX_Main-BoldItalic.ttf': '70ee1f64a20f2048c21940ef46d0144fd215baa953ca69afd1e31e98544f708f',
      'dist/fonts/KaTeX_Main-BoldItalic.woff': 'a6f7ec0d846ac7ad975adb8959c37ed49b94acbc4ae436db9ce9e20287e4a64c',
      'dist/fonts/KaTeX_Main-BoldItalic.woff2': '99cd42a3c072d918f2f44984a807cf7aa16e13545fd0875fc07c6c65f99e715b',
      'dist/fonts/KaTeX_Main-Italic.ttf': '0d85ae7cc30f23790a7f1a58c4a112fdca8aae769b6ba11429af1d98b1b6cb3a',
      'dist/fonts/KaTeX_Main-Italic.woff': 'f1d6ef86f3b11a528bd5185199bd2443ecb2b0dead96d88674b5a2c12be24bdf',
      'dist/fonts/KaTeX_Main-Italic.woff2': '97479ca6cce906abc961ecac96faa5f9ca2e61b8e7670d475826bcdee9a7c267',
      'dist/fonts/KaTeX_Main-Regular.ttf': 'd0332f52868370fd83ae7fa46470f90c8f2eab2fcf12bc4f88080b340c95a830',
      'dist/fonts/KaTeX_Main-Regular.woff': 'c6368d87e8a1a3a5d337623d83d8dc4b868f242a9ad476237d6f8d1e0f168cdc',
      'dist/fonts/KaTeX_Main-Regular.woff2': 'c2342cd8b869e01752a9321dc17213fc40d4d04c79688c1d43f2cf316abd7866',
      'dist/fonts/KaTeX_Math-BoldItalic.ttf': 'f9377ab0271cda59af24bcffbd46a4d0c8a3572ffafdbb38de2ad5ea7b0d5ee5',
      'dist/fonts/KaTeX_Math-BoldItalic.woff': '850c0af5c2238497febaf5e461d880bf458c341f42f4f330f1b1ab5698b1998e',
      'dist/fonts/KaTeX_Math-BoldItalic.woff2': 'dc47344dbb6cb5b655c8460d561f4df5f501b90c804ad3c6cec65fe322351ab1',
      'dist/fonts/KaTeX_Math-Italic.ttf': '08ce98e51b04d58945a301e639e02b6998af29fdfd61a7b8afdd07bbfc479d4a',
      'dist/fonts/KaTeX_Math-Italic.woff': '8a8d244581371912b8f3f5a23e2437cb2a59cd9bcaebb0346e722c05737a2571',
      'dist/fonts/KaTeX_Math-Italic.woff2': '7af58c5ec8f132a2ddde9027c6d7814decce4d3b822a11192a42a20e2e973264',
      'dist/fonts/KaTeX_SansSerif-Bold.ttf': '1ece03f79f95277d57dc7f6b435a74e1379b0d46104a8530286b60ff49369ea0',
      'dist/fonts/KaTeX_SansSerif-Bold.woff': 'ece03cfd83e22c212cdef66feb8442d25a083beb988db3f1883f3f9738d750ba',
      'dist/fonts/KaTeX_SansSerif-Bold.woff2': 'e99ae51144bf1232efcc1bfe5add36262c6866b0faab24fa75740e1b98577a62',
      'dist/fonts/KaTeX_SansSerif-Italic.ttf': '3931dd81faed86ba021bb2bbdc36f5bed9a38d6b4f4077aca59b265aa1b02083',
      'dist/fonts/KaTeX_SansSerif-Italic.woff': '91ee67500cc0129aa0ace3ac5c61ff1692102f0f31d02b69347fba35dcb75bf2',
      'dist/fonts/KaTeX_SansSerif-Italic.woff2': '00b26ac825e2095056396e0553b8ac26d3f8ad158c3826e28b4c45b385c4714a',
      'dist/fonts/KaTeX_SansSerif-Regular.ttf': 'f36ea897e19f4a2e571d1e900e4e3710e438deb05a842486045ba0a3e616a4ad',
      'dist/fonts/KaTeX_SansSerif-Regular.woff': '11e4dc8a6471ff6d6ee561d53d10fde8f7489e798257ff449c5d37c197435605',
      'dist/fonts/KaTeX_SansSerif-Regular.woff2': '68e8c73ef42afd3ccec58bf0fba302cce448938e7fc020a5e31f8a952eee1342',
      'dist/fonts/KaTeX_Script-Regular.ttf': '1c67f068fea8bb09bf099c088b1cf64bd27516a6e07f4684344873564bb66a67',
      'dist/fonts/KaTeX_Script-Regular.woff': 'd96cdf2b3bdd4d64a8fd5f74a4c467f123a8a73931cd435889f08ffaf9bf947a',
      'dist/fonts/KaTeX_Script-Regular.woff2': '036d4e95149b69ff9bcc0cd55771efeb25ffa3947293e69acd78d5ac328c684b',
      'dist/fonts/KaTeX_Size1-Regular.ttf': '95b6d2f1a50173bfedb8c63e1d1c99b10427d0a4df4201cb44513b226951a22b',
      'dist/fonts/KaTeX_Size1-Regular.woff': 'c943cc986384f59e86bea5fd7dc50a9c4dfe567a7c05eb40d6790720dead97c9',
      'dist/fonts/KaTeX_Size1-Regular.woff2': '6b47c40166b6dbe21a5dfca7718413f2147fd2399be1ba605d8ad39cedf25dfe',
      'dist/fonts/KaTeX_Size2-Regular.ttf': 'a6b2099fb555c60e3a0db3a08842ebf1d732c6eb4e4bf44913613bed4fc4e39b',
      'dist/fonts/KaTeX_Size2-Regular.woff': '2014c523c3210bcc166648c4d4cc57f05b747df07a24277bf71c51e67dc79e3d',
      'dist/fonts/KaTeX_Size2-Regular.woff2': 'd04c54219f9eaec6d4d4fd42dfb28785975a4794d6b2fc71e566b9cd6db842dd',
      'dist/fonts/KaTeX_Size3-Regular.ttf': '500e04d54f0d51666332c9d2089aa803be22aa878eca539e59fa53c6e522b082',
      'dist/fonts/KaTeX_Size3-Regular.woff': '6ab6b62e9b62dae2c00dd90f791bd10950be0ecc3490d7d6045f51c2e8fe0949',
      'dist/fonts/KaTeX_Size3-Regular.woff2': '73d591271b1604960cb10bb90fee021670af7297017e0e98480b332d11f51995',
      'dist/fonts/KaTeX_Size4-Regular.ttf': 'c647367d1dd4e162468717d020e1fc0f1dc5c26ebfdffbe55261713bf88c5877',
      'dist/fonts/KaTeX_Size4-Regular.woff': '99f9c6750b489c9462bf04900bd3f939df9b829339daaaaa99ef5495cdddea58',
      'dist/fonts/KaTeX_Size4-Regular.woff2': 'a4af7d414440a1c1790825cfb700cf9cf43b0f2c4b04f0ebc523011ad9853ec0',
      'dist/fonts/KaTeX_Typewriter-Regular.ttf': 'f01f3e87d9c6a61c0c081ceb577abd864eb00a612f7ac1620dd6915fad2ef5aa',
      'dist/fonts/KaTeX_Typewriter-Regular.woff': 'e14fed02b1aba7ce9f5afd5844b5d0321b22351febc720e0de8b8723527609f7',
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
