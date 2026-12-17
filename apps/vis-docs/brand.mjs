// Run node apps/vis-docs/brand.mjs after changing the CUT artwork.
import { mkdir, writeFile } from 'node:fs/promises';
import sharp from 'sharp';

const root = new URL('../../', import.meta.url);
const web = 'apps/vis-companion/public/';
const native = 'apps/vis-companion/native-assets/';
const docs = 'resources/vis-docs/assets/';
const ink = '#101216';
const paper = '#faf9f5';
const yellow = '#ffda00';
const v = '<path d="M0 0H34L39 16L9 26Z M23 66L52 56L59 78L84 0H118L78 110H39Z"/>';
const stripe = '<path d="M11 32L41 22L50 50L21 60Z"/>';
const letters = '<circle cx="138" cy="10" r="15"/><path d="M123 29H153V110H123Z M242 37C230 28 217 25 203 25C179 25 165 36 165 53C165 83 213 76 213 87C213 95 189 94 174 82L161 101C173 110 188 113 203 113C229 113 243 102 243 85C243 54 195 61 195 50C195 43 215 44 230 54Z"/>';

async function save(path, data) {
  const url = new URL(path, root);
  await mkdir(new URL('.', url), { recursive: true });
  await writeFile(url, data);
}

// Embedded SVG follows the color-scheme of its host, even on a manual theme.
function word(color, adaptive = false) {
  const style = adaptive ? `<style>@media(prefers-color-scheme:dark){svg{fill:${paper}}}</style>` : '';
  return `<svg xmlns="http://www.w3.org/2000/svg" width="243" height="118" viewBox="0 -5 243 118" fill="${color}">${style}${v}${letters}<g fill="${yellow}">${stripe}</g></svg>`;
}

function icon(size, width, radius, { mono = false, dark = false, adaptive = false } = {}) {
  const bg = radius == null ? '' : `<rect width="100%" height="100%" rx="${radius}" fill="${dark ? paper : ink}"/>`;
  const color = mono ? '#fff' : dark ? ink : paper;
  const style = adaptive
    ? `<style>@media(prefers-color-scheme:dark){rect{fill:${paper}}svg>g{fill:${ink}}}</style>`
    : '';
  return `<svg xmlns="http://www.w3.org/2000/svg" width="${size}" height="${size}" viewBox="0 0 ${size} ${size}">${style}${bg}<g transform="translate(${size / 2} ${size / 2}) scale(${width / 118}) translate(-59 -55)" fill="${color}">${v}<g fill="${mono ? color : yellow}">${stripe}</g></g></svg>`;
}

async function png(path, svg, height, opaque = false) {
  const image = sharp(Buffer.from(svg), { density: 288 }).resize({ height });
  await save(path, await (opaque ? image.removeAlpha() : image.ensureAlpha()).png().toBuffer());
}

await save(web + 'assets/vis.svg', word(ink, true));
await png('logo.png', word(ink), 590);
await png('logo-dark.png', word(paper), 590);
await png(docs + 'logo.png', word(ink), 118);
await png(docs + 'logo-dark.png', word(paper), 118);
const tile = icon(100, 72, 22);
await save(web + 'assets/vis-icon.svg', icon(100, 72, 22, { adaptive: true }));
await png(web + 'vis-logo.png', tile, 512);
await png('contract/oauth/vis-logo.png', tile, 192);
await png(docs + 'favicon.png', tile, 64);
await png(web + 'assets/apple-touch-icon.png', icon(100, 68, 0), 180, true);
await png(native + 'ios/AppIcon-512@2x.png', icon(100, 68, 0), 1024, true);
await png(native + 'ios/AppIcon-dark.png', icon(100, 68, 0, { dark: true }), 1024, true);
await save(native + 'android/res/values-night/ic_launcher_background.xml',
  `<resources><color name="ic_launcher_background">${paper}</color></resources>\n`);
for (const scale of [1, 2, 3]) {
  const suffix = scale === 1 ? '' : `@${scale}x`;
  await png(`${native}ios/Splash-mark${suffix}.png`, word(ink), 64 * scale);
  await png(`${native}ios/Splash-dark${suffix}.png`, word(paper), 64 * scale);
}
for (const [density, scale] of Object.entries({ mdpi: 1, hdpi: 1.5, xhdpi: 2, xxhdpi: 3, xxxhdpi: 4 })) {
  const res = native + 'android/res/';
  for (const dark of [false, true]) {
    const launcher = `${res}mipmap-${dark ? 'night-' : ''}${density}/ic_launcher`;
    await png(launcher + '.png', icon(100, 72, 22, { dark }), 48 * scale);
    await png(launcher + '_round.png', icon(100, 64, 50, { dark }), 48 * scale);
    await png(launcher + '_foreground.png', icon(108, 46, null, { dark }), 108 * scale);
  }
  await png(`${res}drawable-${density}/ic_stat_vis.png`, icon(24, 22, null, { mono: true }), 24 * scale);
  await png(`${res}drawable-${density}/splash_mark.png`, word(ink), 64 * scale);
  await png(`${res}drawable-night-${density}/splash_mark.png`, word(paper), 64 * scale);
}
