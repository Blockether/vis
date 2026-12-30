// A person must be able to read each word that a component shows. A colour that fits one theme or one surface
// can vanish on another one, such as accent ink on an accent fill.
import assert from 'node:assert/strict';

const LEAST = 3;

/** Each word below the least contrast with what is behind it. A disabled control may be faint. */
function faintWords(root, least) {
  const paint = Object.assign(document.createElement('canvas'), { width: 1, height: 1 }).getContext('2d', { willReadFrequently: true });
  const known = new Map();
  const channels = (color) => {
    if (!known.has(color)) {
      paint.clearRect(0, 0, 1, 1);
      paint.fillStyle = color;
      paint.fillRect(0, 0, 1, 1);
      const [r, g, b, a] = paint.getImageData(0, 0, 1, 1).data;
      known.set(color, [r, g, b, a / 255]);
    }
    return known.get(color);
  };
  const over = ([r, g, b, a], under) => [r, g, b].map((value, at) => value * a + under[at] * (1 - a));
  const light = (rgb) => {
    const [r, g, b] = rgb.map(value => value / 255).map(value => value <= 0.04045 ? value / 12.92 : ((value + 0.055) / 1.055) ** 2.4);
    return 0.2126 * r + 0.7152 * g + 0.0722 * b;
  };
  /** The colour behind an element, or null when a picture or a drawing is there. */
  const behind = (element) => {
    const layers = [];
    const words = element.getBoundingClientRect();
    const isUnder = (drawing) => {
      const { left, right, top, bottom } = drawing.getBoundingClientRect();
      return left <= words.left && right >= words.right && top <= words.top && bottom >= words.bottom;
    };
    for (let node = element; node; node = node.parentElement) {
      if ([...node.children].some(child => child.matches('svg, img, canvas, video') && isUnder(child))) return null;
      const style = getComputedStyle(node);
      if (style.backgroundImage !== 'none') return null;
      const layer = channels(style.backgroundColor);
      if (layer[3]) layers.push(layer);
      if (layer[3] === 1) break;
    }
    return layers.reduceRight((under, layer) => over(layer, under), [255, 255, 255]);
  };
  const found = new Set();
  const texts = document.createTreeWalker(root, NodeFilter.SHOW_TEXT);
  while (texts.nextNode()) {
    const element = texts.currentNode.parentElement;
    const words = texts.currentNode.data.trim();
    if (!/[\p{L}\p{N}]/u.test(words) || element.closest('svg, canvas, video, script, style, :disabled, [aria-disabled=true], [inert], [data-placeholder]')) continue;
    if (!element.checkVisibility({ opacityProperty: true, visibilityProperty: true })) continue;
    const { width, height } = element.getBoundingClientRect();
    if (width < 2 || height < 2) continue;
    const under = behind(element);
    if (!under) continue;
    const [r, g, b, a] = channels(getComputedStyle(element).color);
    let strength = a;
    for (let node = element; node && node !== root; node = node.parentElement) strength *= Number(getComputedStyle(node).opacity);
    const [high, low] = [light(over([r, g, b, strength], under)), light(under)].sort((one, two) => two - one);
    const ratio = (high + 0.05) / (low + 0.05);
    if (ratio < least) found.add(`${element.closest('[data-component]')?.dataset.component}: "${words.slice(0, 40)}" has ${ratio.toFixed(2)}:1`);
  }
  return [...found];
}

export async function checkContrast(page, scope = '[data-preview]') {
  const found = await page.locator(scope).evaluateAll((roots, [body, least]) => {
    const read = new Function('return ' + body)();
    return roots.flatMap(root => read(root, least));
  }, [faintWords.toString(), LEAST]);
  assert.deepEqual([...new Set(found)], [], `Text has less than ${LEAST}:1 contrast`);
}
