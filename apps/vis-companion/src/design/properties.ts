const internal = /^--(?:_|layout-|phone-|narrow-|panel-(?:compact-|icon-)|color-space-)/;
const root = /^:root(?:\[[^\]]*\])?$/;
const themes = /^(?::root|\[data-theme)[^\s,]*(?:,\s*(?::root|\[data-theme)[^\s,]*)*$/;

/** Each variable that a style sheet sets, with its rule and the at-rules around it. */
export function declarations(sheet: string) {
  const open: string[] = [];
  const found: { name: string; value: string; rule: string; within: string[] }[] = [];
  for (const [part, head, name, value] of sheet.replace(/\/\*[\s\S]*?\*\//g, '').matchAll(/([^{};]+)\{|(--[\w-]+)\s*:\s*([^;}]*)|\}/g)) {
    if (head) open.push(head.trim());
    else if (part === '}') open.pop();
    else found.push({ name, value: value.trim(), rule: [...open].reverse().find(item => !item.startsWith('@')) ?? '', within: open.filter(item => item.startsWith('@')) });
  }
  return found;
}

/** Find root defaults and theme colours in one sheet. Only themeLayers selects public sheets. */
export const settings = (sheet: string) => declarations(sheet).filter(({ name, rule, within }) => !internal.test(name) &&
  (within.includes('@layer base') ? root.test(rule) : themes.test(rule) && rule.includes('data-theme')));

export const properties = (...sheets: string[]) => [...new Set(sheets.flatMap(settings).map(({ name }) => name))];

export const primary = ['bg', 'surface', 'fg', 'primary', 'primary-fg', 'ok', 'err', 'warning', 'link-fg'];
export const paletteNames = primary.map(role => '--palette-' + role);

/** Only the two shared sheets define the plugin contract. Component CSS stays in the host. */
export function themeLayers(tokens: string, colors: string) {
  const global: string[] = [];
  const semantic: string[] = [];
  for (const name of properties(tokens, colors)) {
    const scale = /^--(?:space|height|font|text|leading|weight|tracking)-/.test(name);
    if (scale || paletteNames.includes(name)) global.push(name);
    else semantic.push(name);
  }
  return { global, semantic };
}
