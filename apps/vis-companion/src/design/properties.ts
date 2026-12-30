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

/** The variables that a user can set: a default on `:root` in `@layer base`, or a colour of a theme.
    The gallery and the generated SDK share them. A variable outside the layer stays private. */
export const settings = (sheet: string) => declarations(sheet).filter(({ name, rule, within }) => !internal.test(name) &&
  (within.includes('@layer base') ? root.test(rule) : themes.test(rule) && rule.includes('data-theme')));

export const properties = (...sheets: string[]) => [...new Set(sheets.flatMap(settings).map(({ name }) => name))];
