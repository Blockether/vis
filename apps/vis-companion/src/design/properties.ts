/** The gallery and the generated SDK share the same public roles. */
export function properties(...sheets: string[]) {
  const names = new Set<string>();
  for (const sheet of sheets) {
    const css = sheet.replace(/\/\*[\s\S]*?\*\//g, '');
    for (const [, name] of css.matchAll(/(--[\w-]+)\s*:/g)) {
      if (!/^--(?:_|phone-|narrow-|panel-(?:compact-|icon-)|color-space-)/.test(name)) names.add(name);
    }
  }
  return [...names];
}
