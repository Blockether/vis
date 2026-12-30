/** The gallery and the generated SDK expose exactly the same public declarations. */
export function properties(...sheets: string[]) {
  const names = new Set<string>();
  for (const sheet of sheets) {
    const css = sheet.replace(/\/\*[\s\S]*?\*\//g, '');
    for (const [, name] of css.matchAll(/(--vis-[\w-]+)\s*:/g)) names.add(name);
  }
  return [...names];
}
