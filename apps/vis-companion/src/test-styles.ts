import { globSync, readFileSync } from 'node:fs';
import path from 'node:path';

/** The style sheet beside a component or a scene: `<Name>/<Name>.css`. */
export const isOwnSheet = (file: string) => /^src\/(?:components|scenes)\/(\w+)\/\1\.css$/.test(file);
export const ownSheets = new Map(globSync('src/{components,scenes}/*/*.css').map((file) => [file.replaceAll('\\', '/'), readFileSync(file, 'utf8')]));

function inline(file: string): string {
  return readFileSync(file, 'utf8').replace(/^@import '(\.[^']+)';$/gm, (_, target: string) => inline(path.join(path.dirname(file), target)));
}
/** All style sheets of the app in the order of the imports. */
export const appStyles = inline('src/index.css');
