import { themeLayers } from './properties';
import tokens from '../tokens.css?raw';
import colors from '../lib/themes.generated.css?raw';

const layers = themeLayers(tokens, colors);
export function directoryNames(query: string) {
  const filter = query.trim().toLowerCase();
  const matches = (name: string) => name.includes(filter);
  return { global: layers.global.filter(matches), semantic: layers.semantic.filter(matches) };
}
