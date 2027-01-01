import type { BrowserEngine, JsonValue } from './wire.generated.ts';
import type { rankXPages } from '../plugins/x-search.ts';

type Tab = { id: string; profile: string; engine: BrowserEngine };
type Post = ReturnType<typeof rankXPages>[number];

function tab(value: JsonValue): Tab {
  if (value && typeof value === 'object' && !Array.isArray(value)) {
    const { id, profile, engine } = value;
    if (typeof id === 'string' && typeof profile === 'string' &&
        (engine === 'webkit' || engine === 'chrome' || engine === 'firefox')) return { id, profile, engine };
  }
  throw Error('Invalid browser tab');
}

function post(value: JsonValue): Post {
  if (value && typeof value === 'object' && !Array.isArray(value)) {
    const { lang, url, title, summary, published, likes } = value;
    if ((lang === 'PL' || lang === 'EN') && typeof url === 'string' && typeof title === 'string' &&
        typeof summary === 'string' && typeof published === 'string' && typeof likes === 'string') {
      return { lang, url, title, summary, published, likes };
    }
  }
  throw Error('Invalid X search result');
}

function list(value: JsonValue) {
  if (!Array.isArray(value)) throw Error('Expected an array of tool results');
  return value;
}

export const read = {
  tab,
  tabs: (value: JsonValue) => list(value).map(tab),
  posts: (value: JsonValue) => list(value).map(post),
  profiles: (value: JsonValue) => list(value).map(name => {
    if (typeof name !== 'string') throw Error('Invalid browser profile');
    return name;
  }),
  empty(value: JsonValue) {
    if (value !== null) throw Error('Expected an empty result');
    return null;
  },
};
