import { createElement } from 'react';
import type { ReferencePage } from './DesignLayout';
import { overview, type Catalog } from './SdkCatalog';
import { directory } from './sdkDirectory';
import { SdkMap } from './SdkMap';

export function sdkPages(db: Catalog) {
  const sdk = directory(db, 'Plugin API');
  const http = directory(db, 'HTTP');
  const entries = {
    'Plugin API': [...sdk.values()].map(item => item.entry),
    HTTP: [...http.values()].map(item => item.entry),
  };
  const sdkEntries = [...entries['Plugin API'], ...entries.HTTP];
  return (url: URL): ReferencePage => {
    const id = url.hash.slice(1);
    const page = http.get(id) ?? sdk.get(id) ?? sdk.get(overview)!;
    return {
      section: 'sdk', path: url.pathname, title: page.entry.label + ' · Plugin SDK',
      navigation: page.mode + ' navigation', sections: page.mode + ' sections',
      entries: entries[page.mode], sdkEntries, current: page.entry.id,
      logo: url.protocol === 'file:' ? db.logo : undefined,
      children: createElement(SdkMap, { db, page }),
    };
  };
}
