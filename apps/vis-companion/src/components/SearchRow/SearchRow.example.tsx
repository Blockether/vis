import { useState } from 'react';
import { Example } from '@/design/Example';
import { SearchRow } from './SearchRow';

export const group = 'Sessions';

const frame = 'w-full min-w-0 max-w-md border border-edge bg-panel';

export default function SearchRowExample() {
  const [count, setCount] = useState(0);
  return (
    <Example component="SearchRow" summary="Opens the search over all sessions.">
      <div className={frame}><SearchRow onPress={() => setCount(count + 1)} /></div>
      <span className="type-ui text-dialog-hint">Opened: {count}</span>
    </Example>
  );
}
