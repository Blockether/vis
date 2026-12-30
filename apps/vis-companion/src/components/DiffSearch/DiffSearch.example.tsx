import { useRef } from 'react';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import { anchorKey, parseUnifiedDiff } from '@/lib/app-diff';
import { DiffSearch } from './DiffSearch';
import { useDiffSearch } from './diff-search';

export const group = 'Files and media';

const files = parseUnifiedDiff(`--- a/theme.ts
+++ b/theme.ts
@@ -1,4 +1,5 @@
 export function readTheme() {
-  return storage.get('theme');
+  const theme = storage.get('theme');
+  return theme ?? 'light';
 }
 export const themes = ['light', 'dark'];
`);
const lines = files.flatMap(file => file.hunks.flatMap(hunk => hunk.lines));
const marks = { add: '+', remove: '-', context: ' ' } as const;

export default function DiffSearchExample() {
  const container = useRef<HTMLDivElement>(null);
  const search = useDiffSearch(files, container, () => {});
  const hit = search.currentResult;
  return (
    <Example component="DiffSearch" summary="Find text in a diff. Enter goes to the next match, Shift+Enter to the previous one.">
      <Button onClick={search.show}>Find in diff</Button>
      <div ref={container} tabIndex={-1} className="w-full min-w-0">
        <DiffSearch search={search} />
        <pre className="overflow-x-auto border border-edge bg-code p-(--layout-md) face-app type-caption text-code-foreground">
          {lines.map(line => {
            const isHit = hit?.line === line;
            return (
              <div key={anchorKey(line.anchor)} data-search-current={isHit || undefined}>
                {marks[line.kind]} {isHit ? line.text.slice(0, hit.start) : line.text}
                {isHit && <mark className="bg-accent text-accent-foreground">{line.text.slice(hit.start, hit.end)}</mark>}
                {isHit && line.text.slice(hit.end)}
              </div>
            );
          })}
        </pre>
      </div>
    </Example>
  );
}
