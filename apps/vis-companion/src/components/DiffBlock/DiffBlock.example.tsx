import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { DiffBlock } from './DiffBlock';

export const group = 'Text';

const diff = `--- a/src/turns.ts
+++ b/src/turns.ts
@@ -4,3 +4,3 @@
 export function newest(turns: Turn[]) {
-  return turns[turns.length - 1];
+  return turns.at(-1);
 }`;

export default function DiffBlockExample() {
  const mode = useVariants('Full', 'Compact');
  return (
    <Example component="DiffBlock" summary="The changed lines of one file, as a message shows them." variants={mode}>
      <div className="w-full min-w-0"><DiffBlock value={diff} compact={mode.selected === 'Compact'} /></div>
    </Example>
  );
}
