import { Example, Row } from '@/design/Example';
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
  return (
    <Example component="DiffBlock" summary="The changed lines of one file, as a message shows them.">
      <Row label="full"><div className="w-full min-w-0"><DiffBlock value={diff} compact={false} /></div></Row>
      <Row label="compact"><div className="w-full min-w-0"><DiffBlock value={diff} compact /></div></Row>
    </Example>
  );
}
