import { Example, Row } from '@/design/Example';
import { DiffBlock, SyntaxCodeBlock } from './CodeBlock';

export const group = 'Text';

const code = `type Turn = { id: string; status: 'running' | 'done' };

// The newest turn is the last one.
export function newest(turns: Turn[]): Turn | undefined {
  return turns.at(-1);
}`;

const failing = `rows = read("turns.csv")
total = sum(row.cost for row in rows)
print(total / 0)`;
const failedAt = failing.indexOf('total / 0');

const diff = `--- a/src/turns.ts
+++ b/src/turns.ts
@@ -4,3 +4,3 @@
 export function newest(turns: Turn[]) {
-  return turns[turns.length - 1];
+  return turns.at(-1);
 }`;

export default function CodeBlockExample() {
  return (
    <Example component="CodeBlock" summary="Code with colours, line numbers, marks and a copy button.">
      <Row label="code"><div className="w-full min-w-0"><SyntaxCodeBlock value={code} language="ts" compact={false} /></div></Row>
      <Row label="compact"><div className="w-full min-w-0"><SyntaxCodeBlock value="npm run typecheck" language="bash" compact /></div></Row>
      <Row label="numbers and marks">
        <div className="w-full min-w-0"><SyntaxCodeBlock value={code} language="ts" compact startLine={41} lineMarks={[45]} /></div>
      </Row>
      <Row label="failed part">
        <div className="w-full min-w-0">
          <SyntaxCodeBlock value={failing} language="python" compact startLine={1} failed={[failedAt, failedAt + 'total / 0'.length]} failure="ZeroDivisionError: division by zero" />
        </div>
      </Row>
      <Row label="diff"><div className="w-full min-w-0"><DiffBlock value={diff} compact={false} /></div></Row>
    </Example>
  );
}
