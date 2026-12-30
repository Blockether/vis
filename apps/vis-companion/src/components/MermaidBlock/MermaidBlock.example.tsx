import { SyntaxCodeBlock } from '@/components/SyntaxCodeBlock/SyntaxCodeBlock';
import { Example, Row } from '@/design/Example';
import { MermaidBlock } from './MermaidBlock';

export const group = 'Text';

const flow = `flowchart LR
  A[Message] --> B{Goal set?}
  B -->|yes| C[Work on it]
  B -->|no| D[Answer]
  C --> D`;

const sequence = `sequenceDiagram
  App->>Gateway: Send message
  Gateway->>Model: Ask
  Model-->>Gateway: Answer
  Gateway-->>App: Show turn`;

const broken = 'flowchart LR\n  A[Message --> B{';

function Diagram({ source, compact = false, frameless }: { source: string; compact?: boolean; frameless?: boolean }) {
  return (
    <div className="w-full min-w-0">
      <MermaidBlock source={source} compact={compact} frameless={frameless}
        fallback={<SyntaxCodeBlock value={source} language="mermaid" compact={compact} />} />
    </div>
  );
}

export default function MermaidBlockExample() {
  return (
    <Example component="MermaidBlock" summary="A diagram from its source. Copy it as a picture or as text, or open it full screen.">
      <Row label="flowchart"><Diagram source={flow} /></Row>
      <Row label="sequence"><Diagram source={sequence} /></Row>
      <Row label="compact, no frame"><Diagram source={flow} compact frameless /></Row>
      <Row label="cannot draw"><Diagram source={broken} /></Row>
    </Example>
  );
}
