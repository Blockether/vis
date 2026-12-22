import { useRef, useState } from 'react';
import { Button } from './ui/button';

type Attachment = { open: () => Promise<string> };

export function CouncilNote({ attachment }: { attachment: Attachment }) {
  const [scope, replace] = useState({ attachment, key: 0 });
  if (scope.attachment !== attachment) {
    replace({ attachment, key: scope.key + 1 });
    return null;
  }
  return <Reader key={scope.key} attachment={attachment} />;
}

function Reader({ attachment }: { attachment: Attachment }) {
  const [text, show] = useState<string>();
  const [busy, pending] = useState(false);
  const started = useRef(false);
  async function open() {
    if (started.current) return;
    started.current = true;
    pending(true);
    try {
      show(await attachment.open());
    } catch {
      show('Note unavailable');
    }
    pending(false);
  }
  return (
    <section aria-label="Council" className="flex flex-col gap-(--layout-gap)">
      {text === undefined
        ? <Button disabled={busy} onClick={() => void open()}>Open shared note</Button>
        : <output className="whitespace-pre-wrap break-all">{text}</output>}
    </section>
  );
}
