import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { MarkdownArtifact, type DocumentChrome } from './MarkdownArtifact';

export const group = 'Files and media';

const note = new Blob([`# Release plan

Ship the update in two steps.

1. Update the gateway.
2. Update the apps.

## State

| Step | State |
| --- | --- |
| Gateway | done |
| Apps | next |
`]);
const log = new Blob(['09:00 start\n09:01 read 14 files\n\n09:02 done\n']);
const broken = Object.assign(new Blob(), { text: () => Promise.reject(new Error('Gone')) });

const frame = (name: string): DocumentChrome => function Frame({ body }) {
  return (
    <div className="flex h-48 w-full min-w-0 flex-col overflow-hidden border border-edge">
      <p className="border-b border-edge px-(--layout-gutter) py-(--layout-sm) type-ui emphasis-strong">{name}</p>
      {body}
    </div>
  );
};
const frames = { note: frame('plan.md'), log: frame('run.log'), broken: frame('lost.md') };

export default function MarkdownArtifactExample() {
  const mode = useVariants('Markdown', 'Plain text', 'Error');
  const file = {
    Markdown: { source: note, chrome: frames.note },
    'Plain text': { source: log, chrome: frames.log },
    Error: { source: broken, chrome: frames.broken },
  }[mode.selected];
  return (
    <Example component="MarkdownArtifact" summary="Reads a note as a document, inside the frame of its owner." variants={mode}>
      <MarkdownArtifact key={mode.selected} plain={mode.selected === 'Plain text'} {...file} />
    </Example>
  );
}
