import { Example, Row } from '@/design/Example';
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
  return (
    <Example component="MarkdownArtifact" summary="Reads a note as a document, inside the frame of its owner.">
      <Row label="markdown"><MarkdownArtifact source={note} chrome={frames.note} /></Row>
      <Row label="plain text"><MarkdownArtifact plain source={log} chrome={frames.log} /></Row>
      <Row label="cannot read"><MarkdownArtifact source={broken} chrome={frames.broken} /></Row>
    </Example>
  );
}
