import { Example, Row } from '@/design/Example';
import { AppMark } from './AppMark';

export const group = 'Files and media';

const editors = ['vscode', 'cursor', 'windsurf', 'zed', 'sublime', 'intellij', 'xcode', 'emacs'] as const;
const terminals = ['iterm', 'ghostty', 'terminal'] as const;
const others = ['finder', 'editor', 'another-app'] as const;

function Marks({ ids }: { ids: readonly string[] }) {
  return ids.map(id => (
    <span key={id} className="inline-flex items-center gap-(--layout-sm) type-ui"><AppMark id={id} />{id}</span>
  ));
}

export default function AppMarkExample() {
  return (
    <Example component="AppMark" summary="The mark of an app that can open a file. An unknown app gets the editor mark.">
      <Row label="editors"><Marks ids={editors} /></Row>
      <Row label="terminals"><Marks ids={terminals} /></Row>
      <Row label="files, own, unknown"><Marks ids={others} /></Row>
      <Row label="large, accent"><AppMark id="zed" className="size-(--icon-action) text-accent-ink" /></Row>
    </Example>
  );
}
