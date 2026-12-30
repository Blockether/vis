import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { OpenPathContext } from '@/lib/open-path';
import { FileReferenceChip } from './FileReferenceChip';

export const group = 'Composer';

const paths = ['src/lib/router.ts', 'docs/setup.md', 'assets/logo.png'];
const long = 'crates/vis-gateway/src/session/transcript_presentation_builder.rs';

export default function FileReferenceChipExample() {
  const [opened, setOpened] = useState<string>();
  return (
    <Example component="FileReferenceChip" summary="A file that a message names. A press opens the file.">
      <OpenPathContext.Provider value={setOpened}>
        <Row label="in a message">{paths.map((path) => <FileReferenceChip key={path} path={path} token={`@${path}`} />)}</Row>
        <Row label="in the composer">{paths.map((path) => <FileReferenceChip key={path} path={path} token={`@${path}`} editing />)}</Row>
        <Row label="long name"><FileReferenceChip path={long} token={`@${long}`} /></Row>
      </OpenPathContext.Provider>
      <Row label="cannot open"><FileReferenceChip path={paths[0]} token={`@${paths[0]}`} /></Row>
      <p role="status" className="type-ui text-dialog-hint wrap-anywhere">{opened ? `Opened: ${opened}` : 'Press a file.'}</p>
    </Example>
  );
}
