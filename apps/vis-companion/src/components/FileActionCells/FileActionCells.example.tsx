import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { DropdownMenuContent } from '@/components/DropdownMenu/DropdownMenu';
import { Example, Row } from '@/design/Example';
import type { FileVerb } from '@/lib/artifact-save';
import { FileActionCells, FileActionNotice, type Press } from './FileActionCells';

export const group = 'Files and media';

const verbs = ['Open in app', 'Save…', 'Share'] as const satisfies readonly FileVerb[];

export default function FileActionCellsExample() {
  const [press, setPress] = useState<Press>(null);
  const [isFailing, setFailing] = useState(false);
  const run = (verb: FileVerb) => setPress({ verb, isFailed: isFailing });
  const last = press ? `${press.verb}: ${press.isFailed ? 'failed' : 'done'}` : 'Nothing pressed';
  return (
    <Example component="FileActionCells" summary="What a reader can do with an open file, as icons or as menu rows.">
      <Row label="icons">
        <FileActionCells verbs={verbs} press={press} isBusy={false} inMenu={false} run={run} />
        <Button variant="outline" aria-pressed={isFailing} onClick={() => setFailing(!isFailing)}>{isFailing ? 'Let it work' : 'Let it fail'}</Button>
        <span role="status" className="type-ui text-dialog-hint">{last}</span>
      </Row>
      <Row label="busy"><FileActionCells verbs={verbs} press={{ verb: 'Save…', isFailed: false }} isBusy inMenu={false} run={run} /></Row>
      <Row label="failed"><FileActionCells verbs={verbs} press={{ verb: 'Share', isFailed: true }} isBusy={false} inMenu={false} run={run} /></Row>
      <Row label="in a menu">
        <DropdownMenuContent size="sm" label="File" className="relative w-48">
          <FileActionCells verbs={verbs} press={press} isBusy={false} inMenu run={run} />
        </DropdownMenuContent>
      </Row>
      <Row label="FileActionNotice">
        <div className="relative h-24 w-full overflow-hidden border border-edge">
          <FileActionNotice status="" error="Could not save the file. Try again." />
        </div>
      </Row>
    </Example>
  );
}
