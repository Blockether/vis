import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { OpenPathContext } from '@/lib/open-path';
import { FileReferenceChip } from './FileReferenceChip';

export const group = 'Composer';

const paths = {
  Code: 'src/lib/router.ts', Docs: 'docs/setup.md', Image: 'assets/logo.png',
  Long: 'crates/vis-gateway/src/session/transcript_presentation_builder.rs',
};

export default function FileReferenceChipExample() {
  const file = useVariants('Code', 'Docs', 'Image', 'Long');
  const [editing, setEditing] = useState(false);
  const [clickable, setClickable] = useState(true);
  const [opened, setOpened] = useState<string>();
  const path = paths[file.selected];
  return (
    <Example component="FileReferenceChip" summary="A file reference in a message or the composer." variants={file}>
      <Preview controls={<>
        <Checkbox checked={editing} onCheckedChange={setEditing}>Composer</Checkbox>
        <Checkbox checked={clickable} onCheckedChange={setClickable}>Clickable</Checkbox>
      </>}>
        <OpenPathContext.Provider value={clickable ? setOpened : null}>
          <div className="grid min-w-0 justify-items-center gap-(--layout-xs)">
            <FileReferenceChip path={path} token={'@' + path} editing={editing} />
            {clickable && opened === path && <span role="status" className="type-ui text-dialog-hint wrap-anywhere">Opened {opened}</span>}
          </div>
        </OpenPathContext.Provider>
      </Preview>
    </Example>
  );
}
