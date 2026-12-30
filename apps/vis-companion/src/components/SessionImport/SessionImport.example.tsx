import { useRef, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { UploadIcon } from '@/components/Icons/Icons';
import { Example, Row } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { SessionImport } from './SessionImport';

export const group = 'Sessions';

export default function SessionImportExample() {
  const field = useRef<HTMLInputElement>(null);
  const [name, setName] = useState('');
  return (
    <Example component="SessionImport" summary="A hidden file field. The screen opens it and imports the picked session.">
      <Row label="default">
        <SessionImport field={field} run={async (file) => setName(file.name)} />
        <Button leadingIcon={<UploadIcon className={iconSize.mark} />} onClick={() => field.current?.click()}>Import session</Button>
        <span role="status" className="min-w-0 wrap-anywhere type-ui text-dialog-hint">{name ? `Picked: ${name}` : 'No file picked'}</span>
      </Row>
    </Example>
  );
}
