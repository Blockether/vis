import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { EditableName, EditableNameField } from './EditableName';

export const group = 'Sessions';

export default function EditableNameExample() {
  const [name, setName] = useState('Work laptop');
  const [title, setTitle] = useState('Fix the sticky header');
  return (
    <Example component="EditableName" summary="A name that turns into a field when you press it. Enter saves, Escape puts it back.">
      <Row label="press to rename"><EditableName value={name} label="Rename this machine" face="type-ui text-white" onCommit={setName} /></Row>
      <Row label="open field">
        <EditableNameField aria-label="Session title" face="type-ui text-white" value={title} onChange={(event) => setTitle(event.target.value)} />
      </Row>
    </Example>
  );
}
