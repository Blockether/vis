import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { ComposerAttachmentPicker, type ComposerAttachmentCommands } from './ComposerAttachmentPicker';

export const group = 'Composer';

export default function ComposerAttachmentPickerExample() {
  const [status, setStatus] = useState('Nothing attached');
  const pick: ComposerAttachmentCommands = {
    addBrowserFiles: (files) => setStatus(files.map((file) => file.name).join(', ')),
    pickNative: (source) => setStatus(`Opened: ${source}`),
  };
  const record: ComposerAttachmentCommands = {
    ...pick, record: (kind) => setStatus(`Recording: ${kind}`), recordAudio: true, recordVideo: true,
  };
  return (
    <Example component="ComposerAttachmentPicker" summary="Adds files, pictures and recordings to a message.">
      <Row compact label="files only"><ComposerAttachmentPicker accept="image/*" disabled={false} isNative={false} commands={pick} /></Row>
      <Row compact label="with recording"><ComposerAttachmentPicker accept="image/*,audio/*,video/*" disabled={false} isNative={false} commands={record} /></Row>
      <Row compact label="recording busy">
        <ComposerAttachmentPicker accept="image/*" disabled={false} isNative={false} commands={{ ...record, recordingDisabled: true }} />
      </Row>
      <Row compact label="phone app"><ComposerAttachmentPicker accept="image/*" disabled={false} isNative commands={record} /></Row>
      <Row compact label="disabled"><ComposerAttachmentPicker accept="image/*" disabled isNative={false} commands={pick} /></Row>
      <p role="status" className="w-full type-ui text-dialog-hint wrap-anywhere">{status}</p>
    </Example>
  );
}
