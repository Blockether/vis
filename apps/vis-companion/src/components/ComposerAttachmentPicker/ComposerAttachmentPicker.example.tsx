import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { ComposerAttachmentPicker, type ComposerAttachmentCommands } from './ComposerAttachmentPicker';

export const group = 'Composer';

export default function ComposerAttachmentPickerExample() {
  const mode = useVariants('Web', 'Phone app');
  const [status, setStatus] = useState('Nothing attached');
  const [record, setRecord] = useState(true);
  const [busy, setBusy] = useState(false);
  const [disabled, setDisabled] = useState(false);
  const commands: ComposerAttachmentCommands = {
    addBrowserFiles: files => setStatus(files.map(file => file.name).join(', ')),
    pickNative: source => setStatus('Opened ' + source),
    record: record ? kind => setStatus('Recording ' + kind) : undefined,
    recordAudio: record, recordVideo: record, recordingDisabled: busy,
  };
  return (
    <Example component="ComposerAttachmentPicker" summary="Add files, pictures or recordings to a message." variants={mode}>
      <Preview controls={<>
        <Checkbox checked={record} onCheckedChange={setRecord}>Recording</Checkbox>
        <Checkbox checked={busy} onCheckedChange={setBusy} disabled={!record}>Busy</Checkbox>
        <Checkbox checked={disabled} onCheckedChange={setDisabled}>Disabled</Checkbox>
      </>}>
        <ComposerAttachmentPicker accept={record ? 'image/*,audio/*,video/*' : 'image/*'} disabled={disabled}
          isNative={mode.selected === 'Phone app'} commands={commands} />
        <p role="status" className="min-w-0 type-ui text-dialog-hint wrap-anywhere">{status}</p>
      </Preview>
    </Example>
  );
}
