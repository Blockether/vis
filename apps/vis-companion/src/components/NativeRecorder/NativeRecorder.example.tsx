import { useRef, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { CameraIcon, MicIcon, RecordScreenIcon } from '@/components/Icons/Icons';
import { Example } from '@/design/Example';
import type { CaptureKind } from '@/lib/native-recording';
import { iconSize } from '@/lib/ui/classes';
import { NativeRecorder } from './NativeRecorder';

export const group = 'Files and media';

const kinds = [
  { kind: 'audio', label: 'Record audio', Icon: MicIcon },
  { kind: 'camera', label: 'Record camera', Icon: CameraIcon },
  { kind: 'screen', label: 'Record screen', Icon: RecordScreenIcon },
] as const;

export default function NativeRecorderExample() {
  const record = useRef<(kind: CaptureKind) => void>(null);
  const [isBusy, setBusy] = useState(false);
  const [note, setNote] = useState('Nothing recorded');
  return (
    <Example component="NativeRecorder" summary="Records sound, camera or screen, then shows the recording before it is attached.">
      {kinds.map(({ kind, label, Icon }) => (
        <Button key={kind} disabled={isBusy} leadingIcon={<Icon className={iconSize.mark} />} onClick={() => record.current?.(kind)}>{label}</Button>
      ))}
      <NativeRecorder trigger={record} audio video disabled={false} switchTo="a video model" onBusy={setBusy} onError={setNote}
        onFile={async file => {
          setNote(`Attached ${file.name}`);
          return null;
        }} />
      <span role="status" className="type-ui text-dialog-hint">{note}</span>
    </Example>
  );
}
