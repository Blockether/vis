import { useRef, useState, type ChangeEvent } from 'react';
import { keepKeyboard } from '@/lib/keyboard';
import { PlusIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { useDictation, type DictationOptions } from '@/hooks/use-dictation';

export type QueueEditToolsProps = Omit<DictationOptions, 'onWaiting' | 'disabled'> & {
  onFiles: (files: File[]) => void;
};

export function QueueEditTools({ onFiles, ...voice }: QueueEditToolsProps) {
  const picker = useRef<HTMLInputElement>(null);
  const [waiting, setWaiting] = useState(false);

  const mic = useDictation({ ...voice, onWaiting: setWaiting });

  function receiveFiles(event: ChangeEvent<HTMLInputElement>) {
    const input = event.currentTarget;
    const files = Array.from(input.files ?? []);
    // The input keeps no state of its own: the same file must be pickable twice.
    input.value = '';
    if (files.length) onFiles(files);
  }

  return (
    <>
      <input
        ref={picker}
        type="file"
        aria-label="Choose files to attach"
        multiple
        className="hidden"
        onChange={receiveFiles}
      />
      <Button
        variant="ghost"
        size="icon"
        onMouseDown={keepKeyboard}
        disabled={waiting}
        aria-label="Attach files"
        title="Attach files"
        onClick={() => picker.current?.click()}
      >
        <PlusIcon className="size-(--icon-action)" />
      </Button>
      {mic && <Button {...mic} />}
    </>
  );
}
