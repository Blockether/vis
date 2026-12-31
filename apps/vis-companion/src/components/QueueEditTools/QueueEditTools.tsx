import { FileInput } from '@/components/Input/Input';
import { useRef, useState } from 'react';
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

  return (
    <>
      <FileInput ref={picker} multiple aria-label="Choose files to attach" onFiles={onFiles} />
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
