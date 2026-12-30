import { Capacitor } from '@capacitor/core';
import { useRef, useState, type ChangeEvent } from 'react';

import { useCommands } from '@/lib/command-registry';
import { keepKeyboard } from '@/lib/keyboard';
import { CameraIcon, ClipIcon, ImageIcon, MicIcon, PlusIcon, RecordScreenIcon, RecordVideoIcon } from '@/components/Icons/Icons';
import { DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';
import { Button } from '@/components/Button/Button';

export type ComposerAttachmentSource = 'camera' | 'media' | 'files';

export type ComposerAttachmentCommands = {
  addBrowserFiles: (files: File[]) => void | Promise<void>;
  /** Records a file for a model that takes it. The microphone button only dictates. */
  record?: (kind: 'audio' | 'camera' | 'screen') => void;
  /** The model takes recorded audio. */
  recordAudio?: boolean;
  /** Some model takes recorded video. */
  recordVideo?: boolean;
  recordingDisabled?: boolean;
  pickNative: (source: ComposerAttachmentSource) => void | Promise<void>;
};

function hasPickerMenu(isNative: boolean, commands: ComposerAttachmentCommands) {
  return isNative || !!commands.record;
}

type Props = {
  accept: string;
  disabled: boolean;
  commands: ComposerAttachmentCommands;
  isNative?: boolean;
};

/**
 * Owns the composer's one attachment door across browser and native pickers.
 * Native keeps camera, gallery and Files separate because no one OS sheet
 * reaches all three; the browser's file input already spans those sources.
 */
export function ComposerAttachmentPicker({
  accept,
  disabled,
  commands,
  isNative = Capacitor.isNativePlatform(),
}: Props) {
  const inputRef = useRef<HTMLInputElement>(null);
  const [menuOpen, setMenuOpen] = useState(false);
  const hasMenu = hasPickerMenu(isNative, commands);
  const expanded = !disabled && hasMenu && menuOpen;
  // C-x a a keeps the direct browser file shortcut.
  useCommands({ 'pick-file': !disabled && (() => (isNative ? setMenuOpen(true) : inputRef.current?.click())) });
  const label = isNative
    ? 'Attach a photo, clip, recording or file'
    : 'Choose photos, clips, recordings or files';

  function record(kind: 'audio' | 'camera' | 'screen') {
    setMenuOpen(false);
    commands.record?.(kind);
  }

  function pickNative(source: ComposerAttachmentSource) {
    setMenuOpen(false);
    void commands.pickNative(source);
  }

  function receiveBrowserFiles(event: ChangeEvent<HTMLInputElement>) {
    const input = event.currentTarget;
    const files = Array.from(input.files ?? []);
    input.value = '';
    if (files.length) void commands.addBrowserFiles(files);
  }

  return (
    <>
      <input
        ref={inputRef}
        type="file"
        accept={accept}
        aria-label="Choose attachment files"
        multiple
        className="hidden"
        onChange={receiveBrowserFiles}
      />

      <div
        className="relative shrink-0 icon-row"
        onKeyDown={(event) => {
          if (event.key === 'Escape' && menuOpen) {
            event.preventDefault();
            event.stopPropagation();
            setMenuOpen(false);
          }
        }}
      >
        {expanded && (
          <>
            <div
              role="presentation"
              className="fixed inset-0 z-20"
              onMouseDown={keepKeyboard}
              onClick={() => setMenuOpen(false)}
            />
            <dialog open
              aria-label="Attach"
              className="absolute bottom-full left-0 z-30 mb-(--layout-compact) w-max min-w-40 overflow-hidden border border-edge bg-input py-(--layout-xs) [&>*]:border-b-0 [&>*]:pb-(--layout-sm) [&>*]:enabled:hover:bg-hover transition-[opacity,transform,translate,scale,rotate] starting:translate-y-1 starting:opacity-0 motion-reduce:transition-none"
            >
              {isNative ? (
                <>
                  <DropdownMenuItem onMouseDown={keepKeyboard}
                    title="Take a photo"
                    icon={<CameraIcon />}
                    onSelect={() => pickNative('camera')}
                  />
                  <DropdownMenuItem onMouseDown={keepKeyboard}
                    title="Photos or videos"
                    icon={<ImageIcon />}
                    onSelect={() => pickNative('media')}
                  />
                  <DropdownMenuItem onMouseDown={keepKeyboard} title="Choose file" icon={<ClipIcon />} onSelect={() => pickNative('files')} />
                </>
              ) : (
                <DropdownMenuItem onMouseDown={keepKeyboard} title="Choose file" icon={<ClipIcon />} onSelect={() => {
                  setMenuOpen(false);
                  inputRef.current?.click();
                }} />
              )}
              <RecordingItems commands={commands} record={record} />
            </dialog>
          </>
        )}

        <Button
          variant="composer"
          onMouseDown={keepKeyboard}
          onClick={hasMenu ? () => setMenuOpen(!menuOpen) : () => inputRef.current?.click()}
          disabled={disabled}
          aria-haspopup={hasMenu ? 'menu' : undefined}
          aria-expanded={hasMenu ? expanded : undefined}
          aria-label={label}
          title={label}
        >
          <PlusIcon
            className={`transition-transform motion-reduce:transition-none ${expanded ? 'rotate-45' : ''}`}
          />
        </Button>
      </div>
    </>
  );
}

function RecordingItems({ commands, record }: {
  commands: ComposerAttachmentCommands;
  record: NonNullable<ComposerAttachmentCommands['record']>;
}) {
  if (!commands.record) return null;
  return (
    <>
      {commands.recordAudio && (
        <DropdownMenuItem onMouseDown={keepKeyboard} title="Record audio" icon={<MicIcon />} disabled={commands.recordingDisabled}
          onSelect={() => record('audio')} />
      )}
      {commands.recordVideo && (
        <>
          <DropdownMenuItem onMouseDown={keepKeyboard} title="Record video" icon={<RecordVideoIcon />} disabled={commands.recordingDisabled}
            onSelect={() => record('camera')} />
          {typeof navigator.mediaDevices?.getDisplayMedia === 'function' && (
            <DropdownMenuItem onMouseDown={keepKeyboard} title="Record screen" icon={<RecordScreenIcon />} disabled={commands.recordingDisabled}
              onSelect={() => record('screen')} />
          )}
        </>
      )}
    </>
  );
}
