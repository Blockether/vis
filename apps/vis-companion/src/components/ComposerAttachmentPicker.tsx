import { Capacitor } from '@capacitor/core';
import { useLayoutEffect, useRef, useState, type ChangeEvent } from 'react';

import { attachmentsFromFiles, type AttachmentLimits, type PendingAttachment } from '../lib/attachments';
import { Dialog, DialogContent } from '@/components/ui/dialog';
import { Textarea } from '@/components/ui/textarea';
import { useCommands } from '../lib/command-registry';
import { keepKeyboard } from '../lib/keyboard';
import { CameraIcon, ClipIcon, ImageIcon, MicIcon, PencilIcon, PlusIcon, RecordScreenIcon, RecordVideoIcon } from './icons';
import { DropdownMenuItem } from '@/components/ui/dropdown-menu';
import { Button } from '@/components/ui/button';

export type ComposerAttachmentSource = 'camera' | 'media' | 'files';

export type ComposerAttachmentCommands = {
  markdown?: {
    limits: AttachmentLimits;
    generation: () => number;
    stage: (file: PendingAttachment) => void;
  };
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
  return isNative || !!commands.record || !!commands.markdown;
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
  const [editing, setEditing] = useState(false);
  const hasMenu = hasPickerMenu(isNative, commands);
  const expanded = !disabled && hasMenu && menuOpen;
  // C-x a a keeps the direct browser file shortcut.
  useCommands({ 'pick-file': !disabled && !editing && (() => (isNative ? setMenuOpen(true) : inputRef.current?.click())) });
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
      {editing && <MarkdownEditor command={disabled ? undefined : commands.markdown} close={() => setEditing(false)} />}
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
              className="absolute bottom-full left-0 z-30 mb-(--layout-compact) w-max min-w-40 overflow-hidden border border-edge bg-input py-(--layout-xs) [&>*]:border-b-0 [&>*]:pb-(--layout-sm) [&>*]:enabled:hover:bg-hover transition-[opacity,transform,translate,scale,rotate] duration-150 starting:translate-y-1 starting:opacity-0 motion-reduce:transition-none"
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
              {commands.markdown && (
                <DropdownMenuItem onMouseDown={keepKeyboard} title="Markdown" icon={<PencilIcon />}
                  onSelect={() => { setMenuOpen(false); setEditing(true); }} />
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
            className={`transition-transform duration-150 motion-reduce:transition-none ${expanded ? 'rotate-45' : ''}`}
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

function MarkdownEditor({ command, close }: {
  command: ComposerAttachmentCommands['markdown'];
  close: () => void;
}) {
  const [text, setText] = useState('');
  const [error, setError] = useState('');
  const [busy, setBusy] = useState(false);
  // A file read may finish after a capability change or a session switch.
  const current = useRef(command);
  useLayoutEffect(() => {
    current.current = command;
    return () => { current.current = undefined; };
  }, [command]);

  const file = new File([text], 'attachment.md', { type: 'text/markdown' });
  const refusal = !command ? 'Markdown attachments are unavailable.'
    : file.size > command.limits.maxFileBytes ? `Use up to ${command.limits.maxFileBytes} bytes.`
    : text.includes('\0') ? 'Remove null characters.' : '';

  function attach() {
    if (!command || busy || refusal || !text.trim()) return;
    const generation = command.generation();
    setBusy(true);
    void attachmentsFromFiles([file], command.limits)
      .then(({ attachments, rejected }) => {
        if (generation !== current.current?.generation() || file.size > current.current.limits.maxFileBytes) return;
        if (!attachments[0]) throw new Error(rejected[0]);
        current.current.stage(attachments[0]);
        close();
      })
      .catch((cause: unknown) => setError(cause instanceof Error ? cause.message : 'Could not attach Markdown.'))
      .finally(() => setBusy(false));
  }

  return (
    <Dialog variant="fit" within="session" onOpenChange={close}>
      <DialogContent manageFocus title="New Markdown attachment" onClose={close}>
        <div className="flex flex-col gap-(--layout-gap) p-(--layout-md)">
          <Textarea aria-label="Markdown" rows={8} disabled={busy} value={text}
            onChange={(event) => { setText(event.target.value); setError(''); }} />
          {(refusal || error) && <p role="alert">{refusal || error}</p>}
          <Button nativeClick type="button" disabled={busy || !!refusal || !text.trim()} onClick={attach}>
            Attach Markdown
          </Button>
        </div>
      </DialogContent>
    </Dialog>
  );
}
