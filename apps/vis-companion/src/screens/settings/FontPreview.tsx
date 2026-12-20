import { useState } from 'react';
import { Button } from '@/components/ui/button';
import { Dialog, DialogContent } from '@/components/ui/dialog';
import { Select } from '@/components/ui/select';
import { FONT_PAIRS } from '../../lib/fonts';

const presets = FONT_PAIRS.map(({ value, name }) => ({ value, label: name }));
const textFaces = FONT_PAIRS.map(({ value, text }) => ({
  value, label: text, content: <span data-font={value} className="face-app">{text}</span>,
}));
const codeFaces = FONT_PAIRS.map(({ value, code }) => ({
  value, label: code, content: <span data-font={value} className="face-code">{code}</span>,
}));

export function FontPreview({ initial, onClose, onApply }: {
  initial: string;
  onClose: () => void;
  onApply: (font: string) => void;
}) {
  const [text, setText] = useState(initial);
  const [code, setCode] = useState(initial);
  const paired = text === code;
  const choose = (value: string) => {
    setText(value);
    setCode(value);
  };
  return (
    <Dialog variant="fit" onOpenChange={onClose}>
      <DialogContent title="Font preview" onClose={onClose} manageFocus
        footer={
          <div className="flex items-center justify-between gap-(--layout-gap)">
            <span>{paired ? 'Try another text or code font.' : 'Mixed fonts are for preview only.'}</span>
            {paired
              ? <Button disabled={initial === text} onClick={() => onApply(text)}>Use preset</Button>
              : <Button variant="outline" onClick={() => choose(text)}>Match code</Button>}
          </div>
        }>
        <div className="grid grid-cols-2 gap-(--layout-gap) p-(--layout-gutter)">
          <div className="col-span-2 flex items-center justify-between type-label">
            Preset
            <Select aria-label="Preview preset" options={presets} value={paired ? text : ''}
              placeholder="Custom" onValueChange={choose} />
          </div>
          <div className="grid min-w-0 gap-(--layout-xs) type-label">
            Text
            <Select aria-label="Preview text" options={textFaces} value={text} onValueChange={setText} />
          </div>
          <div className="grid min-w-0 gap-(--layout-xs) type-label">
            Code
            <Select aria-label="Preview code" options={codeFaces} value={code} onValueChange={setCode} />
          </div>
        </div>
        <div data-font={text} className="grid gap-(--layout-md) border-t border-edge p-(--layout-gutter) face-app">
          <p className="type-request bg-panel-2 p-(--layout-sm)">Why are some file names missing?</p>
          <div className="type-thinking text-dialog-hint">
            <div className="emphasis-heading">Activity</div>
            <div data-font={code} className="face-code">Read src/files.ts · 28 lines</div>
          </div>
          <p className="type-answer">The filter dropped names with Polish letters. I added a test for
            <code data-font={code}> żółw.ts</code> and kept the original spelling.</p>
          <pre data-font={code} className="overflow-x-auto bg-panel-2 p-(--layout-sm) face-code type-trace-detail"><code><span className="text-dialog-hint">{'// Compare 0O · 1lI · []{}'}</span>{'\n'}<span className="text-accent-ink">const</span>{' id = "O0-lI1";\nexpect(files).toContain("żółw.ts");'}</code></pre>
        </div>
      </DialogContent>
    </Dialog>
  );
}
