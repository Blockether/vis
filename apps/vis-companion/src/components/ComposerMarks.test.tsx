// @vitest-environment jsdom
import { render } from '@testing-library/react';
import { useRef } from 'react';
import { describe, expect, it } from 'vitest';

import { ComposerMarks } from './ComposerMarks';

const commands = { openPaste: () => {}, removePaste: () => {}, editAttachment: () => {}, removeAttachment: () => {} };

function Composer({ text }: { text: string }) {
  const editor = useRef<HTMLTextAreaElement>(null);
  return (
    <div>
      <ComposerMarks
        editor={editor}
        text={text}
        marks={[{ token: '[IMAGE #1]', name: 'image.png', kind: 'image', id: 'a', src: '' }]}
        commands={commands}
        className=""
      />
      <textarea ref={editor} defaultValue={text} />
    </div>
  );
}

describe('ComposerMarks', () => {
  it('follows the textarea when it scrolls to new lines', async () => {
    const view = render(<Composer text={'see [IMAGE #1]\n1\n2\n3\n4\n5'} />);
    await new Promise((resolve) => setTimeout(resolve, 0));
    const textarea = view.container.querySelector('textarea')!;
    textarea.scrollTop = 40;
    textarea.dispatchEvent(new Event('scroll'));
    await new Promise((resolve) => setTimeout(resolve, 0));
    const layer = view.container.querySelector<HTMLElement>('[data-composer-marks] > div')!;
    expect(layer.style.transform).toBe('translateY(-40px)');
  });
});
