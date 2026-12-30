import { Example, Row } from '@/design/Example';
import { TONE_WORD } from '@/lib/view-ink';
import type { ViewTone } from '@/lib/wire.generated';
import { LineMark, ToneMark } from './ToneMark';

export const group = 'Transcript';

const tones: ViewTone[] = ['idle', 'running', 'ok', 'warn', 'error'];

export default function ToneMarkExample() {
  return (
    <Example component="ToneMark" summary="A state as a shape and a colour, so it reads without the colour too.">
      <Row label="states">
        {tones.map((tone) => (
          <span key={tone} className="flex items-center gap-(--layout-gap) type-ui"><ToneMark tone={tone} />{TONE_WORD[tone]}</span>
        ))}
      </Row>
      <Row label="larger">{tones.map((tone) => <ToneMark key={tone} tone={tone} className="size-(--icon-action)" />)}</Row>
      <Row label="beside a text">
        <div className="flex max-w-64 items-start gap-(--layout-gap) type-copy">
          <LineMark tone="warn" className="size-(--icon-row)" />
          <span className="min-w-0">The mark stands on the first line of a text that wraps to more lines.</span>
        </div>
      </Row>
    </Example>
  );
}
