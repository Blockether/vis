import { PROSE } from '@/components/Text/Text';
import { Example, Row } from '@/design/Example';
import { MARKDOWN_LOOK } from '@/lib/ui/markdown-look';
import { JustifiedProse } from './JustifiedProse';

export const group = 'Text';

const prose = `${PROSE} type-answer text-white`;
const text = 'The gateway keeps one record for each turn. A client asks only for the turns that it does not have yet, so a long session opens as fast as a short one.';

export default function JustifiedProseExample() {
  return (
    <Example component="JustifiedProse" summary="Running text with even edges. A line whose gaps would be too wide keeps its natural spaces.">
      <Row label="paragraph"><div className="w-full min-w-0 max-w-md"><JustifiedProse className={prose}>{text}</JustifiedProse></div></Row>
      <Row label="marks and a path">
        <div className="w-full min-w-0 max-w-md">
          <JustifiedProse className={prose}>
            The reader lives in <code className={MARKDOWN_LOOK.code}>crates/vis-gateway/src/session/transcript.rs</code>. It
            is <strong className={MARKDOWN_LOOK.strong}>the only place</strong> that reads a stored turn.
          </JustifiedProse>
        </div>
      </Row>
      <Row label="narrow"><div className="w-full min-w-0 max-w-48"><JustifiedProse className={prose}>{text}</JustifiedProse></div></Row>
      <Row label="list items">
        <ol className="w-full min-w-0 max-w-md list-decimal pl-(--layout-xxl)">
          <JustifiedProse as="li" value={3} className={prose}>{text}</JustifiedProse>
          <JustifiedProse as="li" className={prose}>A short item stays on one line.</JustifiedProse>
        </ol>
      </Row>
      <Row label="turned off"><div className="w-full min-w-0 max-w-md"><JustifiedProse enabled={false} className="type-answer text-white">{text}</JustifiedProse></div></Row>
    </Example>
  );
}
