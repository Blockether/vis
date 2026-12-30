import { Example, Row } from '@/design/Example';
import { TraceProse } from './TraceProse';

export const group = 'Transcript';

const text = 'The list reads the turns of each session on its own. One query can read them all, and the order of the rows stays the same.';

export default function TraceProseExample() {
  return (
    <Example component="TraceProse" summary="Small running text inside the steps of a turn.">
      <Row label="default"><div className="w-full min-w-0 max-w-md"><TraceProse className="text-white">{text}</TraceProse></div></Row>
      <Row label="quiet"><div className="w-full min-w-0 max-w-md"><TraceProse className="text-dialog-hint">{text}</TraceProse></div></Row>
      <Row label="long word">
        <div className="w-full min-w-0 max-w-48">
          <TraceProse className="text-white">Wrote crates/vis-gateway/src/session/transcript_presentation_builder.rs</TraceProse>
        </div>
      </Row>
    </Example>
  );
}
