import { Example, Row } from '@/design/Example';
import { ActivityTargets } from './ActivityTargets';

export const group = 'Transcript';

const caption = 'min-w-0 type-ui text-vis-message';

export default function ActivityTargetsExample() {
  return (
    <Example component="ActivityTargets" summary="The names of what a step worked on, inside its caption.">
      <Row label="one"><p className={caption}>Read <ActivityTargets names={['router.ts']} /></p></Row>
      <Row label="several"><p className={caption}>Edited <ActivityTargets names={['router.ts', 'session.ts', 'title.test.ts']} /></p></Row>
      <Row label="long name">
        <p className={caption}>
          Searched <ActivityTargets names={['crates/vis-gateway/src/session/transcript/activity_presentation_builder.rs', 'docs']} />
        </p>
      </Row>
    </Example>
  );
}
