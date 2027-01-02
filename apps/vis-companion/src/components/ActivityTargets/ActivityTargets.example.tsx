import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { ActivityTargets } from './ActivityTargets';

export const group = 'Transcript';

const caption = 'min-w-0 type-ui text-vis-message';

export default function ActivityTargetsExample() {
  const mode = useVariants('One', 'Several', 'Long name');
  const samples = {
    One: ['Read', ['router.ts']],
    Several: ['Edited', ['router.ts', 'session.ts', 'title.test.ts']],
    'Long name': ['Searched', ['crates/vis-gateway/src/session/transcript/activity_presentation_builder.rs', 'docs']],
  } satisfies Record<typeof mode.selected, [string, string[]]>;
  const [verb, names] = samples[mode.selected];
  return (
    <Example component="ActivityTargets" summary="The names of what a step worked on, inside its caption." variants={mode}>
      <p className={caption}>{verb} <ActivityTargets names={names} /></p>
    </Example>
  );
}
