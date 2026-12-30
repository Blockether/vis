import { Example } from '@/design/Example';
import { Avatar } from './Avatar';

export const group = 'Text';

export default function AvatarExample() {
  return (
    <Example component="Avatar" summary="Initials in three sizes.">
      {(['small', 'medium', 'large'] as const).map((size) => <Avatar key={size} name="Vis Agent" size={size} />)}
      <Avatar name="Vis" size="large" />
    </Example>
  );
}
