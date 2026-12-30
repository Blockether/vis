import { FolderIcon } from '@/components/Icons/Icons';
import { Example } from '@/design/Example';
import { IconText } from './IconText';

export const group = 'Text';

export default function IconTextExample() {
  return (
    <Example component="IconText" summary="An icon and its words on one line.">
      <IconText className="type-ui text-dialog-hint"><FolderIcon open={false} />Companion</IconText>
      <IconText className="type-body"><FolderIcon open />Gateway</IconText>
    </Example>
  );
}
