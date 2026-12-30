import { Example, Row } from '@/design/Example';
import { MediaShareButton } from './MediaShareButton';

export const group = 'Files and media';

export default function MediaShareButtonExample() {
  return (
    <Example component="MediaShareButton" summary="Shares or saves one file. It reads the file at the press.">
      <Row label="ready"><MediaShareButton name="notes.txt" load={async () => new Blob(['An example file'])} /></Row>
      <Row label="cannot read"><MediaShareButton name="removed.txt" load={async () => { throw new Error('The file is gone.'); }} /></Row>
    </Example>
  );
}
