import { Example, Row } from '@/design/Example';
import { LicenceNotice } from './LicenceNotice';

export const group = 'Settings';

const licenceUrl = 'https://example.com/licence';

export default function LicenceNoticeExample() {
  return (
    <Example component="LicenceNotice" summary="The licence of a model, with a link to its text or its source.">
      <Row label="name only"><LicenceNotice licence="Apache 2.0" /></Row>
      <Row label="licence link"><LicenceNotice licence="MIT" licenceUrl={licenceUrl} /></Row>
      <Row label="source only"><LicenceNotice source="https://example.com/source" /></Row>
      <Row label="notice and links">
        <LicenceNotice licence="CC BY 4.0" licenceUrl={licenceUrl}
          notice="This voice uses public recordings. You must name the authors when you share the audio. https://voices.example.org/credits" />
      </Row>
    </Example>
  );
}
