import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { LicenceNotice } from './LicenceNotice';

export const group = 'Settings';

const licenceUrl = 'https://example.com/licence';

const notices = {
  Name: { licence: 'Apache 2.0' },
  Link: { licence: 'MIT', licenceUrl },
  Source: { source: 'https://example.com/source' },
  Notice: {
    licence: 'CC BY 4.0', licenceUrl,
    notice: 'This voice uses public recordings. You must name the authors when you share the audio. https://voices.example.org/credits',
  },
};

export default function LicenceNoticeExample() {
  const mode = useVariants('Name', 'Link', 'Source', 'Notice');
  return (
    <Example component="LicenceNotice" summary="Show a model licence, link to its source or include a credit." variants={mode}>
      <LicenceNotice {...notices[mode.selected]} />
    </Example>
  );
}
