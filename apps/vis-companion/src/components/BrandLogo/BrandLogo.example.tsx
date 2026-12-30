import { Example, Row } from '@/design/Example';
import { BrandLogo } from './BrandLogo';

export const group = 'Files and media';

export default function BrandLogoExample() {
  return (
    <Example component="BrandLogo" summary="The Vis mark, or the logo of a white label. The wordmark takes the text color of the theme.">
      <Row label="wordmark"><BrandLogo alt="Vis" className="h-14 w-auto" /></Row>
      <Row label="small"><BrandLogo className="h-8 w-auto" /></Row>
      <Row label="icon"><BrandLogo icon alt="Vis icon" className="h-8 w-auto" /></Row>
    </Example>
  );
}
