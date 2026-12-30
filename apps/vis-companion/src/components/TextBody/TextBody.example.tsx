import { Example, Row } from '@/design/Example';
import { parseSubtitles } from '@/lib/subtitles';
import { SubtitleBody, TextBody } from './TextBody';

export const group = 'Files and media';

const frame = 'w-full min-w-0 border border-edge';
const note = '# Plan\n\nWrite the **test** first, then the fix.\n';
const settings = '{\n  "theme": "dark",\n  "language": "en"\n}\n';
const cues = parseSubtitles(`WEBVTT

00:00:01.000 --> 00:00:03.000
<v Host>Welcome back.

00:00:03.500 --> 00:00:06.000
<v Host>Today we look at the new list.

00:00:07.000 --> 00:00:09.000
<v Guest>It opens much faster now.
`);

export default function TextBodyExample() {
  return (
    <Example component="TextBody" summary="The text of a file: a note as a document, subtitles as a script, and other text as it is.">
      <Row label="document"><div className={frame}><TextBody text={note} mime="text/markdown" name="plan.md" /></div></Row>
      <Row label="source"><div className={frame}><TextBody raw text={note} mime="text/markdown" name="plan.md" /></div></Row>
      <Row label="other text"><div className={frame}><TextBody text={settings} mime="application/json" name="settings.json" /></div></Row>
      <Row label="subtitles"><div className={frame}><SubtitleBody cues={cues} name="talk.vtt" /></div></Row>
    </Example>
  );
}
