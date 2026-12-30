import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { Pager } from './Pager';

export const group = 'Sessions';

export default function PagerExample() {
  const [page, setPage] = useState(2);
  return (
    <Example component="Pager" summary="Turns the pages of a list. Type a number to go to that page.">
      <Row label="pages"><Pager page={page} pageCount={12} onPage={setPage} label="example sessions" /></Row>
      <Row label="last page"><Pager page={3} pageCount={3} onPage={() => {}} label="short list" /></Row>
      <Row label="disabled"><Pager disabled page={1} pageCount={4} onPage={() => {}} label="loading list" /></Row>
    </Example>
  );
}
