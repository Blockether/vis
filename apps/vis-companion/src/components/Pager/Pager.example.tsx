import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Example, Preview } from '@/design/Example';
import { Pager } from './Pager';

export const group = 'Sessions';

export default function PagerExample() {
  const [page, setPage] = useState(2);
  const [disabled, setDisabled] = useState(false);
  const total = 12;
  return (
    <Example component="Pager" summary="Use the arrows or type a page number.">
      <Preview controls={<>
        <Checkbox checked={page === total} onCheckedChange={last => setPage(last ? total : 2)}>Last page</Checkbox>
        <Checkbox checked={disabled} onCheckedChange={setDisabled}>Disabled</Checkbox>
      </>}>
        <Pager disabled={disabled} page={page} pageCount={total} onPage={setPage} label="example sessions" />
      </Preview>
    </Example>
  );
}
