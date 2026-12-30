import { useEffect } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import type { SessionNotice } from '@/lib/notification';
import { useNotices } from '@/lib/use-notices';
import { NoticeToast } from './NoticeToast';

export const group = 'Feedback';

const HOUR_MS = 3_600_000;
const notices: SessionNotice[] = [
  { id: 'info', kind: 'neutral', title: 'Export', text: 'The export of this session started.' },
  { id: 'done', kind: 'ok', title: 'Checks', source: 'ci', text: 'All checks passed. Log: https://example.com/runs/7' },
  { id: 'warning', kind: 'warn', title: 'Disk', text: 'Less than one gigabyte is free on this machine.' },
  { id: 'failure', kind: 'err', title: 'Import', text: 'The import failed: this file is not a session.' },
];

export default function NoticeToastExample() {
  const shown = useNotices();
  const { push } = shown;
  useEffect(() => {
    push({ ...notices[1], durationMs: HOUR_MS });
  }, [push]);
  return (
    <Example component="NoticeToast" summary="The notices of one screen, newest first. A URL in the text is a link.">
      <Row label="send">
        {notices.map((notice) => <Button key={notice.id} onClick={() => push(notice)}>{notice.id}</Button>)}
        <Button variant="cancel" onClick={shown.clear}>Clear</Button>
      </Row>
      <Row label="toast">
        <div className="w-full max-w-sm">
          {shown.page ? <NoticeToast notices={shown} /> : <p className="type-ui text-dialog-hint">No notices.</p>}
        </div>
      </Row>
    </Example>
  );
}
