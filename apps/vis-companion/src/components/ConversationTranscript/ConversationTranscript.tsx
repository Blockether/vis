import type { ComponentPropsWithRef, ReactNode, Ref } from 'react';
import { transcriptColumnClass } from '@/lib/ui/transcript-column';
import { TRANSCRIPT_SCROLLER_CLASS } from '@/lib/ui/transcript-layout';

type Viewport = Pick<ComponentPropsWithRef<'div'>,
  'ref' | 'onScroll' | 'onClickCapture' | 'onKeyDown' | 'onBlur' | 'onPointerDown' | 'onWheel' | 'onTouchMove'>;

type TranscriptProps = Viewport & {
  children: ReactNode;
  busy: boolean;
  empty: boolean;
  isLive?: boolean;
  before?: ReactNode;
  after?: ReactNode;
} & (
  | { kind: 'feed'; column: Ref<HTMLDivElement>; label: string }
  | { kind: 'list'; column: Ref<HTMLOListElement> }
);

// Not a live region: WebKit would re-scan the entire transcript on each streamed
// mutation. Individual turns announce their phase via a short status instead.
export function ConversationTranscript(props: TranscriptProps) {
  const { ref, onScroll, onClickCapture, onKeyDown, onBlur, onPointerDown, onWheel, onTouchMove } = props;
  const className = transcriptColumnClass({ empty: props.empty, isLive: props.isLive });
  return (
    <div ref={ref} role="region" aria-label="Transcript" data-keeps-reading-position
      className={`${TRANSCRIPT_SCROLLER_CLASS} bg-ink`} onScroll={onScroll} onClickCapture={onClickCapture}
      onKeyDown={onKeyDown} onBlur={onBlur} onPointerDown={onPointerDown} onWheel={onWheel} onTouchMove={onTouchMove}>
      {props.before}
      {props.kind === 'feed' ? (
        <div ref={props.column} role="feed" aria-label={props.label} aria-busy={props.busy} className={className}>
          {props.children}
        </div>
      ) : !props.empty && (
        <ol ref={props.column} aria-busy={props.busy} className={className}>{props.children}</ol>
      )}
      {props.after}
    </div>
  );
}
