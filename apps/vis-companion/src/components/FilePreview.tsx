import type { GatewayClient } from '../lib/gateway';
import { fileName, useSessionFile } from '../lib/session-file';
import { FileBody } from './FileView';
import { ImageViewer } from './ImageViewer';
import { FilePathBar } from './FilePanel';
import { Dialog } from '@/components/ui/dialog';

/**
 * THE FILE A PRESS NAMED, READ WHERE THE SESSION IS READ.
 *
 * A step names the files it touched by their path on the machine that ran it.
 * Opening the editor there is the right answer for whoever sits at that machine —
 * and no answer at all for a reader holding a phone, who watches nothing happen.
 * So the press shows the file itself: the gateway reads a bounded window of text
 * and the sheet stands at the line the press named, with an editor icon for the
 * machine that actually holds the tree.
 *
 * One read answers every file, and its `kind` says what came back: a picture
 * opens in the image viewer (#432), a recording or a video plays from a stream
 * of the gateway (#449), and another binary file says that it has no preview
 * here. Other refusals — a path this session cannot read, a file that
 * is gone — are shown in the gateway's own words rather than as an empty box.
 * A wide screen shows the same file in the side panel instead: see `FilePanel`.
 */
export function FilePreview({
  client,
  sid,
  path,
  line,
  onClose,
}: {
  client: GatewayClient;
  sid: string;
  path: string;
  /** Where in the file to stand, 1-based. A patch header points at its first hunk. */
  line?: number;
  onClose: () => void;
}) {
  const read = useSessionFile(client, sid, path, line);
  const name = fileName(path);

  if (read.picture && !read.failure) return <ImageViewer src={read.picture} name={name} onClose={onClose} />;

  return (
    <Dialog within="session" onOpenChange={onClose}>
      {/* The same file view as the side panel: the path row, then the lines. */}
      <section
        role="dialog"
        aria-modal="true"
        aria-label={name}
        data-slot="dialog-content"
        className="flex min-h-0 flex-1 flex-col overflow-hidden rounded-none border-t border-edge-strong bg-panel pt-[env(safe-area-inset-top)] pb-[env(safe-area-inset-bottom)] sm:border sm:border-dialog-edge sm:pt-0 sm:pb-0 sm:shadow-float"
        onKeyDown={(event) => {
          if (event.key !== 'Escape' || event.defaultPrevented) return;
          event.preventDefault();
          event.stopPropagation();
          onClose();
        }}
      >
        <FilePathBar
          client={client}
          sid={sid}
          path={path}
          line={line}
          onFailure={read.setFailure}
          onClose={onClose}
          closeLabel={`Close ${name}`}
        />
        <div className="min-h-0 flex-1 overflow-auto overscroll-contain bg-code py-1 font-mono text-chip">
          <FileBody client={client} path={path} line={line} read={read} />
        </div>
      </section>
    </Dialog>
  );
}
