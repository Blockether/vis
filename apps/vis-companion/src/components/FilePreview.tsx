import { useState } from 'react';

import type { GatewayClient } from '../lib/gateway';
import { homeifyPath } from '../lib/path';
import { fileName, useSessionFile } from '../lib/session-file';
import { FileBody } from './FileView';
import { ArrowOutIcon } from './icons';
import { ImageViewer } from './ImageViewer';
import { DialogContent, Dialog } from '@/components/ui/dialog';
import { Button } from '@/components/ui/button';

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
  const [isOpening, setIsOpening] = useState(false);
  const name = fileName(path);

  const openThere = () => {
    setIsOpening(true);
    read.setFailure(null);
    void client
      .openPath(sid, path)
      .catch((cause: unknown) => read.setFailure((cause as Error).message))
      .finally(() => setIsOpening(false));
  };

  if (read.picture && !read.failure) return <ImageViewer src={read.picture} name={name} onClose={onClose} />;

  return (
    <Dialog within="session" onOpenChange={onClose}>
      <DialogContent
        title={name}
        subtitle={homeifyPath(path)}
        isTitleHidden
        closeLabel={`Close ${name}`}
        onClose={onClose}
        actions={
          <Button variant="band" size="icon" title="Open in editor" aria-label="Open in editor" disabled={isOpening} onClick={openThere}>
            <ArrowOutIcon />
          </Button>
        }
      >
        <div className="min-h-0 flex-1 overflow-auto py-1 font-mono text-chip">
          <FileBody client={client} path={path} line={line} read={read} />
        </div>
      </DialogContent>
    </Dialog>
  );
}
