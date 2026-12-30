import type { Ref } from 'react';
import { Button } from '@/components/Button/Button';
import { Spinner } from '@/components/Spinner/Spinner';

export type ScanPhase = 'starting' | 'live' | 'busy' | 'error';

export function QrScannerView({
  phase, error, slowStart, noHitYet, videoRef, canvasRef, onCancel, onPhoto,
}: {
  phase: ScanPhase | 'opening';
  error?: string;
  slowStart?: boolean;
  noHitYet?: boolean;
  videoRef?: Ref<HTMLVideoElement>;
  canvasRef?: Ref<HTMLCanvasElement>;
  onCancel: () => void;
  onPhoto?: () => void;
}) {
  const live = phase === 'live';
  const hint = noHitYet
    ? 'Move closer and keep the whole QR code in the frame.'
    : 'Point the camera at the Vis QR code.';
  return (
    <section aria-label="Scan QR Code" className="flex w-full min-w-0 flex-col items-start gap-(--layout-md) type-transcript">
      {phase !== 'error' && (
        <div className="relative aspect-square w-full max-w-[min(24rem,50dvh)] overflow-hidden bg-panel-2">
          <video ref={videoRef} className="absolute inset-0 size-full object-cover" playsInline muted autoPlay />
          <canvas ref={canvasRef} className="hidden" />
          {live ? (
            <div aria-hidden="true" className="pointer-events-none absolute inset-[10%] border border-accent outline-[10vmax] outline-panel/50" />
          ) : (
            <div role="status" className="absolute inset-0 flex flex-col items-center justify-center gap-(--layout-gap) bg-panel-2 px-(--layout-md) text-center">
              <Spinner variant="accent" />
              {phase === 'opening' ? 'Opening the scanner…' : phase === 'busy' ? 'Reading the photo…' : 'Starting the camera…'}
              {phase === 'starting' && (
                <p className="text-dialog-hint">
                  {slowStart ? 'Still waiting for the camera. Allow access if prompted.' : 'Allow camera access if prompted.'}
                </p>
              )}
            </div>
          )}
        </div>
      )}
      {live && <p role="status">{hint}</p>}
      {error && <p role="status" className="text-err">{error}</p>}
      <div className="flex flex-wrap gap-(--layout-md)">
        <Button variant="cancel" onClick={onCancel}>Cancel</Button>
        {onPhoto && (
          <Button variant="outline" onClick={onPhoto} disabled={phase === 'busy'}>
            {phase === 'busy' ? 'Reading…' : 'Take a photo instead'}
          </Button>
        )}
      </div>
    </section>
  );
}
