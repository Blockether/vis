import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import { QrImagePicker, QrScanner } from './QrScanner';

export const group = 'Files and media';

export default function QrScannerExample() {
  const [isScanning, setScanning] = useState(false);
  const [note, setNote] = useState('No code yet');
  const finish = (text: string) => {
    setScanning(false);
    setNote(text);
  };
  return (
    <Example component="QrScanner" summary="Reads a QR code with the camera, or from a picture.">
      <Row label="QrScanner">
        {isScanning
          ? <QrScanner onResult={raw => finish(`Read: ${raw}`)} onCancel={() => finish('Cancelled')} />
          : <Button onClick={() => setScanning(true)}>Open the camera</Button>}
      </Row>
      <Row label="QrImagePicker">
        <div className="w-full max-w-sm">
          <QrImagePicker onResult={raw => setNote(`Read: ${raw}`)} onCancel={() => setNote('Cancelled')} />
        </div>
      </Row>
      <Row label="result"><span role="status" className="type-ui wrap-anywhere text-dialog-hint">{note}</span></Row>
    </Example>
  );
}
