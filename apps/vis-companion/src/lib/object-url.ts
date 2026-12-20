/** The preview or cache entry owns the URL until it is closed or evicted. */
export class ObjectUrl {
  readonly blob: Blob;
  readonly url: string;
  private disposed = false;

  constructor(blob: Blob) {
    this.blob = blob;
    this.url = URL.createObjectURL(blob);
  }

  dispose() {
    if (this.disposed) return;
    this.disposed = true;
    URL.revokeObjectURL(this.url);
  }
}
