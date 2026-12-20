// pdf.js omits the legacy worker entry from its declarations.
declare module 'pdfjs-dist/legacy/build/pdf.worker.mjs' {
  export const WorkerMessageHandler: {
    setup(handler: unknown, port: unknown): void;
  };
}
