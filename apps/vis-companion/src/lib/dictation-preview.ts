import { TextReveal, canRevealText } from './text-reveal';

/**
 * The words of a phrase that the speech engine can still change. They are gray until it
 * confirms them, and new words are written in like an answer (see lib/text-reveal).
 */
export class Reading {
  readonly host = document.createElement('span');
  private readonly words = document.createTextNode('');
  private reveal: TextReveal | null = null;

  constructor() {
    this.host.dataset.dictationReading = '';
    this.host.className = 'text-dialog-hint';
    this.host.append(this.words);
  }

  /** The host must be in the page. A corrected word changes in place. */
  paint(words: string): void {
    if (this.words.data !== words) this.words.data = words;
    if (canRevealText()) this.reveal ??= new TextReveal(this.host, { enters: true, live: true });
  }

  remove(): void {
    this.stop();
    this.host.remove();
  }

  /** The human changed the text around the words: keep them as usual text. */
  keep(): void {
    this.stop();
    this.host.replaceWith(this.words);
  }

  private stop(): void {
    this.reveal?.stop();
    this.reveal = null;
  }
}
