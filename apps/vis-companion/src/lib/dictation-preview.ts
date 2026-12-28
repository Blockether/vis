/**
 * The words of a phrase that the speech engine can still change. They are gray until it
 * confirms them. The reveal of the whole dictation writes them in (see screens/session/dictation).
 */
export class Reading {
  readonly host = document.createElement('span');
  private readonly words = document.createTextNode('');

  constructor() {
    this.host.dataset.dictationReading = '';
    this.host.className = 'text-dialog-hint';
    this.host.append(this.words);
  }

  /** A corrected word changes in place. */
  paint(words: string): void {
    if (this.words.data !== words) this.words.data = words;
  }

  remove(): void {
    this.host.remove();
  }

  /** The human changed the text around the words: keep them as usual text. */
  keep(): void {
    this.host.replaceWith(this.words);
  }
}

const split = (text: string) => text.split(/\s+/).filter(Boolean);

/** The first words of `shown`, as many as `read` has. The text on screen stays as it is. */
export function wordsUpTo(shown: string, read: string): string {
  return split(shown).slice(0, split(read).length).join(' ');
}

/** `next` reads the start of a phrase again. Keep the words on screen until it has as many. */
export function follow(shown: string, next: string): string {
  return split(next).length >= split(shown).length ? next : shown;
}

/** The words of `preview` after the ones that `confirmed` replaces: speech after the pause. */
export function wordsAfter(preview: string, confirmed: string): string {
  return split(preview).slice(split(confirmed).length).join(' ');
}
