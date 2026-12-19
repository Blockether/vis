import './dictation-preview.css';

export function createReading() {
  const host = document.createElement('span');
  host.dataset.dictationReading = '';
  return host;
}

// GigaAM may finish a word in the next chunk. Keep its node and animation.
export function paintReading(host: HTMLElement, words: string) {
  const parts = words.match(/\s*\S+|\s+$/gu) ?? [];
  let index = 0;
  while (index < parts.length && host.children[index]?.textContent === parts[index]) index++;
  if (index === parts.length && index === host.childElementCount) return;
  for (let i = 0; i < index; i++) host.children[i].removeAttribute('data-dictation-change');

  const partial = host.children[index];
  if (partial?.textContent && parts[index]?.startsWith(partial.textContent)) {
    partial.append(parts[index].slice(partial.textContent.length));
    partial.setAttribute('data-dictation-change', '');
    index++;
  }
  while (host.childElementCount > index) host.lastElementChild?.remove();
  const start = index;
  for (; index < parts.length; index++) {
    const word = document.createElement('span');
    word.dataset.dictationChange = '';
    word.style.animationDelay = Math.min(140, (index - start) * 35) + 'ms';
    word.textContent = parts[index];
    host.append(word);
  }
}
