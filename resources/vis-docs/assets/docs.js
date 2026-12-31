/* The gateway serves the standalone manual without the web portal. */
Prism.highlightAll();

const steps = [...document.querySelectorAll('.nav [data-step]')];
if (steps.length && steps[0].pathname === location.pathname) {
  function markStep() {
    const heading = document.getElementById(location.hash.slice(1));
    const current = steps.findLast((step) => {
      const section = document.getElementById(step.hash.slice(1));
      return section === heading ||
        (heading && (section.compareDocumentPosition(heading) & Node.DOCUMENT_POSITION_FOLLOWING));
    });
    for (const step of steps) step.classList.toggle('active', step === (current || steps[0]));
  }
  markStep();
  window.addEventListener('hashchange', markStep);
}
for (const step of steps) {
  step.addEventListener('click', () => {
    document.getElementById('navtoggle').checked = false;
  });
}

for (const code of document.querySelectorAll('.content pre > code')) {
  const pre = code.parentElement;
  const block = document.createElement('div');
  block.className = 'code-example';
  pre.replaceWith(block);
  block.append(pre);
  const copy = document.createElement('button');
  copy.type = 'button';
  copy.textContent = 'Copy';
  copy.setAttribute('aria-live', 'polite');
  copy.onclick = async () => {
    try {
      await navigator.clipboard.writeText(code.textContent);
      copy.textContent = 'Copied';
    } catch {
      copy.textContent = 'Copy failed';
    }
  };
  copy.onblur = copy.onpointerleave = () => { copy.textContent = 'Copy'; };
  block.append(copy);
}

/* Safari ignores `user-scalable=no` and `touch-action`, so the page refuses its
   pinch gestures directly; the layout is already sized for the screen. */
for (const gesture of ['gesturestart', 'gesturechange', 'gestureend']) {
  document.addEventListener(gesture, (event) => event.preventDefault(), { passive: false });
}
