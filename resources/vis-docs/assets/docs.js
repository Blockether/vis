/* Both docs modes load the bundled highlighter before this script. */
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
  // The reference layout mounts Companion's copy action. The gateway runs without React.
  if (document.querySelector('[data-reference-entry]')) continue;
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

/* Scrolling and full-size image links still work without JavaScript. */
for (const gallery of document.querySelectorAll('[data-screenshot-gallery]')) {
  const track = gallery.querySelector('.screenshot-gallery__track');
  const slides = Array.from(track.children);
  const controls = gallery.querySelector('.screenshot-gallery__controls');
  const previous = controls.querySelector('[data-previous]');
  const next = controls.querySelector('[data-next]');
  const status = controls.querySelector('[role="status"]');
  let current = 0;

  function update(index) {
    current = index;
    previous.disabled = current === 0;
    next.disabled = current === slides.length - 1;
    status.textContent = `${current + 1} / ${slides.length}`;
  }

  function goTo(index) {
    const target = Math.max(0, Math.min(index, slides.length - 1));
    track.scrollTo({
      left: slides[target].offsetLeft - slides[0].offsetLeft,
      behavior: window.matchMedia('(prefers-reduced-motion: reduce)').matches
        ? 'instant'
        : 'smooth',
    });
    update(target);
  }

  previous.addEventListener('click', () => goTo(current - 1));
  next.addEventListener('click', () => goTo(current + 1));
  track.addEventListener('keydown', (event) => {
    if (event.target !== track || event.altKey || event.ctrlKey || event.metaKey) return;
    const targets = {
      ArrowLeft: current - 1,
      ArrowRight: current + 1,
      Home: 0,
      End: slides.length - 1,
    };
    if (Object.hasOwn(targets, event.key)) {
      event.preventDefault();
      goTo(targets[event.key]);
    }
  });
  track.addEventListener(
    'scroll',
    () => {
      const origin = slides[0].offsetLeft;
      const nearest = slides.reduce(
        (best, slide, index) =>
          Math.abs(slide.offsetLeft - origin - track.scrollLeft) <
          Math.abs(slides[best].offsetLeft - origin - track.scrollLeft)
            ? index
            : best,
        0,
      );
      update(nearest);
    },
    { passive: true },
  );
  update(0);
  controls.hidden = false;
}

/* Safari ignores `user-scalable=no` and `touch-action`, so the page refuses its
   pinch gestures directly; the layout is already sized for the screen. */
for (const gesture of ['gesturestart', 'gesturechange', 'gestureend']) {
  document.addEventListener(gesture, (event) => event.preventDefault(), { passive: false });
}
