import { JSDOM } from 'jsdom';
import { expect, it } from 'vitest';
import { isVisualControls } from '../src/lib/visualization-settings';
import { VISUALIZATION_SHELL } from '../src/lib/visualization';

function preview(window) {
  let view;
  window.ResizeObserver = class { observe() {} };
  window.postMessage = ({ visualControls }) => {
    expect(isVisualControls(visualControls)).toBe(true);
    view = visualControls;
  };
  window.view = () => view;
  window.edit = visualEdit => window.dispatchEvent(new window.MessageEvent('message', {
    source: window, data: { visualEdit },
  }));
}

it('switches named variants without losing local edits', async () => {
  const dom = new JSDOM(VISUALIZATION_SHELL + `
    <section data-variant="Compact"><input></section>
    <section data-variant="Detailed">Details</section>`, {
    runScripts: 'dangerously',
    beforeParse: preview,
  });
  const { document } = dom.window;
  try {
    await new Promise((resolve) => document.addEventListener('DOMContentLoaded', resolve));
    const [first, second] = document.querySelectorAll('section');
    const { view, edit } = dom.window;
    expect(document.querySelector('select')).toBeNull();
    expect(view().variants).toEqual(['Compact', 'Detailed']);
    expect(second.hidden).toBe(true);
    first.querySelector('input').value = 'edited';
    edit({ variant: 1 });
    expect(first.hidden).toBe(true);
    expect(second.hidden).toBe(false);
    expect(view().active).toBe(1);
    edit({ variant: 0 });
    expect(first.hidden).toBe(false);
    expect(first.querySelector('input').value).toBe('edited');
  } finally {
    dom.window.close();
  }
});

it('keeps design settings local to each variant and resets the active group', async () => {
  const dom = new JSDOM(VISUALIZATION_SHELL + `
    <section data-variant="First" aria-label="Layout" id="sample"></section>
    <section data-variant="Second">Other</section>
    <script>
      const sample = document.getElementById('sample');
      const state = {size:16, color:'#168a86', bold:false, align:'left'};
      const t = new Tweak({container:sample, onChange:()=>sample.textContent=JSON.stringify(state)});
      t.addSlider(state,'size',{label:'Size',min:12,max:28,unit:'px'});
      t.addColorPicker(state,'color',{label:'Ink'});
      t.addToggle(state,'bold',{label:'Bold'});
      t.addSelect(state,'align',{label:'Align',options:['left','right']});
    </script>`, {
    runScripts: 'dangerously',
    beforeParse: preview,
  });
  const { document } = dom.window;
  try {
    await new Promise((resolve) => document.addEventListener('DOMContentLoaded', resolve));
    const { view, edit } = dom.window;
    expect(document.querySelector('details')).toBeNull();
    [21, '#ff9922', true, 'right'].forEach((value, field) => edit({ group: 0, field, value }));
    const read = () => JSON.parse(document.querySelector('#sample').textContent);
    expect(read()).toEqual({size:21, color:'#ff9922', bold:true, align:'right'});
    edit({ variant: 1 });
    expect(view().groups).toEqual([]);
    edit({ variant: 0 });
    expect(view().groups[0].fields[0].value).toBe(21);
    edit({ group: 0, reset: true });
    expect(read()).toEqual({size:16, color:'#168a86', bold:false, align:'left'});
  } finally {
    dom.window.close();
  }
});
