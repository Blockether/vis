// Runs in the opaque preview frame. Only the fragment owns the values and callbacks.
export const VISUALIZATION_SETTINGS = `
(() => {
  const panel = document.createElement('details');
  panel.className = 'vis-settings';
  panel.innerHTML = '<summary>Design settings</summary>';
  const groups = [];
  function refresh() {
    panel.hidden = !groups.some(group => {
      return group.fields.childElementCount > 2 && !group.fields.hidden;
    });
  }
  function update() {
    for (const group of groups) {
      group.fields.hidden = !group.container.isConnected || !!group.container.closest('section[data-variant][hidden]');
    }
    refresh();
  }
  document.addEventListener('DOMContentLoaded', () => {
    document.body.append(panel);
    update();
  });
  document.addEventListener('vis-variant', update);
  window.Tweak = class {
    constructor({container, onChange}) {
      this.container = container;
      this.onChange = onChange;
      this.controls = [];
      const fields = this.fields = document.createElement('fieldset');
      const legend = document.createElement('legend');
      legend.textContent = container.getAttribute('aria-label') || container.dataset.variant || 'Preview';
      const reset = document.createElement('button');
      reset.type = 'button';
      reset.textContent = 'Reset';
      reset.onclick = () => {
        for (const restore of this.controls) restore();
        this.onChange();
      };
      fields.append(legend, reset);
      panel.append(fields);
      groups.push(this);
    }
    addSlider(obj, key, options) { this.add('range', obj, key, options); }
    addColorPicker(obj, key, options) { this.add('color', obj, key, options); }
    addToggle(obj, key, options) { this.add('checkbox', obj, key, options); }
    addSelect(obj, key, options) { this.add('select', obj, key, options); }
    add(type, obj, key, options = {}) {
      if (this.controls.length >= 12) return;
      const label = document.createElement('label');
      const text = document.createElement('span');
      text.textContent = options.label || key;
      const input = document.createElement(type === 'select' ? 'select' : 'input');
      if (type === 'select') {
        for (const item of options.options.slice(0, 12)) {
          input.add(new Option(item.label ?? item, item.value ?? item));
        }
      } else {
        input.type = type;
        if (type === 'range') {
          input.min = options.min;
          input.max = options.max;
          input.step = options.step ?? 1;
        }
      }
      const initial = obj[key];
      const value = document.createElement('output');
      function paint() {
        if (type === 'range') value.textContent = input.value + (options.unit || '');
      }
      function restore() {
        obj[key] = initial;
        if (type === 'checkbox') input.checked = initial;
        else input.value = initial;
        paint();
      }
      restore();
      this.controls.push(restore);
      input.oninput = () => {
        obj[key] = type === 'range' ? input.valueAsNumber : type === 'checkbox' ? input.checked : input.value;
        paint();
        this.onChange();
      };
      label.append(text, input, value);
      this.fields.lastElementChild.before(label);
      update();
    }
  };
})();
`;
