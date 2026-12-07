// Minimal DOM harness exercises the real event handlers with invented assets.
// Reads only report/report-common.js and report/report.js. No browser, network or study files are accessed.
const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');
class Element {
  constructor(tag) { this.tag = tag; this.children = []; this.events = {}; this.dataset = {}; }
  append(...children) { this.children.push(...children); }
  replaceChildren(...children) { this.children = children; }
  addEventListener(name, handler) { this.events[name] = handler; }
  setAttribute(name, value) { this[name] = value; }
  querySelector(selector) { return this.children.find(x => x.className === selector.slice(1)); }
}
const descendants = node => node.children.flatMap(child => [child, ...descendants(child)]);
function exercise(mode) {
  const nodes = {};
  for (const id of ['primary', 'secondary', 'demographics']) {
    const section = nodes[id] = new Element('section'); section.id = id;
    for (const name of ['controls', 'contents']) {
      const child = new Element('div'); child.className = name; section.append(child);
    }
  }
  for (const id of ['report-data', 'report-mode', 'show-observed-points', 'points-note']) nodes[id] = new Element('div');
  const tabs = ['primary', 'secondary', 'demographics'].map(id => {
    const tab = new Element('button'); tab.dataset.tab = id; return tab;
  });
  const plots = ['biomarker', 'mri', 'tst_sensitivity'].flatMap(analysis_profile =>
    [false, true].flatMap(show_points => ['standard', 'hc3'].map(inference_type => {
      const plot_id = `${analysis_profile}_${inference_type}_${show_points}`;
      const view = { analysis_profile, show_points, inference_type, plot_id,
        cohort: 'model_specific', predictor: 'sleep', selection: analysis_profile === 'mri' ? 'all_mri' : 'all_fluid',
        selection_label: 'Synthetic outcomes', outcomes: ['y'], plot_view: 'isolated', image: `image:${plot_id}`, image_format: mode === 'publication' ? 'png' : 'webp' };
      if (mode === 'publication') view.pdf = `pdf:${plot_id}`;
      return view;
    })));
  nodes['report-data'].textContent = JSON.stringify({ report_mode: mode, plots,
    predictors: [{ predictor: 'sleep', predictor_label: 'Synthetic sleep' }], results: [], comparisons: [],
    demographics: [{ cohort: 'Overall analysis population', cohort_n: 10, section: 'Demographic',
      label: 'Synthetic age', level: null, mean: 1, sd: 1, median: 1, q1: 0, q3: 2, available: 10, missing: 0 }] });
  let ready;
  const document = {
    createElement: tag => new Element(tag), getElementById: id => nodes[id],
    addEventListener: (event, handler) => { if (event === 'DOMContentLoaded') ready = handler; },
    querySelectorAll: selector => selector === '[data-tab]' ? tabs : ['primary', 'secondary', 'demographics'].map(id => nodes[id])
  };
  // Browser order: the shared helpers define ReportCommon before report.js.
  const context = vm.createContext({
    document, Blob, URL: { createObjectURL: () => 'blob:synthetic', revokeObjectURL: () => {} }
  });
  vm.runInContext(fs.readFileSync('report/report-common.js', 'utf8'), context);
  vm.runInContext(fs.readFileSync('report/report.js', 'utf8'), context);
  ready();
  const plotNodes = () => ['primary', 'secondary'].flatMap(id => descendants(nodes[id]));
  const images = () => plotNodes().filter(n => n.tag === 'img');
  assert.equal(images().length, 3);
  assert(images().every(n => n.src.endsWith('_false')));
  const controlsBefore = descendants(nodes.secondary).filter(n => n.tag === 'select').map(n => n.value);
  for (const checked of [true, false, true]) {
    nodes['show-observed-points'].events.change({ target: { checked } });
    assert(images().every(n => n.src.endsWith(`_${checked}`)));
    assert.equal(nodes['points-note'].hidden, !checked);
    assert.deepEqual(descendants(nodes.secondary).filter(n => n.tag === 'select').map(n => n.value), controlsBefore);
    const links = plotNodes().filter(n => n.tag === 'a');
    const imageLabel = mode === 'publication' ? 'Download PNG' : 'Download WEBP';
    assert(links.filter(n => n.textContent === imageLabel).every(n => n.href.endsWith(`_${checked}`)));
    assert.equal(links.filter(n => n.textContent === 'Download PDF').length, mode === 'publication' ? 3 : 0);
    tabs[1].events.click();
    assert.equal(nodes.secondary.hidden, false);
    assert(images().every(n => n.src.endsWith(`_${checked}`)));
  }
  assert(nodes['report-mode'].textContent.includes(mode === 'exploration' ? '150 dpi' : 'Publication'));
}
exercise('publication');
exercise('exploration');
console.log('PASS: global toggle switches both tabs and downloads, preserves selectors, and hides PDFs in exploration');
