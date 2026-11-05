// No file/data access beyond loading the static report JavaScript module.
const assert = require('node:assert/strict');
const { adjustment, toCsv, filterView } = require('../report/report.js');
assert.equal(adjustment('mri'), 'primary');
assert.equal(adjustment('ahi_sensitivity'), 'ahi_sensitivity');
const view = { cohort: 'paired', predictor: 'x', inference_type: 'hc3', outcomes: ['p', 'c'], analysis_profile: 'ahi_sensitivity' };
const rows = ['p', 'c', 'other'].map(outcome => ({ ...view, outcome, estimate: 1.23456789012345 }));
assert.equal(filterView(rows, view).length, 2);
assert.equal(filterView(rows, { ...view, inference_type: 'standard' }).length, 0);
assert.equal(filterView(rows.map(r => ({ ...r, sensitivity_profile: r.analysis_profile })), view, true).length, 2);
assert.equal(filterView(rows, { ...view, outcomes: 'p' }).length, 1);
const csv = toCsv([{ label: 'a,"b"', estimate: 1.23456789012345, q: null }]);
assert(csv.includes('"a,""b"""'));
assert(csv.includes('1.23456789012345'));
assert(csv.endsWith('""'));
console.log('PASS: selection filtering and full-precision CSV encoding');
