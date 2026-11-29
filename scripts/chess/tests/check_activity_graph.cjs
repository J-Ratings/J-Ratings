const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');

async function run() {
  const context = {
    URL, URLSearchParams, Intl, window: {}, ChessNames: {displayName: s => s},
    document: {currentScript: {src: 'https://example.org/Chess/chess.js'}, addEventListener() {}},
    location: {search: ''},
    fetch: async () => ({ok: true, json: async () => ({asof: '2026-10-31'})})
  };
  vm.createContext(context);
  vm.runInContext(fs.readFileSync('Chess/chess.js', 'utf8'), context);
  const ui = context.window.ChessUI;
  await ui.loadRatingAsOf();
  const fischer = [{x: '1972-08-27', y: 2800}];
  for (const mode of ['daily', 'weekly', 'monthly', 'quarterly', 'yearly']) {
    const line = ui.ratingPeriods(fischer, mode);
    assert(line.some(p => p.x === '1975-08-27' && p.y === 2800));
    assert(line.every(p => p.x <= '1975-08-27'));
    assert(line.filter(p => Number.isFinite(p.y)).every(p => p.y === 2800));
  }
  const returned = ui.ratingPeriods([...fischer, {x: '1992-09-02', y: 2750}], 'monthly');
  assert(returned.some(p => p.y === null && p.x > '1975-08-27' && p.x < '1992-09-02'));
  assert(!returned.some(p => Number.isFinite(p.y) && p.x > '1975-08-27' && p.x < '1992-09-02'));
  const current = ui.ratingPeriods([{x: '2025-01-01', y: 2500}], 'monthly');
  assert.equal(current.at(-1).x, '2026-10-31');
  assert.equal(ui.inactivityEnd('2000-02-29'), '2003-02-28');
  assert.equal(ui.inactivityEnd('1850-06-01'), '1855-06-01');
  assert.equal(ui.inactivityEnd('1896-06-01'), '1900-01-01');
  assert.equal(fischer.length, 1);
  console.log('PASS: flat inactivity tails, exact expiry, breaks before returns, data-date cap and leap-year boundaries.');
}
run().catch(error => {console.error(error); process.exitCode = 1;});
