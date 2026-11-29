(() => {
  'use strict';
  const root = new URL('./', document.currentScript.src);
  const pools = {classical: 'Classical', rapid: 'Rapid', blitz: 'Blitz', freestyle: 'Freestyle'};
  const requested = new URLSearchParams(location.search).get('pool');
  const pool = Object.hasOwn(pools, requested) ? requested : 'classical';
  function countryLabel(code) {
    if (window.ChessHistoricalCountries && window.ChessHistoricalCountries[code]) return window.ChessHistoricalCountries[code];
    const custom = {'gb-eng':'England','gb-sct':'Scotland','gb-wls':'Wales','gb-nir':'Northern Ireland'};
    if (custom[code]) return custom[code];
    if (!code) return '';
    try { return new Intl.DisplayNames(['en'], {type:'region'}).of(code.toUpperCase()) || code.toUpperCase(); }
    catch (_) { return code.toUpperCase(); }
  }
  function genderCell(value) {
    const cell = document.createElement('td');
    cell.className = 'gender-cell';
    const gender = String(value || '').trim().toLowerCase();
    const label = gender === 'male' ? 'Male' : gender === 'female' ? 'Female' : '';
    if (label) {
      cell.textContent = gender === 'male' ? '♂' : '♀';
      cell.setAttribute('aria-label', label);
      cell.title = label;
    }
    return cell;
  }
  // Sample the latest known rating at each period end, carrying it through gaps.
  function ratingPeriods(series, mode) {
    const points = series.filter(p => Number.isFinite(p.y) && !Number.isNaN(Date.parse(p.x)))
      .slice().sort((a, b) => Date.parse(a.x) - Date.parse(b.x));
    if (!points.length) return [];
    const start = new Date(String(points[0].x).slice(0, 10) + 'T00:00:00Z');
    const end = String(points[points.length - 1].x).slice(0, 10);
    function periodEnd(d) {
      const y = d.getUTCFullYear(), m = d.getUTCMonth();
      if (mode === 'weekly') d.setUTCDate(d.getUTCDate() + (7 - d.getUTCDay()) % 7);
      else if (mode === 'monthly') d = new Date(Date.UTC(y, m + 1, 0));
      else if (mode === 'yearly') d = new Date(Date.UTC(y, 11, 31));
      else if (mode === 'decade') d = new Date(Date.UTC(Math.floor(y / 10) * 10 + 9, 11, 31));
      return d;
    }
    const out = [];
    let cursor = periodEnd(start), index = 0, latest;
    while (true) {
      const x = cursor.toISOString().slice(0, 10);
      const sampleDate = x > end ? end : x;
      while (index < points.length && String(points[index].x).slice(0, 10) <= sampleDate) {
        latest = points[index++];
      }
      if (latest) out.push({...latest, x: sampleDate});
      if (x >= end) break;
      cursor.setUTCDate(cursor.getUTCDate() + 1);
      cursor = periodEnd(cursor);
    }
    return out;
  }
  window.ChessUI = {pool, ratingPeriods, displayName: ChessNames.displayName, countryLabel, genderCell,
    flagURL: code => new URL(`../flags/${encodeURIComponent(code)}.svg`, root).href,
    dataURL: path => new URL(`data/${pool}/${path}`, root).href};
  function carryPool(link) {
    if (!link.getAttribute('href') || link.getAttribute('href').startsWith('#')) return;
    const url = new URL(link.href, location.href);
    if (url.origin === root.origin && url.pathname.startsWith(root.pathname) &&
        !url.pathname.includes('/data/')) {
      url.searchParams.set('pool', pool);
      if (link.href !== url.href) link.href = url.href;
    }
  }
  document.addEventListener('DOMContentLoaded', () => {
    const nav = document.querySelector('.topnav');
    if (nav) {
      const label = document.createElement('label');
      label.className = 'pool-switch';
      label.append('Pool: ');
      const select = document.createElement('select');
      select.setAttribute('aria-label', 'Chess rating pool');
      for (const [value, title] of Object.entries(pools)) select.add(new Option(title, value));
      select.value = pool;
      select.addEventListener('change', () => {
        location.href = new URL(`home/?pool=${select.value}`, root).href;
      });
      label.append(select);
      nav.append(label);
    }
    document.querySelectorAll('a[href]').forEach(carryPool);
    new MutationObserver(records => {
      for (const record of records) {
        if (record.type === 'attributes') carryPool(record.target);
        for (const node of record.addedNodes) {
          if (!(node instanceof Element)) continue;
          if (node.matches('a[href]')) carryPool(node);
          node.querySelectorAll('a[href]').forEach(carryPool);
        }
      }
    }).observe(document.body, {subtree: true, childList: true, attributes: true, attributeFilter: ['href']});
  });
  document.addEventListener('click', event => {
    const link = event.target.closest('a[href]');
    if (link) carryPool(link);
  }, true);
})();
