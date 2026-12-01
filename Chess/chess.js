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
  function displayFlag(flag, date) {
    const year = Number(String(date || '').slice(0,4));
    if (!Number.isFinite(year) || !year || !['de','wd-q43287','wd-q27306','wd-q153015','wd-q16957'].includes(flag)) return flag;
    if (flag === 'wd-q27306' && year < 1871) return flag;
    if (flag === 'wd-q16957' && year >= 1949 && year <= 1990) return flag;
    return year >= 1871 && year <= 1918 ? 'wd-q43287' : 'de';
  }
  function genderCell(value) {
    const cell = document.createElement('td');
    cell.className = 'gender-cell';
    const gender = String(value || '').trim().toLowerCase();
    const label = gender === 'male' ? 'Male' : gender === 'female' ? 'Female' : '';
    if (label) {
      cell.textContent = gender === 'male' ? '\u2642' : '\u2640';
      cell.setAttribute('aria-label', label);
      cell.title = label;
    }
    return cell;
  }
  let ratingAsOf = null, asOfRequest;
  function loadRatingAsOf() {
    if (!asOfRequest) asOfRequest = fetch(new URL(`data/${pool}/meta.json`, root), {cache:'no-cache'})
      .then(r => {if (!r.ok) throw Error('Rating date unavailable'); return r.json();})
      .then(meta => {ratingAsOf = String(meta.asof || meta.updated_to).slice(0,10);})
      .catch(error => {asOfRequest = null; throw error;});
    return asOfRequest;
  }
  function addYears(day, years) {
    const d = new Date(day + 'T00:00:00Z'), month = d.getUTCMonth();
    d.setUTCFullYear(d.getUTCFullYear() + years);
    if (d.getUTCMonth() !== month) d.setUTCDate(0);
    return d.toISOString().slice(0,10);
  }
  function inactivityEnd(day) {
    if (day >= '1900-01-01') return addYears(day,3);
    const end = addYears(day,5);
    return end <= '1900-01-01' ? end : [addYears(day,3),'1900-01-01'].sort().at(-1);
  }
  // Display-only carry: histories and game records retain their real dates.
  function ratingPeriods(series, mode) {
    const points = series.filter(p => Number.isFinite(p.y) && !Number.isNaN(Date.parse(p.x)))
      .map(p => ({...p, x:String(p.x).slice(0,10)})).sort((a,b) => a.x.localeCompare(b.x));
    if (!points.length) return [];
    const last = points.at(-1), expiry = inactivityEnd(last.x);
    const end = ratingAsOf ? [expiry,ratingAsOf].sort()[0] : last.x;
    function periodEnd(d) {
      const y=d.getUTCFullYear(), m=d.getUTCMonth();
      if (mode==='weekly') d.setUTCDate(d.getUTCDate()+(7-d.getUTCDay())%7);
      else if (mode==='monthly') d=new Date(Date.UTC(y,m+1,0));
      else if (mode==='quarterly') d=new Date(Date.UTC(y,Math.floor(m/3)*3+3,0));
      else if (mode==='yearly') d=new Date(Date.UTC(y,11,31));
      else if (mode==='decade') d=new Date(Date.UTC(Math.floor(y/10)*10+9,11,31));
      return d;
    }
    const out=[{...points[0]}];
    let cursor=periodEnd(new Date(points[0].x+'T00:00:00Z')), index=0, latest;
    while (true) {
      const x=cursor.toISOString().slice(0,10), sample=x>end ? end : x;
      while(index<points.length && points[index].x<=sample) latest=points[index++];
      if(latest) out.push({...latest,x:sample,y:sample<inactivityEnd(latest.x) ? latest.y : null});
      if(x>=end) break;
      cursor.setUTCDate(cursor.getUTCDate()+1);cursor=periodEnd(cursor);
    }
    // Exact endpoints prevent monthly/yearly sampling from shortening the
    // flat tail or drawing a diagonal across a long inactive interval.
    for(let i=0;i<points.length;i++) {
      const point=points[i], stop=inactivityEnd(point.x), next=points[i+1];
      if(stop<=end && (!next || next.x>stop)) {
        out.push({...point,x:stop},{...point,x:stop,y:null});
        if(next && next.x<=end) out.push({...next});
      }
    }
    return out.sort((a,b)=>a.x.localeCompare(b.x) || (a.y===null)-(b.y===null));
  }
  window.ChessUI = {pool, ratingPeriods, loadRatingAsOf, inactivityEnd, displayName: ChessNames.displayName, countryLabel, genderCell, displayFlag,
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
