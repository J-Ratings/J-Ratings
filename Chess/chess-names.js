/* Website labels only. Never use these labels as rating identities or IDs. */
(function (root) {
  'use strict';
  // Explicit name exceptions avoid guessing nationality from a surname. For
  // example Wei Yi keeps family-name-first order, but Awonder Liang does not.
  const familyFirst = new Set([
    'Bai, Jinshi', 'Bu, Xiangzhi', 'Dai, Changren', 'Ding, Liren',
    'Hou, Yifan', 'Ju, Wenjun', 'Lei, Tingjie', 'Li, Chao', 'Li, Di',
    'Li, Shilong', 'Li, Zunian', 'Lin, Weiguo', 'Liu, Qingnan',
    'Liu, Wenzhe', 'Lu, Shanglei', 'Ma, Qun', 'Ni, Hua',
    'Peng, Li Min', 'Peng, Xiaomin', 'Peng, Zhaoqin', 'Tan, Zhongyi',
    'Wang, Hao', 'Wang, Lei', 'Wang, Pin', 'Wang, Rui', 'Wang, Yue',
    'Wang, Zili', 'Wei, Yi', 'Wen, Yang', 'Wu, Shaobin', 'Wu, Wenjin',
    'Xie, Jun', 'Xu, Jun', 'Xu, Xiangyu', 'Xu, Yinglun', 'Xu, Yuhua',
    'Ye, Jiangchuan', 'Ye, Rongguang', 'Yu, Ruiyuan', 'Yu, Shaoteng',
    'Yu, Yangyi', 'Zhang, Pengxiang', 'Zhang, Zhong', 'Zhang, Ziji',
    'Zhao, Jun', 'Zhao, Xue', 'Zhao, Zong-Yuan', 'Zhou, Jianchao',
    'Zhou, Weiqi', 'Zhu, Chen', 'Zhu, Jiner', 'Karthikeyan, Murali',
    'Tan, Lian Ann', 'Le, Quang Liem', 'Nguyen, Ngoc Truong Son',
    'Nguyen, Anh Khoi', 'Nguyen, Duc Hoa', 'Tran, Tuan Minh', 'Tran, Thanh Tu'
  ]);
  const overrides = new Map([
    ['Tabatabaei, M.Amin', 'Amin Tabatabaei'],
    ['M.Amin Tabatabaei', 'Amin Tabatabaei'],
    ['Vidit, Santosh Gujrathi', 'Vidit Gujrathi'],
    ['Adhiban, B', 'B. Adhiban'],
    ['Sethuraman, S P', 'S. P. Sethuraman'],
    ['Yi Wei', 'Wei Yi']
  ]);
  function fullName(value) {
    const name = String(value ?? '').trim();
    if (overrides.has(name)) return overrides.get(name);
    const parts = name.match(/^([^,]+),\s*([^,]+)$/);
    if (!parts) return name; // Already natural order; do not shuffle it.
    const family = parts[1].trim();
    const given = parts[2].trim();
    // Leave ambiguous abbreviated names in their existing order.
    if (familyFirst.has(name) || /^(?:[A-Z]\.?\s*){1,4}$/.test(given)) {
      return `${family} ${given}`;
    }
    return `${given} ${family}`;
  }
  function labelKey(value) {
    return value.normalize('NFKD').replace(/[\u0300-\u036f]/g, '').toLocaleLowerCase('en')
      .replace(/[^\p{L}\p{N}]+/gu, ' ').trim();
  }
  function nameForms(value, countryCodes) {
    const original = String(value ?? '').trim();
    // Source country/colour suffixes are annotations, not given names. Only
    // remove complete known tokens; retain surname particles and hyphens.
    const cleanPart = part => {
      let words = part.trim().split(/\s+/);
      while (words.length > 1 && countryCodes.has(words.at(-1).replace(/^\(|\)$/g, ''))) words.pop();
      return words.join(' ');
    };
    const clean = original.replace(/\s*\((?:wh|bl)\)\s*$/i, '').split(',').map(cleanPart).join(', ');
    const full = fullName(clean);
    if (overrides.has(clean)) return {short: full, full, original: fullName(original)};
    const match = clean.match(/^([^,]+),\s*([^,]+)$/);
    if (!match) {
      const words = full.split(/\s+/);
      const middle = words.slice(1,-1);
      if (words.length>2 && words[0].length>1 && middle.every(word=>/^[A-Z]\.?$/.test(word))) {
        return {short:`${words[0]} ${words.at(-1)}`,full,original:fullName(original),middle:middle.map(labelKey)};
      }
      return {short:full,full,original:fullName(original)};
    }
    if (familyFirst.has(original) || familyFirst.has(clean)) {
      return {short: full, full, original: fullName(original)};
    }
    const given = match[2].trim().split(/\s+/);
    // Initial-only names and compound family-name-first given names need all
    // their existing detail. Natural-order names have no reliable split here.
    const short = given.length > 1 && !/^(?:[A-Z]\.?\s*){1,4}$/.test(match[2])
      ? `${given[0]} ${match[1].trim()}` : full;
    return {short, full, original: fullName(original), middle: given.length>1 ? given.slice(1).map(labelKey) : []};
  }
  function buildDisplayNames(profiles, codes) {
    const countryCodes = new Set(codes);
    const rows = profiles.map(profile => {
      const forms = nameForms(profile.display_name || profile.name, countryCodes);
      if (profile.preserve_family_first || familyFirst.has(profile.name.replace(/\d+/g, ''))) {
        const match = (profile.display_name || profile.name).match(/^([^,]+),\s*([^,]+)$/);
        if (match) forms.short = forms.full = forms.original = `${match[1].trim()} ${match[2].trim()}`;
      }
      return {...profile, ...forms};
    });
    const collisions = field => {
      const groups = new Map();
      for (const row of rows) {
        const key = labelKey(row[field]);
        if (!groups.has(key)) groups.set(key, []);
        groups.get(key).push(row);
      }
      return [...groups.values()].filter(group => new Set(group.map(row => row.player_id)).size > 1);
    };
    for (const row of rows) row.label = row.short;
    const shortenedConflicts = collisions('label');
    for (const group of shortenedConflicts) {
      // A short source name and its fuller variant do not establish two
      // different people. Preserve middles only when they actually disagree.
      const middles = group.map(row => row.middle || []).filter(parts => parts.length);
      const distinct = middles.some((left, index) => middles.slice(index+1).some(right =>
        left.some((part, i) => right[i] && part !== right[i] &&
          !(part.length===1 && right[i].startsWith(part)) &&
          !(right[i].length===1 && part.startsWith(right[i])))));
      if (distinct) for (const row of group) row.label = row.full;
    }
    // If removing annotations itself hides the difference, preserve the
    // original information. No display change is allowed to merge identities.
    for (const group of collisions('label')) {
      if (group.every(row => row.short === row.full)) for (const row of group) row.label = row.original;
    }
    const finalConflicts = collisions('label');
    // Identical public names are allowed. Registry IDs and links distinguish
    // records; internal ambiguity must not become an invented player name.
    return {rows, protectedCollisionGroups: shortenedConflicts.length, qualifiedCollisionGroups: finalConflicts.length};
  }
  function displayName(value) {
    const name = String(value ?? '').trim();
    // Explicit name-order exceptions take precedence over generated labels.
    if (familyFirst.has(name) || overrides.has(name)) return fullName(name);
    const labels = root.ChessNameLabels;
    return labels && Object.hasOwn(labels, name) ? labels[name] : fullName(name);
  }
  const api = {displayName, fullName, buildDisplayNames};
  if (typeof module !== 'undefined' && module.exports) module.exports = api;
  else root.ChessNames = api;
})(typeof window !== 'undefined' ? window : this);
