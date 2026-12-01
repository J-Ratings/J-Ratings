'use strict';
const assert = require('node:assert/strict');
const {buildDisplayNames} = require('../../../Chess/chess-names.js');
const names = ['Botvinnik, Mikhail URS', 'Fischer, Robert J', 'Petrosian, Tigran V', 'Petrosian, Tigran L',
  'de la Riva, Oscar', 'Le, Quang Liem', 'Sethuraman, S P', 'Tabatabaei, M.Amin', 'Smith, John USA', 'Smith, John ENG'];
const result = buildDisplayNames(names.map((name, index) => ({name, player_id: String(index)})), ['URS', 'USA', 'ENG']);
const labels = new Map(result.rows.map(row => [row.name, row.label]));
assert.equal(labels.get(names[0]), 'Mikhail Botvinnik');
assert.equal(labels.get(names[1]), 'Robert Fischer');
assert.equal(labels.get(names[2]), 'Tigran V Petrosian');
assert.equal(labels.get(names[3]), 'Tigran L Petrosian');
assert.equal(labels.get(names[4]), 'Oscar de la Riva');
assert.equal(labels.get(names[5]), 'Le Quang Liem');
assert.equal(labels.get(names[6]), 'S. P. Sethuraman');
assert.equal(labels.get(names[7]), 'Amin Tabatabaei');
assert.notEqual(labels.get(names[8]), labels.get(names[9]));
assert.equal(new Set(result.rows.map(row => row.label)).size, names.length);
const repaired=buildDisplayNames([
  {name:'Li Chao2',display_name:'Li, Chao',preserve_family_first:true,player_id:'chinese'},
  {name:'Hrá?ek, Zbyn?k',display_name:'Hracek, Zbynek',player_id:'czech'},
  {name:'Sokolov, Andrei1',display_name:'Sokolov, Andrei',player_id:'one'},
  {name:'Sokolov, Andrei',player_id:'two'}
],[]);
assert.equal(repaired.rows[0].label,'Li Chao');
assert.equal(repaired.rows[1].label,'Zbynek Hracek');
assert.equal(repaired.rows[2].label,'Andrei Sokolov');
assert.equal(repaired.rows[3].label,'Andrei Sokolov');
assert.notEqual(repaired.rows[2].player_id,repaired.rows[3].player_id);
assert(repaired.rows.every(row=>! /\(profile \d+\)/.test(row.label)));
assert(!repaired.rows[2].label.includes('Andrei1'));
const variants=buildDisplayNames([
  'Fischer, Robert J','Fischer, Robert','Spassky, Boris V','Spassky, Boris URS',
  'Vaganian, Rafael A','Vaganian, Rafael ARM','Beliavsky, Alexander G',
  'Smith, James A','Smith, James Andrew','Smith, James B'
].map((name,index)=>({name,player_id:String(index)})),['URS','ARM']);
assert.deepEqual(variants.rows.slice(0,7).map(row=>row.label),[
  'Robert Fischer','Robert Fischer','Boris Spassky','Boris Spassky',
  'Rafael Vaganian','Rafael Vaganian','Alexander Beliavsky']);
assert.equal(variants.rows[7].label,'James A Smith');
assert.equal(variants.rows[9].label,'James B Smith');
assert.equal(buildDisplayNames([{name:'Robert J Fischer',player_id:'natural'}],[]).rows[0].label,'Robert Fischer');
console.log('Display-name safeguards passed.');

const chinese = buildDisplayNames([
 {name:'Wei, Yi',player_id:'wei',preserve_family_first:true},
 {name:'Wang, Tianyi',player_id:'wang',preserve_family_first:true},
 {name:'Liang, Awonder',player_id:'liang'},
 {name:'Ding, Liren',player_id:'ding'}
],[]);
assert.deepEqual(chinese.rows.map(row=>row.label),['Wei Yi','Wang Tianyi','Awonder Liang','Ding Liren']);
const vm = require('node:vm'), fs = require('node:fs');
const context={window:{ChessNameLabels:{'Wei, Yi':'Yi Wei','Ding, Liren':'Liren Ding'}}};
vm.runInNewContext(fs.readFileSync(require.resolve('../../../Chess/chess-names.js'),'utf8'),context);
assert.equal(context.window.ChessNames.displayName('Wei, Yi'),'Wei Yi');
assert.equal(context.window.ChessNames.displayName('Ding, Liren'),'Ding Liren');
assert.equal(context.window.ChessNames.displayName('Yi Wei'),'Wei Yi');
