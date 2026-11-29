const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');
const path = require('node:path');
const zlib = require('node:zlib');
const root = path.resolve(__dirname,'../../..');
const fflate = require(path.join(root,'site/vendor/fflate-0.8.2/fflate.js'));
const payload = [{date:'1900-01-01',rating:2500,event:'Test'}];
const calls=[];
const window={fflate,fetch:async(input)=>{
  const url=String(input);calls.push(url);
  if(url.includes('missing') && url.endsWith('.gz')) return new Response('',{status:404});
  if(url.includes('decoded') || !url.endsWith('.gz')) return new Response(JSON.stringify(payload));
  return new Response(zlib.gzipSync(JSON.stringify(payload)));
}};
vm.runInNewContext(fs.readFileSync(path.join(root,'public-data.js'),'utf8'),
  {window,location:new URL('https://example.com/Chess/home/'),URL,Request,Response,Uint8Array});
(async()=>{
  for(const file of ['../data/classical/history/player.json','../../Go/data/games/player.json','../data/classical/history/decoded.json']) {
    assert.deepEqual(await (await window.fetch(file,{cache:'no-cache'})).json(),payload);
    assert.ok(calls.at(-1).endsWith('.json.gz'));
  }
  await window.fetch('../data/classical/players.json');
  assert.ok(!calls.at(-1).endsWith('.gz'));
  await window.fetch('https://other.example/data/history/a.json');
  assert.ok(!calls.at(-1).endsWith('.gz'));
  assert.deepEqual(await (await window.fetch('../data/classical/history/missing.json')).json(),payload);
  assert.ok(calls.at(-2).endsWith('.gz'));assert.ok(calls.at(-1).endsWith('.json'));
  console.log('Public gzip loader: compressed, decoded, plain, external and fallback requests passed.');
})().catch(error=>{console.error(error);process.exitCode=1;});
