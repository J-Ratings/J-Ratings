const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');
const path = require('node:path');
const root = path.resolve(__dirname, '../../..');
const chart = {textContent:'', on(){this.handlers=(this.handlers || 0)+1;}};
const controls = {querySelector:()=>null, querySelectorAll:()=>[]};
let purges=0, plots=0, ranges=[];
const context = {
  window:{matchMedia:()=>({matches:false})},
  document:{body:{},getElementById:id=>id==='test-chart'?chart:null},
  getComputedStyle:()=>({backgroundColor:'#111',color:'#fff'}),
  Plotly:{
    purge(el){assert.equal(el,chart);purges++;delete el._fullLayout;},
    async react(id,traces){assert.ok(traces[0].x.length);plots++;chart._fullLayout={xaxis:{}};},
    async relayout(id,layout){if(layout['xaxis.range']) {ranges.push(layout['xaxis.range']);chart._fullLayout.xaxis.range=layout['xaxis.range'];}}
  }
};
vm.runInNewContext(fs.readFileSync(path.join(root,'jratings-graph.js'),'utf8'),context);
const graph=context.window.JRGraph.createChart({chartId:'test-chart',controlsEl:controls,defaultRange:'ALL',aggregateSeries:x=>x});
const items=(a,b)=>[{name:'Player',raw:[{x:`${a}-01-01`,y:2500},{x:`${b}-01-01`,y:2600}]}];
(async()=>{
  await graph.render(items(2000,2020));
  graph.reset();
  await graph.render(items(1880,1890));
  assert.equal(purges,1);
  assert.equal(plots,2);
  assert.equal(chart.handlers,2,'Plotly handlers must be reattached after purge');
  const latest=ranges.at(-1);
  assert.equal(new Date(latest[0]).getFullYear(),1880,'Second comparison must not retain first comparison dates');
  assert.equal(new Date(latest[1]).getFullYear(),1890);
  graph.reset();
  await graph.render(items(1950,1960));
  assert.equal(plots,3);
  console.log('Repeated comparison reset and date-range checks passed.');
})().catch(err=>{console.error(err);process.exitCode=1;});
