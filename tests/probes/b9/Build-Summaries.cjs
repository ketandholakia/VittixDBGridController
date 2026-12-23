// Deterministic projections/validation of recorded probe evidence; no new timings.
const fs=require('fs'),path=require('path');
const root=path.resolve(__dirname,'../../..'),dir=path.join(root,'benchmarks/results/b9');
const read=name=>JSON.parse(fs.readFileSync(path.join(dir,name),'utf8').replace(/^\uFEFF/,''));
const perfRoot=read('win32-release/performance.json'), profileRoot=read('win32-release/profile.json');
if(perfRoot.unexpectedFailures || profileRoot.unexpectedFailures) throw Error('Unexpected measured failure');
const rows=perfRoot.events;
if(rows.length!==896 || rows.some(r=>r.category!=='performance')) throw Error('Incomplete performance matrix');
const keys=new Set();
for(const r of rows){
  const key=[r.dataset,r.rows,r.case,r.evaluator,r.diagnostics].join('|');
  if(keys.has(key)) throw Error('Duplicate matrix key'); keys.add(key);
  if(r.samples!==5 || r.warmup!==2 || r.p95Us!==null) throw Error('Unexpected sampling metadata');
  if(r.evaluator!=='legacy' && (r.verdict!=='PASS'||r.actualAccepted!==r.expectedAccepted)) throw Error('Exact candidate failed');
}
const csv=(name,data,fields)=>fs.writeFileSync(path.join(dir,name),[fields,...data.map(r=>fields.map(k=>r[k]??''))]
  .map(row=>row.map(v=>'"'+String(v).replace(/"/g,'""')+'"').join(',')).join('\n')+'\n');
csv('performance.csv',rows,['dataset','rows','case','evaluator','diagnostics','warmup','samples',
  'minUs','medianUs','maxUs','p95Us','expectedAccepted','actualAccepted','exactComparisons',
  'conditionCompiles','valueConversions','guardedFallbacks','retainedHeapDelta','verdict']);
csv('profile.csv',profileRoot.events,['dataset','rows','stage','minUs','medianUs','maxUs','scope','sink']);
const all=read('win32-release/all.json');
csv('binding-evidence.csv',all.events.filter(e=>['parameter','server-identities','server-echo','unsupported-binding',
  'server-result-mapping','production-provider','master-detail'].includes(e.category)),['category','name','expected','actual','verdict']);
const evaluations=['legacy','current_exact','integral_fast','scaled_fast','guarded_fallback','validated_reader','combined_fast'];
const cases=['integer_relation','largeint_relation','bcd_range','fmtbcd_relation','fmtbcd_range','compound_and','compound_or','high_precision_fallback'];
const datasets=['TClientDataSet','TFDMemTable'];
let table='| Dataset / 100K case | Legacy | Current exact | Integral | Scaled | Guarded reference | Validated reader | Combined |\n'+
  '|---|---:|---:|---:|---:|---:|---:|---:|\n';
for(const dataset of datasets) for(const scenario of cases){
  const values=evaluations.map(evaluator=>rows.find(r=>r.dataset===dataset&&r.rows===100000&&r.case===scenario&&r.evaluator===evaluator&&!r.diagnostics).medianUs);
  table+='| '+dataset+' / '+scenario+' | '+values.join(' | ')+' |\n';
}
let profile='| 100K-row microprofile stage | Min us | Median us | Max us |\n|---|---:|---:|---:|\n';
for(const r of profileRoot.events) profile+=`| ${r.stage} | ${r.minUs} | ${r.medianUs} | ${r.maxUs} |\n`;
const doc=path.join(root,'docs/design/EXACT_FILTER_PERFORMANCE_DESIGN.md');
let text=fs.readFileSync(doc,'utf8');
for(const [label,body] of [['profile',profile],['performance',table]]){
  const re=new RegExp(`<!-- ${label}-results:start -->[\\s\\S]*?<!-- ${label}-results:end -->`);
  if(!re.test(text)) throw Error('Missing measured-table marker');
  text=text.replace(re,`<!-- ${label}-results:start -->\n${body}<!-- ${label}-results:end -->`);
}
fs.writeFileSync(doc,text);
const configurations=['win32-debug','win32-release','win64-debug','win64-release'];
const suites=configurations.map(configuration=>{
  const j=read(configuration+'/all.json');
  if(j.unexpectedFailures) throw Error('Unexpected probe assertion failure '+configuration);
  return {configuration,probeSourceCommit:j.probeSourceCommit,events:j.events.length,
    independentArithmeticChecks:j.events.filter(e=>['fastmath-oracle','scaled-oracle','guarded-fallback-oracle'].includes(e.category)).length,
    arithmeticFailures:j.events.filter(e=>e.verdict==='FAIL').length,
    firebird:j.events.find(e=>e.category==='environment'&&e.name==='Firebird'),
    compiledConditionBytes:j.events.find(e=>e.category==='prototype-memory')};
});
fs.writeFileSync(path.join(dir,'summary.json'),JSON.stringify({schema:'vittix-b9-summary/1',
  productionBaseline:perfRoot.productionBaseline,performanceProbeCommit:perfRoot.probeSourceCommit,
  performanceRows:rows.length,exactCandidatePasses:rows.filter(r=>r.evaluator!=='legacy'&&r.verdict==='PASS').length,
  legacyWrongIdentityCases:rows.filter(r=>r.verdict==='LEGACY WRONG IDENTITIES').length,
  configurations:suites},null,2)+'\n');
console.log('Validated four probe configurations, 896 measured rows and independent exact identities; generated projections/tables.');
