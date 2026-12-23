// Keyed projection of raw before/after B9-A timings. Does not run measurements.
const fs = require('fs'), path = require('path'), crypto = require('crypto');
const root = path.resolve(__dirname, '../../..');
const directory = path.join(root, 'benchmarks/results/b9a');
const load = name => JSON.parse(fs.readFileSync(name, 'utf8').replace(/^\uFEFF/, ''));
const versions = {};
for (const version of ['before', 'after']) {
  const rows = [];
  for (const kind of ['clientdataset', 'fdmemtable']) for (const size of [1000, 10000, 50000, 100000]) {
    const folder = path.join(directory, 'performance', version, `${kind}-${size}`);
    const files = fs.readdirSync(folder).filter(file => file.endsWith('.json'));
    if (files.length !== 1) throw Error(`Expected one raw measurement in ${folder}`);
    const raw = load(path.join(folder, files[0]));
    if (raw.environment.platform !== 'Win32' || raw.environment.buildConfig !== 'Release') throw Error('Wrong build');
    if (raw.results.length !== 14) throw Error('Incomplete case set');
    for (const row of raw.results) {
      if (row.rows !== size || row.iterations !== 5 || row.warmup !== 2 || !row.diagnostics || row.p95Us !== null) throw Error('Mismatched sampling');
      if (row.case.endsWith('_exact') && !row.correctness.startsWith('OK')) throw Error('Exact identity failure');
      if (row.correctness.startsWith('FAIL')) throw Error('Unexpected benchmark failure');
      rows.push(row);
    }
  }
  versions[version] = rows;
}
const key = row => [row.datasetKind, row.rows, row.cols, row.scenario, row.case, row.iterations, row.warmup, row.diagnostics].join('|');
const before = new Map(versions.before.map(row => [key(row), row]));
if (before.size !== 112) throw Error('Duplicate/incomplete baseline');
const pairs = versions.after.map(after => {
  const original = before.get(key(after));
  if (!original || original.correctness !== after.correctness || original.counters !== after.counters) throw Error(`Behavior/counter drift: ${key(after)}`);
  return {dataset: after.datasetKind, rows: after.rows, case: after.case,
    beforeMedianUs: original.medianUs, afterMedianUs: after.medianUs,
    ratio: after.medianUs / original.medianUs, correctness: after.correctness};
});
const median = values => {
  const ordered = values.slice().sort((a,b) => a-b), n = ordered.length;
  return n % 2 ? ordered[(n-1)/2] : (ordered[n/2-1]+ordered[n/2])/2;
};
const summary = {
  schema: 'vittix-b9a-performance/1', baselineCommit: 'b4b69363e4bd139f6bab42f52325099575c56d82',
  measuredSourceCommit: load(path.join(root, 'build/b9a-verification/matrix/manifest.json')).sourceCommit,
  baselineExecutableSHA256: crypto.createHash('sha256').update(fs.readFileSync(path.join(root, 'build/b9a-before/build/Win32/Release/VittixDBGridBenchmarks.exe'))).digest('hex'),
  afterExecutableSHA256: crypto.createHash('sha256').update(fs.readFileSync(path.join(root, 'build/Win32/Release/VittixDBGridBenchmarks.exe'))).digest('hex'),
  pairedCases: pairs.length, exactIdentityPassesPerVersion: 56, legacyKnownMismatchesPerVersion: 32,
  medianPairedRatio: median(pairs.map(p => p.ratio)),
  medianExactRatio: median(pairs.filter(p => p.case.endsWith('_exact')).map(p => p.ratio)),
  medianLegacyRatio: median(pairs.filter(p => p.case.endsWith('_legacy')).map(p => p.ratio)),
  minimumRatio: Math.min(...pairs.map(p => p.ratio)), maximumRatio: Math.max(...pairs.map(p => p.ratio)),
  at100k: pairs.filter(p => p.rows === 100000), pairs
};
fs.writeFileSync(path.join(directory, 'performance-summary.json'), JSON.stringify(summary, null, 2)+'\n');
const columns = ['dataset','rows','case','beforeMedianUs','afterMedianUs','ratio','correctness'];
fs.writeFileSync(path.join(directory, 'performance-summary.csv'), [columns.join(','), ...pairs.map(row => columns.map(column => JSON.stringify(row[column])).join(','))].join('\n')+'\n');
process.stdout.write(JSON.stringify({...summary, pairs: undefined, at100k: undefined}, null, 2)+'\n');
const confirmation = [];
for (const round of [1,2]) for (const kind of ['clientdataset','fdmemtable']) {
  const measured = {};
  for (const version of ['before','after']) {
    const folder = path.join(directory,'performance-confirmation',`round-${round}`,version,`${kind}-100000`);
    const files = fs.readdirSync(folder).filter(file => file.endsWith('.json'));
    if (files.length !== 1) throw Error('Incomplete confirmation run');
    measured[version] = load(path.join(folder,files[0])).results;
    if (measured[version].length !== 14) throw Error('Incomplete confirmation cases');
  }
  const original = new Map(measured.before.map(row => [key(row),row]));
  for (const row of measured.after) {
    const prior = original.get(key(row));
    if (!prior || prior.correctness !== row.correctness || prior.counters !== row.counters || row.iterations !== 5 || row.warmup !== 2 || row.correctness.startsWith('FAIL')) throw Error('Confirmation behavior drift');
    confirmation.push({round, dataset:row.datasetKind, rows:row.rows, case:row.case,
      beforeMedianUs:prior.medianUs, afterMedianUs:row.medianUs, ratio:row.medianUs/prior.medianUs, correctness:row.correctness});
  }
}
const confirmed = {pairedCases:confirmation.length,
  medianPairedRatio:median(confirmation.map(p=>p.ratio)),
  repeatExact:confirmation.filter(p=>p.case==='repeat_5x_exact'), pairs:confirmation};
fs.writeFileSync(path.join(directory,'performance-confirmation-summary.json'),JSON.stringify(confirmed,null,2)+'\n');
process.stdout.write(JSON.stringify({...confirmed,pairs:undefined},null,2)+'\n');
