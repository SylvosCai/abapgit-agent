const fs = require('fs');
const os = require('os');
const path = require('path');
const { diagnostic, jestResult, buildSummary, reportXml, writeReports, printReport } = require('../helpers/ci-test-report');
const suites = [{ key: 'cmd', label: 'Command Tests' }, { key: 'pull', label: 'Pull' }, { key: 'conflict', label: 'Conflict' }];
const metadata = { sha: 'abc123', wallTime: 20, setupDuration: 2 };

function jestData() {
  return {
    numTotalTests: 3, numPassedTests: 1, numFailedTests: 1, numPendingTests: 1, numTodoTests: 0,
    numTotalTestSuites: 1, numPassedTestSuites: 0, numFailedTestSuites: 1, numPendingTestSuites: 0,
    testResults: [{ name: path.join(process.cwd(), 'tests/unit/example.test.js'), status: 'failed', assertionResults: [
      { title: 'pass', fullName: 'group pass', status: 'passed', duration: 125 },
      { title: 'fail<&', status: 'failed', failureMessages: ['password="secret" https://user:token@example.test/body'], duration: null },
      { title: 'skip', status: 'pending' }
    ] }]
  };
}
test('Jest uses structured cases/files and does not invent missing timings', () => {
  const result = jestResult(jestData());
  expect(result.counts).toMatchObject({ passed: 1, failed: 1, skipped: 1 });
  expect(result.fileCounts).toMatchObject({ total: 1, failed: 1 });
  expect(result.cases[0]).toMatchObject({ name: 'group pass', duration: 0.125 });
  expect(result.cases[1].duration).toBeUndefined();
  const group = buildSummary([{ key: 'jest', label: 'Jest' }], { jest: { ...result, success: false } }, new Set(['jest']), metadata).groups[0];
  const output = reportXml(group);
  expect(output).toContain('fail&lt;&amp;');
  expect(output).toContain('<skipped message="pending"');
  expect(output).not.toContain('secret');
  expect(output).not.toContain('user:token');
});
test.each([null, {}, { ...jestData(), numTotalTests: 0 }, { ...jestData(), numPassedTests: 2 }, { ...jestData(), testResults: [] }])('missing/empty/malformed Jest evidence is rejected', data => {
  expect(() => jestResult(data)).toThrow();
});
test('nested workflow retains provenance, parent counts once, standalone not selected is distinct', () => {
  const standard = { name: 'standard', passed: true, group: 'standard' };
  const pull = { name: 'pull named case', passed: true, group: 'pull' };
  const result = { success: true, duration: 10, results: [standard, pull], children: [
    { key: 'standard', label: 'Standard command cases', result: { success: true, results: [standard], duration: 1 } },
    { key: 'pull', label: 'Pull workflow', result: { success: true, results: [pull], duration: 9 } }
  ] };
  const summary = buildSummary(suites, { cmd: result }, new Set(['cmd']), metadata);
  expect(summary.success).toBe(true);
  expect(summary.groups[0].counts.passed).toBe(2);
  expect(summary.groups[1]).toMatchObject({ status: 'nested', parent: 'cmd' });
  expect(summary.groups[2].status).toBe('not-selected');
  const output = reportXml(summary.groups[0]);
  expect(output.match(/name="pull named case"/g)).toHaveLength(1);
  expect(output.match(/name="standard"/g)).toHaveLength(1);
  expect(output).toContain('cli-sap.cmd.pull');
  const print = jest.fn(); printReport(summary, print);
  const consoleOutput = print.mock.calls.flat().join('\n');
  expect(consoleOutput).toMatch(/Command Tests\s+✅ PASSED\s+2\s+0\s+0\s+0\s+10\.0s/);
  expect(consoleOutput).toContain('Timing: inclusive suite times');
  expect(consoleOutput).toContain('20.0s');
  expect(consoleOutput).toContain('Standard command cases');
  expect(consoleOutput).not.toContain('Pull: ⚪ NOT SELECTED');
});
test('selected setup errors and missing result are blocked, empty green named runners are incomplete', () => {
  const summary = buildSummary(suites, { cmd: { success: false, skipped: true, error: 'ABAP not configured', results: [] }, pull: { success: true, results: [] } }, new Set(['cmd', 'pull', 'conflict']), metadata);
  expect(summary.success).toBe(false);
  expect(summary.groups.map(g => g.status)).toEqual(['blocked', 'incomplete', 'blocked']);
  expect(reportXml(summary.groups[0])).toContain('<error message="ABAP not configured"');
});
test('genuine optional skips preserve reason, count-only limits remain explicit', () => {
  const summary = buildSummary(suites, { cmd: { success: true, skipped: true, error: 'Optional runner unavailable', results: [] }, pull: { success: true, passedCount: 2, totalCount: 2 } }, new Set(['cmd', 'pull']), metadata);
  expect(summary.success).toBe(true);
  expect(summary.groups[0].status).toBe('skipped');
  expect(reportXml(summary.groups[0])).toContain('<skipped message="Optional runner unavailable"');
  expect(reportXml(summary.groups[0])).toContain('name="runner skipped"');
  expect(summary.groups[1].note).toContain('Count-only');
  expect(summary.groups[1].counts.skipped).toBeNull();
});
test('AUnit reuses unit emitter with phase and real methods; validation errors are separate', () => {
  const result = { success: false, classes: [{ className: 'ZCL_TEST', methods: [{ name: 'PARTIAL_META_SUCCESS', testClassName: 'LTCL_TEST', passed: true, executionTime: 0.2 }] }], results: [{ name: 'PARTIAL_META_SUCCESS', passed: true }], errors: ['ZCL_OTHER: Zero methods'], classCount: 1, expectedClassCount: 2 };
  const summary = buildSummary([{ key: 'aunit', label: 'AUnit' }], { aunit: result }, new Set(['aunit']), metadata);
  expect(summary.groups[0].counts.passed).toBe(1);
  const output = reportXml(summary.groups[0], result);
  expect(output).toContain('full-aunit.ZCL_TEST.LTCL_TEST');
  expect(output).toContain('name="PARTIAL_META_SUCCESS"');
  expect(output).toContain('<error message="ZCL_OTHER: Zero methods"');
  expect(output).not.toContain('(no tests)');
});
test('failed child with no cases cannot disappear into a passed parent', () => {
  const result = { success: true, results: [{ name: 'standard', passed: true, group: 'standard' }], children: [{ key: 'pull', label: 'Pull', result: { success: false, results: [], error: 'clone failed' } }] };
  const summary = buildSummary(suites, { cmd: result }, new Set(['cmd']), metadata);
  expect(summary.success).toBe(false);
  expect(reportXml(summary.groups[0])).toContain('clone failed');
});
test('parent runner failure is retained even when every named child passes', () => {
  const item = { name: 'named child', passed: true };
  const summary = buildSummary(suites, { cmd: { success: false, error: 'parent runner failed', results: [item], children: [{ key: 'standard', label: 'Standard', result: { success: true, results: [item] } }] } }, new Set(['cmd']), metadata);
  expect(summary.success).toBe(false);
  expect(reportXml(summary.groups[0])).toContain('<error message="parent runner failed"');
});
test('blocked retained native cases are not fabricated skips or passes', () => {
  const summary = buildSummary(suites, { conflict: { success: false, results: [{ name: 'next scenario', blocked: true, reason: 'earlier scenario failed' }] } }, new Set(['conflict']), metadata);
  expect(summary.groups[2].counts).toMatchObject({ passed: 0, failed: 0, skipped: 0, blocked: 1 });
  expect(reportXml(summary.groups[2])).toContain('<error message="earlier scenario failed"');
});
test('retained reports contain named XML and safe summary only', () => {
  const root = fs.mkdtempSync(path.join(os.tmpdir(), 'ci-report-test-'));
  try {
    const summary = buildSummary(suites, { conflict: { success: false, results: [{ name: 'failed', passed: false, output: '{"rows":[{"private":"secret"}]}' }] } }, new Set(['conflict']), metadata);
    const directory = path.join(root, 'reports/ci-tests');
    fs.mkdirSync(directory, { recursive: true });
    fs.writeFileSync(path.join(directory, 'stale.xml'), 'old SHA');
    fs.writeFileSync(path.join(root, 'reports/unit-results.xml'), 'earlier changed-ABAP phase');
    writeReports(root, summary, {});
    expect(fs.readFileSync(path.join(root, 'reports/unit-results.xml'), 'utf8')).toBe('earlier changed-ABAP phase');
    expect(fs.readdirSync(directory).sort()).toEqual(['conflict.xml', 'summary.json']);
    expect(fs.readFileSync(path.join(directory, 'summary.json'), 'utf8')).not.toContain('secret');
  } finally { fs.rmSync(root, { recursive: true, force: true }); }
});
test('diagnostics strip controls, redact credential fields/URLs, and are bounded', () => {
  const text = diagnostic('\x1b[31mfail\x00\x9b\u2028\u2029\ufffe password: "sensitive" token=abc Authorization: Bearer-secret https://user:pass@example.test/path\n' + 'a'.repeat(2000));
  expect(text).not.toMatch(/sensitive|Bearer-secret|token=abc|user:pass|[\x1b\x00\x7f-\x9f\u2028\u2029\ufffe]/);
  expect(text.length).toBeLessThanOrEqual(1000);
});

test('explicit standalone workflow attempts have separate JUnit identity from nested command attempts', () => {
  const item = { name: 'same named case', passed: true };
  const summary = buildSummary(suites, { cmd: { success: true, results: [item], children: [{ key: 'pull', label: 'Pull workflow', result: { success: true, results: [item] } }] }, pull: { success: true, results: [item] } }, new Set(['cmd', 'pull']), metadata);
  expect(reportXml(summary.groups[0])).toContain('classname="cli-sap.cmd.pull"');
  expect(reportXml(summary.groups[1])).toContain('classname="cli-sap.pull"');
});

test('Jest file setup failure retains a named diagnostic even when no assertions execute', () => {
  const response = { ...jestData(), numTotalTests: 0, numPassedTests: 0, numFailedTests: 0, numPendingTests: 0, testResults: [{ name: '/repo/broken.test.js', status: 'failed', assertionResults: [], message: 'SyntaxError: bad source' }] };
  const result = jestResult(response);
  expect(result.counts.passed).toBe(0);
  expect(result.errors[0]).toContain('broken.test.js');
  expect(result.errors[0]).toContain('SyntaxError: bad source');
});

test('console table separates failure causes, blocked cases and unselected suites without changing evidence', () => {
  const summary = buildSummary(suites, { conflict: { success: false, duration: 89.5, results: [
    ...['unchanged', 'Git-only', 'cleanup'].map(name => ({ name, passed: true })),
    { name: 'SAP-only', passed: false, error: 'Expected LOCAL_EDIT password=private' },
    ...['both changed', 'explicit ignore', 'partial activation'].map(name => ({ name, blocked: true, reason: 'Earlier scenario failed' }))
  ] } }, new Set(['conflict']), { ...metadata, sha: '0325e797ad5a0b73c51e3c1ea85c52603cabe266' });
  const before = JSON.stringify(summary), lines = [];
  printReport(summary, line => lines.push(line));
  const output = lines.join('\n');
  expect(output).toMatch(/Suite\s+Result\s+Passed Failed Skipped Blocked\s+Time/);
  expect(output).toMatch(/Conflict\s+❌ FAILED\s+3\s+1\s+0\s+3\s+89\.5s/);
  expect(output).toContain('❌ SAP-only');
  expect(output).toContain('Expected LOCAL_EDIT password=[redacted]');
  expect(output).toContain('🚫 Blocked (3)');
  expect(output.match(/Earlier scenario failed/g)).toHaveLength(1);
  expect(output).toContain('⚪ Not selected: Command Tests; Pull');
  expect(output.indexOf('Commit: 0325')).toBeGreaterThan(output.indexOf('\nReference'));
  expect(output).not.toContain('password=private');
  expect(JSON.stringify(summary)).toBe(before);
});

test('console preserves different blocked reasons and names, and parent errors without duplicate child failures', () => {
  const child = { success: false, results: [{ name: 'one failure', passed: false, error: 'failed cause' },
    { name: 'blocked one', blocked: true, reason: 'reason one' }, { name: 'blocked two', blocked: true, reason: 'reason two' }] };
  const summary = buildSummary(suites, { cmd: { ...child, error: 'parent failure', children: [{ key: 'pull', label: 'Pull workflow', result: child }] } }, new Set(['cmd']), metadata);
  const lines = []; printReport(summary, line => lines.push(line));
  const output = lines.join('\n');
  expect(output.match(/❌ one failure/g)).toHaveLength(1);
  for (const value of ['parent failure', 'reason one', 'reason two', 'blocked one', 'blocked two']) expect(output).toContain(value);
});

test('console keeps missing counts distinct from zero, optional skip reasons and count-only limits', () => {
  const summary = buildSummary(suites, { cmd: { success: true, skipped: true, error: 'Optional unavailable', results: [] },
    pull: { success: true, totalCount: 2, passedCount: 2 } }, new Set(['cmd', 'pull']), metadata);
  const lines = []; printReport(summary, line => lines.push(line));
  const output = lines.join('\n');
  expect(output).toMatch(/Pull\s+✅ PASSED\s+2\s+0\s+—\s+—/);
  expect(output).toContain('⏭️ Command Tests: Optional unavailable');
  expect(output).toContain('Count-only runner; case names and skip counts unavailable');
});

test('console leaves file and class verification in the final reference section', () => {
  const summary = buildSummary([{ key: 'jest', label: 'Jest' }, { key: 'aunit', label: 'AUnit Tests' }], {
    jest: { ...jestResult(jestData()), success: false },
    aunit: { success: true, results: [{ name: 'method', passed: true }], classCount: 1, expectedClassCount: 1 }
  }, new Set(['jest', 'aunit']), metadata);
  const lines = []; printReport(summary, line => lines.push(line));
  const output = lines.join('\n');
  expect(output).toContain('ABAP Unit (methods)');
  expect(output).toContain('Jest files: 0 passed, 1 failed, 0 skipped, 1 total.');
  expect(output.indexOf('ABAP classes: 1/1')).toBeGreaterThan(output.indexOf('\nReference'));
});
