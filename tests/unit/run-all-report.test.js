jest.mock('../integration/setup-runner', () => ({ runSetup: jest.fn() }));
jest.mock('../integration/lifecycle-runner', () => ({ runLifecycleTests: jest.fn() }));
jest.mock('../integration/pull-runner', () => ({ runPullTests: jest.fn() }));
jest.mock('../integration/pull-full-runner', () => ({ runFullPullTests: jest.fn() }));
jest.mock('../integration/sync-xml-runner', () => ({ runSyncXmlTests: jest.fn() }));
jest.mock('../integration/xml-only-runner', () => ({ runXmlOnlyTests: jest.fn() }));
jest.mock('../integration/async-pull-runner', () => ({ runAsyncPullTests: jest.fn() }));
jest.mock('../integration/abap-commands', () => []);
jest.mock('child_process', () => ({ execSync: jest.fn(), execFileSync: jest.fn(), spawnSync: jest.fn() }));
const fs = require('fs');
const { execSync, spawnSync } = require('child_process');
const { runSetup } = require('../integration/setup-runner');
const { main, SUITES, runCommandTests, runJestTests } = require('../run-all');
const cases = require('../integration/abap-commands');
const children = [require('../integration/lifecycle-runner').runLifecycleTests, require('../integration/pull-runner').runPullTests,
  require('../integration/pull-full-runner').runFullPullTests, require('../integration/sync-xml-runner').runSyncXmlTests,
  require('../integration/xml-only-runner').runXmlOnlyTests, require('../integration/async-pull-runner').runAsyncPullTests];
let argv, ci, writes;
beforeEach(() => {
  argv = process.argv; ci = process.env.CI; process.env.CI = 'true'; writes = [];
  jest.clearAllMocks(); cases.length = 0;
  jest.spyOn(console, 'log').mockImplementation(() => {});
  jest.spyOn(process.stdout, 'write').mockImplementation(() => true);
  jest.spyOn(process, 'exit').mockImplementation(() => {});
  jest.spyOn(fs, 'rmSync').mockImplementation(() => {});
  jest.spyOn(fs, 'mkdirSync').mockImplementation(() => {});
  jest.spyOn(fs, 'writeFileSync').mockImplementation((file, content) => writes.push({ file, content }));
  jest.spyOn(fs, 'existsSync').mockReturnValue(true);
  jest.spyOn(global, 'setTimeout').mockImplementation(callback => { callback(); return 0; });
  execSync.mockReturnValue('exact-sha\n');
  runSetup.mockReturnValue({ success: true });
  for (const child of children) child.mockReturnValue({ success: true, results: [{ name: 'child named case', passed: true }] });
});
afterEach(() => { process.argv = argv; if (ci === undefined) delete process.env.CI; else process.env.CI = ci; jest.restoreAllMocks(); });
const retainedSummary = () => JSON.parse(writes.find(write => write.file.endsWith('summary.json')).content);

test('default CI includes conflict as first-class group and retains every prior default suite', async () => {
  process.argv = ['node', 'tests/run-all.js'];
  for (const suite of SUITES) jest.spyOn(suite, 'run').mockReturnValue({ success: true, results: [{ name: 'named', passed: true }] });
  await main();
  expect(SUITES.find(suite => suite.key === 'conflict').ciDefault).toBe(true);
  for (const suite of SUITES.filter(suite => suite.ciDefault === true)) expect(suite.run).toHaveBeenCalledTimes(1);
  expect(runSetup.mock.calls[0][2]).toEqual({ includeConflict: true });
  expect(retainedSummary()).toMatchObject({ success: true, sha: 'exact-sha' });
  expect(fs.rmSync).toHaveBeenCalledWith(expect.stringMatching(/reports\/ci-tests$/), { recursive: true, force: true });
});
test('explicit flags replace defaults without applying unselected conflict prerequisites', async () => {
  process.argv = ['node', 'tests/run-all.js', '--aunit'];
  jest.spyOn(SUITES.find(s => s.key === 'aunit'), 'run').mockReturnValue({ success: true, results: [{ name: 'ABAP_METHOD', passed: true }] });
  await main();
  expect(runSetup.mock.calls[0][2]).toEqual({ includeConflict: false });
  expect(retainedSummary().groups.find(group => group.key === 'conflict').status).toBe('not-selected');
});
test('selected setup failure produces finally reports and blocked groups rather than disappearing', async () => {
  process.argv = ['node', 'tests/run-all.js', '--conflict'];
  runSetup.mockReturnValue({ success: false, failedCount: 0 });
  const run = jest.spyOn(SUITES.find(s => s.key === 'conflict'), 'run');
  await main();
  expect(run).not.toHaveBeenCalled();
  expect(process.exit).toHaveBeenCalledWith(1);
  expect(retainedSummary().groups.find(group => group.key === 'conflict').status).toBe('blocked');
  expect(writes.some(write => write.file.endsWith('conflict.xml') && write.content.includes('<error'))).toBe(true);
});
test('runner exceptions and missing selected results retain failed reports', async () => {
  process.argv = ['node', 'tests/run-all.js', '--conflict', '--no-setup'];
  jest.spyOn(SUITES.find(s => s.key === 'conflict'), 'run').mockImplementation(() => { throw new Error('fixture setup failed'); });
  await main();
  expect(runSetup).not.toHaveBeenCalled();
  expect(retainedSummary().success).toBe(false);
  expect(writes.find(write => write.file.endsWith('conflict.xml')).content).toContain('fixture setup failed');
});
test('command inclusive duration includes child workflows and counts each named case once', () => {
  let clock = 1000;
  jest.spyOn(Date, 'now').mockImplementation(() => clock);
  cases.push({ command: 'view', name: 'standard', args: [], verify: () => true });
  spawnSync.mockImplementation(() => { clock += 1000; return { stdout: 'valid', status: 0 }; });
  for (const child of children) child.mockImplementation(() => { clock += 2000; return { success: true, results: [{ name: 'nested case', passed: true }], duration: 2 }; });
  const result = runCommandTests();
  expect(result).toMatchObject({ success: true, passedCount: 7, totalCount: 7, duration: '13.0' });
  expect(result.children).toHaveLength(7);
  expect(result.results.map(r => r.group)).toEqual(['standard', 'lifecycle', 'pull', 'fullPull', 'syncXml', 'xmlOnly', 'asyncPull']);
});
test('child setup failure remains failure even when standard command cases pass', () => {
  cases.push({ command: 'view', name: 'standard', args: [], verify: () => true });
  spawnSync.mockReturnValue({ stdout: 'valid', status: 0 });
  children[0].mockReturnValue({ success: false, skipped: true, results: [], error: 'missing config' });
  expect(runCommandTests().success).toBe(false);
});
test('Jest exit failures retain structured evidence, missing reports fail, temporary raw data is removed', () => {
  jest.spyOn(fs, 'mkdtempSync').mockReturnValue('/tmp/jest-test');
  jest.spyOn(fs, 'readFileSync').mockReturnValue(JSON.stringify({ numTotalTests: 1, numPassedTests: 0, numFailedTests: 1, numPendingTests: 0, numTotalTestSuites: 1, numFailedTestSuites: 1, numPassedTestSuites: 0, numPendingTestSuites: 0,
    testResults: [{ name: '/repo/fail.test.js', status: 'failed', assertionResults: [{ title: 'failed case', status: 'failed', failureMessages: ['assertion failed'] }] }] }));
  execSync.mockImplementation(() => { throw new Error('nonzero Jest'); });
  expect(runJestTests()).toMatchObject({ success: false, counts: { passed: 0, failed: 1 }, cases: [{ name: 'failed case' }] });
  expect(execSync.mock.calls[0][0]).toContain('--json --outputFile=');
  fs.readFileSync.mockReturnValue('{');
  expect(runJestTests()).toMatchObject({ success: false, errors: expect.any(Array) });
  expect(fs.rmSync).toHaveBeenCalledWith('/tmp/jest-test', { recursive: true, force: true });
});
