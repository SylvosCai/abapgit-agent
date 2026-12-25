jest.mock('child_process', () => ({ execFileSync: jest.fn() }));
jest.mock('fs', () => ({ existsSync: jest.fn(() => true), readdirSync: jest.fn(() => ['zcl_test.clas.testclasses.abap']) }));
const fs = require('fs');
const { execFileSync } = require('child_process');
const { runAUnitTests, discoverTestClasses } = require('../integration/aunit-runner');
const helpers = { printSubHeader: jest.fn(), printSuccess: jest.fn(), printError: jest.fn() };
const data = (methods = [{ name: 'PARTIAL_META_SUCCESS', testClassName: 'LTCL_TEST', passed: true, executionTime: 0.25 }]) => [{ className: 'ZCL_TEST', methods }];
beforeEach(() => { jest.clearAllMocks(); fs.readdirSync.mockReturnValue(['zcl_test.clas.testclasses.abap']); execFileSync.mockReturnValue(JSON.stringify(data())); });

test('discovers only test includes and retains named methods/classes/timing from JSON', () => {
  fs.readdirSync.mockReturnValue(['zcl_test.clas.abap', 'zcl_test.clas.testclasses.abap']);
  expect(discoverTestClasses('/repo')).toHaveLength(1);
  const result = runAUnitTests('/repo', helpers);
  expect(result).toMatchObject({ success: true, passedCount: 1, totalCount: 1, classCount: 1, expectedClassCount: 1 });
  expect(result.results[0]).toMatchObject({ name: 'PARTIAL_META_SUCCESS', className: 'ZCL_TEST.LTCL_TEST', executionTime: 0.25 });
  expect(execFileSync.mock.calls[0][1]).toContain('--json');
});
test('failed CLI still retains failed method evidence without parsing success text', () => {
  execFileSync.mockImplementation(() => { const error = new Error('exit 1'); error.stdout = JSON.stringify(data([{ name: 'FAILED_TEST', passed: false, title: 'All tests passed is not evidence' }])); error.status = 1; throw error; });
  const result = runAUnitTests('/repo', helpers);
  expect(result).toMatchObject({ success: false, passedCount: 0, totalCount: 1, classCount: 1, errors: [] });
});
test.each([
  ['zero methods', data([])], ['mismatched identity', [{ className: 'ZCL_OTHER', methods: data()[0].methods }]],
  ['empty array', []], ['HTTP error', { error: 'unauthorized' }], ['malformed method', data([{ name: 'BAD', passed: 'X' }])]
])('%s fails expected class validation, not a synthetic pass', (_label, response) => {
  execFileSync.mockReturnValue(JSON.stringify(response));
  const result = runAUnitTests('/repo', helpers);
  expect(result.success).toBe(false);
  expect(result.totalCount).toBe(0);
  expect(result.errors).toHaveLength(1);
});
test('no discovered active classes and malformed JSON cannot be green', () => {
  fs.readdirSync.mockReturnValue([]);
  expect(runAUnitTests('/repo', helpers).success).toBe(false);
  fs.readdirSync.mockReturnValue(['zcl_test.clas.testclasses.abap']);
  execFileSync.mockReturnValue('All tests passed');
  expect(runAUnitTests('/repo', helpers).success).toBe(false);
});
test('nonzero command with otherwise passed methods remains a failure', () => {
  execFileSync.mockImplementation(() => { const error = new Error('crash'); error.stdout = JSON.stringify(data()); throw error; });
  const result = runAUnitTests('/repo', helpers);
  expect(result).toMatchObject({ success: false, passedCount: 1, totalCount: 1 });
  expect(result.errors[0]).toContain('Unit command failed');
});
