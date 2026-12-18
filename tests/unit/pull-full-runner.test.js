'use strict';

jest.mock('child_process', () => ({ execSync: jest.fn() }));
jest.mock('../integration/test-repos', () => ({ getTestRepoUrl: () => 'https://example.test/pull.git' }));

const { execSync } = require('child_process');
const { runFullPullTests } = require('../integration/pull-full-runner');

let helpers;
let branch;

beforeEach(() => {
  jest.clearAllMocks();
  helpers = Object.fromEntries(['printSubHeader', 'printInfo', 'printSuccess', 'printError'].map(name => [name, jest.fn()]));
  helpers.colorize = (_, text) => text;
  execSync.mockImplementation(cmd => {
    if (cmd.includes(' pull ')) {
      branch = cmd.match(/--branch (\S+)/)[1];
      return 'Pull completed successfully';
    }
    return 'get_message ' + (branch === 'v0.1.0' ? '' : branch === 'feature/test-branch' ? 'calculate_sum' : 'validate_input');
  });
});

function fail(message) {
  throw Object.assign(new Error('CLI failed'), { status: 1, stdout: message, stderr: '' });
}

test('seeds only the extra interface before the existing reset, then tests full pulls without overrides', () => {
  expect(runFullPullTests('/repo', helpers)).toMatchObject({ success: true, passedCount: 9, totalCount: 9 });
  const pulls = execSync.mock.calls.map(([cmd]) => cmd).filter(cmd => cmd.includes(' pull '));
  expect(pulls).toHaveLength(7);
  expect(pulls[0]).toContain('--branch feature/test-branch');
  expect(pulls[0]).toContain('--files src/zif_abgagt_conflict_test.intf.abap --conflict-mode ignore');
  expect(pulls[1]).toContain('--branch v0.1.0');
  expect(pulls[1]).toContain('--conflict-mode ignore');
  for (const cmd of pulls) expect(cmd).toContain("--transport ''");
  for (const cmd of pulls.slice(2)) {
    expect(cmd).not.toContain('--files');
    expect(cmd).not.toContain('--conflict-mode');
  }
});

test('stops before the original reset if fixture recovery fails and prints its complete response', () => {
  const response = 'Pull aborted\nUntrusted conflict baseline for INTF ZIF_ABGAGT_CONFLICT_TEST';
  execSync.mockImplementation(() => fail(response));
  expect(runFullPullTests('/repo', helpers).success).toBe(false);
  expect(execSync).toHaveBeenCalledTimes(1);
  expect(helpers.printError).toHaveBeenCalledWith(expect.stringContaining(response));
});

test('stops if fixture recovery returns failure text with a zero exit code', () => {
  execSync.mockReturnValue('Pull aborted');
  expect(runFullPullTests('/repo', helpers).success).toBe(false);
  expect(execSync).toHaveBeenCalledTimes(1);
});

test('preserves full normal-pull diagnostics even without the word Error', () => {
  const success = execSync.getMockImplementation();
  const response = 'Pull aborted\nUntrusted conflict baseline for INTF ZIF_ABGAGT_CONFLICT_TEST\nNo objects activated';
  execSync.mockImplementation(cmd => {
    if (cmd.includes('--branch feature/test-branch') && !cmd.includes('--files')) fail(response);
    return success(cmd);
  });
  expect(runFullPullTests('/repo', helpers).success).toBe(false);
  expect(helpers.printError).toHaveBeenCalledWith(expect.stringContaining(response));
});
