'use strict';

jest.mock('child_process', () => ({ execSync: jest.fn() }));
jest.mock('../integration/test-repos', () => ({ getTestRepoUrl: () => 'https://example.com/pull-test.git' }));

const { execSync } = require('child_process');
const { runAsyncPullTests } = require('../integration/async-pull-runner');
const printers = {
  printSubHeader: jest.fn(), printInfo: jest.fn(), printSuccess: jest.fn(), printError: jest.fn(),
  colorize: (_color, text) => text
};

beforeEach(() => jest.clearAllMocks());

function runWithSmallPull(result) {
  execSync.mockReturnValueOnce('Pull completed')
    .mockReturnValueOnce('Pull scheduled as background job: 123\nPull completed')
    .mockImplementationOnce(() => {
      if (result instanceof Error) throw result;
      return result;
    });
  return runAsyncPullTests('/test/repo', printers);
}

test.each(['Pull completed', 'Pull scheduled as background job: 456\nPull completed'])(
  'small pull accepts successful completion: %s', output => {
    const result = runWithSmallPull(output);
    expect(result.success).toBe(true);
    expect(result.passedCount).toBe(2);
  }
);

test('scheduling without completion still fails', () => {
  expect(runWithSmallPull('Pull scheduled as background job: 456').success).toBe(false);
});

test('nonzero exit still fails even when output mentions completion', () => {
  const error = Object.assign(new Error('pull failed'), { status: 1, stdout: 'Pull completed', stderr: '' });
  expect(runWithSmallPull(error).success).toBe(false);
});

test('large pull still requires background execution', () => {
  execSync.mockReturnValue('Pull completed');
  const result = runAsyncPullTests('/test/repo', printers);
  expect(result.results[0].passed).toBe(false);
  expect(result.results[1].passed).toBe(true);
  expect(result.success).toBe(false);
});
