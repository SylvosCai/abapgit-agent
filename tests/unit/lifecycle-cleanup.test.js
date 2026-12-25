const fs = require('fs');
const os = require('os');
const path = require('path');
const { execFileSync } = require('child_process');
jest.mock('../integration/git-helpers', () => {
  const actual = jest.requireActual('../integration/git-helpers');
  return { gitExec: (cmd, opts) => actual.gitExec(cmd, { ...opts, stdio: 'pipe' }) };
});
const { _pushLifecycleCommit: push, _cleanupLifecycleBranch: cleanup, _captureLifecycleImport: capture } = require('../integration/lifecycle-runner');
let dir, clone, remote, start;
const git = (cwd, ...args) => execFileSync('git', args, { cwd, encoding: 'utf8', stdio: 'pipe' }).trim();
function commit(message) {
  fs.writeFileSync(path.join(clone, 'fixture.txt'), message);
  git(clone, 'add', 'fixture.txt');
  git(clone, '-c', 'user.name=Fixture Test', '-c', 'user.email=fixture@example.invalid', '-c', 'commit.gpgsign=false', 'commit', '-m', message);
  return git(clone, 'rev-parse', 'HEAD');
}
const tip = () => git(remote, 'rev-parse', 'refs/heads/main');
const state = () => ({ cloneDir: clone, start, expected: start });
beforeEach(() => {
  dir = fs.mkdtempSync(path.join(os.tmpdir(), 'lifecycle-cleanup-test-'));
  remote = path.join(dir, 'remote.git'); clone = path.join(dir, 'clone');
  git(dir, 'init', '--bare', remote); git(dir, 'clone', remote, clone); git(clone, 'checkout', '-b', 'main');
  commit('original baseline'); start = commit('existing published history');
  git(clone, 'push', 'origin', 'HEAD:refs/heads/main', 'HEAD:refs/heads/other', 'HEAD:refs/tags/fixture');
});
afterEach(() => fs.rmSync(dir, { recursive: true, force: true }));

test('repeated runs restore the initial reset and later commits without discarding existing history or other refs', () => {
  for (const message of ['first run', 'second run']) {
    const own = state();
    git(clone, 'reset', '--hard', git(clone, 'rev-list', '--max-parents=0', 'HEAD')); push(own);
    commit(message); push(own); cleanup(own);
    expect(tip()).toBe(start); expect(git(remote, 'rev-list', '--count', 'main')).toBe('2');
    expect(git(remote, 'rev-parse', 'refs/heads/other')).toBe(start); expect(git(remote, 'rev-parse', 'refs/tags/fixture')).toBe(start);
    git(clone, 'reset', '--hard', start);
  }
});
test('import attribution requires the exact nonce-bearing message and expected parent', () => {
  const own = state(), message = 'test: initial import [lifecycle unique-run]';
  const imported = commit(message); git(clone, 'push', 'origin', 'HEAD:main'); capture(own, message);
  expect(own.expected).toBe(imported); cleanup(own); expect(tip()).toBe(start);
});
test('a different writer cannot be claimed as an import or overwritten by cleanup', () => {
  const own = state(), other = commit('another writer'); git(clone, 'push', 'origin', 'HEAD:main');
  expect(() => capture(own, 'test: initial import [lifecycle unique-run]')).toThrow('Cannot attribute');
  expect(() => cleanup(own)).toThrow('another writer'); expect(tip()).toBe(other);
});
test('matching import message with an unexpected parent still refuses attribution', () => {
  const own = state(), message = 'test: initial import [lifecycle unique-run]'; commit('another writer');
  const imported = commit(message); git(clone, 'push', 'origin', 'HEAD:main');
  expect(() => capture(own, message)).toThrow('Cannot attribute'); expect(tip()).toBe(imported);
});
test('lease rejects a concurrent change after the cleanup read', () => {
  const own = state(), saved = commit('temporary'); push(own); const other = commit('racing writer');
  git(clone, 'push', 'origin', `${other}:refs/heads/race-holder`); git(clone, 'reset', '--hard', saved);
  const hook = path.join(clone, '.git', 'hooks', 'pre-push');
  fs.writeFileSync(hook, `#!/bin/sh\ngit --git-dir '${remote}' update-ref refs/heads/main '${other}'\n`); fs.chmodSync(hook, 0o700);
  expect(() => cleanup(own)).toThrow(); expect(tip()).toBe(other);
});
test('runner restores its initial reset in finally after an unexpected test error and removes only its clone', () => {
  const cp = require('child_process'), originalSync = cp.execSync, originalFile = cp.execFileSync;
  const sync = jest.spyOn(cp, 'execSync').mockImplementation((cmd, opts) => {
    if (cmd === 'git commit -m "chore: init project"') throw new Error('deliberate runner error');
    return originalSync(cmd, { ...opts, stdio: 'pipe' });
  });
  const file = jest.spyOn(cp, 'execFileSync').mockImplementation((cmd, args, opts) => cmd === 'abapgit-agent' ? 'not configured' : originalFile(cmd, args, opts));
  const mkdtemp = jest.spyOn(fs, 'mkdtempSync');
  const log = jest.spyOn(console, 'log').mockImplementation(() => {});
  jest.doMock('../integration/test-repos', () => ({ getTestRepoUrl: () => remote }));
  try {
    let runner; jest.isolateModules(() => { runner = require('../integration/lifecycle-runner'); });
    const print = { printSubHeader: jest.fn(), printInfo: jest.fn(), printSuccess: jest.fn(), printError: jest.fn(), colorize: () => '', colors: { gray: '', reset: '' } };
    const result = runner.runFullLifecycleTests(dir, print);
    expect(result.success).toBe(false);
    expect(result.results).toContainEqual(expect.objectContaining({ name: 'ERROR', output: 'deliberate runner error' }));
    expect(result.results).toContainEqual(expect.objectContaining({ name: 'lifecycle restores starting fixture SHA', passed: true }));
    expect(tip()).toBe(start); expect(fs.existsSync(mkdtemp.mock.results[0].value)).toBe(false); expect(fs.existsSync(clone)).toBe(true);
  } finally { sync.mockRestore(); file.mockRestore(); mkdtemp.mockRestore(); log.mockRestore(); jest.dontMock('../integration/test-repos'); }
});

test('pending own push can be restored but unavailable reads cannot authorize a reset', () => {
  const own = state(); own.pending = commit('temporary'); git(clone, 'push', 'origin', 'HEAD:main'); cleanup(own); expect(tip()).toBe(start);
  git(clone, 'remote', 'set-url', 'origin', path.join(dir, 'missing.git'));
  expect(() => cleanup(own)).toThrow(); expect(tip()).toBe(start);
});
