const fs = require('fs');
const os = require('os');
const path = require('path');
const { execFileSync } = require('child_process');
jest.mock('../integration/git-helpers', () => {
  const actual = jest.requireActual('../integration/git-helpers');
  return { gitExec: (cmd, opts) => actual.gitExec(cmd, { ...opts, stdio: ['pipe', 'pipe', 'pipe'] }) };
});
const { _cleanupBranch, _pushRunCommit } = require('../integration/sync-xml-runner');

const branch = 'feature/sync-xml-test';
let dir, clone, remote, start;
const git = (cwd, ...args) => execFileSync('git', args, { cwd, encoding: 'utf8', stdio: ['pipe', 'pipe', 'pipe'] }).trim();
function commit(text) {
  fs.writeFileSync(path.join(clone, 'fixture.txt'), text);
  git(clone, 'add', 'fixture.txt');
  git(clone, '-c', 'user.name=Fixture Test', '-c', 'user.email=fixture@example.invalid',
    '-c', 'commit.gpgsign=false', 'commit', '-m', text);
  return git(clone, 'rev-parse', 'HEAD');
}
const tip = () => git(remote, 'rev-parse', `refs/heads/${branch}`);
const state = () => ({ cloneDir: clone, start, expected: start });

beforeEach(() => {
  dir = fs.mkdtempSync(path.join(os.tmpdir(), 'sync-cleanup-test-'));
  remote = path.join(dir, 'remote.git');
  clone = path.join(dir, 'clone');
  git(dir, 'init', '--bare', remote);
  git(dir, 'clone', remote, clone);
  git(clone, 'checkout', '-b', branch);
  start = commit('baseline');
  git(clone, 'push', 'origin', `HEAD:refs/heads/${branch}`);
});
afterEach(() => fs.rmSync(dir, { recursive: true, force: true }));

test('multiple test runs restore the exact starting SHA without growing history', () => {
  for (const run of ['first run', 'second run']) {
    const owned = state();
    git(clone, 'reset', '--hard', start);
    commit(run);
    _pushRunCommit(owned);
    expect(tip()).not.toBe(start);
    _cleanupBranch(owned);
    expect(tip()).toBe(start);
    expect(git(remote, 'rev-list', '--count', `refs/heads/${branch}`)).toBe('1');
  }
});

test('cleanup preserves history that existed before the run', () => {
  start = commit('older published history');
  git(clone, 'push', 'origin', `HEAD:refs/heads/${branch}`);
  const owned = state();
  commit('temporary');
  _pushRunCommit(owned);
  _cleanupBranch(owned);
  expect(tip()).toBe(start);
  expect(git(remote, 'rev-list', '--count', `refs/heads/${branch}`)).toBe('2');
});

test('cleanup leaves unrelated branches and tags untouched', () => {
  git(clone, 'push', 'origin', `${start}:refs/heads/main`, `${start}:refs/tags/fixture`);
  const owned = state();
  commit('temporary');
  _pushRunCommit(owned);
  _cleanupBranch(owned);
  expect(git(remote, 'rev-parse', 'refs/heads/main')).toBe(start);
  expect(git(remote, 'rev-parse', 'refs/tags/fixture')).toBe(start);
});

test('cleanup rejects a concurrent writer rather than overwriting its commit', () => {
  const owned = state();
  commit('temporary');
  _pushRunCommit(owned);
  const other = commit('another writer');
  git(clone, 'push', 'origin', `HEAD:refs/heads/${branch}`);
  expect(() => _cleanupBranch(owned)).toThrow('another writer');
  expect(tip()).toBe(other);
});

test('explicit lease rejects a writer racing after the cleanup read', () => {
  const owned = state();
  const own = commit('temporary');
  _pushRunCommit(owned);
  const other = commit('racing writer');
  git(clone, 'push', 'origin', `${other}:refs/heads/race-holder`);
  git(clone, 'reset', '--hard', own);
  const hook = path.join(clone, '.git', 'hooks', 'pre-push');
  fs.writeFileSync(hook, `#!/bin/sh\ngit --git-dir '${remote}' update-ref 'refs/heads/${branch}' '${other}'\n`);
  fs.chmodSync(hook, 0o700);
  expect(() => _cleanupBranch(owned)).toThrow();
  expect(tip()).toBe(other);
});

test('pending own commit is recoverable after an ambiguous push result', () => {
  const owned = state();
  owned.pending = commit('temporary');
  git(clone, 'push', 'origin', `HEAD:refs/heads/${branch}`);
  _cleanupBranch(owned);
  expect(tip()).toBe(start);
});

test('failed remote reads are errors, not permission to reset', () => {
  const owned = state();
  git(clone, 'remote', 'set-url', 'origin', path.join(dir, 'missing.git'));
  expect(() => _cleanupBranch(owned)).toThrow();
  expect(tip()).toBe(start);
});
