const fs = require('fs');
const path = require('path');
jest.mock('child_process', () => ({ execSync: jest.fn(), execFileSync: jest.fn() }));
const { execFileSync, execSync } = require('child_process');
const { verifyConflictBundle, runSetup } = require('../integration/setup-runner');
const { PACKAGE, REFS, OBJECTS, EDITOR } = require('../integration/conflict-runner');
const url = 'https://github.com/SylvosCai/abgagt-conflict-test.git';
beforeEach(() => { jest.clearAllMocks(); execFileSync.mockImplementation((_git, args) => args[0] === 'remote' ? url + '\n' : ''); });
afterEach(() => jest.restoreAllMocks());

test('conflict repository has no built-in URL and comes only from configuration', () => {
  jest.spyOn(fs, 'existsSync').mockReturnValue(false);
  jest.isolateModules(() => {
    const { getTestRepoUrl } = require('../integration/test-repos');
    expect(getTestRepoUrl('conflict')).toBeUndefined();
    expect(getTestRepoUrl('pull')).toBe('https://github.com/SylvosCai/abgagt-pull-test.git');
  });
  fs.existsSync.mockReturnValue(true);
  jest.spyOn(fs, 'readFileSync').mockReturnValue(JSON.stringify({ testRepos: { conflict: 'https://example.test/conflict.git', pull: 'https://example.test/pull.git' } }));
  jest.isolateModules(() => expect(require('../integration/test-repos').getTestRepoUrl('conflict')).toBe('https://example.test/conflict.git'));
});
test('repository defaults omit conflict and configuration examples put it immediately after pull', () => {
  const source = fs.readFileSync(path.join(__dirname, '../integration/test-repos.js'), 'utf8');
  const defaults = source.match(/const DEFAULTS = \{([\s\S]*?)\n\};/)[1];
  expect([...defaults.matchAll(/^\s+(\w+):/gm)].map(match => match[1]).slice(0, 4)).toEqual(['pull', 'drop', 'customize', 'debug']);
  expect(source).not.toContain('github.com/SylvosCai/abgagt-conflict-test.git');
  expect(source).not.toContain('github.tools.sap/I045696/abgagt-conflict-test.git');
  for (const file of ['.abapGitAgent.example', 'examples/configuration/central/repository.abapGitAgent.json']) {
    const config = JSON.parse(fs.readFileSync(path.join(__dirname, '../..', file), 'utf8'));
    expect(Object.keys(config.testRepos).slice(0, 4)).toEqual(['pull', 'conflict', 'drop', 'customize']);
    expect(config.testRepos.conflict).toBe('https://github.com/your-org/abgagt-conflict-test.git');
  }
});
test('conflict fixtures have a separate SAP package and identities from ordinary pull fixtures', () => {
  expect(PACKAGE).toBe('$ABGAGT_CF_TEST');
  expect(OBJECTS.map(object => object.name)).toEqual(['ZCL_ABGAGT_CI_CF_STATE', 'ZIF_ABGAGT_CI_CF_STATE', 'ZABGAGT_CI_CF_ST']);
  expect(EDITOR).toBe('ZCL_ABGAGT_CI_CF_EDIT');
  expect(OBJECTS.find(object => object.type === 'TABL').name.length).toBeLessThanOrEqual(16);
});
test('setup verifies main and all three refs, seven fixture files, without any SAP command', () => {
  expect(PACKAGE).toBe('$ABGAGT_CF_TEST');
  expect(verifyConflictBundle(url, '/clone', jest.fn())).toBe(true);
  expect(execFileSync.mock.calls.every(call => call[0] === 'git')).toBe(true);
  for (const ref of ['main', ...Object.values(REFS)]) {
    expect(execFileSync).toHaveBeenCalledWith('git', ['rev-parse', '--verify', `refs/remotes/origin/${ref}`], expect.any(Object));
  }
  expect(execFileSync.mock.calls.filter(call => call[1][0] === 'cat-file')).toHaveLength(28);
  expect(execFileSync.mock.calls.some(call => call[1].join(' ').includes('package.devc'))).toBe(false);
});
test.each(['wrong origin', 'missing ref', 'missing bundle'])('%s fails closed before activation', mode => {
  execFileSync.mockImplementation((_git, args) => {
    if (args[0] === 'remote') return mode === 'wrong origin' ? 'https://other.test/repo.git' : url;
    if ((mode === 'missing ref' && args[0] === 'rev-parse') || (mode === 'missing bundle' && args[0] === 'cat-file')) throw new Error(mode);
    return '';
  });
  expect(verifyConflictBundle(url, '/clone', jest.fn())).toBe(false);
});
test('selected conflict without configuration fails setup before any Git or SAP command', () => {
  jest.spyOn(fs, 'existsSync').mockReturnValue(true);
  jest.spyOn(fs, 'readFileSync').mockReturnValue('{}');
  const helper = { printSubHeader: jest.fn(), printInfo: jest.fn(), printSuccess: jest.fn(), printError: jest.fn(), printWarning: jest.fn(), colorize: (_color, text) => text };
  jest.isolateModules(() => {
    expect(require('../integration/setup-runner').runSetup('/repo', helper)).toMatchObject({ success: false, failedCount: 1, error: expect.stringContaining('Configure testRepos.conflict') });
  });
  expect(execSync).not.toHaveBeenCalled();
  expect(execFileSync).not.toHaveBeenCalled();
});
test('unselected conflict does not clone/fetch/provision its prerequisites in general setup', () => {
  jest.spyOn(fs, 'existsSync').mockReturnValue(true);
  jest.spyOn(fs, 'readFileSync').mockReturnValue('{}');
  jest.spyOn(fs, 'writeFileSync').mockImplementation(() => {});
  execSync.mockReturnValue('healthy created already active');
  const helper = { printSubHeader: jest.fn(), printInfo: jest.fn(), printSuccess: jest.fn(), printError: jest.fn(), printWarning: jest.fn(), colorize: (_color, text) => text };
  runSetup('/repo', helper, { includeConflict: false });
  expect(execFileSync).not.toHaveBeenCalled();
  expect(execSync.mock.calls.some(call => call[0].includes('abgagt-conflict-test'))).toBe(false);
});
test('Jenkins publishes isolated reports exactly once in finally under the existing library lock', () => {
  const pipeline = fs.readFileSync(path.join(__dirname, '../../Jenkinsfile'), 'utf8');
  expect(pipeline).toMatch(/abapResource\s*:\s*'abapgit-agent-ci-fixtures'/);
  expect(pipeline).toContain("sh 'rm -rf reports/ci-tests'");
  expect(pipeline).toMatch(/finally\s*\{\s*try\s*\{\s*try\s*\{\s*archiveArtifacts/);
  expect(pipeline.match(/archiveArtifacts/g)).toHaveLength(1);
  expect(pipeline.match(/junit testResults/g)).toHaveLength(1);
  expect(pipeline).toContain("testResults: 'reports/ci-tests/*.xml', allowEmptyResults: false");
  expect(pipeline).toContain('if (testFailure == null) throw publicationFailure');
  expect(pipeline).not.toContain("testResults: 'reports/**/*.xml'");
});
