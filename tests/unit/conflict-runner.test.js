const crypto = require('crypto');
jest.mock('child_process', () => ({ execFileSync: jest.fn() }));
jest.mock('fs', () => ({ mkdtempSync: jest.fn(() => '/tmp/conflict-runner-test'), readFileSync: jest.fn(() => '{}'), writeFileSync: jest.fn(), existsSync: jest.fn(() => false), rmSync: jest.fn() }));
jest.mock('../integration/test-repos', () => ({ getTestRepoUrl: jest.fn(() => 'https://example.com/conflict-test.git') }));
const { execFileSync } = require('child_process');
const fs = require('fs');
const { runConflictTests } = require('../integration/conflict-runner');
const names = ['ZCL_ABGAGT_CI_CF_STATE', 'ZIF_ABGAGT_CI_CF_STATE', 'ZABGAGT_CI_CF_ST'];
const types = ['CLAS', 'INTF', 'TABL'];
const callbacks = () => ({ printSubHeader: jest.fn(), printInfo: jest.fn(), printSuccess: jest.fn(), printError: jest.fn() });
const hash = value => crypto.createHash('sha1').update(value).digest('hex').toUpperCase();
function simulate(mode = '') {
  const versions = ['BASE', 'BASE', 'TABLE'];
  const checkpoints = versions.map((version, index) => ({ OBJ_TYPE: types[index], OBJ_NAME: names[index], LAST_GIT_SHA: hash(version), LAST_PULL_BRANCH: 'test/conflict-command-base' }));
  const calls = [];
  execFileSync.mockImplementation((_node, argv, options) => {
    const [, command, ...args] = argv; calls.push({ command, args, options });
    const option = name => args[args.indexOf(name) + 1];
    if (command === 'view') {
      const name = option('--objects'), index = names.indexOf(name);
      if (mode === 'wrong_fixture' && index === 0) return JSON.stringify({ SUCCESS: true, OBJECTS: [{ NAME: name, NOT_FOUND: true }] });
      const source = name === 'ZCL_ABGAGT_CI_CF_EDIT' ? (mode === 'wrong_editor' ? 'unknown editor' : 'ZCL_ABGAGT_CI_CF_STATE $ABGAGT_CF_TEST GET_VERSION CF_COMMAND_FIXTURE CF_EDIT_OK') : `\" CF_COMMAND_FIXTURE\nrv_version = \`${versions[index]}\`.`;
      if (option('--type') === 'CLAS' && !args.includes('--full')) return JSON.stringify({ SUCCESS: true, OBJECTS: [{ NAME: name, SECTIONS: [] }] });
      return JSON.stringify({ SUCCESS: true, OBJECTS: [{ NAME: name, SOURCE: source, SECTIONS: [{ METHOD_NAME: 'GET_VERSION', LINES: source.split('\n') }], COMPONENTS: [{ FIELD: 'MANDT', KEY: true, TYPE: 'CLNT', LENGTH: 3 }, { FIELD: 'KEY_FIELD', KEY: true, TYPE: 'CHAR', LENGTH: 10 }, { FIELD: 'VALUE_FIELD', KEY: false, TYPE: 'CHAR', LENGTH: 50 }] }] });
    }
    if (command === 'preview') {
      const table = option('--objects'), where = option('--where'), index = names.findIndex(name => where.includes(`'${name}'`));
      const rows = table === 'TADIR' ? [{ DEVCLASS: mode === 'wrong_editor_package' && index === -1 ? '$OTHER' : '$ABGAGT_CF_TEST' }] : [checkpoints[index]];
      if (mode === 'failed_preview' && table === 'ZABGAGT_OBJ_META') return JSON.stringify({ SUCCESS: false, OBJECTS: [] });
      return JSON.stringify({ SUCCESS: true, OBJECTS: [{ NAME: table, ROWS: rows }] });
    }
    if (command === 'run') {
      versions[0] = 'LOCAL';
      if (mode === 'editor_checkpoints') checkpoints[0] = { ...checkpoints[0], LAST_GIT_SHA: hash('LOCAL') };
      const serialized = mode === 'serialized_local' ? 'X' : mode === 'serialized_stale' ? ' ' : null;
      return JSON.stringify({ SUCCESS: true, OUTPUT: `CF_EDIT_OK password=private${mode === 'api_saved' ? '\nCF_EDIT_API_SAVED' : serialized === null ? '' : `\nCF_EDIT_SERIALIZED_LOCAL:${serialized}`}` });
    }
    if (command === 'pull') {
      if (mode === 'base_pull_failure') {
        const error = new Error('pull failed'); error.status = 1;
        error.stdout = JSON.stringify({ SUCCESS: false, CODE: 'GIT_ERROR', ERROR: 'Git request rejected password="secret" https://host/repo', ACTIVATED_OBJECTS: [], FAILED_OBJECTS: [] });
        error.stderr = 'warning on stderr'; throw error;
      }
      const ref = option('--branch'), ignore = option('--conflict-mode') === 'ignore';
      const indexes = names.map((_, i) => i).filter(i => option('--files').includes(names[i].toLowerCase()));
      const desired = ref.endsWith('partial') ? 'PARTIAL' : ref.endsWith('git') ? 'GIT' : 'BASE';
      const data = { SUCCESS: 'X', CONFLICT_COUNT: 0, FAILED_COUNT: 0, ACTIVATED_OBJECTS: [], FAILED_OBJECTS: [] };
      if (!ignore && indexes.includes(0) && (versions[0] === 'LOCAL' || (versions[0] === 'PARTIAL' && desired !== 'PARTIAL'))) {
        data.SUCCESS = ''; data.CONFLICT_COUNT = mode === 'wrong_conflict_count' ? 0 : 1;
        data.CONFLICT_REPORT = `${ref.endsWith('git') || mode === 'wrong_conflict_type' ? 'SYSTEM_EDIT' : 'LOCAL_EDIT'} CLAS ${names[0]} password=private`;
      } else {
        for (const i of indexes) {
          if (desired === 'PARTIAL' && i === 0) { versions[i] = 'PARTIAL'; data.SUCCESS = ''; data.FAILED_COUNT++; data.FAILED_OBJECTS.push({ OBJ_TYPE: types[i], OBJ_NAME: names[i] }); continue; }
          versions[i] = i === 2 ? 'TABLE' : desired;
          data.ACTIVATED_OBJECTS.push({ OBJ_TYPE: types[i], OBJ_NAME: names[i] });
          if (!(mode === 'skip_partial_checkpoint' && desired === 'PARTIAL')) checkpoints[i] = { ...checkpoints[i], LAST_GIT_SHA: hash(versions[i]), LAST_PULL_BRANCH: ref };
        }
        if (mode === 'no_partial_activation' && desired === 'PARTIAL') data.ACTIVATED_OBJECTS = [];
      }
      if (data.SUCCESS !== 'X' && mode !== 'zero_exit_conflict') { const error = new Error('pull failed'); error.status = 1; error.stdout = JSON.stringify(data); throw error; }
      return JSON.stringify(data);
    }
    throw new Error(`Unexpected command ${command}`);
  });
  return { calls, versions, checkpoints };
}
beforeEach(() => jest.clearAllMocks());
test.each([undefined, null, '', '   '])('missing/blank configured URL (%s) fails before Git, SAP or workspace creation', url => {
  require('../integration/test-repos').getTestRepoUrl.mockReturnValueOnce(url);
  const result = runConflictTests('/repo', callbacks());
  expect(result.success).toBe(false);
  expect(result.results[0].error).toContain('Configure testRepos.conflict in .abapGitAgent');
  expect(result.results.filter(item => item.blocked)).toHaveLength(7);
  expect(execFileSync).not.toHaveBeenCalled();
  expect(fs.mkdtempSync).not.toHaveBeenCalled();
  expect(fs.rmSync).not.toHaveBeenCalled();
});
test('six scenarios plus finally cleanup pass through isolated structured command calls', () => {
  const state = simulate(); const result = runConflictTests('/repo', callbacks());
  expect(result).toMatchObject({ success: true, passedCount: 7, totalCount: 7 });
  expect(require('../integration/test-repos').getTestRepoUrl).toHaveBeenCalledWith('conflict');
  expect(state.versions).toEqual(['BASE', 'BASE', 'TABLE']);
  expect(state.calls.every(call => call.options.cwd === '/tmp/conflict-runner-test')).toBe(true);
  expect(state.calls.find(call => call.command === 'run').args).toContain('ZCL_ABGAGT_CI_CF_EDIT');
  expect(state.calls.filter(call => call.command === 'view' && call.args.includes('CLAS')).every(call => call.args.includes('--full'))).toBe(true);
  expect(state.calls.filter(call => call.command === 'pull').every(call => call.args.includes('--files') && call.args.includes('--json'))).toBe(true);
  const repair = state.calls.find(call => call.command === 'pull' && call.args.includes('ignore') && call.args.includes('test/conflict-command-git') && call.args[call.args.indexOf('--files') + 1] === 'src/zcl_abgagt_ci_cf_state.clas.abap');
  expect(repair).toBeDefined();
  expect(fs.rmSync).toHaveBeenCalledWith('/tmp/conflict-runner-test', { recursive: true, force: true });
});
test.each([['api_saved', 'saved; active source checked in new request'], ['serialized_local', 'LOCAL'], ['serialized_stale', 'not LOCAL'], ['', 'unavailable']])('scoped class-source diagnostic is safe and never weakens checks: %s', (mode, expected) => {
  simulate(mode); const output = callbacks(); const result = runConflictTests('/repo', output);
  expect(result.success).toBe(true);
  expect(output.printInfo).toHaveBeenCalledWith(`Fixture editor class-source API: ${expected}`);
  expect(JSON.stringify(output.printInfo.mock.calls)).not.toContain('password=private');
});
test.each([
  ['zero_exit_conflict', 'CLI exit 0, conflicts 1 (number), activated 0'],
  ['wrong_conflict_count', 'CLI exit 1, conflicts 0 (number), activated 0'],
  ['wrong_conflict_type', 'SYSTEM_EDIT CLAS ZCL_ABGAGT_CI_CF_STATE']
])('failed conflict assertion retains safe actual outcome: %s', (mode, expected) => {
  simulate(mode); const result = runConflictTests('/repo', callbacks());
  expect(result.success).toBe(false);
  expect(result.results[2].error).toContain('Expected LOCAL_EDIT;');
  expect(result.results[2].error).toContain(expected);
  expect(result.results[2].error).not.toContain('password=private');
  expect(result.results.filter(item => item.blocked)).toHaveLength(3);
  expect(result.results.at(-1).passed).toBe(true);
});
test('structured BASE failure keeps safe cause despite stderr, and blocks scenarios', () => {
  const state = simulate('base_pull_failure'); const result = runConflictTests('/repo', callbacks());
  expect(result.success).toBe(false);
  expect(result.results[0].error).toContain('CLI exit 1: GIT_ERROR; Git request rejected');
  expect(result.results[0].error).not.toMatch(/secret|https:\/\/host/);
  expect(result.results.filter(item => item.blocked)).toHaveLength(6);
  expect(state.calls.some(call => call.command === 'run')).toBe(false);
  expect(result.results.at(-1).error).toContain('GIT_ERROR');
});
test.each(['wrong_fixture', 'wrong_editor', 'wrong_editor_package'])('%s fails before any mutating command', mode => {
  const state = simulate(mode); const result = runConflictTests('/repo', callbacks());
  expect(result.success).toBe(false); expect(state.calls.some(call => ['pull', 'run'].includes(call.command))).toBe(false);
  expect(result.results.filter(item => item.blocked)).toHaveLength(7);
});
test.each(['failed_preview', 'editor_checkpoints', 'skip_partial_checkpoint', 'no_partial_activation'])('%s cannot count as successful command verification and cleanup still runs', mode => {
  const state = simulate(mode); const result = runConflictTests('/repo', callbacks());
  expect(result.success).toBe(false);
  expect(result.results.at(-1).name).toBe('finally restores only owned conflict fixtures');
  expect(state.calls.at(-1)).toMatchObject({ command: 'pull' });
  expect(state.calls.at(-1).args).toContain('ignore');
  expect(fs.rmSync).toHaveBeenCalled();
});
