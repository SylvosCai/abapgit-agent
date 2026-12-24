const crypto = require('crypto');
jest.mock('child_process', () => ({ execFileSync: jest.fn() }));
jest.mock('fs', () => ({ mkdtempSync: jest.fn(() => '/tmp/conflict-runner-test'), readFileSync: jest.fn(() => '{}'), writeFileSync: jest.fn(), existsSync: jest.fn(() => false), rmSync: jest.fn() }));
jest.mock('../integration/test-repos', () => ({ getTestRepoUrl: () => 'https://example.com/pull-test.git' }));
const { execFileSync } = require('child_process');
const fs = require('fs');
const { runConflictTests } = require('../integration/conflict-runner');
const names = ['ZCL_ABGAGT_CF_STATE', 'ZIF_ABGAGT_CF_STATE', 'ZABGAGT_CF_STATE'];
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
      const source = `\" CF_COMMAND_FIXTURE\nrv_version = \`${versions[index]}\`.`;
      if (option('--type') === 'CLAS' && !args.includes('--full')) return JSON.stringify({ SUCCESS: true, OBJECTS: [{ NAME: name, SECTIONS: [] }] });
      return JSON.stringify({ SUCCESS: true, OBJECTS: [{ NAME: name, SOURCE: source, SECTIONS: [{ METHOD_NAME: 'GET_VERSION', LINES: source.split('\n') }], COMPONENTS: [{ FIELD: 'MANDT', KEY: true, TYPE: 'CLNT', LENGTH: 3 }, { FIELD: 'KEY_FIELD', KEY: true, TYPE: 'CHAR', LENGTH: 10 }, { FIELD: 'VALUE_FIELD', KEY: false, TYPE: 'CHAR', LENGTH: 50 }] }] });
    }
    if (command === 'preview') {
      const table = option('--objects'), where = option('--where'), index = names.findIndex(name => where.includes(`'${name}'`));
      const rows = table === 'TADIR' ? [{ DEVCLASS: '$ABGABT_PULL_TEST' }] : [checkpoints[index]];
      if (mode === 'failed_preview' && table === 'ZABGAGT_OBJ_META') return JSON.stringify({ SUCCESS: false, OBJECTS: [] });
      return JSON.stringify({ SUCCESS: true, OBJECTS: [{ NAME: table, ROWS: rows }] });
    }
    if (command === 'run') {
      versions[0] = 'LOCAL';
      if (mode === 'editor_checkpoints') checkpoints[0] = { ...checkpoints[0], LAST_GIT_SHA: hash('LOCAL') };
      return JSON.stringify({ SUCCESS: true, OUTPUT: 'CF_EDIT_OK' });
    }
    if (command === 'pull') {
      const ref = option('--branch'), ignore = option('--conflict-mode') === 'ignore';
      const indexes = names.map((_, i) => i).filter(i => option('--files').includes(names[i].toLowerCase()));
      const desired = ref.endsWith('partial') ? 'PARTIAL' : ref.endsWith('git') ? 'GIT' : 'BASE';
      const data = { SUCCESS: 'X', CONFLICT_COUNT: 0, FAILED_COUNT: 0, ACTIVATED_OBJECTS: [], FAILED_OBJECTS: [] };
      if (!ignore && indexes.includes(0) && (versions[0] === 'LOCAL' || (versions[0] === 'PARTIAL' && desired !== 'PARTIAL'))) {
        data.SUCCESS = ''; data.CONFLICT_COUNT = 1; data.CONFLICT_REPORT = `${ref.endsWith('git') ? 'SYSTEM_EDIT' : 'LOCAL_EDIT'} CLAS ${names[0]}`;
      } else {
        for (const i of indexes) {
          if (desired === 'PARTIAL' && i === 0) { versions[i] = 'PARTIAL'; data.SUCCESS = ''; data.FAILED_COUNT++; data.FAILED_OBJECTS.push({ OBJ_TYPE: types[i], OBJ_NAME: names[i] }); continue; }
          versions[i] = i === 2 ? 'TABLE' : desired;
          data.ACTIVATED_OBJECTS.push({ OBJ_TYPE: types[i], OBJ_NAME: names[i] });
          if (!(mode === 'skip_partial_checkpoint' && desired === 'PARTIAL')) checkpoints[i] = { ...checkpoints[i], LAST_GIT_SHA: hash(versions[i]), LAST_PULL_BRANCH: ref };
        }
        if (mode === 'no_partial_activation' && desired === 'PARTIAL') data.ACTIVATED_OBJECTS = [];
      }
      if (data.SUCCESS !== 'X') { const error = new Error('pull failed'); error.status = 1; error.stdout = JSON.stringify(data); throw error; }
      return JSON.stringify(data);
    }
    throw new Error(`Unexpected command ${command}`);
  });
  return { calls, versions, checkpoints };
}
beforeEach(() => jest.clearAllMocks());
test('six scenarios plus finally cleanup pass through isolated structured command calls', () => {
  const state = simulate(); const result = runConflictTests('/repo', callbacks());
  expect(result).toMatchObject({ success: true, passedCount: 7, totalCount: 7 });
  expect(state.versions).toEqual(['BASE', 'BASE', 'TABLE']);
  expect(state.calls.every(call => call.options.cwd === '/tmp/conflict-runner-test')).toBe(true);
  expect(state.calls.find(call => call.command === 'run').args).toContain('ZCL_ABGAGT_CF_EDIT');
  expect(state.calls.filter(call => call.command === 'view' && call.args.includes('CLAS')).every(call => call.args.includes('--full'))).toBe(true);
  expect(state.calls.filter(call => call.command === 'pull').every(call => call.args.includes('--files') && call.args.includes('--json'))).toBe(true);
  const repair = state.calls.find(call => call.command === 'pull' && call.args.includes('ignore') && call.args.includes('test/conflict-command-git') && call.args[call.args.indexOf('--files') + 1] === 'src/zcl_abgagt_cf_state.clas.abap');
  expect(repair).toBeDefined();
  expect(fs.rmSync).toHaveBeenCalledWith('/tmp/conflict-runner-test', { recursive: true, force: true });
});
test('unknown fixture fails before any mutating command', () => {
  const state = simulate('wrong_fixture'); const result = runConflictTests('/repo', callbacks());
  expect(result.success).toBe(false); expect(state.calls.some(call => ['pull', 'run'].includes(call.command))).toBe(false);
});
test.each(['failed_preview', 'editor_checkpoints', 'skip_partial_checkpoint', 'no_partial_activation'])('%s cannot count as successful command verification and cleanup still runs', mode => {
  const state = simulate(mode); const result = runConflictTests('/repo', callbacks());
  expect(result.success).toBe(false);
  expect(result.results.at(-1).name).toBe('finally restores only owned conflict fixtures');
  expect(state.calls.at(-1)).toMatchObject({ command: 'pull' });
  expect(state.calls.at(-1).args).toContain('ignore');
  expect(fs.rmSync).toHaveBeenCalled();
});
