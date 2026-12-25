jest.mock('child_process', () => ({ execFileSync: jest.fn() }));
jest.mock('fs');
jest.mock('crypto', () => ({ randomBytes: () => Buffer.from('aabbccdd', 'hex') }));
const fs = require('fs');
const { execFileSync } = require('child_process');
const { runCustomizeTests } = require('../integration/customize-runner');
// Simulated processes test runner orchestration, not actual SAP or CLI implementation.
function installProcesses(fault) {
  const files = new Map(), rows = new Map(), records = new Map(); let sequence = 0;
  const fail = code => ({ success: false, code });
  const json = data => JSON.stringify(data);
  fs.mkdtempSync.mockReturnValue('/tmp/customize-runner-unit');
  fs.readFileSync.mockImplementation(file => files.get(file) || '{}');
  fs.writeFileSync.mockImplementation((file, text) => files.set(file, text));
  execFileSync.mockImplementation((_, argv) => {
    const [, command, ...args] = argv;
    const option = name => args[args.indexOf(name) + 1];
    let result;
    if (command === 'view') result = { SUCCESS: true, OBJECTS: [{ NAME: 'ZABGAGT_CUS_TST', NOT_FOUND: fault === 'missing_fixture', ERROR: '', COMPONENTS: [{ FIELD: 'MANDT', KEY: true, TYPE: 'CLNT', LENGTH: 3 }, { FIELD: 'KEY_FIELD', KEY: true, TYPE: 'CHAR', LENGTH: 10 }, { FIELD: 'VALUE_FIELD', KEY: false, TYPE: 'CHAR', LENGTH: fault === 'wrong_fixture_schema' ? 40 : 50 }] }] };
    else if (command === 'preview') result = fault === 'preview_failure' ? { SUCCESS: false, OBJECTS: [] } : { SUCCESS: true, OBJECTS: [{ NAME: fault === 'wrong_preview_name' ? 'OTHER' : 'ZABGAGT_CUS_TST', ROWS: fault === 'invalid_preview_rows' ? {} : [...rows.values()].filter(row => [...option('--where').matchAll(/'([^']*)'/g)].some(match => match[1] === row.KEY_FIELD)) }] };
    else if (command === 'customize') {
      let keys, values;
      if (args.includes('--set')) { values = {}; for (const part of args.slice(args.indexOf('--set') + 1)) { if (part.startsWith('--')) break; const index = part.indexOf('='); values[part.slice(0, index)] = part.slice(index + 1); } keys = [values.KEY_FIELD]; if (!keys[0] || Object.keys(values).some(field => !['KEY_FIELD', 'VALUE_FIELD'].includes(field))) result = fail('INVALID_REQUEST'); }
      else if (args.includes('--keys-file')) keys = JSON.parse(files.get(option('--keys-file'))).map(row => row.KEY_FIELD);
      else if (args.includes('--key')) keys = [option('--key').split('=')[1]];
      else result = fail('INVALID_REQUEST');
      if (!result && !values && keys.some(key => !rows.has(key))) result = fail('NOT_FOUND');
      if (!result) {
        const items = keys.map((key, index) => ({ item_id: String(index + 1), keys: [{ field: 'KEY_FIELD', value: key }], before: rows.get(key) || null, after: values ? { KEY_FIELD: key, VALUE_FIELD: values.VALUE_FIELD || '' } : null }));
        for (const item of items) { if (item.after) rows.set(item.keys[0].value, item.after); else rows.delete(item.keys[0].value); }
        const operation_id = `00000000-0000-4000-8000-${String(++sequence).padStart(12, '0')}`;
        result = { success: true, status: 'APPLIED', operation_id, item_count: items.length, items, recovered_item_ids: [], description: args.includes('--description') ? option('--description') : '' };
        records.set(operation_id, result);
      }
    } else if (command === 'operation') {
      if (args[0] === 'list') result = { success: true, items: [...records.values()].map(({ operation_id, description }) => ({ operation_id, description })) };
      else {
        const source = records.get(option('--id'));
        if (!source) result = fail('NOT_FOUND');
        else if (args[0] === 'show') result = args.includes('--preview') ? { ...source, preview: { data: { items: source.items } } } : source;
        else if (args[0] === 'recover') {
          const selected = args.includes('--items') ? args.slice(args.indexOf('--items') + 1).filter(arg => !arg.startsWith('--')) : source.items.map(item => item.item_id);
          const remaining = source.items.filter(item => selected.includes(item.item_id) && !source.recovered_item_ids.includes(item.item_id));
          if (remaining.some(item => json(rows.get(item.keys[0].value) || null) !== json(item.after))) result = fail('RECOVERY_CONFLICT');
          else {
            for (const item of remaining) { if (item.before) rows.set(item.keys[0].value, item.before); else rows.delete(item.keys[0].value); source.recovered_item_ids.push(item.item_id); }
            source.status = source.recovered_item_ids.length === source.items.length ? 'RECOVERED' : 'APPLIED';
            result = fault === 'wrong_restore_id' ? { ...source, operation_id: 'wrong' } : source;
          }
        } else throw new Error(`Unexpected operation ${args[0]}`);
      }
    } else throw new Error(`Unexpected command ${command}`);
    if (!result.success && !result.SUCCESS) { const error = new Error(result.code || 'Process failed'); error.status = 1; error.stdout = json(result); throw error; }
    if (command === 'operation' && !args.includes('--json')) {
      const items = args[0] === 'list' ? result.items : [result];
      return items.map(item => `ID: ${item.operation_id}\nDescription: ${fault === `missing_human_${args[0]}_description` ? '—' : item.description}`).join('\n\n');
    }
    return json(result);
  });
  return { files, rows, records };
}
const output = () => ({ printSubHeader: jest.fn(), printInfo: jest.fn(), printSuccess: jest.fn(), printError: jest.fn(), colorize: (_, text) => text });
describe('direct customize runner (simulated processes)', () => {
  beforeEach(() => { jest.resetAllMocks(); jest.spyOn(console, 'log').mockImplementation(() => {}); });
  afterEach(() => jest.restoreAllMocks());
  test('all nine direct cases and finally cleanup preserve unrelated rows and journals', () => {
    const state = installProcesses(); state.rows.set('UNRELATED', { KEY_FIELD: 'UNRELATED', VALUE_FIELD: 'keep' });
    const result = runCustomizeTests('/project', output());
    expect(result.results.filter(item => !item.passed)).toEqual([]); expect(result.success).toBe(true); expect(result.totalCount).toBe(9);
    expect([...state.rows.values()]).toEqual([{ KEY_FIELD: 'UNRELATED', VALUE_FIELD: 'keep' }]); expect(state.records.size).toBeGreaterThan(0);
    expect([...state.records.values()].every(item => ['Direct customize integration test', 'Direct fixture change'].includes(item.description))).toBe(true);
    expect(execFileSync.mock.calls.filter(([, args]) => args[1] === 'operation' && !args.includes('--json'))).toHaveLength(2);
    expect(execFileSync.mock.calls.some(([, args]) => args[1] === 'pull' || args[1] === 'drop' || args.includes('commit') || args.includes('--reviewed') || args.includes('--conflict-mode'))).toBe(false);
    expect(execFileSync.mock.calls.find(([, args]) => args[1] === 'view')[2].cwd).toBe('/tmp/customize-runner-unit');
    expect(JSON.parse(state.files.get('/tmp/customize-runner-unit/.abapGitAgent'))).toMatchObject({ package: '$ABGAGT_CUS_TST', folder: '/src/' });
    expect(fs.rmSync).toHaveBeenCalledWith('/tmp/customize-runner-unit', { recursive: true, force: true });
    expect(fs.writeFileSync.mock.calls.every(([file]) => file.startsWith('/tmp/customize-runner-unit/'))).toBe(true);
  });
  test.each(['missing_fixture', 'wrong_fixture_schema', 'preview_failure', 'wrong_preview_name', 'invalid_preview_rows'])('bad prerequisite %s blocks target calls', fault => {
    installProcesses(fault); const result = runCustomizeTests('/project', output()); expect(result.success).toBe(false); expect(execFileSync.mock.calls.some(([, args]) => args[1] === 'customize' || args[1] === 'operation')).toBe(false);
  });
  test('wrong recovery identity fails but interrupted reporting still runs owned cleanup', () => {
    const state = installProcesses('wrong_restore_id'); const callbacks = output(); callbacks.printError.mockImplementationOnce(() => { throw new Error('Reporting interrupted'); });
    const result = runCustomizeTests('/project', callbacks); expect(result.success).toBe(false); expect(result.results.at(-1)).toMatchObject({ name: 'cleanup deletes only run-owned keys through direct recording', passed: true }); expect(state.rows.size).toBe(0); expect(fs.rmSync).toHaveBeenCalled();
  });
  test.each(['list', 'show'])('missing human %s description fails but still cleans up owned rows', action => {
    const state = installProcesses(`missing_human_${action}_description`);
    const result = runCustomizeTests('/project', output());
    expect(result.success).toBe(false);
    expect(result.results.some(item => item.output.includes(`Human ${action} lost description`))).toBe(true);
    expect(result.results.at(-1)).toMatchObject({ name: 'cleanup deletes only run-owned keys through direct recording', passed: true });
    expect(state.rows.size).toBe(0);
  });
  test('wrong recovery identity is rejected, not treated as a new proposal', () => {
    installProcesses('wrong_restore_id'); const result = runCustomizeTests('/project', output()); expect(result.success).toBe(false); expect(result.results.some(item => item.output.includes('Recovery returned a different operation ID'))).toBe(true);
  });
});
