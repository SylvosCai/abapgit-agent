/** Direct record/recover command checks. Only fresh owned keys; no CTS, table imports or settings changes. */
const { execFileSync } = require('child_process');
const crypto = require('crypto');
const path = require('path');
const fs = require('fs');
const os = require('os');
const TEST_TABLE = 'ZABGAGT_CUS_TST';
function runAgent(agentBin, cwd, command, args, json = true) {
  let output, exitCode = 0;
  try { output = execFileSync(process.execPath, [agentBin, command, ...args, ...(json ? ['--json'] : [])], { cwd, encoding: 'utf8', stdio: ['pipe', 'pipe', 'pipe'], timeout: 120000 }); }
  catch (error) { output = (error.stdout || '') + (error.stderr || ''); exitCode = error.status || 1; }
  let data;
  try { data = JSON.parse(output); } catch { /* Callers reject malformed output. */ }
  return { exitCode, output, data };
}
function requireResult(result, status) {
  const success = result.data?.success ?? result.data?.SUCCESS;
  if (result.exitCode !== 0 || (success !== true && success !== 'X') || status && result.data.status !== status) throw new Error(result.output || `Expected ${status || 'successful JSON'}`);
  return result.data;
}
function runCustomizeTests(repoRoot, { printSubHeader, printInfo, printSuccess, printError, colorize }) {
  printSubHeader('Running Direct Record / Recover Integration Tests');
  const agentBin = path.join(repoRoot, 'bin', 'abapgit-agent');
  const started = Date.now(), results = [];
  const check = (condition, message) => { if (!condition) throw new Error(message); };
  const addResult = (name, passed, output = '') => { results.push({ name, passed, output: output.substring(0, 300) }); console.log(colorize(passed ? 'green' : 'red', passed ? '  ✅ ' : '  ❌ ') + name); if (!passed && output) printError(output.substring(0, 300)); };
  const test = (name, action) => { try { action(); addResult(name, true); } catch (error) { addResult(name, false, error.message); } };
  const prefix = crypto.randomBytes(4).toString('hex').toUpperCase();
  const keys = [`R${prefix}A`, `R${prefix}B`];
  let workspace, cleanup, ownsKeys = false;
  try {
    workspace = fs.mkdtempSync(path.join(os.tmpdir(), 'abgagt-customize-run-'));
    const config = JSON.parse(fs.readFileSync(path.join(repoRoot, '.abapGitAgent'), 'utf8'));
    config.package = '$ABGAGT_CUS_TST'; config.folder = '/src/';
    if (process.env.TEST_GIT_USR) config.gitUsername = process.env.TEST_GIT_USR;
    if (process.env.TEST_GIT_PSW) config.gitPassword = process.env.TEST_GIT_PSW;
    fs.writeFileSync(path.join(workspace, '.abapGitAgent'), JSON.stringify(config), { mode: 0o600 });
    const definition = requireResult(runAgent(agentBin, workspace, 'view', ['--objects', TEST_TABLE, '--type', 'TABL']));
    const table = definition.OBJECTS?.find(object => object.NAME === TEST_TABLE);
    check(table && !table.NOT_FOUND && !table.ERROR, 'Install the disposable fixture before running command tests');
    check(JSON.stringify(table.COMPONENTS?.map(field => [field.FIELD, field.KEY, field.TYPE, field.LENGTH])) === JSON.stringify([['MANDT', true, 'CLNT', 3], ['KEY_FIELD', true, 'CHAR', 10], ['VALUE_FIELD', false, 'CHAR', 50]]), 'Disposable fixture schema differs; no table definition will be changed');
    printInfo('Verified installed fixture; no table import, settings, conflict override or CTS commands.');
    const customize = args => runAgent(agentBin, workspace, 'customize', [TEST_TABLE, ...args, '--no-transport']);
    const operation = (action, id, extra = []) => runAgent(agentBin, workspace, 'operation', [action, '--id', id, ...extra]);
    const rows = () => {
      const data = requireResult(runAgent(agentBin, workspace, 'preview', ['--objects', TEST_TABLE, '--where', `KEY_FIELD IN ('${keys.join("','")}')`, '--limit', '10']));
      const object = (data.OBJECTS || data.objects || []).find(item => (item.NAME ?? item.name) === TEST_TABLE);
      check(object && (object.success ?? object.SUCCESS) !== false, 'Missing or failed preview object');
      const raw = object.ROWS ?? object.rows;
      const values = typeof raw === 'string' ? JSON.parse(raw) : raw;
      check(Array.isArray(values), 'Invalid preview rows; cannot infer absence');
      check(values.every(row => keys.includes(String(row.KEY_FIELD ?? row.key_field ?? '').trim())), 'Preview includes a key not owned by this run');
      return values;
    };
    const value = key => { const row = rows().find(item => String(item.KEY_FIELD ?? item.key_field ?? '').trim() === key); return row ? String(row.VALUE_FIELD ?? row.value_field ?? '').trim() : null; };
    const snapshot = source => {
      const view = requireResult(operation('show', source.operation_id, ['--preview']));
      const items = view.preview?.data?.items;
      check(Array.isArray(items) && items.length === source.item_count, 'Incomplete recorded snapshot');
      const itemKeys = items.map(item => item.keys?.find(field => field.field === 'KEY_FIELD')?.value?.trim());
      check(new Set(itemKeys).size === items.length && itemKeys.every(key => keys.includes(key)), 'Snapshot has duplicate or foreign keys');
      return view;
    };
    const record = (args, count = 1) => { const data = requireResult(customize(args.includes('--description') ? args : [...args, '--description', 'Direct customize integration test']), 'APPLIED'); check(data.operation_id && data.item_count === count, 'Wrong recorded identity/count'); snapshot(data); return data; };
    const recover = (source, items = []) => {
      const data = requireResult(operation('recover', source.operation_id, ['--no-transport', ...(items.length ? ['--items', ...items] : [])]));
      check(data.operation_id === source.operation_id, 'Recovery returned a different operation ID');
      check(['APPLIED', 'RECOVERED'].includes(data.status) && Array.isArray(data.recovered_item_ids) && (items.length ? items.every(id => data.recovered_item_ids.includes(id)) : data.status === 'RECOVERED'), 'Recovery did not confirm the selected items');
      return data;
    };
    cleanup = () => {
      const remaining = rows().map(row => ({ KEY_FIELD: String(row.KEY_FIELD ?? row.key_field).trim() }));
      if (remaining.length) { const filename = path.join(workspace, 'cleanup-keys.json'); fs.writeFileSync(filename, JSON.stringify(remaining)); record(['--delete', '--keys-file', filename], remaining.length); }
      check(rows().length === 0, 'Cleanup left run-owned rows');
    };
    check(rows().length === 0, 'Run key collision; refusing to overwrite existing data'); ownsKeys = true;
    let inserted, updated, deletion;
    test('set changes data and records its complete snapshot atomically', () => { inserted = record(['--set', `KEY_FIELD=${keys[0]}`, 'VALUE_FIELD=hello']); check(value(keys[0]) === 'hello', 'Recorded insert did not write expected value'); });
    test('recovery directly reverses insertion and repeated recovery is a no-op', () => { recover(inserted); check(value(keys[0]) === null, 'Insert not reversed'); recover(inserted); check(value(keys[0]) === null, 'Repeated recovery rewrote the entry'); record(['--set', `KEY_FIELD=${keys[0]}`, 'VALUE_FIELD=hello']); });
    test('set update recovery restores the complete previous row', () => { updated = record(['--set', `KEY_FIELD=${keys[0]}`, 'VALUE_FIELD=updated']); check(value(keys[0]) === 'updated', 'Update not applied'); recover(updated); check(value(keys[0]) === 'hello', 'Previous row not recovered'); });
    test('deletion recovery refuses a recreated key and later restores the original', () => {
      const source = record(['--delete', '--key', `KEY_FIELD=${keys[0]}`]); check(value(keys[0]) === null, 'Delete not applied');
      record(['--set', `KEY_FIELD=${keys[0]}`, 'VALUE_FIELD=collision']);
      const conflict = operation('recover', source.operation_id, ['--no-transport']); check(conflict.exitCode !== 0 && conflict.data?.code === 'RECOVERY_CONFLICT' && value(keys[0]) === 'collision', 'Recovery overwrote recreated data');
      record(['--delete', '--key', `KEY_FIELD=${keys[0]}`]); recover(source); check(value(keys[0]) === 'hello', 'Original row not recovered');
    });
    test('description identifies the operation in history, summary and preview', () => {
      const source = record(['--set', `KEY_FIELD=${keys[0]}`, 'VALUE_FIELD=hello', '--description', 'Direct fixture change']);
      const history = requireResult(runAgent(agentBin, workspace, 'operation', ['list', '--object-type', 'TABU', '--object-name', TEST_TABLE]));
      check(history.items.some(item => item.operation_id === source.operation_id && item.description === 'Direct fixture change'), 'Record not found in history');
      const summary = requireResult(operation('show', source.operation_id));
      check(summary.description === 'Direct fixture change', 'Summary lost description');
      check(snapshot(source).description === 'Direct fixture change', 'Explicit preview lost description');
      for (const args of [['list', '--object-type', 'TABU', '--object-name', TEST_TABLE], ['show', '--id', source.operation_id]]) {
        const result = runAgent(agentBin, workspace, 'operation', args, false);
        const block = result.output.split('\n\n').find(text => text.includes(source.operation_id));
        check(result.exitCode === 0 && block?.includes('Description: Direct fixture change'), `Human ${args[0]} lost description for the recorded ID`);
      }
    });
    test('one batch deletion supports direct subset recovery on the same ID', () => {
      record(['--set', `KEY_FIELD=${keys[1]}`, 'VALUE_FIELD=second']);
      const filename = path.join(workspace, 'delete-keys.json'); fs.writeFileSync(filename, JSON.stringify(keys.map(key => ({ KEY_FIELD: key }))));
      deletion = record(['--delete', '--keys-file', filename], 2); check(rows().length === 0, 'Batch deletion incomplete');
      const items = snapshot(deletion).preview.data.items;
      recover(deletion, [items[0].item_id]); const first = items[0].keys.find(field => field.field === 'KEY_FIELD').value.trim();
      check(value(first) !== null && value(keys.find(key => key !== first)) === null, 'Subset restored wrong entries');
      recover(deletion, [items[1].item_id]); check(rows().length === 2, 'Remaining row not recovered'); recover(deletion); check(rows().length === 2, 'Repeated batch recovery changed data');
    });
    test('one conflicting recovery item aborts the whole batch', () => {
      const filename = path.join(workspace, 'delete-keys.json'); const source = record(['--delete', '--keys-file', filename], 2);
      record(['--set', `KEY_FIELD=${keys[1]}`, 'VALUE_FIELD=changed']);
      const result = operation('recover', source.operation_id, ['--no-transport']); check(result.exitCode !== 0 && result.data?.code === 'RECOVERY_CONFLICT', 'Conflicting batch recovery succeeded');
      check(value(keys[0]) === null && value(keys[1]) === 'changed', 'Recovery partially overwrote data');
    });
    test('invalid fields and missing keys fail without changing data', () => { for (const args of [['--set', `KEY_FIELD=${keys[0]}`, 'BOGUS_FIELD=x'], ['--delete'], ['--set']]) { const result = customize(args); check(result.exitCode !== 0 && result.data?.success === false, 'Invalid input succeeded'); } });
  } catch (error) { addResult('direct customize setup/prerequisites', false, error.message); }
  finally {
    try { if (ownsKeys) test('cleanup deletes only run-owned keys through direct recording', cleanup); }
    finally { if (workspace) fs.rmSync(workspace, { recursive: true, force: true }); }
    if (ownsKeys && results.at(-1)?.passed === false) printInfo(`Cleanup failed: inspect owned keys ${keys.join(', ')}; journals remain in SAP.`);
  }
  const passedCount = results.filter(item => item.passed).length, duration = ((Date.now() - started) / 1000).toFixed(1);
  const summary = `Direct customize tests: ${passedCount}/${results.length} passed (${duration}s)`;
  if (passedCount === results.length) printSuccess(summary); else printError(summary);
  return { success: results.length > 0 && passedCount === results.length, results, duration, passedCount, totalCount: results.length };
}
module.exports = { runCustomizeTests };
