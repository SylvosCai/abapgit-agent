'use strict';

/** Real pull conflict checks. Dedicated fixtures only; no checkpoint writes or global overrides. */
const { execFileSync } = require('child_process');
const fs = require('fs');
const path = require('path');
const os = require('os');
const { getTestRepoUrl } = require('./test-repos');
const { diagnostic } = require('../helpers/ci-test-report');
const REFS = { base: 'test/conflict-command-base', git: 'test/conflict-command-git', partial: 'test/conflict-command-partial' };
const OBJECTS = [
  { type: 'CLAS', name: 'ZCL_ABGAGT_CI_CF_STATE', file: 'src/zcl_abgagt_ci_cf_state.clas.abap' },
  { type: 'INTF', name: 'ZIF_ABGAGT_CI_CF_STATE', file: 'src/zif_abgagt_ci_cf_state.intf.abap' },
  { type: 'TABL', name: 'ZABGAGT_CI_CF_ST', file: 'src/zabgagt_ci_cf_st.tabl.xml' }
];
const EDITOR = 'ZCL_ABGAGT_CI_CF_EDIT';
const PACKAGE = '$ABGAGT_CF_TEST';
const SCENARIOS = [
  'unchanged source and canonical TABL pull cleanly twice',
  'Git-only changes update active source and checkpoints',
  'SAP-only change aborts without overwrite or checkpoint change',
  'Git and SAP changes abort as SYSTEM_EDIT and preserve both state and checkpoint',
  'explicit owned-fixture ignore installs Git and subsequent normal pull is clean',
  'mixed INTF success and CLAS failure checkpoint only successful objects'
];
const CLEANUP = 'finally restores only owned conflict fixtures';
const get = (data, key) => data?.[key] ?? data?.[key.toUpperCase()];
function runAgent(bin, cwd, command, args) {
  let output, exitCode = 0;
  try { output = execFileSync(process.execPath, [bin, command, ...args, '--json'], { cwd, encoding: 'utf8', stdio: ['pipe', 'pipe', 'pipe'], timeout: 180000 }); }
  catch (error) { output = String(error.stdout || error.stderr || ''); exitCode = error.status || 1; }
  let data;
  try { data = JSON.parse(output); } catch { /* Malformed output is never success or absence. */ }
  return { output, data, exitCode };
}
function requireSuccess(result) {
  if (result.exitCode || ![true, 'X'].includes(get(result.data, 'success'))) {
    const details = [get(result.data, 'code'), get(result.data, 'error'), get(result.data, 'message'),
      ...(get(result.data, 'failed_objects') || []).map(item => [get(item, 'obj_name'), get(item, 'error')].filter(Boolean).join(': '))]
      .filter(value => typeof value === 'string' && value.trim()).map(diagnostic).join('; ');
    throw new Error(`CLI exit ${result.exitCode}: ${details || diagnostic(result.output || 'Missing successful JSON result')}`);
  }
  return result.data;
}
function runConflictTests(repoRoot, { printSubHeader, printInfo, printSuccess, printError }) {
  printSubHeader('Running Real Pull Conflict Scenarios');
  const started = Date.now(), results = [], bin = path.join(repoRoot, 'bin', 'abapgit-agent');
  const url = getTestRepoUrl('conflict');
  let workspace, ownsFixtures = false;
  const check = (value, message) => { if (!value) throw new Error(message); };
  const test = (name, action) => {
    try { const evidence = action(); results.push({ name, passed: true, ...(evidence ? { evidence } : {}) }); printSuccess(name); return true; }
    catch (error) { results.push({ name, passed: false, error: diagnostic(error.message) }); printError(`${name}: ${diagnostic(error.message)}`); return false; }
  };
  try {
    check(typeof url === 'string' && url.trim(), 'Configure testRepos.conflict in .abapGitAgent (Jenkins managed job configuration in CI)');
    workspace = fs.mkdtempSync(path.join(os.tmpdir(), 'abgagt-conflict-run-'));
    const config = JSON.parse(fs.readFileSync(path.join(repoRoot, '.abapGitAgent'), 'utf8'));
    config.package = PACKAGE; config.folder = '/src/';
    fs.writeFileSync(path.join(workspace, '.abapGitAgent'), JSON.stringify(config), { mode: 0o600 });
    // Preserve project safeguards; only connection/repository context is isolated.
    const policy = path.join(repoRoot, '.abapgit-agent.json');
    if (fs.existsSync(policy)) fs.writeFileSync(path.join(workspace, '.abapgit-agent.json'), fs.readFileSync(policy), { mode: 0o600 });
    const agent = (command, args) => runAgent(bin, workspace, command, args);
    const identity = item => `${get(item, 'obj_type')}/${get(item, 'obj_name')}`;
    const view = object => {
      const data = requireSuccess(agent('view', ['--objects', object.name, '--type', object.type, ...(object.type === 'CLAS' ? ['--full'] : [])]));
      const found = get(data, 'objects')?.find(item => get(item, 'name') === object.name);
      check(found && !get(found, 'not_found') && !get(found, 'error'), `Missing/failed fixture ${object.name}`);
      return found;
    };
    const source = object => {
      const objectView = view(object);
      if (object.type === 'INTF') { const value = get(objectView, 'source'); check(typeof value === 'string', 'Missing interface source'); return value; }
      const sections = get(objectView, 'sections'); check(Array.isArray(sections), 'Missing class method sections');
      const method = sections.find(item => get(item, 'method_name')?.toUpperCase() === 'GET_VERSION');
      const lines = get(method, 'lines'); check(Array.isArray(lines), 'Missing GET_VERSION method'); return lines.join('\n');
    };
    const assertVersion = (object, version) => check(source(object).includes(`\`${version}\``), `Wrong active ${object.name} content; expected ${version}`);
    const checkpoint = object => {
      const data = requireSuccess(agent('preview', ['--objects', 'ZABGAGT_OBJ_META', '--where', `OBJ_TYPE = '${object.type}' AND OBJ_NAME = '${object.name}'`, '--limit', '2']));
      const found = get(data, 'objects')?.find(item => get(item, 'name') === 'ZABGAGT_OBJ_META');
      const raw = get(found, 'rows'); const rows = typeof raw === 'string' ? JSON.parse(raw) : raw;
      check(Array.isArray(rows) && rows.length === 1, `Expected one checkpoint for ${object.name}`);
      const row = rows[0];
      check(String(get(row, 'obj_type')).trim() === object.type && String(get(row, 'obj_name')).trim() === object.name, 'Checkpoint identity mismatch');
      check(/^[0-9A-F]{40}$/i.test(String(get(row, 'last_git_sha'))), 'Invalid checkpoint fingerprint');
      return row;
    };
    const pull = (ref, objects = OBJECTS, ignore = false) => {
      const result = agent('pull', ['--url', url, '--branch', ref, '--files', objects.map(item => item.file).join(','), '--conflict-mode', ignore ? 'ignore' : 'abort']);
      check(result.data && Array.isArray(get(result.data, 'activated_objects')) && Array.isArray(get(result.data, 'failed_objects')), 'Missing structured pull outcome');
      return result;
    };
    const cleanPull = (ref, objects = OBJECTS, ignore = false) => {
      const data = requireSuccess(pull(ref, objects, ignore));
      check(!get(data, 'conflict_count') && !get(data, 'failed_count'), 'Pull reported conflicts/failures'); return data;
    };
    const assertConflict = (result, type) => {
      const count = get(result.data, 'conflict_count');
      const report = String(get(result.data, 'conflict_report') || '');
      const detail = `CLI exit ${result.exitCode}, conflicts ${String(count)} (${typeof count}), activated ${get(result.data, 'activated_objects').length}; ${report || get(result.data, 'error') || get(result.data, 'message') || 'No conflict report'}`;
      check(result.exitCode !== 0 && count === 1 && report.includes(type), `Expected ${type}; ${diagnostic(detail)}`);
    };
    const systemEdit = () => {
      const before = checkpoint(OBJECTS[0]);
      const data = agent('run', ['--class', EDITOR]); requireSuccess(data);
      check(JSON.stringify(data.data).includes('CF_EDIT_OK'), 'Fixture editor did not confirm its scoped edit');
      const editorOutput = String(get(data.data, 'output') || '');
      printInfo(`Fixture editor class-source API: ${editorOutput.includes('CF_EDIT_API_SAVED') ? 'saved; active source checked in new request' : editorOutput.includes('CF_EDIT_SERIALIZED_LOCAL:X') ? 'LOCAL' : editorOutput.includes('CF_EDIT_SERIALIZED_LOCAL:') ? 'not LOCAL' : 'unavailable'}`);
      assertVersion(OBJECTS[0], 'LOCAL');
      check(JSON.stringify(checkpoint(OBJECTS[0])) === JSON.stringify(before), 'SAP edit unexpectedly changed checkpoint');
    };
    printInfo('Only three named fixtures in the dedicated conflict repository; SAP edit helper changes one method and never checkpoints.');
    // Installation is separate: never overwrite an unknown existing object during setup.
    for (const object of [...OBJECTS, { type: 'CLAS', name: EDITOR }]) {
      const current = view(object);
      const catalog = requireSuccess(agent('preview', ['--objects', 'TADIR', '--where', `PGMID = 'R3TR' AND OBJECT = '${object.type}' AND OBJ_NAME = '${object.name}'`, '--limit', '2']));
      const raw = get(get(catalog, 'objects')?.find(item => get(item, 'name') === 'TADIR'), 'rows');
      const rows = typeof raw === 'string' ? JSON.parse(raw) : raw;
      check(Array.isArray(rows) && rows.length === 1 && String(get(rows[0], 'devclass')).trim() === PACKAGE, `Unexpected fixture package for ${object.name}`);
      if (object.name === EDITOR) check([OBJECTS[0].name, PACKAGE, 'GET_VERSION', 'CF_COMMAND_FIXTURE', 'CF_EDIT_OK'].every(marker => JSON.stringify(current).includes(marker)), 'Unrecognised fixture editor source');
      if (object.type !== 'TABL' && object.name !== EDITOR) check(source(object).includes('CF_COMMAND_FIXTURE') && /`(?:BASE|GIT|PARTIAL|LOCAL)`/.test(source(object)), `Unrecognised fixture content for ${object.name}`);
    }
    const table = get(view(OBJECTS[2]), 'components');
    check(JSON.stringify(table?.map(item => [get(item, 'field'), get(item, 'key'), get(item, 'type'), get(item, 'length')])) === JSON.stringify([['MANDT', true, 'CLNT', 3], ['KEY_FIELD', true, 'CHAR', 10], ['VALUE_FIELD', false, 'CHAR', 50]]), 'Unexpected canonical TABL fixture schema');
    ownsFixtures = true;
    cleanPull(REFS.base, OBJECTS, true); // Explicit, owned-fixture baseline reset only.
    let healthy = test(SCENARIOS[0], () => {
      const before = OBJECTS.map(checkpoint); cleanPull(REFS.base); cleanPull(REFS.base);
      for (let i = 0; i < OBJECTS.length; i++) check(get(checkpoint(OBJECTS[i]), 'last_git_sha') === get(before[i], 'last_git_sha'), 'Unchanged content changed fingerprint');
      assertVersion(OBJECTS[0], 'BASE'); assertVersion(OBJECTS[1], 'BASE');
    });
    if (healthy) healthy = test(SCENARIOS[1], () => {
      const before = OBJECTS.slice(0, 2).map(checkpoint); cleanPull(REFS.git); cleanPull(REFS.git);
      for (let i = 0; i < 2; i++) { assertVersion(OBJECTS[i], 'GIT'); check(get(checkpoint(OBJECTS[i]), 'last_git_sha') !== get(before[i], 'last_git_sha'), 'Git change not checkpointed'); }
    });
    if (healthy) healthy = test(SCENARIOS[2], () => {
      cleanPull(REFS.base); systemEdit(); const before = checkpoint(OBJECTS[0]); const result = pull(REFS.base, [OBJECTS[0]]);
      assertConflict(result, 'LOCAL_EDIT');
      check(get(result.data, 'activated_objects').length === 0, 'Aborted pull activated an object'); assertVersion(OBJECTS[0], 'LOCAL');
      check(JSON.stringify(checkpoint(OBJECTS[0])) === JSON.stringify(before), 'Abort changed checkpoint');
    });
    if (healthy) healthy = test(SCENARIOS[3], () => {
      const before = checkpoint(OBJECTS[0]); const result = pull(REFS.git, [OBJECTS[0]]);
      assertConflict(result, 'SYSTEM_EDIT');
      check(get(result.data, 'activated_objects').length === 0, 'Aborted pull activated an object'); assertVersion(OBJECTS[0], 'LOCAL');
      check(JSON.stringify(checkpoint(OBJECTS[0])) === JSON.stringify(before), 'Abort changed checkpoint');
    });
    if (healthy) healthy = test(SCENARIOS[4], () => {
      cleanPull(REFS.git, [OBJECTS[0]], true); assertVersion(OBJECTS[0], 'GIT'); cleanPull(REFS.git, [OBJECTS[0]]);
    });
    if (healthy) test(SCENARIOS[5], () => {
      cleanPull(REFS.base); const before = OBJECTS.slice(0, 2).map(checkpoint); const result = pull(REFS.partial, OBJECTS.slice(0, 2));
      check(result.exitCode !== 0 && get(result.data, 'conflict_count') === 0, 'Expected activation failure, not pre-import conflict');
      check(get(result.data, 'activated_objects').map(identity).includes('INTF/ZIF_ABGAGT_CI_CF_STATE') && get(result.data, 'failed_objects').map(identity).includes('CLAS/ZCL_ABGAGT_CI_CF_STATE'), 'Fixture did not produce a real partial activation');
      assertVersion(OBJECTS[1], 'PARTIAL'); check(get(checkpoint(OBJECTS[1]), 'last_git_sha') !== get(before[1], 'last_git_sha'), 'Successful INTF checkpoint not advanced');
      check(JSON.stringify(checkpoint(OBJECTS[0])) === JSON.stringify(before[0]), 'Failed CLAS checkpoint changed');
      const repeat = pull(REFS.partial, OBJECTS.slice(0, 2)); check(repeat.exitCode !== 0 && get(repeat.data, 'conflict_count') === 0, 'Repeated partial pull falsely conflicted');
      const successfulCheckpoint = checkpoint(OBJECTS[1]);
      const repair = pull(REFS.git, OBJECTS.slice(0, 2));
      check(repair.exitCode !== 0 && get(repair.data, 'conflict_count') === 1 && get(repair.data, 'activated_objects').length === 0 && JSON.stringify(repair.data).includes('SYSTEM_EDIT') && JSON.stringify(repair.data).includes(OBJECTS[0].name), 'Failed class source must remain protected during repair');
      check(JSON.stringify(checkpoint(OBJECTS[0])) === JSON.stringify(before[0]) && JSON.stringify(checkpoint(OBJECTS[1])) === JSON.stringify(successfulCheckpoint), 'Aborted repair changed checkpoints');
      // SAP retains attempted failed-class source; override only this owned fixture after verifying the conflict.
      cleanPull(REFS.git, [OBJECTS[0]], true); cleanPull(REFS.git, [OBJECTS[1]]);
      assertVersion(OBJECTS[0], 'GIT'); assertVersion(OBJECTS[1], 'GIT'); cleanPull(REFS.git);
      return { activated: get(result.data, 'activated_objects').map(identity), failed: get(result.data, 'failed_objects').map(identity), repeatedPartialConflicts: get(repeat.data, 'conflict_count'), repairConflicts: get(repair.data, 'conflict_count'), failedClassCheckpointPreserved: true, successfulInterfaceCheckpointAdvanced: true };
    });
  } catch (error) { results.push({ name: 'fixture setup', passed: false, error: diagnostic(error.message) }); printError(diagnostic(error.message)); }
  finally {
    for (const name of SCENARIOS) {
      if (!results.some(result => result.name === name)) results.push({ name, passed: false, blocked: true, reason: 'Fixture setup or an earlier scenario failed' });
    }
    try {
      if (workspace && ownsFixtures) test(CLEANUP, () => {
        const result = runAgent(bin, workspace, 'pull', ['--url', url, '--branch', REFS.base, '--files', OBJECTS.map(item => item.file).join(','), '--conflict-mode', 'ignore']);
        const data = requireSuccess(result); check(!get(data, 'failed_count') && !get(data, 'conflict_count'), 'Fixture cleanup failed');
      });
      else results.push({ name: CLEANUP, passed: false, blocked: true, reason: 'Fixture ownership not verified; no reset attempted' });
    } finally { if (workspace) fs.rmSync(workspace, { recursive: true, force: true }); }
  }
  const passedCount = results.filter(item => item.passed).length;
  return { success: results.length === 7 && passedCount === 7, results, passedCount, totalCount: results.length, duration: ((Date.now() - started) / 1000).toFixed(1) };
}
module.exports = { runConflictTests, REFS, OBJECTS, EDITOR, PACKAGE };
