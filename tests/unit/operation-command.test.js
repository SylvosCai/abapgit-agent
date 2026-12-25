jest.mock('../../src/utils/transport-selector', () => ({ selectTransport: jest.fn(), _getTransportHookConfig: jest.fn() }));
const selector = require('../../src/utils/transport-selector');
const command = require('../../src/commands/operation');
const DateTimeFormat = Intl.DateTimeFormat;
const id = '8ce3444a-0207-4b38-985f-04c22db1f133';
const other = '8ce3444a-0207-4b38-985f-04c22db1f134';
const path = '/sap/bc/z_abapgit_agent/operation';
const capabilities = { success: true, protocol_version: 2, actions: ['list', 'show', 'recover', 'housekeeping'], supported_commands: [{ command: 'customize', operations: ['set', 'delete'] }] };
const applied = { success: true, operation_id: id, status: 'APPLIED', command: 'customize', operation: 'delete', target_summary: 'ZCFG', item_count: 2, item_ids: ['01', '02'], recovered_item_ids: [], backup_state: 'AVAILABLE', recovery_options: { subset_supported: true, transport_kind: 'customizing', transport_required: true, local_change_allowed: true } };
const recovered = { ...applied, status: 'RECOVERED', recovered_item_ids: ['01', '02'] };
const historyItem = { operation_id: id, command: 'customize', operation: 'delete', object_type: 'TABU', object_name: 'ZCFG', description: 'Reason', status: 'APPLIED', item_count: 2, applied_at: '2026-12-22T10:00:00Z', backup_state: 'AVAILABLE', recover_until: '2027-03-22T10:00:00Z' };

describe('direct recovery and recorded history', () => {
  let http, context, output, oldTransport;
  beforeEach(() => {
    jest.resetAllMocks(); process.exitCode = undefined; oldTransport = process.env.ABAP_TRANSPORT; delete process.env.ABAP_TRANSPORT;
    jest.spyOn(Intl, 'DateTimeFormat').mockImplementation((locale, options) => new DateTimeFormat(locale, { ...options, timeZone: 'UTC' }));
    output = jest.spyOn(console, 'log').mockImplementation(() => {}); jest.spyOn(console, 'error').mockImplementation(() => {});
    http = { get: jest.fn().mockResolvedValue(capabilities), fetchCsrfToken: jest.fn().mockResolvedValue('token'), post: jest.fn().mockResolvedValue(applied) };
    context = { loadConfig: jest.fn().mockReturnValue({}), AbapHttp: jest.fn(() => http), getTransport: jest.fn(), getTransportSettings: jest.fn() };
  });
  afterEach(() => { jest.restoreAllMocks(); process.exitCode = undefined; if (oldTransport === undefined) delete process.env.ABAP_TRANSPORT; else process.env.ABAP_TRANSPORT = oldTransport; });
  const result = () => JSON.parse(output.mock.calls[0][0]);
  const human = () => output.mock.calls.flat().join('\n');
  test.each([['--help'], ['recover', '-h']].map(args => [args]))('help bypasses all access %j', async args => { await command.execute(args, context); expect(context.loadConfig).not.toHaveBeenCalled(); expect(http.get).not.toHaveBeenCalled(); expect(output.mock.calls[0][0]).toContain('no separate prepare or commit'); });
  test.each([
    [], ['approve'], ['commit', '--id', id], ['prepare_restore', '--id', id], ['restore', '--id', id], ['show'], ['show', '--id', 'bad'], ['show', '--id', `${id}\n`], ['show', '--id', id, 'extra'], ['show', '--id', id, '--items', '01'], ['recover', '--id', id, '--reviewed'], ['recover', '--id', id, '--notes', 'Reason'], ['recover', '--id', id, '--items'], ['recover', '--id', id, '--items', '01', '01'], ['recover', '--id', id, '--items', ' '], ['recover', '--id', id, '--items', '01\n'], ['recover', '--id', id, '--transport', 'DEVK900001', '--no-transport'], ['recover', '--id', id, '--transport', 'DEVK900001\n'], ['housekeeping', '--execute', '--dry-run'], ['housekeeping', '--id', id], ['show', '--id', id, '--id', id], ['recover', '--id', id, '--yes'], ['housekeeping', '--json', '--json'], ['list'], ['list', '--table', 'ZCFG'], ['list', '--object-type', 'TABLE'], ['list', '--object-type', 'TABU\n'], ['list', '--object-name', ' ZCFG'], ['list', '--object-name', 'ZCFG\n'], ['list', '--object-name', 'Z'.repeat(121)], ['list', '--object-type', 'TABU', '--limit', '0'], ['list', '--object-type', 'TABU', '--limit', '101'], ['list', '--object-type', 'TABU', '--limit', '1.5'], ['list', '--object-type', 'TABU', '--limit', '20\n'], ['list', '--object-type', 'TABU', '--before', 'bad']
  ].map(args => [args]))('rejects invalid input before configuration %j', async args => { await command.execute([...args, ...(args.includes('--json') ? [] : ['--json'])], context); expect(result()).toMatchObject({ success: false, code: 'INVALID_REQUEST' }); expect(http.get).not.toHaveBeenCalled(); expect(http.post).not.toHaveBeenCalled(); expect(process.exitCode).toBe(1); });
  test.each([null, {}, { ...capabilities, protocol_version: 1 }, { ...capabilities, success: false }, { ...capabilities, actions: ['show'] }, { ...capabilities, actions: ['list', 'show', 'restore', 'housekeeping'] }, { ...capabilities, supported_commands: [{}] }])('old or invalid backend cannot receive POST %j', async data => { http.get.mockResolvedValue(data); await command.execute(['show', '--id', id, '--json'], context); expect(result().code).toBe('UNSUPPORTED_OPERATION'); expect(http.post).not.toHaveBeenCalled(); expect(http.fetchCsrfToken).not.toHaveBeenCalled(); });
  test('show sends only the ID and preview flag', async () => { await command.execute(['show', '--id', id.toUpperCase(), '--json'], context); expect(http.post).toHaveBeenCalledWith(path, { action: 'show', operation_id: id, include_preview: false }, { csrfToken: 'token' }); expect(result().success).toBe(true); });
  test('normal output suppresses accidentally included notes and snapshots', async () => { http.post.mockResolvedValue({ ...applied, notes: 'PRIVATE', preview: { data_json: 'SECRET' }, payload_json: 'SECRET', receipt_json: 'SECRET' }); await command.execute(['show', '--id', id, '--json'], context); expect(JSON.stringify(result())).not.toMatch(/PRIVATE|SECRET/); });
  test('explicit preview includes all items but suppresses legacy notes', async () => { const data = { items: [{ item_id: '01', before: ' leading ' }, { item_id: '02', after: '\u001btext' }] }; http.post.mockResolvedValue({ ...applied, notes: 'PRIVATE\nreason', preview: { view_type: 'table_rows', view_version: 1, data_json: JSON.stringify(data) } }); await command.execute(['show', '--id', id, '--preview', '--json'], context); expect(result().preview.data).toEqual(data); expect(result().notes).toBeUndefined(); expect(JSON.stringify(result())).not.toContain('PRIVATE'); expect(output.mock.calls[0][0]).not.toContain('\u001b'); });
  test.each([{}, { items: [{ item_id: '01' }] }, { items: [{ item_id: '01' }, { item_id: '01' }] }, { items: [{ item_id: '01' }, { item_id: '99' }] }, { items: [{ item_id: '01' }, { item_id: 2 }] }])('rejects partial or corrupt preview %j', async data => { http.post.mockResolvedValue({ ...applied, preview: { view_type: 'table_rows', view_version: 1, data_json: JSON.stringify(data) } }); await command.execute(['show', '--id', id, '--preview', '--json'], context); expect(result().code).toBe('INTEGRITY_ERROR'); expect(result().preview).toBeUndefined(); });
  test('unknown renderer fails closed', async () => { http.post.mockResolvedValue({ ...applied, preview: { view_type: 'unknown', view_version: 1, data_json: '{}' } }); await command.execute(['show', '--id', id, '--preview', '--json'], context); expect(result().code).toBe('UNSUPPORTED_OPERATION'); });
  test('recover directly reverses the original ID with no preparation or commit', async () => { http.post.mockResolvedValueOnce(applied).mockResolvedValueOnce(recovered); await command.execute(['recover', '--id', id, '--items', '01', '02', '--transport', 'DEVK900002', '--json'], context); expect(http.post.mock.calls[1][1]).toEqual({ action: 'recover', operation_id: id, item_ids: ['01', '02'], no_transport: false, transport: 'DEVK900002' }); expect(result()).toEqual(recovered); expect(output).toHaveBeenCalledTimes(1); expect(http.post).toHaveBeenCalledTimes(2); });
  test('partial recovery can remain APPLIED with a recovered-item receipt', async () => { http.post.mockResolvedValueOnce(applied).mockResolvedValueOnce({ ...applied, recovered_item_ids: ['01'] }); await command.execute(['recover', '--id', id, '--items', '01', '--no-transport', '--json'], context); expect(result()).toEqual({ ...applied, recovered_item_ids: ['01'] }); });
  test('already recovered items can be retried without transport or snapshot', async () => { http.post.mockResolvedValue({ ...recovered, backup_state: 'PURGED', recovery_options: undefined }); await command.execute(['recover', '--id', id, '--json'], context); expect(result().success).toBe(true); expect(selector.selectTransport).not.toHaveBeenCalled(); expect(http.post.mock.calls[1][1]).toEqual({ action: 'recover', operation_id: id, no_transport: false }); });
  test.each(['EXPIRED', 'PURGED'])('unrecovered %s snapshot cannot be recovered', async backup_state => { http.post.mockResolvedValue({ ...applied, backup_state }); await command.execute(['recover', '--id', id, '--no-transport', '--json'], context); expect(result().code).toBe(`RECOVERY_${backup_state}`); expect(http.post).toHaveBeenCalledTimes(1); });
  test.each([{ operation_id: other }, { status: 'PREPARED' }, { recovery_options: undefined }, { recovery_options: { ...applied.recovery_options, subset_supported: false } }, { recovery_options: { ...applied.recovery_options, local_change_allowed: false } }])('invalid source prevents recover %j', async patch => { http.post.mockResolvedValue({ ...applied, ...patch }); await command.execute(['recover', '--id', id, '--items', '01', '--no-transport', '--json'], context); expect(result().success).toBe(false); expect(http.post).toHaveBeenCalledTimes(1); });
  test.each(['customizing', 'workbench'])('new %s transport is resolved, never inherited', async transport_kind => { http.post.mockResolvedValueOnce({ ...applied, receipt: { transport: 'OLDK900001' }, recovery_options: { ...applied.recovery_options, transport_kind } }).mockResolvedValueOnce(recovered); selector._getTransportHookConfig.mockReturnValue({ hook: 'hook.js' }); selector.selectTransport.mockResolvedValue('DEVK900002'); await command.execute(['recover', '--id', id, '--json'], context); expect(selector.selectTransport.mock.calls[0][5]).toBe(transport_kind); expect(selector.selectTransport.mock.calls[0][6]).toEqual({ existingOnly: true }); expect(http.post.mock.calls[1][1].transport).toBe('DEVK900002'); });
  test('local recovery skips all transport resolution', async () => { http.post.mockResolvedValueOnce(applied).mockResolvedValueOnce(recovered); await command.execute(['recover', '--id', id, '--no-transport', '--json'], context); expect(context.getTransport).not.toHaveBeenCalled(); expect(selector.selectTransport).not.toHaveBeenCalled(); expect(result().success).toBe(true); });
  test('missing required transport never becomes local silently', async () => { await command.execute(['recover', '--id', id, '--json'], context); expect(result().success).toBe(false); expect(http.post).toHaveBeenCalledTimes(1); });
  test('lost recover response preserves ID and uncertainty, without retry', async () => { http.post.mockResolvedValueOnce(applied).mockRejectedValueOnce(new Error('network lost')); await command.execute(['recover', '--id', id, '--no-transport', '--json'], context); expect(result()).toMatchObject({ success: false, operation_id: id, status: 'UNCERTAIN' }); expect(http.post).toHaveBeenCalledTimes(2); });
  test('backend conflict keeps the exact JSON error and is not falsely marked uncertain', async () => { const response = { success: false, code: 'RECOVERY_CONFLICT', error: 'Changed', operation_id: id }; http.post.mockResolvedValueOnce(applied).mockResolvedValueOnce(response); await command.execute(['recover', '--id', id, '--no-transport', '--json'], context); expect(result()).toEqual(response); expect(output).toHaveBeenCalledTimes(1); expect(process.exitCode).toBe(1); });
  test.each([{ operation_id: other }, { status: 'PREPARED' }, { recovered_item_ids: [] }])('invalid recovery outcome fails %j', async patch => { http.post.mockResolvedValueOnce(applied).mockResolvedValueOnce({ ...recovered, ...patch }); await command.execute(['recover', '--id', id, '--no-transport', '--json'], context); expect(result().success).toBe(false); });
  test.each([[], ['--dry-run'], ['--execute']].map(flags => [flags]))('housekeeping defaults to dry run and keeps exact JSON counts %j', async flags => { const dry_run = !flags.includes('--execute'); const response = { success: true, dry_run, eligible: 2, purged: dry_run ? 0 : 2, skipped: 1, failed: 0 }; http.post.mockResolvedValue(response); await command.execute(['housekeeping', ...flags, '--json'], context); expect(http.post.mock.calls[0][1]).toEqual({ action: 'housekeeping', dry_run }); expect(result()).toEqual(response); expect(output).toHaveBeenCalledTimes(1); });
  test('failed housekeeping count cannot claim success', async () => { http.post.mockResolvedValue({ success: true, dry_run: false, eligible: 2, purged: 1, skipped: 0, failed: 1 }); await command.execute(['housekeeping', '--execute', '--json'], context); expect(result().success).toBe(false); });
  test('history sends both normalized filters and strips all raw data', async () => { http.post.mockResolvedValue({ success: true, object_type: 'TABU', object_name: 'ZCFG', items: [{ ...historyItem, notes: 'PRIVATE', payload_json: 'PRIVATE', before: 'PRIVATE' }], next_before: id }); await command.execute(['list', '--object-type', 'tabu', '--object-name', 'zcfg', '--limit', '1', '--before', other.toUpperCase(), '--json'], context); expect(http.post.mock.calls[0][1]).toEqual({ action: 'list', object_type: 'TABU', object_name: 'ZCFG', limit: 1, before_id: other }); expect(result()).toEqual({ success: true, object_type: 'TABU', object_name: 'ZCFG', items: [historyItem], next_before: id }); });
  test.each([{ flags: ['--object-type', 'TABU'], filters: { object_type: 'TABU' }, root: { object_type: 'TABU', object_name: '' }, second: { object_type: 'TABU', object_name: 'OTHER_NAME' } }, { flags: ['--object-name', 'ZCFG'], filters: { object_name: 'ZCFG' }, root: { object_type: '', object_name: 'ZCFG' }, second: { object_type: 'CLAS', object_name: 'ZCFG' } }])('either filter retains actual item identities %j', async ({ flags, filters, root, second }) => { const items = [historyItem, { ...historyItem, operation_id: other, ...second }]; http.post.mockResolvedValue({ success: true, ...root, items, next_before: other }); await command.execute(['list', ...flags, '--json'], context); expect(http.post.mock.calls[0][1]).toEqual({ action: 'list', ...filters, limit: 20 }); expect(result().items).toEqual(items); });
  test('history requires applied_at, not the removed creation timestamp', async () => {
    const { applied_at, ...legacy } = historyItem;
    http.post.mockResolvedValue({ success: true, object_type: 'TABU', object_name: 'ZCFG', items: [{ ...legacy, created_at: applied_at }], next_before: '' });
    await command.execute(['list', '--object-type', 'TABU', '--object-name', 'ZCFG', '--json'], context);
    expect(result().success).toBe(false);
  });
  test.each([{ object_name: 'OTHER' }, { object_type: 'TABL' }, { items: null }, { items: [{ ...historyItem, object_name: 'OTHER' }] }, { items: [{ ...historyItem, object_type: 'TABL' }] }, { items: [historyItem, historyItem] }, { items: [{ ...historyItem, operation_id: 'bad' }] }, { items: [{ ...historyItem, applied_at: 'bad' }] }, { next_before: other }])('rejects corrupt or cross-object history %j', async patch => { http.post.mockResolvedValue({ success: true, object_type: 'TABU', object_name: 'ZCFG', items: [historyItem], next_before: '', ...patch }); await command.execute(['list', '--object-type', 'TABU', '--object-name', 'ZCFG', '--json'], context); expect(result().success).toBe(false); });
  test('human history uses labelled blocks with full IDs and actual targets', async () => {
    http.post.mockResolvedValue({ success: true, object_type: 'TABU', object_name: '', items: [historyItem, { ...historyItem, operation_id: other, object_name: 'ZOTHER', operation: 'set', description: '', status: 'RECOVERED', item_count: 1, applied_at: '2026-12-21T12:15:00+02:00', backup_state: 'PURGED' }], next_before: other });
    await command.execute(['list', '--object-type', 'tabu', '--limit', '2'], context);
    expect(human()).toBe(`📋 Recorded operations (2 shown)
   Filter: type=TABU
   Order: newest applied first

1. TABU ZCFG — customize delete
   Description: Reason
   ID: ${id}
   Applied: 2026-12-22 10:00:00 UTC
   Status: APPLIED  Items: 2  Backup: AVAILABLE

2. TABU ZOTHER — customize set
   Description: —
   ID: ${other}
   Applied: 2026-12-21 10:15:00 UTC
   Status: RECOVERED  Items: 1  Backup: PURGED

Next page:
   abapgit-agent operation list --object-type TABU --limit 2 --before ${other}`);
    expect(human()).not.toContain('Recovered item');
  });
  test('human history preserves full long values for terminal wrapping', async () => {
    const name = 'Z'.repeat(120), description = 'long description '.repeat(10);
    http.post.mockResolvedValue({ success: true, object_type: 'TABU', object_name: '', items: [{ ...historyItem, object_name: name, description }], next_before: null });
    await command.execute(['list', '--object-type', 'TABU'], context);
    expect(human()).toContain(`TABU ${name} — customize delete`);
    expect(human()).toContain(`Description: ${description}`);
    expect(human()).toContain(`ID: ${id}`);
    expect(human()).not.toContain('Next page:');
  });
  test('human history escapes controls and preserves exact cursor filters', async () => {
    http.post.mockResolvedValue({ success: true, object_type: '', object_name: 'ZCFG', items: [{ ...historyItem, description: 'text\u001b[31m\n\u007f\u009b\u2028\u2029' }], next_before: id });
    await command.execute(['list', '--object-name', 'ZCFG'], context);
    expect(human()).not.toMatch(/[\x00-\x09\x0b-\x1f\x7f-\x9f\u2028\u2029]/);
    expect(human()).toContain('Description: text\\u001b[31m\\n\\u007f\\u009b\\u2028\\u2029');
    expect(human()).toContain('Filter: name=ZCFG');
    expect(human()).toContain(`operation list --object-name 'ZCFG' --limit 20 --before ${id}`);
  });
  test.each(["Z'CFG", 'Z"\\$(NOT_A_COMMAND);*', 'Z\u009bCFG', 'Z\u2028CFG'])('cursor hint safely round-trips the exact shell filter %j', async name => {
    http.post.mockResolvedValue({ success: true, object_type: '', object_name: name, items: [{ ...historyItem, object_name: name }], next_before: id });
    await command.execute(['list', '--object-name', name, '--limit', '1'], context);
    const hint = human().split('   abapgit-agent operation list ')[1];
    const actual = require('child_process').execFileSync('/bin/sh', ['-c', `set -- ${hint}; printf '%s' "$2"`], { encoding: 'utf8' });
    expect(actual).toBe(name);
    expect(hint).toContain(`--limit 1 --before ${id}`);
    expect(human()).not.toMatch(/[\x7f-\x9f\u2028\u2029]/);
  });
  test.each([
    { flags: ['--object-type', 'TABU'], object_type: 'TABU', object_name: '', label: 'type=TABU' },
    { flags: ['--object-name', 'ZCFG'], object_type: '', object_name: 'ZCFG', label: 'name=ZCFG' },
    { flags: ['--object-type', 'TABU', '--object-name', 'ZCFG'], object_type: 'TABU', object_name: 'ZCFG', label: 'TABU ZCFG' }
  ])('empty human history is successful and has no continuation %j', async ({ flags, object_type, object_name, label }) => {
    http.post.mockResolvedValue({ success: true, object_type, object_name, items: [], next_before: null });
    await command.execute(['list', ...flags, '--before', other], context);
    expect(human()).toBe(`📋 Recorded operations (0 shown)\n   Filter: ${label}\n\nNo recorded operations found for these filters.`);
    expect(process.exitCode).toBeUndefined();
  });
  test('empty JSON history retains the existing response contract', async () => {
    http.post.mockResolvedValue({ success: true, object_type: '', object_name: 'ZCFG', items: [], next_before: '' });
    await command.execute(['list', '--object-name', 'ZCFG', '--before', other, '--json'], context);
    expect(result()).toEqual({ success: true, object_type: '', object_name: 'ZCFG', items: [], next_before: null });
    expect(output).toHaveBeenCalledTimes(1);
    expect(process.exitCode).toBeUndefined();
  });
  test('both-filter cursor hints keep the page size and continuation numbering restarts', async () => {
    http.post.mockResolvedValueOnce({ success: true, object_type: 'TABU', object_name: 'ZCFG', items: [historyItem], next_before: id })
      .mockResolvedValueOnce({ success: true, object_type: 'TABU', object_name: 'ZCFG', items: [{ ...historyItem, operation_id: other }], next_before: null });
    await command.execute(['list', '--object-type', 'TABU', '--object-name', 'ZCFG', '--limit', '1'], context);
    expect(human()).toContain('Filter: TABU ZCFG');
    expect(human()).toContain(`operation list --object-type TABU --object-name 'ZCFG' --limit 1 --before ${id}`);
    output.mockClear();
    await command.execute(['list', '--object-type', 'TABU', '--object-name', 'ZCFG', '--limit', '1', '--before', id], context);
    expect(http.post.mock.calls[1][1]).toEqual({ action: 'list', object_type: 'TABU', object_name: 'ZCFG', limit: 1, before_id: id });
    expect(human()).toContain('Recorded operations (1 shown)');
    expect(human()).toContain(`1. TABU ZCFG — customize delete\n   Description: Reason\n   ID: ${other}`);
    expect(human()).not.toContain('Next page:');
  });
  test.each([
    ['UTC', '2026-12-22T10:00:00Z', '2026-12-22 10:00:00 UTC'],
    ['Asia/Shanghai', '2026-12-22T20:00:00Z', '2026-12-23 04:00:00 UTC+08:00'],
    ['Asia/Kathmandu', '2026-12-22T10:00:00Z', '2026-12-22 15:45:00 UTC+05:45'],
    ['America/New_York', '2026-12-22T02:00:00Z', '2026-12-21 21:00:00 UTC-05:00'],
    ['America/New_York', '2026-07-22T10:00:00Z', '2026-07-22 06:00:00 UTC-04:00'],
    ['Asia/Shanghai', '2026-12-22T10:00:00.123Z', '2026-12-22 18:00:00.123 UTC+08:00']
  ])('human timestamps use the process timezone %s at %s without changing JSON', (timezone, applied_at, expected) => {
    const item = { ...historyItem, description: '', applied_at, recover_until: applied_at };
    const source = { ...applied, description: '', applied_at, recover_until: applied_at };
    const text = require('child_process').execFileSync(process.execPath, ['-e', `
      const command = require('./src/commands/operation');
      const item = ${JSON.stringify(item)}, source = ${JSON.stringify(source)};
      const output = [];
      console.log = text => output.push(text);
      const http = { get: async () => (${JSON.stringify(capabilities)}), fetchCsrfToken: async () => 'token',
        post: async (_, payload) => payload.action === 'list'
          ? { success: true, object_type: 'TABU', object_name: '', items: [item], next_before: null } : source };
      const context = { loadConfig: () => ({}), AbapHttp: function () { return http; } };
      (async () => {
        const results = [];
        for (const args of [['list', '--object-type', 'TABU'], ['show', '--id', source.operation_id],
          ['list', '--object-type', 'TABU', '--json'], ['show', '--id', source.operation_id, '--json']]) {
          output.length = 0;
          await command.execute(args, context);
          results.push(output.join('\\n'));
        }
        process.stdout.write(JSON.stringify(results));
      })().catch(error => { console.error(error); process.exitCode = 1; });
    `], { cwd: require('path').resolve(__dirname, '../..'), env: { ...process.env, TZ: timezone }, encoding: 'utf8' });
    const [list, show, listJson, showJson] = JSON.parse(text);
    expect(list).toContain(`Applied: ${expected}`);
    expect(show).toContain(`Applied: ${expected}`);
    expect(show).toContain(`Recover until: ${expected}`);
    expect(list).toContain('Description: —');
    expect(show).toContain('Description: —');
    expect(JSON.parse(listJson).items).toEqual([item]);
    expect(JSON.parse(showJson)).toEqual(source);
  });
  test('human show labels actual metadata, local timestamps and stable item IDs', async () => {
    http.post.mockResolvedValue({ ...applied, target_kind: 'TABU', target_name: 'ZCFG', description: 'Remove obsolete settings', applied_at: '2026-12-22T12:00:00+02:00', recover_until: '2027-03-22T10:00:00Z' });
    await command.execute(['show', '--id', id], context);
    expect(human()).toBe(`📋 Recorded operation
   ID: ${id}
   Command: customize delete
   Target: TABU ZCFG
   Description: Remove obsolete settings
   Applied: 2026-12-22 10:00:00 UTC
   Status: APPLIED
   Items: 2  Item IDs: 01, 02
   Recovered item IDs: none
   Backup: AVAILABLE
   Recover until: 2027-03-22 10:00:00 UTC`);
  });
  test('human show omits missing optional fields and uses the target summary', async () => {
    http.post.mockResolvedValue({ success: true, operation_id: id, target_summary: 'ZCFG: 2 exact rows', status: 'APPLIED', item_count: 2, description: '', applied_at: null, recover_until: null });
    await command.execute(['show', '--id', id], context);
    expect(human()).toBe(`📋 Recorded operation\n   ID: ${id}\n   Target: ZCFG: 2 exact rows\n   Description: —\n   Status: APPLIED\n   Items: 2\n   Recover until: no automatic expiry`);
    expect(human()).not.toMatch(/undefined|Applied:|Command:|Item IDs:|Backup:/);
  });
  test('human show preserves unavailable item IDs, recovered IDs and backup status independently', async () => {
    const { item_ids, ...metadata } = recovered;
    http.post.mockResolvedValue({ ...metadata, backup_state: 'PURGED' });
    await command.execute(['show', '--id', id], context);
    expect(human()).toContain('Status: RECOVERED');
    expect(human()).toContain('Items: 2');
    expect(human()).not.toContain('Item IDs:');
    expect(human()).toContain('Recovered item IDs: 01, 02');
    expect(human()).toContain('Backup: PURGED');
    expect(human()).not.toContain('Recover until:');
  });
  test('human preview labels and preserves every snapshot item while escaping controls', async () => {
    const data = { items: [{ item_id: '01', before: ' leading \u001b\u009b' }, { item_id: '02', after: ' trailing ' }] };
    http.post.mockResolvedValue({ ...applied, notes: 'PRIVATE', payload_json: 'SECRET', receipt_json: 'SECRET', preview: { view_type: 'table_rows', view_version: 1, data_json: JSON.stringify(data) } });
    await command.execute(['show', '--id', id, '--preview'], context);
    const preview = JSON.parse(human().split('Snapshot:\n')[1]);
    expect(preview).toEqual({ view_type: 'table_rows', view_version: 1, data });
    expect(human()).not.toMatch(/PRIVATE|SECRET|[\x1b\x9b]/);
  });
  test('human show suppresses unsolicited snapshots and escapes metadata controls', async () => {
    http.post.mockResolvedValue({ ...applied, description: 'reason\n\u001b\u009b', target_kind: 'TABU', target_name: 'ZCFG\u009b', preview: { data_json: 'SECRET' }, payload_json: 'SECRET', notes: 'PRIVATE' });
    await command.execute(['show', '--id', id], context);
    expect(human()).toContain('Description: reason\\n\\u001b\\u009b');
    expect(human()).toContain('Target: TABU ZCFG\\u009b');
    expect(human()).not.toMatch(/SECRET|PRIVATE|Snapshot:|[\x1b\x9b]/);
  });
  test('show JSON keeps API timestamps, domain receipt and capabilities without human formatting', async () => {
    const response = { ...applied, target_kind: 'TABU', target_name: 'ZCFG', description: 'Reason\u009b', applied_at: '2026-12-22T12:00:00+02:00', recover_until: null, receipt: { affected_items: 2, no_transport: true } };
    http.post.mockResolvedValue({ ...response, preview: { data_json: 'SECRET' }, notes: 'PRIVATE', payload_json: 'SECRET', receipt_json: 'SECRET' });
    await command.execute(['show', '--id', id, '--json'], context);
    expect(result()).toEqual(response);
    expect(output).toHaveBeenCalledTimes(1);
  });
  test('human subset recovery retains its existing output and original applied time', async () => {
    const response = { ...applied, description: 'Reason', applied_at: historyItem.applied_at, target_summary: 'ZCFG: 2 exact rows', recovered_item_ids: ['01'], recover_until: historyItem.recover_until };
    http.post.mockResolvedValueOnce(applied).mockResolvedValueOnce(response);
    await command.execute(['recover', '--id', id, '--items', '01', '--no-transport'], context);
    expect(human()).toBe(`✅ APPLIED: ${id}\n   Target: ZCFG: 2 exact rows  Items: 2\n   Description: Reason\n   Recovery: AVAILABLE until 2027-03-22T10:00:00Z\n   Recovered items: 01`);
    expect(response.applied_at).toBe(historyItem.applied_at);
  });
  test.each([true, false])('human housekeeping preserves counts and dry-run semantics %j', async dry_run => {
    http.post.mockResolvedValue({ success: true, dry_run, eligible: 2, purged: dry_run ? 0 : 2, skipped: 1, failed: 0 });
    await command.execute(['housekeeping', ...(dry_run ? [] : ['--execute'])], context);
    expect(human()).toBe(`✅ Housekeeping${dry_run ? ' (dry run)' : ''}: eligible 2, purged ${dry_run ? 0 : 2}, skipped 1, failed 0`);
  });
  test('human errors remain nonzero, labelled and control-safe with the known ID', async () => {
    http.post.mockResolvedValue({ success: false, code: 'RECOVERY_CONFLICT', error: 'Changed\n\u001b\u009b', operation_id: id });
    await command.execute(['show', '--id', id], context);
    expect(console.error.mock.calls.flat().join('\n')).toBe(`❌ RECOVERY_CONFLICT: Changed\\n\\u001b\\u009b\n   Operation: ${id}`);
    expect(output).not.toHaveBeenCalled();
    expect(process.exitCode).toBe(1);
  });
});
