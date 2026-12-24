jest.mock('fs');
jest.mock('../../src/utils/transport-selector', () => ({ selectTransport: jest.fn(), _getTransportHookConfig: jest.fn() }));
const fs = require('fs');
const selector = require('../../src/utils/transport-selector');
const command = require('../../src/commands/customize');
const id = '8ce3444a-0207-4b38-985f-04c22db1f133';
const capabilities = { success: true, protocol_version: 2, actions: ['list', 'show', 'recover', 'housekeeping'], supported_commands: [{ command: 'customize', operations: ['set', 'delete'] }] };

describe('direct recorded customize changes', () => {
  let http, context, output, oldTransport;
  beforeEach(() => {
    jest.resetAllMocks(); process.exitCode = undefined;
    oldTransport = process.env.ABAP_TRANSPORT; delete process.env.ABAP_TRANSPORT;
    output = jest.spyOn(console, 'log').mockImplementation(() => {});
    jest.spyOn(console, 'error').mockImplementation(() => {});
    http = { get: jest.fn().mockResolvedValue(capabilities), fetchCsrfToken: jest.fn().mockResolvedValue('token'), post: jest.fn().mockResolvedValue({ success: true, status: 'APPLIED', operation_id: id, item_count: 1 }) };
    context = { loadConfig: jest.fn().mockReturnValue({}), AbapHttp: jest.fn(() => http), getTransport: jest.fn(), getTransportSettings: jest.fn() };
  });
  afterEach(() => { jest.restoreAllMocks(); process.exitCode = undefined; if (oldTransport === undefined) delete process.env.ABAP_TRANSPORT; else process.env.ABAP_TRANSPORT = oldTransport; });
  const result = () => JSON.parse(output.mock.calls[0][0]);
  test('help bypasses all access and describes direct recording', async () => {
    await command.execute(['--help'], context);
    expect(output.mock.calls[0][0]).toContain('snapshot together');
    expect(output.mock.calls[0][0]).not.toContain('PREPARED');
    expect(output.mock.calls[0][0]).toContain('--description');
    expect(output.mock.calls[0][0]).not.toContain('--notes');
    expect(context.loadConfig).not.toHaveBeenCalled(); expect(http.get).not.toHaveBeenCalled();
  });
  test.each([
    [], ['BAD TABLE', '--set', 'KEY=A'], ['ZCFG\n', '--set', 'KEY=A'], ['ZCFG'], ['ZCFG', '--delete'],
    ['ZCFG', '--set', 'KEY=A', '--delete', '--key', 'KEY=A'], ['ZCFG', '--set', 'KEY=A', '--key', 'KEY=A'], ['ZCFG', '--set', 'bad'], ['ZCFG', '--set', 'KEY=A', 'key=B'],
    ['ZCFG', '--delete', '--key', 'KEY=A', '--keys-file', 'keys.json'], ['ZCFG', '--delete', '--key'],
    ['ZCFG', '--set', 'KEY=A', '--yes'], ['ZCFG', '--set', 'KEY=A', '--force'], ['ZCFG', '--set', 'KEY=A', '--where', '1=1'], ['ZCFG', '--set', 'KEY=A', '--reviewed'],
    ['ZCFG', '--set', 'KEY=A', '--transport', 'DEVK900001', '--no-transport'], ['ZCFG', '--set', 'KEY=A', '--transport', 'DEVK900001\n']
  ].map(args => [args]))('rejects invalid input before access: %j', async args => {
    await command.execute([...args, '--json'], context);
    expect(result()).toMatchObject({ success: false, code: 'INVALID_REQUEST' }); expect(http.get).not.toHaveBeenCalled(); expect(http.post).not.toHaveBeenCalled(); expect(process.exitCode).toBe(1);
  });
  test('set applies and records once, preserving blank, zero and equals strings', async () => {
    await command.execute(['zcfg', '--set', 'KEY=001', 'VALUE=A=B', 'EMPTY=', '--no-transport', '--json'], context);
    expect(http.post).toHaveBeenCalledWith('/sap/bc/z_abapgit_agent/customize', { action: 'record_set', table_name: 'ZCFG', field_values: [{ field: 'KEY', value: '001' }, { field: 'VALUE', value: 'A=B' }, { field: 'EMPTY', value: '' }], transport: '', no_transport: true }, { csrfToken: 'token' });
    expect(result().status).toBe('APPLIED'); expect(http.post).toHaveBeenCalledTimes(1);
  });
  test('delete records exact keys without approval fields', async () => {
    await command.execute(['ZCFG', '--delete', '--key', 'KEY=001', '--no-transport', '--json'], context);
    expect(http.post.mock.calls[0][1]).toEqual({ action: 'record_delete', table_name: 'ZCFG', keys: [[{ field: 'KEY', value: '001' }]], transport: '', no_transport: true });
    expect(result().status).toBe('APPLIED');
  });
  test('description is retained and legacy notes stay out of output', async () => {
    http.get.mockResolvedValue({ ...capabilities, features: ['annotations'] });
    http.post.mockResolvedValue({ success: true, status: 'APPLIED', operation_id: id, item_count: 1, description: 'Reason', notes: 'PRIVATE\ntext', preview: { rows: 'SECRET' } });
    await command.execute(['ZCFG', '--delete', '--key', 'KEY=A', '--no-transport', '--description', ' Reason ', '--json'], context);
    expect(http.post.mock.calls[0][1]).toMatchObject({ description: 'Reason' }); expect(http.post.mock.calls[0][1]).not.toHaveProperty('notes');
    expect(result().description).toBe('Reason'); expect(JSON.stringify(result())).not.toMatch(/PRIVATE|SECRET/);
  });
  test('annotation feature is checked before selector and POST', async () => {
    await command.execute(['ZCFG', '--set', 'KEY=A', '--description', 'Reason', '--json'], context);
    expect(result().code).toBe('UNSUPPORTED_OPERATION'); expect(http.post).not.toHaveBeenCalled(); expect(selector.selectTransport).not.toHaveBeenCalled();
  });
  test.each([['--description', ' '], ['--description', 'x'.repeat(201)], ['--description', 'two\nlines']])('rejects invalid annotation %s', async (flag, value) => {
    await command.execute(['ZCFG', '--set', 'KEY=A', flag, value, '--json'], context); expect(result().code).toBe('INVALID_REQUEST'); expect(context.loadConfig).not.toHaveBeenCalled();
  });
  test.each(['Removed notes', ''])('rejects removed --notes before system access: %j', async notes => {
    await command.execute(['ZCFG', '--set', 'KEY=A', '--notes', notes, '--json'], context);
    expect(result()).toMatchObject({ success: false, code: 'INVALID_REQUEST' });
    expect(result().error).toContain('Unknown option: --notes');
    expect(context.loadConfig).not.toHaveBeenCalled(); expect(http.post).not.toHaveBeenCalled();
  });
  test('keys file preserves a whole batch and large numeric strings', async () => {
    fs.readFileSync.mockReturnValue(JSON.stringify([{ KEY: '001', NUMBER: '9007199254740993' }, { KEY: '002', NUMBER: '0000' }]));
    http.post.mockResolvedValue({ success: true, status: 'APPLIED', operation_id: id, item_count: 2 });
    await command.execute(['ZCFG', '--delete', '--keys-file', 'keys.json', '--no-transport', '--json'], context);
    expect(http.post.mock.calls[0][1].keys).toEqual([[{ field: 'KEY', value: '001' }, { field: 'NUMBER', value: '9007199254740993' }], [{ field: 'KEY', value: '002' }, { field: 'NUMBER', value: '0000' }]]); expect(http.post).toHaveBeenCalledTimes(1);
  });
  test.each([[], {}, [null], [{}], [{ KEY: 1 }], [{ KEY: null }], [{ KEY: 'A', key: 'B' }], [{ KEY: 'A' }, { KEY: 'A' }]].map(data => [data]))('rejects malformed file %j', async data => {
    fs.readFileSync.mockReturnValue(JSON.stringify(data)); await command.execute(['ZCFG', '--delete', '--keys-file', 'keys.json', '--json'], context); expect(result().success).toBe(false); expect(http.post).not.toHaveBeenCalled();
  });
  test.each(['[{"KEY":"A","KEY":"B"}]', String.raw`[{"KEY":"A","\u004bEY":"B"}]`])('rejects raw duplicate field names: %s', async source => {
    fs.readFileSync.mockReturnValue(source); await command.execute(['ZCFG', '--delete', '--keys-file', 'keys.json', '--json'], context); expect(result().success).toBe(false); expect(http.post).not.toHaveBeenCalled();
  });
  test('string punctuation cannot become JSON structure', async () => {
    fs.readFileSync.mockReturnValue(JSON.stringify([{ KEY: 'A}:{"KEY":"B"}' }])); await command.execute(['ZCFG', '--delete', '--keys-file', 'keys.json', '--no-transport', '--json'], context); expect(result().status).toBe('APPLIED');
  });
  test.each([0, 1])('old protocol %i fails before any write or selector', async version => {
    http.get.mockResolvedValue({ ...capabilities, protocol_version: version }); await command.execute(['ZCFG', '--set', 'KEY=A', '--json'], context); expect(result().code).toBe('UNSUPPORTED_OPERATION'); expect(http.post).not.toHaveBeenCalled(); expect(http.fetchCsrfToken).not.toHaveBeenCalled(); expect(selector.selectTransport).not.toHaveBeenCalled();
  });
  test('explicit transport wins and -t works', async () => {
    context.getTransport.mockReturnValue('DEVK900002'); await command.execute(['ZCFG', '--set', 'KEY=A', '-t', 'DEVK900001', '--json'], context); expect(http.post.mock.calls[0][1].transport).toBe('DEVK900001'); expect(context.getTransport).not.toHaveBeenCalled();
  });
  test('selector is existing-only and follows protocol check', async () => {
    selector._getTransportHookConfig.mockReturnValue({ hook: 'hook.js' }); selector.selectTransport.mockResolvedValue('DEVK900001'); await command.execute(['ZCFG', '--set', 'KEY=A', '--json'], context); expect(selector.selectTransport.mock.calls[0][6]).toEqual({ existingOnly: true }); expect(http.get.mock.invocationCallOrder[0]).toBeLessThan(selector.selectTransport.mock.invocationCallOrder[0]);
  });
  test('backend denial exits nonzero', async () => {
    http.post.mockResolvedValue({ success: false, code: 'NOT_AUTHORIZED', error: 'Denied' }); await command.execute(['ZCFG', '--set', 'KEY=A', '--no-transport', '--json'], context); expect(result()).toMatchObject({ success: false, code: 'NOT_AUTHORIZED' }); expect(result().status).toBeUndefined(); expect(process.exitCode).toBe(1);
  });
  test.each([['--set', 'KEY=A', 'VALUE=B'], ['--delete', '--key', 'KEY=A']].map(args => [args]))('lost mutating response reports uncertainty without an ID: %j', async args => {
    let serverApplied = false;
    http.post.mockImplementation(async () => { serverApplied = true; throw Object.assign(new Error('socket hang up'), { code: 'ECONNRESET' }); });
    await command.execute(['ZCFG', ...args, '--no-transport', '--json'], context);
    expect(serverApplied).toBe(true);
    expect(result()).toMatchObject({ success: false, code: 'ECONNRESET', status: 'UNCERTAIN' });
    expect(result().operation_id).toBeUndefined();
    expect(result().error).toContain('abapgit-agent operation list --object-type TABU --object-name ZCFG');
    expect(http.post).toHaveBeenCalledTimes(1);
  });
  test.each([undefined, {}, { success: 'true' }])('malformed mutating response is uncertain: %j', async response => {
    http.post.mockResolvedValue(response);
    await command.execute(['ZCFG', '--set', 'KEY=A', '--no-transport', '--json'], context);
    expect(result()).toMatchObject({ success: false, status: 'UNCERTAIN' });
    expect(result().error).toContain('Inspect history before retrying');
    expect(http.post).toHaveBeenCalledTimes(1);
  });
  test.each(['get', 'fetchCsrfToken'])('failure before POST is not uncertain: %s', async method => {
    http[method].mockRejectedValue(new Error('connection lost before POST'));
    await command.execute(['ZCFG', '--set', 'KEY=A', '--no-transport', '--json'], context);
    expect(result().success).toBe(false); expect(result().status).toBeUndefined();
    expect(result().error).not.toContain('outcome is uncertain'); expect(http.post).not.toHaveBeenCalled();
  });
  test('definite backend conflict with a returned ID is not uncertain', async () => {
    http.post.mockResolvedValue({ success: false, code: 'STALE', operation_id: id, error: 'Nothing applied' });
    await command.execute(['ZCFG', '--set', 'KEY=A', '--no-transport', '--json'], context);
    expect(result()).toMatchObject({ success: false, code: 'STALE', operation_id: id });
    expect(result().status).toBeUndefined(); expect(http.post).toHaveBeenCalledTimes(1);
  });
  test('backend uncertainty without an ID directs the caller to history', async () => {
    http.post.mockResolvedValue({ success: false, code: 'EXECUTION_ERROR', status: 'UNCERTAIN', error: 'Commit unconfirmed' });
    await command.execute(['ZCFG', '--set', 'KEY=A', '--no-transport', '--json'], context);
    expect(result().status).toBe('UNCERTAIN'); expect(result().error).toContain('operation list --object-type TABU --object-name ZCFG');
  });
  test('human output includes history-before-retry advice after a lost response', async () => {
    http.post.mockRejectedValue(new Error('socket hang up'));
    await command.execute(['ZCFG', '--delete', '--key', 'KEY=A', '--no-transport'], context);
    expect(console.error.mock.calls.flat().join('\n')).toContain('operation list --object-type TABU --object-name ZCFG');
    expect(http.post).toHaveBeenCalledTimes(1);
  });
  test('uncertain response preserves only the valid original ID for inspection', async () => {
    http.post.mockResolvedValue({ success: false, code: 'EXECUTION_ERROR', status: 'UNCERTAIN', operation_id: id, error: 'Commit uncertain', payload_json: 'SECRET', notes: 'PRIVATE' });
    await command.execute(['ZCFG', '--set', 'KEY=A', '--no-transport', '--json'], context);
    expect(result()).toMatchObject({ success: false, status: 'UNCERTAIN', operation_id: id });
    expect(JSON.stringify(result())).not.toMatch(/SECRET|PRIVATE/);
    expect(result().error).toContain(`operation show --id ${id}`);
    expect(http.post).toHaveBeenCalledTimes(1);
  });
  test('invalid confirmation keeps a valid ID and never automatically repeats the change', async () => {
    http.post.mockResolvedValue({ success: true, status: 'APPLIED', operation_id: id, item_count: 0 });
    await command.execute(['ZCFG', '--set', 'KEY=A', '--no-transport', '--json'], context);
    expect(result()).toMatchObject({ success: false, status: 'UNCERTAIN', operation_id: id }); expect(http.post).toHaveBeenCalledTimes(1);
  });
  test.each([{ status: 'PREPARED' }, { operation_id: 'bad' }, { item_count: 0 }])('rejects an unconfirmed change %j', async patch => {
    http.post.mockResolvedValue({ success: true, status: 'APPLIED', operation_id: id, item_count: 1, ...patch }); await command.execute(['ZCFG', '--set', 'KEY=A', '--no-transport', '--json'], context); expect(result().success).toBe(false); expect(process.exitCode).toBe(1);
  });
});
