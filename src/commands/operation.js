'use strict';

const { operationPath, checkOperationProtocol } = require('../utils/operation-protocol');
const isUuid = value => typeof value === 'string' && value.length === 36 && /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i.test(value);
const isTransport = value => typeof value === 'string' && value.length === 10 && /^[A-Z0-9]{3}K[0-9]{6}$/.test(value);
const escapeControls = value => value.replace(/[\x7f-\x9f\u2028\u2029]/g, character => `\\u${character.charCodeAt(0).toString(16).padStart(4, '0')}`);
const safe = value => escapeControls(JSON.stringify(String(value)).slice(1, -1));
const localTime = value => {
  if (typeof value !== 'string' || !Number.isFinite(Date.parse(value))) return safe(value);
  const date = new Date(value);
  const parts = Object.fromEntries(new Intl.DateTimeFormat('en-GB', {
    year: 'numeric', month: '2-digit', day: '2-digit', hour: '2-digit', minute: '2-digit', second: '2-digit',
    hourCycle: 'h23', calendar: 'gregory', numberingSystem: 'latn', timeZoneName: 'longOffset'
  }).formatToParts(date).map(part => [part.type, part.value]));
  const milliseconds = date.getMilliseconds() ? `.${String(date.getMilliseconds()).padStart(3, '0')}` : '';
  return `${parts.year.padStart(4, '0')}-${parts.month}-${parts.day} ${parts.hour}:${parts.minute}:${parts.second}${milliseconds} ${parts.timeZoneName.replace('GMT', 'UTC').replace('UTC+00:00', 'UTC')}`;
};
// printf keeps control-bearing filters copyable without emitting terminal controls.
const shellQuote = value => /[\x7f-\x9f\u2028\u2029]/.test(value)
  ? `"$(printf '%b' '${[...Buffer.from(value)].map(byte => `\\0${byte.toString(8).padStart(3, '0')}`).join('')}')"`
  : `'${value.replace(/'/g, "'\\''")}'`;

module.exports = {
  name: 'operation',
  description: 'Find recorded changes and recover them directly',
  requiresAbapConfig: true,
  requiresVersionCheck: false,
  async execute(args, context) {
    if (args.includes('--help') || args.includes('-h')) {
      console.log(`
Usage:
  abapgit-agent operation list [--object-type <type>] [--object-name <name>] [--limit 20] [--before <uuid>] [--json]
  abapgit-agent operation show --id <uuid> [--preview] [--json]
  abapgit-agent operation recover --id <uuid> [--items <id> ...] [--transport <TRKORR> | --no-transport] [--json]
  abapgit-agent operation housekeeping [--dry-run | --execute] [--json]

List requires at least one object filter; both mean AND. It returns your history without row data.
Customize records table contents (TABU), not table definitions (TABL).
Show returns metadata; --preview explicitly discloses the complete recorded snapshot.
Recover directly reverses all or selected entries, refusing to overwrite changed or recreated data.
Repeated recovery of the same items does not apply them again. There is no separate prepare or commit.
Housekeeping defaults to dry-run and removes only expired snapshots, never target entries or history.
No --yes, --force, approval/review flag or raw-journal import is available.
`);
      return;
    }
    const jsonOutput = args.includes('--json');
    let action, payload, attempted = false;
    const report = response => {
      const { preview, payload_json, receipt_json, notes, ...result } = response;
      if (response.success === true && args.includes('--preview')) {
        if (preview) result.preview = preview;
      }
      if (jsonOutput) console.log(JSON.stringify(result, null, 2));
      else if (result.success !== true) {
        console.error(`❌ ${safe(result.code || 'EXECUTION_ERROR')}: ${safe(result.error || 'Operation failed')}`);
        if (result.operation_id) console.error(`   Operation: ${safe(result.operation_id)}`);
      } else if (action === 'list') {
        console.log(`📋 Recorded operations (${result.items.length} shown)`);
        console.log(`   Filter: ${result.object_type && result.object_name ? `${safe(result.object_type)} ${safe(result.object_name)}` : result.object_type ? `type=${safe(result.object_type)}` : `name=${safe(result.object_name)}`}`);
        if (result.items.length) console.log('   Order: newest applied first');
        else console.log('\nNo recorded operations found for these filters.');
        // Let the terminal wrap full names and descriptions rather than truncating them.
        for (const [index, item] of result.items.entries()) {
          console.log(`\n${index + 1}. ${safe(item.object_type)} ${safe(item.object_name)} — ${safe(item.command)} ${safe(item.operation)}`);
          console.log(`   Description: ${item.description ? safe(item.description) : '—'}`);
          console.log(`   ID: ${item.operation_id}`);
          console.log(`   Applied: ${localTime(item.applied_at)}`);
          console.log(`   Status: ${safe(item.status)}  Items: ${item.item_count}  Backup: ${safe(item.backup_state)}`);
        }
        const filters = [result.object_type && `--object-type ${result.object_type}`, result.object_name && `--object-name ${shellQuote(result.object_name)}`].filter(Boolean).join(' ');
        if (result.next_before) console.log(`\nNext page:\n   abapgit-agent operation list ${filters} --limit ${payload.limit} --before ${result.next_before}`);
      } else if (action === 'show') {
        console.log('📋 Recorded operation');
        console.log(`   ID: ${safe(result.operation_id)}`);
        const command = [result.command, result.operation].filter(Boolean).map(safe).join(' ');
        if (command) console.log(`   Command: ${command}`);
        console.log(`   Target: ${result.target_kind && result.target_name ? `${safe(result.target_kind)} ${safe(result.target_name)}` : safe(result.target_summary)}`);
        console.log(`   Description: ${result.description ? safe(result.description) : '—'}`);
        if (result.applied_at) console.log(`   Applied: ${localTime(result.applied_at)}`);
        console.log(`   Status: ${safe(result.status)}`);
        console.log(`   Items: ${result.item_count}${Array.isArray(result.item_ids) ? `  Item IDs: ${result.item_ids.map(safe).join(', ') || 'none'}` : ''}`);
        if (Array.isArray(result.recovered_item_ids)) console.log(`   Recovered item IDs: ${result.recovered_item_ids.map(safe).join(', ') || 'none'}`);
        if (result.backup_state) console.log(`   Backup: ${safe(result.backup_state)}`);
        if (result.recover_until === null) console.log('   Recover until: no automatic expiry');
        else if (result.recover_until) console.log(`   Recover until: ${localTime(result.recover_until)}`);
        if (result.preview) console.log(`Snapshot:\n${escapeControls(JSON.stringify(result.preview, null, 2))}`);
      } else if (action === 'housekeeping') {
        console.log(`✅ Housekeeping${result.dry_run ? ' (dry run)' : ''}: eligible ${result.eligible}, purged ${result.purged}, skipped ${result.skipped}, failed ${result.failed}`);
      } else {
        console.log(`✅ ${safe(result.status)}: ${safe(result.operation_id)}`);
        console.log(`   Target: ${safe(result.target_summary)}  Items: ${result.item_count}`);
        if (result.description) console.log(`   Description: ${safe(result.description)}`);
        if (result.backup_state) console.log(`   Recovery: ${safe(result.backup_state)}${result.recover_until ? ` until ${safe(result.recover_until)}` : ''}`);
        if (result.recovered_item_ids?.length) console.log(`   Recovered items: ${result.recovered_item_ids.map(safe).join(', ')}`);
        if (result.preview) console.log(JSON.stringify(result.preview, null, 2));
      }
      if (result.success !== true) process.exitCode = 1;
    };
    try {
      action = args[0];
      const allowed = {
        list: ['--object-type', '--object-name', '--limit', '--before', '--json'],
        show: ['--id', '--preview', '--json'],
        recover: ['--id', '--items', '--transport', '--no-transport', '--json'],
        housekeeping: ['--dry-run', '--execute', '--json']
      }[action];
      if (!allowed) throw new Error('Specify list, show, recover or housekeeping');
      const options = {};
      for (let i = 1; i < args.length; i++) {
        const flag = args[i];
        if (!allowed.includes(flag)) throw new Error(`Unknown or inapplicable option: ${flag}`);
        if (Object.hasOwn(options, flag)) throw new Error(`Duplicate option: ${flag}`);
        if (flag === '--items') {
          options[flag] = [];
          while (i + 1 < args.length && !args[i + 1].startsWith('-')) options[flag].push(args[++i]);
          if (!options[flag].length || options[flag].some(id => !id.trim() || /[\x00-\x1f\x7f]/.test(id)) || new Set(options[flag]).size !== options[flag].length) throw new Error('--items requires unique nonempty stable item IDs');
        } else if (['--id', '--transport', '--object-type', '--object-name', '--limit', '--before'].includes(flag)) {
          if (!args[i + 1] || args[i + 1].startsWith('-')) throw new Error(`Value required for ${flag}`);
          options[flag] = args[++i];
        } else options[flag] = true;
      }
      if (!['list', 'housekeeping'].includes(action) && !isUuid(options['--id'])) throw new Error('--id must be a canonical hyphenated operation UUID');
      if (action === 'list') {
        if (!options['--object-type'] && !options['--object-name']) throw new Error('Specify --object-type, --object-name or both');
        if (options['--object-type'] !== undefined && (!/^[A-Z0-9]{1,4}$/i.test(options['--object-type']) || /[\x00-\x20\x7f]/.test(options['--object-type']))) throw new Error('--object-type requires 1 to 4 standard object-type characters');
        if (options['--object-name'] !== undefined && (!options['--object-name'] || options['--object-name'].length > 120 || options['--object-name'] !== options['--object-name'].trim() || /[\x00-\x1f\x7f]/.test(options['--object-name']))) throw new Error('--object-name requires an exact name of 1 to 120 characters');
        if (options['--limit'] !== undefined && (!/^[1-9][0-9]{0,2}$/.test(options['--limit']) || Number(options['--limit']) > 100 || /\s/.test(options['--limit']))) throw new Error('--limit must be an integer from 1 to 100');
        if (options['--before'] !== undefined && !isUuid(options['--before'])) throw new Error('--before requires a canonical operation UUID');
      }
      if (options['--transport'] && (!isTransport(options['--transport']) || options['--no-transport'])) throw new Error('Use a valid transport or --no-transport, not both');
      if (options['--dry-run'] && options['--execute']) throw new Error('--dry-run and --execute are mutually exclusive');
      payload = action === 'list' ? { action, ...(options['--object-type'] ? { object_type: options['--object-type'].toUpperCase() } : {}), ...(options['--object-name'] ? { object_name: options['--object-name'].toUpperCase() } : {}), limit: Number(options['--limit'] || 20), ...(options['--before'] ? { before_id: options['--before'].toLowerCase() } : {}) } : action === 'housekeeping' ? { action, dry_run: !options['--execute'] } : { action, operation_id: options['--id'].toLowerCase(), ...(action === 'show' ? { include_preview: Boolean(options['--preview']) } : { no_transport: Boolean(options['--no-transport']), ...(options['--items'] ? { item_ids: options['--items'] } : {}) }) };
      const config = context.loadConfig();
      const http = new context.AbapHttp(config, { command: 'operation' });
      await checkOperationProtocol(http, undefined, undefined, action);
      const csrfToken = await http.fetchCsrfToken();
      if (action === 'recover') {
        const source = await http.post(operationPath, { action: 'show', operation_id: payload.operation_id, include_preview: false }, { csrfToken });
        if (source?.success !== true) { report(source || { success: false, code: 'EXECUTION_ERROR', error: 'Missing source response' }); return; }
        if (source.operation_id?.toLowerCase() !== payload.operation_id || !['APPLIED', 'RECOVERED'].includes(source.status)) throw new Error('Recover requires the selected recorded change');
        const done = Array.isArray(source.recovered_item_ids) && (options['--items'] ? options['--items'].every(id => source.recovered_item_ids.includes(id)) : source.status === 'RECOVERED');
        if (!done) {
          if (['EXPIRED', 'PURGED'].includes(source.backup_state)) { const error = new Error(`Recovery data is ${source.backup_state.toLowerCase()}`); error.code = `RECOVERY_${source.backup_state}`; throw error; }
          const recovery = source.recovery_options;
          if (!recovery || typeof recovery.subset_supported !== 'boolean' || typeof recovery.transport_required !== 'boolean' || typeof recovery.local_change_allowed !== 'boolean' || ![null, 'customizing', 'workbench'].includes(recovery.transport_kind)) throw new Error('Source has no supported recovery options');
          if (options['--items'] && (!recovery.subset_supported || !Array.isArray(source.item_ids) || options['--items'].some(id => !source.item_ids.includes(id)))) throw new Error('Source does not support the selected item IDs');
          if (!recovery.transport_kind && (options['--transport'] || options['--no-transport'])) throw new Error('Source does not support transport/local options');
          if (options['--no-transport'] && !recovery.local_change_allowed) throw new Error('Local recovery is not allowed');
          if (recovery.transport_kind && !payload.no_transport) {
            payload.transport = options['--transport'] || context.getTransport?.() || config.transport || process.env.ABAP_TRANSPORT;
            if (!payload.transport) {
              const { selectTransport, _getTransportHookConfig } = require('../utils/transport-selector');
              if (!jsonOutput || _getTransportHookConfig()?.hook) payload.transport = await selectTransport(config, http, () => config, context.AbapHttp, context.getTransportSettings, recovery.transport_kind, { existingOnly: true });
            }
            if (payload.transport && !isTransport(payload.transport)) throw new Error('Invalid resolved transport request/task');
            if (!payload.transport && recovery.transport_required) throw new Error('Resolve a new recovery transport');
            if (!payload.transport) delete payload.transport;
          }
        }
      }
      attempted = true;
      const response = await http.post(operationPath, payload, { csrfToken });
      if (!response || typeof response.success !== 'boolean') throw new Error('Malformed operation response');
      if (!response.success) { report(response); return; }
      if (action === 'list') {
        if (response.object_type !== (payload.object_type || '') || response.object_name !== (payload.object_name || '') || !Array.isArray(response.items) || response.items.length > payload.limit || response.items.some(item => !item || !isUuid(item.operation_id) || typeof item.object_type !== 'string' || !/^[A-Z0-9]{1,4}$/.test(item.object_type) || typeof item.object_name !== 'string' || !item.object_name || item.object_name.length > 120 || item.object_name !== item.object_name.trim() || /[\x00-\x1f\x7f]/.test(item.object_name) || payload.object_type && item.object_type !== payload.object_type || payload.object_name && item.object_name !== payload.object_name || typeof item.command !== 'string' || !item.command || typeof item.operation !== 'string' || !item.operation || typeof item.status !== 'string' || !item.status || typeof item.description !== 'string' || item.description.length > 200 || typeof item.applied_at !== 'string' || !Number.isFinite(Date.parse(item.applied_at)) || typeof item.backup_state !== 'string' || !Number.isSafeInteger(item.item_count) || item.item_count < 1) || new Set(response.items.map(item => item.operation_id.toLowerCase())).size !== response.items.length || response.next_before && (!isUuid(response.next_before) || response.next_before !== response.items.at(-1)?.operation_id)) throw new Error('Invalid object history response');
        const items = response.items.map(({ operation_id, command, operation, object_type, object_name, description, status, item_count, applied_at, backup_state, recover_until }) => ({ operation_id, command, operation, object_type, object_name, description, status, item_count, applied_at, backup_state, recover_until }));
        report({ success: true, object_type: payload.object_type || '', object_name: payload.object_name || '', items, next_before: response.next_before || null });
        return;
      }
      if (action === 'housekeeping') {
        if (response.dry_run !== payload.dry_run || ['eligible', 'purged', 'skipped', 'failed'].some(key => !Number.isSafeInteger(response[key]) || response[key] < 0) || response.failed > 0 || payload.dry_run && response.purged !== 0) throw new Error('Invalid housekeeping outcome');
      } else if (!isUuid(response.operation_id) || response.operation_id.toLowerCase() !== payload.operation_id || typeof response.status !== 'string' || !response.status || action === 'recover' && !['APPLIED', 'RECOVERED'].includes(response.status) || typeof response.target_summary !== 'string' || !Number.isSafeInteger(response.item_count) || response.item_count < 1 || action === 'recover' && (!Array.isArray(response.recovered_item_ids) || !response.recovered_item_ids.length || payload.item_ids && payload.item_ids.some(id => !response.recovered_item_ids.includes(id)) || !payload.item_ids && response.status !== 'RECOVERED')) throw new Error('Invalid operation identity or outcome');
      const { preview, receipt_json, payload_json, notes, ...result } = response;
      if (options['--preview']) {
        if (preview?.view_type !== 'table_rows' || preview.view_version !== 1 || typeof preview.data_json !== 'string') { const error = new Error('Unsupported snapshot preview'); error.code = 'UNSUPPORTED_OPERATION'; throw error; }
        const data = JSON.parse(preview.data_json);
        const ids = Array.isArray(data?.items) ? data.items.map(item => item?.item_id) : [];
        if (ids.length !== response.item_count || ids.some(id => typeof id !== 'string' || !id.trim()) || new Set(ids).size !== ids.length || Array.isArray(response.item_ids) && (response.item_ids.length !== ids.length || response.item_ids.some(id => !ids.includes(id)))) { const error = new Error('Snapshot preview must contain every item exactly once'); error.code = 'INTEGRITY_ERROR'; throw error; }
        result.preview = { view_type: preview.view_type, view_version: preview.view_version, data };
      }
      report(result);
    } catch (error) {
      report({ success: false, code: error.code || (payload ? 'EXECUTION_ERROR' : 'INVALID_REQUEST'), error: error.message, ...(payload?.operation_id ? { operation_id: payload.operation_id } : {}), ...(attempted && action === 'recover' ? { status: 'UNCERTAIN', error: 'Recovery outcome could not be confirmed; inspect the same ID before retrying' } : {}) });
    }
  }
};
