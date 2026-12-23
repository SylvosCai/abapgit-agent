'use strict';

const fs = require('fs');
const { checkOperationProtocol, operationAnnotations } = require('../utils/operation-protocol');
const { printHttpError } = require('../utils/format-error');
const isName = value => typeof value === 'string' && !/\s/.test(value) && /^[A-Z_/][A-Z0-9_/]{0,29}$/i.test(value);
const isUuid = value => typeof value === 'string' && value.length === 36 && /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i.test(value);
const isTransport = value => typeof value === 'string' && value.length === 10 && /^[A-Z0-9]{3}K[0-9]{6}$/.test(value);

function pairs(values) {
  const seen = new Set();
  return values.map(pair => {
    const equals = pair.indexOf('=');
    const field = pair.slice(0, equals).toUpperCase();
    if (equals < 1 || !isName(field) || seen.has(field)) throw new Error('Expected unique FIELD=value pairs with valid field names');
    seen.add(field);
    return { field, value: pair.slice(equals + 1) };
  });
}

module.exports = {
  name: 'customize',
  description: 'Apply and record recoverable customizing changes',
  requiresAbapConfig: true,
  requiresVersionCheck: false,

  async execute(args, context) {
    if (args.includes('--help') || args.includes('-h')) {
      console.log(`
Usage:
  abapgit-agent customize <table> --set FIELD=value [...] [--transport <TRKORR> | --no-transport] [--json]
  abapgit-agent customize <table> --delete --key FIELD=value [...] [--transport <TRKORR> | --no-transport] [--json]
  abapgit-agent customize <table> --delete --keys-file keys.json [--transport <TRKORR> | --no-transport] [--json]

Apply a change to an eligible delivery-class C/E table and save its recovery snapshot together.
Provide complete keys; SAP supplies the client. --set replaces a whole row: omitted non-key fields become initial.
A keys file is a nonempty JSON array of objects whose field values are strings.
The change and snapshot are committed atomically; there is no separate prepare or commit command.
The agent must obtain your confirmation before deletion in the normal conversation.
Optional --description <text> (200 characters) and --notes <text> (2000 characters) annotate the recorded change.
Descriptions remain in history; notes expire with recovery data and appear only in explicit previews.
Recover with operation recover --id <uuid>. No wildcard/filter, --yes or --force is available.
`);
      return;
    }
    const jsonOutput = args.includes('--json');
    const fail = error => {
      const reference = isUuid(error.operation_id) ? { operation_id: error.operation_id.toLowerCase() } : {};
      const uncertain = error.status === 'UNCERTAIN';
      const inspect = reference.operation_id ? `abapgit-agent operation show --id ${reference.operation_id}` : `abapgit-agent operation list --object-type TABU --object-name ${payload?.table_name}`;
      const message = uncertain ? `${error.message}; outcome is uncertain. Inspect history before retrying: ${inspect}` : error.message;
      if (jsonOutput) console.log(JSON.stringify({ success: false, code: error.code || 'INVALID_REQUEST', error: message, ...reference, ...(uncertain ? { status: 'UNCERTAIN' } : {}) }, null, 2));
      else {
        console.error(`❌ ${error.code || 'INVALID_REQUEST'}: ${message}`);
        if (reference.operation_id && !uncertain) console.error(`Inspect before retrying: ${inspect}`);
      }
      process.exitCode = 1;
    };
    let payload;
    try {
      let table;
      const options = {};
      for (let i = 0; i < args.length; i++) {
        const token = args[i] === '-t' ? '--transport' : args[i];
        if (!token.startsWith('-')) {
          if (table) throw new Error('Specify exactly one table');
          table = token;
          continue;
        }
        if (!['--set', '--delete', '--key', '--keys-file', '--transport', '--no-transport', '--description', '--notes', '--json', '--verbose'].includes(token)) throw new Error(`Unknown option: ${token}`);
        if (Object.hasOwn(options, token)) throw new Error(`Duplicate option: ${token}`);
        if (['--set', '--key'].includes(token)) {
          options[token] = [];
          while (i + 1 < args.length && !args[i + 1].startsWith('-')) options[token].push(args[++i]);
          if (!options[token].length) throw new Error(`Values required for ${token}`);
        } else if (['--keys-file', '--transport', '--description', '--notes'].includes(token)) {
          if (!args[i + 1] || args[i + 1].startsWith('-')) throw new Error(`Value required for ${token}`);
          options[token] = args[++i];
        } else options[token] = true;
      }
      if (!isName(table)) throw new Error('A valid customizing table name is required');
      if (Boolean(options['--set']) === Boolean(options['--delete'])) throw new Error('Use exactly one of --set or --delete');
      if (options['--transport'] && (!isTransport(options['--transport']) || options['--no-transport'])) throw new Error('Use a valid transport or --no-transport, not both');
      if (options['--set'] && (options['--key'] || options['--keys-file'])) throw new Error('--key/--keys-file apply only to deletion');
      const operation = options['--set'] ? 'set' : 'delete';
      payload = { action: `record_${operation}`, table_name: table.toUpperCase(),
        transport: options['--transport'] || '', no_transport: Boolean(options['--no-transport']) };
      if (operation === 'set') payload.field_values = pairs(options['--set']);
      else {
        if (Boolean(options['--key']) === Boolean(options['--keys-file'])) throw new Error('Deletion requires exactly one of --key or --keys-file');
        if (options['--key']) payload.keys = [pairs(options['--key'])];
        else {
          const source = fs.readFileSync(options['--keys-file'], 'utf8');
          const rows = JSON.parse(source);
          if (!Array.isArray(rows) || !rows.length) throw new Error('Keys file must contain a nonempty array');
          payload.keys = rows.map(row => {
            if (!row || typeof row !== 'object' || Array.isArray(row) || !Object.keys(row).length || Object.values(row).some(value => typeof value !== 'string')) throw new Error('Every key must be a nonempty object with string values');
            return pairs(Object.entries(row).map(([field, value]) => `${field}=${value}`));
          });
          // JSON.parse discards duplicate names; reject ambiguous keys, including escaped spellings.
          const names = new Set();
          let lastString;
          for (const [token] of source.matchAll(/"(?:\\.|[^"\\])*"|[{}:]/g)) {
            if (token === '{') names.clear();
            else if (token === ':') {
              const name = lastString.toUpperCase();
              if (names.has(name)) throw new Error('Duplicate field name in keys file');
              names.add(name);
            } else if (token.startsWith('"')) lastString = JSON.parse(token);
          }
        }
        const identities = payload.keys.map(key => JSON.stringify([...key].sort((a, b) => a.field.localeCompare(b.field))));
        if (new Set(identities).size !== identities.length) throw new Error('Duplicate deletion keys');
      }
      Object.assign(payload, operationAnnotations(options));
    } catch (error) { fail(error); return; }

    let returnedId, attempted = false;
    try {
      const config = context.loadConfig();
      const http = new context.AbapHttp(config, { command: 'customize' });
      // An old backend can ignore action and write immediately: check BEFORE any POST or selector hook.
      await checkOperationProtocol(http, 'customize', payload.action.slice('record_'.length), undefined,
        payload.description !== undefined || payload.notes !== undefined ? 'annotations' : undefined);
      if (!payload.no_transport && !payload.transport) {
        payload.transport = context.getTransport?.() || config.transport || process.env.ABAP_TRANSPORT || '';
        if (!payload.transport) {
          const { selectTransport, _getTransportHookConfig } = require('../utils/transport-selector');
          if (!jsonOutput || _getTransportHookConfig()?.hook) payload.transport = await selectTransport(config, http, () => config,
            context.AbapHttp, context.getTransportSettings, 'customizing', { existingOnly: true }) || '';
        }
        if (payload.transport && !isTransport(payload.transport)) throw new Error('Invalid resolved transport request/task');
      }
      const csrfToken = await http.fetchCsrfToken();
      attempted = true;
      const result = await http.post('/sap/bc/z_abapgit_agent/customize', payload, { csrfToken });
      returnedId = result?.operation_id;
      if (!result || typeof result.success !== 'boolean') throw new Error('Backend did not confirm the recorded change');
      if (result.success === false) {
        fail({ code: result.code || 'EXECUTION_ERROR', message: result.error || 'Customizing change failed', operation_id: returnedId, status: result.status });
        return;
      }
      if (result.status !== 'APPLIED' || !isUuid(result.operation_id) || result.item_count !== (payload.keys?.length || 1)) throw new Error('Backend did not confirm the recorded change; inspect its returned ID before retrying');
      if (payload.description !== undefined && result.description !== payload.description) throw new Error('Backend did not retain the operation description');
      const { preview, payload_json, receipt_json, notes, ...summary } = result;
      if (jsonOutput) console.log(JSON.stringify(summary, null, 2));
      else {
        console.log(`✅ APPLIED and recorded: ${result.operation_id}`);
        if (result.description) console.log(`   Description: ${JSON.stringify(result.description).slice(1, -1)}`);
        console.log(`   Table: ${payload.table_name}  Operation: ${payload.action.slice('record_'.length)}  Items: ${result.item_count}`);
        console.log(`   Inspect: abapgit-agent operation show --id ${result.operation_id} --preview`);
        console.log(`   Recover: abapgit-agent operation recover --id ${result.operation_id}`);
      }
    } catch (error) {
      if (!jsonOutput && args.includes('--verbose')) printHttpError(error, { verbose: true });
      fail({ code: error.code || 'EXECUTION_ERROR', message: error.message, operation_id: returnedId, ...(attempted ? { status: 'UNCERTAIN' } : {}) });
    }
  }
};
