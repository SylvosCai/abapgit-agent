---
layout: default
title: operation - Inspect and Recover Recorded Changes
nav_order: 25
parent: Development Commands
---

# operation Command

Find recorded changes, inspect their snapshots and recover them directly. The owning command supplies domain-specific capture and compensation; this command does not implement a universal undo algorithm. There is no prepare, approve or separate commit action.

## Usage

```bash
abapgit-agent operation list --object-type TABU
abapgit-agent operation list --object-name ZTABLE_CONFIG
abapgit-agent operation list --object-type TABU --object-name ZTABLE_CONFIG --limit 20 --before <last-id> --json
abapgit-agent operation show --id <operation-id>
abapgit-agent operation show --id <operation-id> --preview
abapgit-agent operation recover --id <operation-id> --no-transport
abapgit-agent operation recover --id <operation-id> --items 1 2 --transport DEVK900456
abapgit-agent operation housekeeping --dry-run --json
abapgit-agent operation housekeeping --execute --json
```

A subcommand is required. Help works without configuration or SAP access.

## Prerequisites

- `.abapGitAgent` selects the intended system/client and authenticated user.
- The backend provides direct-record protocol 2, the journal and a compatible owning adapter. Old protocol versions fail before any POST.
- Operation IDs are references, not authorization tokens. The caller needs journal/domain/client/transport rights.
- Housekeeping requires separate administrator authorization. Ordinary commands cannot shorten retention or purge the journal.

## Options

| Option | Applies to | Behavior |
|--------|------------|----------|
| `--object-type <type>` | List | Standard object type, 1–4 characters; optional if name is supplied |
| `--object-name <name>` | List | Exact name, 1–120 characters; optional if type is supplied |
| `--limit <n>` | List | Page size 1–100; default 20 |
| `--before <uuid>` | List | Cursor from the last returned item |
| `--id <uuid>` | Show/recover | Original hyphenated operation ID |
| `--preview` | Show | Explicitly disclose the complete captured snapshot |
| `--items <id> ...` | Restore | Unique stable item IDs; omission selects all original items |
| `--transport <TRKORR>` | Restore | New existing request/task where supported |
| `--no-transport` | Restore | Explicit local recovery where current SAP policy permits it |
| `--dry-run` | Housekeeping | Inspect eligible payloads without purging; default |
| `--execute` | Housekeeping | Purge eligible expired snapshots |
| `--json` | All | One structured response; failures exit nonzero |
| `--help`, `-h` | All | Help without system access |

Reject unknown/duplicate flags, missing values, empty/duplicate item selections and irrelevant options. Transport/local and dry-run/execute pairs are mutually exclusive. No `--reviewed`, `--yes`, `--force`, raw import, replacement rows or caller-selected adapter exists.

## List and show

List requires type, name or both; both filters mean AND. It returns your records in the selected client, newest applied time and binary ID first, without loading snapshot data. Every item reports its actual type/name. Customize uses `TABU` for contents; `TABL` is a different definition target. There is no table alias or legacy-summary scan.

The cursor must match the supplied filters and user. Expired/purged records remain discoverable, and empty history is successful. No total count, cross-user/client search or unbounded pagination is provided.

Show returns identity, description, execution outcome, `applied_at`, counts, original/recovered item IDs and recovery availability. `APPLIED_AT` is the single journal timestamp, set after the change and before atomic commit; retention and history use it, and recovery leaves it unchanged. `--preview` additionally verifies integrity and a supported renderer, then discloses every captured item exactly once. Missing/duplicate/mismatched items fail rather than displaying a sample. The initial renderer is `table_rows` version 1 with `data_json.items`; the CLI expands this JSON into structured preview data.

Descriptions remain in history. There is no separate notes parameter or response field. Historical snapshots are kept unchanged and remain recoverable. Never capture sensitive previews in shared CI logs. Ordinary output strips snapshot data and escapes terminal controls.

## Direct recovery

1. Load and authorize the original record, then lock/reload it.
2. Validate selected IDs and remove items already recorded as recovered. If nothing remains, return the existing outcome without another write.
3. Require an intact, unexpired original snapshot and compatible adapter/schema. Resolve new current execution options, never implicitly reuse the original transport.
4. Build the inverse and revalidate every remaining item's recorded after-state under native protection.
5. Apply compensation and update the original recovered-item receipt in one transaction. Any selected conflict aborts the entire remaining selection.

The result uses the **same operation ID**. A partially recovered record remains `APPLIED` with `recovered_item_ids`; `RECOVERED` means all items are complete. Repeating completed items is a no-op. No child proposal, approval deadline, backup copy, undo chain or new retention deadline is created.

For customize, deleted keys must still be absent, and set recovery requires complete current state to equal recorded after-state. Later changes are never overwritten. Recovery does not rewind external effects or imported transports. See [customize notes](customize-command.md#notes).

After a lost response, inspect/retry the same recovery ID rather than assuming rollback or making another destructive change. Infrastructure uncertainty is reported explicitly. These bounded requests execute synchronously; timeout is not cancellation.

## Housekeeping

Default to dry-run. Explicit execution locks each timed candidate, rechecks its original deadline, and clears only the snapshot while recording purge audit. It never deletes target rows, operation metadata or receipts and never performs recovery. Record status remains separate from `AVAILABLE`, `EXPIRED` or `PURGED` backup availability.

Default retention is 90 days from the original commit. Existing SAP `TVARVC` parameter `ZABGAGT_RECOVERY_DAYS` (`TYPE=P`, `NUMB=0000`) accepts 1–36500 days or `UNTIL_ADMIN_PURGE`; malformed/ambiguous values fail. Later settings do not shorten existing guarantees. Untimed records are not automatic purge candidates; no arbitrary early-purge or hold workflow is exposed. SAP backups may retain older copies.

A trusted dedicated scheduler may call the same service independently. Do not run administrator housekeeping from untrusted PR code or pass arbitrary cutoffs/payloads to Jenkins.

## Request and response contract

Read-only `GET /sap/bc/z_abapgit_agent/operation`:

```json
{
  "success": true,
  "protocol_version": 2,
  "actions": ["list", "show", "recover", "housekeeping"],
  "features": ["annotations"],
  "supported_commands": [{ "command": "customize", "operations": ["set", "delete"] }]
}
```

The CLI validates capabilities before any POST or transport hook. Customize uses `record_set` / `record_delete`; requests with creation text additionally require `annotations`. There is no old immediate-write or preparation fallback.

`POST /sap/bc/z_abapgit_agent/operation`:

| Action | Required | Optional |
|--------|----------|----------|
| `list` | `object_type` or `object_name` | Other filter, `limit`, `before_id` |
| `show` | `operation_id` | `include_preview` boolean, default false |
| `recover` | `operation_id` | String `item_ids`, `transport`, `no_transport` boolean |
| `housekeeping` | None | `dry_run` boolean, default true |

Identity/client come from authentication and the adapter from the journal. Unknown actions, workflow fields and irrelevant members fail.

```json
{
  "action": "recover",
  "operation_id": "8ce3444a-0207-4b38-985f-04c22db1f133",
  "item_ids": ["1"],
  "no_transport": true
}
```

```json
{
  "success": true,
  "command": "customize",
  "operation": "delete",
  "operation_id": "8ce3444a-0207-4b38-985f-04c22db1f133",
  "status": "APPLIED",
  "target_kind": "TABU",
  "target_name": "ZTABLE_CONFIG",
  "target_summary": "ZTABLE_CONFIG: 2 exact rows",
  "item_count": 2,
  "item_ids": ["1", "2"],
  "recovered_item_ids": ["1"],
  "backup_state": "AVAILABLE",
  "recovery_policy": { "mode": "days", "days": 90 },
  "receipt": { "affected_items": 1, "no_transport": true }
}
```

A list response contains `success`, root filters (unspecified filters are empty strings), metadata `items` and `next_before`. Show/recover return the original record's safe summary and latest domain receipt. Recovery options advertise subset/transport/local capabilities but remain subject to backend revalidation. After payload expiry/purge, metadata and completed outcome remain available, not new recovery or full preview.

## Errors

| Code | Meaning |
|------|---------|
| `INVALID_REQUEST` | Invalid action, ID, selection, text or option combination |
| `NOT_FOUND` / `NOT_AUTHORIZED` | Record unavailable or missing permissions |
| `UNSUPPORTED_OPERATION` | Unsupported protocol, adapter/version, renderer or transaction model |
| `INVALID_CONFIGURATION` | Invalid shared SAP retention settings |
| `STALE` / `SCHEMA_CHANGED` | Current state/schema/policy no longer matches |
| `RECOVERY_CONFLICT` | Selected compensation would overwrite later data; no partial recovery |
| `RECOVERY_EXPIRED` / `RECOVERY_PURGED` | New recovery cannot use the snapshot |
| `BATCH_LIMIT_EXCEEDED` | Complete count/byte bounds exceeded; no chunk commits |
| `INTEGRITY_ERROR` | Snapshot/header/outcome differs or cannot be decoded safely |
| `TRANSPORT_ERROR` / `EXECUTION_ERROR` | Execution failed or outcome cannot be confirmed |

## Related commands

- [customize](customize-command.md): apply and record table changes.
- [preview](../explore/preview-command.md): read current data.
- [transport](transport-command.md): manage transports separately.
- [Recoverable Operations](../architecture/recoverable-operations.md): shared integrity, transaction and retention boundaries.
