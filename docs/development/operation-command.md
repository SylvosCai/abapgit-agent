---
layout: default
title: operation - Inspect and Recover Recorded Changes
nav_order: 25
parent: Development Commands
---

# operation Command

Find recorded changes, inspect their details and snapshots, and recover all or selected items. Recovery updates the original operation; it does not create a new operation.

## Command

```bash
abapgit-agent operation list [--object-type <type>] [--object-name <name>] [options]
abapgit-agent operation show --id <operation-id> [--preview] [--json]
abapgit-agent operation recover --id <operation-id> [options]
abapgit-agent operation housekeeping [--dry-run | --execute] [--json]
```

A subcommand is required. `--help` and `-h` work without configuration or SAP access.

## Prerequisite

- `.abapGitAgent` selects the intended SAP system, client and authenticated user.
- The backend supports operation protocol 2 and the command that recorded the change.
- The user has the required journal, target and transport permissions. Housekeeping requires separate administrator authorization.

## Parameters

| Parameter | Applies to | Required | Default | Description |
|-----------|------------|----------|---------|-------------|
| `--object-type <type>` | list | Type or name | - | Standard object type, 1–4 alphanumeric characters. |
| `--object-name <name>` | list | Type or name | - | Exact object name, 1–120 characters; not a wildcard pattern. |
| `--limit <n>` | list | No | 20 | Maximum records in one page, 1–100. |
| `--before <uuid>` | list | No | - | Cursor returned by the preceding page; keep the same filters. |
| `--id <uuid>` | show, recover | Yes | - | Original hyphenated operation ID. |
| `--preview` | show | No | false | Include the complete captured snapshot. |
| `--items <id> ...` | recover | No | All items | Unique item IDs from `show`; these are not list row numbers. |
| `--transport <TRKORR>` | recover | No | Resolved below | Existing request/task for this recovery, where supported. |
| `--no-transport` | recover | No | false | Explicit local recovery, where SAP policy permits it. |
| `--dry-run` | housekeeping | No | true | Report eligible expired snapshots without purging. |
| `--execute` | housekeeping | No | false | Purge eligible expired snapshots. |
| `--json` | All | No | false | Print one JSON response instead of human-readable output. |
| `--help`, `-h` | All | No | - | Display help without system access. |

Unknown, repeated or inapplicable options and missing values fail before system access. `--transport` and `--no-transport` are mutually exclusive, as are `--dry-run` and `--execute`. There is no force, approval or separate commit option.

## What It Does

### List

1. Validate the filters and page size. Type and name are normalized to uppercase; both filters mean AND.
2. Read the current user's records in the selected client, newest `applied_at` first, then descending binary operation ID.
3. Display metadata only, with the actual object type and name for each record.
4. Print a next-page command when a continuation cursor is returned.

Customize records table contents as `TABU`, not the table definition `TABL`. Expired and purged records remain in history. The displayed count is the current page size, not a total history count.

### Show

Return the operation's description, command, target, original applied time, status, item IDs, recovered item IDs and backup availability. `--preview` additionally verifies and displays every captured item exactly once; it fails if the snapshot is unavailable, incomplete, corrupt or uses an unsupported renderer.

### Recover

1. Read the original operation and determine which selected items still need recovery.
2. Resolve a new transport or explicit local mode using current policy; do not inherit the original transport.
3. Lock and revalidate the selected items against their recorded after-state.
4. Apply the inverse change and update the original recovered-item receipt in one transaction.

Any selected conflict aborts the entire remaining selection. Later changes are never overwritten. Already recovered items are skipped; repeating a completed selection is a no-op. Recovery does not reverse external effects or imported transports.

Transport priority is explicit CLI request, current context/configuration, `ABAP_TRANSPORT`, then the existing-only picker or hook. `--no-transport` skips selection. JSON mode does not open an interactive picker without a configured hook.

### Housekeeping

Report or purge eligible expired snapshots, not target data or operation history. Execution locks each candidate and rechecks its deadline before purging. Metadata and recovered-item receipts remain available.

Default retention is 90 days from the original applied time. Later retention settings and recovery do not shorten or renew an existing record's guarantee. Untimed records are not automatically eligible. See [Recoverable Operations](../architecture/recoverable-operations.md) for SAP retention configuration and purge rules.

## Output

### List

```text
📋 Recorded operations (2 shown)
   Filter: TABU ZTABLE_CONFIG
   Order: newest applied first

1. TABU ZTABLE_CONFIG — customize delete
   Description: Remove obsolete settings
   ID: 8ce3444a-0207-4b38-985f-04c22db1f133
   Applied: 2026-12-24 18:30:00 UTC+08:00
   Status: APPLIED  Items: 2  Backup: AVAILABLE

2. TABU ZTABLE_CONFIG — customize set
   Description: —
   ID: 8ce3444a-0207-4b38-985f-04c22db1f134
   Applied: 2026-12-23 17:15:00 UTC+08:00
   Status: RECOVERED  Items: 1  Backup: AVAILABLE
```

Each record is a labelled block with the full operation ID, actual type/name and command/action. Empty descriptions are displayed as `Description: —`; no description is invented for historical records. Long names and descriptions are not truncated; the terminal wraps them. Human-readable times use the CLI machine's local timezone with an explicit UTC offset (the examples use UTC+08:00); stored timestamps and JSON output are unchanged. Terminal control characters are escaped. List numbering is for reading only and is not a recovery item ID.

For type-only filtering, display `Filter: type=TABU`; for name-only filtering, display `Filter: name=ZTABLE_CONFIG`. When both are supplied, use the type/name form above. Do not include snapshots or recovered-item counts that are not returned by list.

If a cursor is returned, append a copyable command preserving the filters and page size:

```text
Next page:
   abapgit-agent operation list --object-type TABU --object-name 'ZTABLE_CONFIG' --limit 2 --before 8ce3444a-0207-4b38-985f-04c22db1f134
```

Do not print a next-page command when `next_before` is null.

### Empty List

```text
📋 Recorded operations (0 shown)
   Filter: TABU ZTABLE_CONFIG

No recorded operations found for these filters.
```

An empty list is successful. Expired or purged snapshots do not hide their records.

### Show

```text
📋 Recorded operation
   ID: 8ce3444a-0207-4b38-985f-04c22db1f133
   Command: customize delete
   Target: TABU ZTABLE_CONFIG
   Description: Remove obsolete settings
   Applied: 2026-12-24 18:30:00 UTC+08:00
   Status: APPLIED
   Items: 2  Item IDs: 1, 2
   Recovered item IDs: none
   Backup: AVAILABLE
   Recover until: 2027-03-24 18:30:00 UTC+08:00
```

Target uses `target_kind` and `target_name` when both are present, otherwise `target_summary`. Absent optional fields are omitted; empty descriptions are displayed as `Description: —`, and empty recovered-item IDs as `none`. Applied times and recovery deadlines use the same local-time formatting as list. A null recovery deadline is displayed as `Recover until: no automatic expiry`. Item IDs may be unavailable after snapshot expiry or purge. Backup availability is separate from operation status and does not guarantee that a new recovery will pass conflict, authorization or policy checks.

With `--preview`, append `Snapshot:` and the complete structured preview JSON. The current renderer is `table_rows`, version 1. The CLI expands the backend's encoded `data_json` into `preview.data`; it does not sample or truncate captured items. Preview may contain sensitive data: do not send it to shared logs.

### Recovery

```text
✅ RECOVERED: 8ce3444a-0207-4b38-985f-04c22db1f133
   Target: ZTABLE_CONFIG: 2 exact rows  Items: 2
   Description: Remove obsolete settings
   Recovery: AVAILABLE until 2027-03-24T10:30:00Z
   Recovered items: 1, 2
```

`RECOVERED` means all original items are complete. A successful subset can remain `APPLIED`; `recovered_item_ids` identifies the completed items. The original operation ID and `applied_at` remain unchanged.

### Housekeeping

```text
✅ Housekeeping (dry run): eligible 2, purged 0, skipped 1, failed 0
```

Execution omits `(dry run)` and reports the actual purged count. A failed count is not a successful outcome.

### JSON Output

`--json` prints one JSON object without headings, progress text or next-command hints. Names and timestamps retain their API values; human-readable formatting must not change this contract. Snapshots are excluded unless a verified preview is requested. Internal encoded payload/receipt fields are always excluded; the structured domain `receipt` remains available.

Example list response for `--limit 1`:

```json
{
  "success": true,
  "object_type": "TABU",
  "object_name": "ZTABLE_CONFIG",
  "items": [
    {
      "operation_id": "8ce3444a-0207-4b38-985f-04c22db1f133",
      "command": "customize",
      "operation": "delete",
      "object_type": "TABU",
      "object_name": "ZTABLE_CONFIG",
      "description": "Remove obsolete settings",
      "status": "APPLIED",
      "item_count": 2,
      "applied_at": "2026-12-24T10:30:00Z",
      "backup_state": "AVAILABLE",
      "recover_until": "2027-03-24T10:30:00Z"
    }
  ],
  "next_before": "8ce3444a-0207-4b38-985f-04c22db1f133"
}
```

| Response | Fields |
|----------|--------|
| list | `success`, filters, metadata `items`, `next_before`. An unspecified filter is `""`; no further page is `null`. |
| show, recover | Original `operation_id`, `command`/`operation`, `target_kind`/`target_name`/`target_summary`, `description`, `applied_at`, `status`, `item_count`, `item_ids`, `recovered_item_ids`, `backup_state`, `recover_until`, `recovery_policy` and latest domain `receipt`. `item_ids` and `recovery_options` may be omitted when unavailable; recovery options describe subset, transport and local-mode capabilities. |
| show --preview | Show fields plus `preview: { "view_type": "table_rows", "view_version": 1, "data": { "items": [...] } }`. The item contents depend on the recording command. |
| housekeeping | `success`, `dry_run`, `eligible`, `purged`, `skipped`, `failed`. |
| Error | `success: false`, `code`, `error`, and operation ID when known. An unconfirmed recovery additionally reports `status: "UNCERTAIN"`. |

## Errors

```text
❌ RECOVERY_CONFLICT: Selected items no longer match the recorded after-state
   Operation: 8ce3444a-0207-4b38-985f-04c22db1f133
```

```json
{
  "success": false,
  "code": "RECOVERY_CONFLICT",
  "error": "Selected items no longer match the recorded after-state",
  "operation_id": "8ce3444a-0207-4b38-985f-04c22db1f133"
}
```

Messages depend on the backend; codes define the failure category. Failures exit nonzero.

| Code | Meaning |
|------|---------|
| `INVALID_REQUEST` | Invalid action, ID, item selection or option combination. |
| `NOT_FOUND` / `NOT_AUTHORIZED` | Record unavailable or required permission missing. |
| `UNSUPPORTED_OPERATION` | Unsupported protocol, adapter, renderer or transaction model. |
| `INVALID_CONFIGURATION` | Invalid shared SAP retention settings. |
| `STALE` / `SCHEMA_CHANGED` | Current state, schema or policy no longer matches. |
| `RECOVERY_CONFLICT` | Selected recovery would overwrite later data; the remaining selection is not partially committed. |
| `RECOVERY_EXPIRED` / `RECOVERY_PURGED` | Snapshot unavailable for new recovery or full preview. |
| `BATCH_LIMIT_EXCEEDED` | Complete count/byte bounds exceeded; no chunk commits. |
| `INTEGRITY_ERROR` | Snapshot or recorded outcome cannot be verified safely. |
| `TRANSPORT_ERROR` / `EXECUTION_ERROR` | Execution failed or the outcome could not be confirmed. |

After a lost recovery response, inspect the same operation ID before retrying. `UNCERTAIN` and timeout do not prove rollback; the CLI does not automatically repeat recovery.

## Request and Response

The CLI checks capabilities with `GET /sap/bc/z_abapgit_agent/operation` before any action POST or transport hook. The backend must advertise protocol 2 and the requested action.

Actions use `POST /sap/bc/z_abapgit_agent/operation`:

| Action | Required members | Optional members |
|--------|------------------|------------------|
| `list` | `action`, `object_type` or `object_name` | Other filter, `limit` (20), `before_id`. |
| `show` | `action`, `operation_id` | `include_preview` (false). |
| `recover` | `action`, `operation_id` | String `item_ids`, `transport`, `no_transport` (false). |
| `housekeeping` | `action` | `dry_run` (true). |

User/client come from authentication; the recording adapter comes from the journal. Unknown or irrelevant request members fail. See the JSON output section for CLI response fields and [Recoverable Operations](../architecture/recoverable-operations.md) for the shared protocol and transaction boundaries.

## Examples

```bash
# Find recorded table-content changes
abapgit-agent operation list --object-type TABU --object-name ZTABLE_CONFIG

# Inspect metadata or explicitly disclose the snapshot
abapgit-agent operation show --id 8ce3444a-0207-4b38-985f-04c22db1f133
abapgit-agent operation show --id 8ce3444a-0207-4b38-985f-04c22db1f133 --preview --json

# Recover selected item IDs using a new transport
abapgit-agent operation recover --id 8ce3444a-0207-4b38-985f-04c22db1f133 \
  --items 1 --transport DEVK900456

# Recover all items locally, where permitted
abapgit-agent operation recover --id 8ce3444a-0207-4b38-985f-04c22db1f133 --no-transport

# Administrator: inspect eligibility before explicitly purging
abapgit-agent operation housekeeping --dry-run --json
abapgit-agent operation housekeeping --execute --json
```

## Related Commands

- [customize](customize-command.md) — Apply and record table changes.
- [preview](../explore/preview-command.md) — Read current data, not a recorded snapshot.
- [transport](transport-command.md) — Manage transports separately.
- [Recoverable Operations](../architecture/recoverable-operations.md) — Integrity, transactions and retention configuration.
