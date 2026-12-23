---
layout: default
title: customize - Record Customizing Table Changes
nav_order: 22
parent: Development Commands
---

# `customize` Command

## Overview

Insert, replace or delete customizing table entries and save their recovery snapshot **in the same transaction**. The command returns the recorded operation ID after applying the change. There is no separate prepare, approval or commit step.

Eligible tables are active transparent tables with delivery class `C` or `E`. Their entries are not managed by abapGit. This command performs direct table maintenance, not business APIs or SM30 events; do not use it for changes requiring those effects. SAP authorization, client-change policy and transport rules remain mandatory.

Shared defaults are 90-day recovery retention, at most 100 entries and a 1 MiB complete payload. No per-table registration is required.

## Usage

```bash
# Insert or replace one complete row
abapgit-agent customize ZTABLE_CONFIG --set KEY=MYAPP VALUE=active --transport DEVK900001

# Delete one entry, after confirmation in the normal conversation
abapgit-agent customize ZTABLE_CONFIG --delete --key KEY=MYAPP --no-transport \
  --description "Remove obsolete setting" --notes "Confirmed this exact key"

# Delete a bounded batch
abapgit-agent customize ZTABLE_CONFIG --delete --keys-file keys.json --no-transport --json

# Recover an incorrect deletion directly
abapgit-agent operation recover --id <operation-id> --no-transport
```

## Parameters

| Parameter | Required | Description |
|-----------|----------|-------------|
| `<table>` | Yes | Active transparent delivery-class C/E table. |
| `--set <field=value> ...` | Set mode | Complete non-client primary key and fields to write. Omitted non-key fields become initial. |
| `--delete` | Delete mode | Delete exactly the keys supplied with `--key` or `--keys-file`. |
| `--key <field=value> ...` | Single deletion | Complete non-client primary key. |
| `--keys-file <path>` | Batch deletion | UTF-8 JSON array of complete key objects with string values. |
| `--transport <TRKORR>`, `-t` | No | Existing open customizing request/task with an owned modifiable task. |
| `--no-transport` | No | Explicit local change where SAP policy permits it. |
| `--description <text>` | No | Single-line label, at most 200 characters; retained in history. |
| `--notes <text>` | No | At most 2000 characters; retained with the snapshot and disclosed only by explicit full preview. |
| `--json` | No | One structured response; failures exit nonzero. |
| `--help`, `-h` | No | Help without configuration or SAP access. |

Use exactly one of `--set` or `--delete`. Use exactly one of `--key` or `--keys-file` for deletion. Missing values, unknown flags, duplicate fields/keys, wildcards and SQL filters are rejected. No `--yes`, `--force` or review flag exists.

### Transport resolution

Priority: explicit CLI number, `.abapGitAgent` configuration, `ABAP_TRANSPORT`, then the existing-only customizing picker/hook. `--no-transport` disables selection and conflicts with `--transport`.

Local packages or packages without transport recording do not require a transport. Transportable tables require a suitable request/task or an explicitly permitted local mode. Automatic-recording client policy cannot be bypassed with local mode. The command never creates tasks implicitly or records the whole table instead of the selected keys.

## Output

```text
✅ APPLIED and recorded: 8ce3444a-0207-4b38-985f-04c22db1f133
   Table: ZTABLE_CONFIG  Operation: delete  Items: 2
   Inspect: abapgit-agent operation show --id 8ce3444a-0207-4b38-985f-04c22db1f133 --preview
   Recover: abapgit-agent operation recover --id 8ce3444a-0207-4b38-985f-04c22db1f133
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
  "backup_state": "AVAILABLE",
  "recovery_policy": { "mode": "days", "days": 90 }
}
```

Ordinary output excludes before/after rows and detailed notes. `APPLIED` means the change and snapshot committed together. A lost or malformed response after the POST reports `UNCERTAIN`; a timeout does not prove rollback. Inspect the returned ID before retrying. If no ID was received, first list `operation list --object-type TABU --object-name <table>` and inspect the relevant record. The CLI does not automatically repeat the change. Failures before the POST and definite backend rejections are not marked uncertain.

## Validation

| Check | Error |
|-------|-------|
| Backend lacks direct-record protocol 2 | `UNSUPPORTED_OPERATION` before any customize POST |
| Missing/inactive/non-C/E table, unsupported fields or unsafe SQL NULL capture | `UNSUPPORTED_OPERATION` |
| Malformed shared retention settings | `INVALID_CONFIGURATION` |
| Insufficient rights or closed client/system | `NOT_AUTHORIZED` |
| Incomplete/duplicate keys, unknown fields, non-key deletion fields or invalid typed values | `INVALID_REQUEST` |
| Missing deletion row | `NOT_FOUND`; no silent reduction of the batch |
| Count/byte bounds exceeded | `BATCH_LIMIT_EXCEEDED`; no separate chunk commits |
| Incompatible schema, corrupt snapshot or changed selected state | `SCHEMA_CHANGED`, `INTEGRITY_ERROR`, `STALE` |
| Invalid request/task or failed exact-key recording | `TRANSPORT_ERROR` |
| Target or journal write fails | `EXECUTION_ERROR`; rollback before commit |

SAP supplies the client field; never include MANDT or another managed client field. Preserve string values, leading zeros and trailing blanks. The backend validates DDIC conversions and full-row round trips; floating/deep fields and non-character-like keys need a supported lossless adapter.

## Transport Types

Customizing uses request type `W` with an existing owned modifiable `Q` task in the current client; workbench requests are not accepted. A recovery resolves a new request/task or permitted local mode, never implicitly reuses the original request. No task creation or release is part of this command.

## Examples

```json
[
  { "KEY": "FEATURE_A" },
  { "KEY": "FEATURE_B" }
]
```

Before deleting, inspect the exact current rows with the existing `preview` command and obtain the person's confirmation in the normal conversation. The CLI does not persist an approval workflow or independently prove human intent.

```bash
abapgit-agent operation list --object-type TABU --object-name ZTABLE_CONFIG
abapgit-agent operation show --id <operation-id> --preview
abapgit-agent operation recover --id <operation-id> --items 1 --no-transport
abapgit-agent preview --objects ZTABLE_CONFIG
```

## Notes

- **Set semantics:** insert if absent; otherwise replace the complete row. Unspecified non-key fields become initial.
- **Atomicity:** capture full before/after state, revalidate under native protection, apply selected rows and exact CTS keys, and save the journal outcome in one transaction. Any selected conflict aborts the whole batch.
- **Recovery:** deleted rows are reinserted only if their keys remain absent. Set recovery requires current state to equal the recorded after-state. No overwrite, arbitrary replacement rows or undo chain.
- **Identity:** history targets table contents (`TABU`), not the table definition (`TABL`). External IDs remain hyphenated C36; storage uses a binary UUID.
- **Repeat recovery:** already recovered items are skipped. Recovery updates the original record's recovered-item receipt, without another operation or a new retention deadline.
- **Annotations:** description remains in history. Detailed notes live only in the intact eligible snapshot and are excluded from ordinary/list output.
- **Retention:** default 90 days from the original commit. Existing SAP `TVARVC` parameter `ZABGAGT_RECOVERY_DAYS` (`TYPE=P`, `NUMB=0000`) accepts 1–36500 days or `UNTIL_ADMIN_PURGE`. Later settings do not shorten existing records. Housekeeping purges expired snapshots, not target rows or history. Normal SAP backups may retain older copies.

## Related Commands

| Command | Purpose |
|---------|---------|
| [operation](operation-command.md) | Find, inspect and directly recover recorded changes |
| [preview](../explore/preview-command.md) | Read current table contents |
| [transport](transport-command.md) | Manage transport requests separately |
| [pull](pull-command.md) | Activate ABAP code objects |
