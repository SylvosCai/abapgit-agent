---
layout: default
title: Recoverable Operations
parent: Architecture
grand_parent: Reference
nav_order: 6
---

# Recoverable Operations

Two actions: **apply a change and record its snapshot together**, then **recover from that record when requested**. There is no persisted preparation, approval, review deadline, hold or separate commit workflow. Before deletion, the agent obtains confirmation of the exact entries in the normal conversation; the backend does not claim to prove human intent.

A command supplies domain-specific capture, validation and compensation. The shared service supplies atomic journaling, authorization, integrity, recovery outcome and retention. This is not a universal undo mechanism for arbitrary commands.

## Command surface

- [customize](../development/customize-command.md) `--set` or `--delete`: apply and record atomically, returning the committed ID.
- [operation](../development/operation-command.md) `list` / `show`: discover metadata and explicitly inspect snapshots.
- `operation recover --id <id> [--items ...]`: recover directly on the original ID.
- `operation housekeeping`: inspect or purge expired snapshots, never target rows or journal history.

External IDs are hyphenated C36; journal keys use `SYSUUID_X16`. Generic history filters canonical `TROBJTYPE` and object name; customize records table contents (`TABU`), not definitions (`TABL`). A record is relevant per command operation, not because every command needs a journal.

## Record and change

```mermaid
flowchart TD
  A[Explicit change request] --> B[Authorize and capture complete before / after]
  B --> C[Revalidate under native domain protection]
  C --> D{All selected preconditions match?}
  D -->|No| E[Rollback: no target change or record]
  D -->|Yes| F[Apply target changes and exact CTS keys]
  F --> G[Write immutable snapshot and APPLIED receipt]
  G --> H[One transaction commit]
  H --> I[Return recorded operation ID]
```

Capture bounded complete typed data, schema identity, stable item IDs and execution settings. Verify the capture again under native protection before the first write. Target changes, exact transport recording and journal outcome belong to the same LUW; the domain must not commit or roll back independently. A missing/changed selected row, failed write, journal failure or count mismatch aborts the whole batch.

The journal is not committed before the change. Its ID is generated before execution so an uncertain commit response can carry the same reference. Before repeating a destructive request, query that ID; a timeout does not prove rollback. The CLI rejects older protocol before any domain POST or transport hook.

## Recover

```mermaid
flowchart TD
  A[Explicit recovery of recorded ID] --> B[Authorize and lock original record]
  B --> C[Validate requested IDs and skip recovered items]
  C --> D{Any items remain?}
  D -->|No| E[Return recorded outcome without another write]
  D -->|Yes| F[Verify original snapshot and retention]
  F --> G[Build inverse using new execution options]
  G --> H{Current selected state equals recorded after-state?}
  H -->|No| I[Rollback: no overwrite or partial recovery]
  H -->|Yes| J[Apply inverse and update recovered-item receipt]
  J --> K[One transaction commit; return original ID]
```

Recovery uses the original snapshot as input. It does not create another operation, copy backup payloads, extend retention or support recovery-of-recovery. Unknown/duplicate IDs are invalid. Repeated recovery skips items already recorded as recovered; a partially recovered record remains `APPLIED`, and `RECOVERED` means all items are complete.

For deletion, insert the complete original row only if its key remains absent. For set-insert, delete only if current data equals recorded after-state. For set-update, restore the complete original row only if current data equals recorded after-state. Any selected conflict aborts the entire remaining selection. Never infer missing data from a failed read, overwrite later changes, broaden keys or guess through schema differences.

Resolve current policy and new recovery transport/local options; do not inherit the original request/task. The original payload, digest and deadline stay unchanged. Recovery updates only the original record's outcome receipt. It cannot rewind external business effects or imported transports.

## ABAP boundaries

`ZIF_ABGAGT_RECOVERABLE`, implemented by the owning command, supplies policy, typed capture, renderer, protected validation, apply, recovery capture/validation/apply and lock release. Internal capture methods are not public workflow phases and do not save preparations.

`ZIF_ABGAGT_RECOVERY_SERVICE`, implemented by `ZCL_ABGAGT_RECOVERY_SERVICE`, exposes `record`, `recover`, `get_status`, `list` and `housekeeping`. Resources and command wrappers inject this interface for tests; production uses the real factory/service. There are no raw-journal setters, caller-selected adapters, fake approval flags or test-mode REST routes.

Use the existing ABAP Test Double Framework for caller/service boundaries; use a stateful domain fake and OSQL doubles when testing actual service transactions. These are isolated tests, not proof of native locks or real CTS atomicity.

## Journal and integrity

One unbuffered client-dependent `ZABGAGT_OP` row stores the whole bounded operation. No per-entry table, local-file backup or Git/CI payload copy is needed.

| Fields | Purpose |
|--------|---------|
| `MANDT`, `OP_ID` | Client and binary identity |
| `COMMAND`, `OPERATION`, `ADAPTER_VERSION` | Owning implementation and compatibility |
| `TARGET_KIND`, `TARGET_NAME`, `TARGET_SUMMARY`, `ITEM_COUNT` | Canonical identity and audit summary |
| `DESCRIPTION`, `REQUESTED_BY`, `APPLIED_AT` | Searchable label, ownership and the single execution timestamp |
| `STATUS`, `RECEIPT` | Recorded outcome and original/recovered item IDs |
| `PAYLOAD`, `PAYLOAD_SHA` | Immutable typed before/after envelope and SHA-256 |
| `RETENTION_MODE`, `RETENTION_DAYS`, `RECOVER_UNTIL` | Frozen recovery guarantee |
| `BACKUP_STATE`, `PURGED_AT`, `PURGED_BY` | Availability and purge audit |

`PAYLOAD` binds ID, owner/client, command, adapter version, description, policy and typed domain snapshot. Hash exact immutable UTF-8 bytes with SHA-256; unavailable hashing fails closed. Verify hash and header/payload identity before recovery or full preview. Do not compare snapshots using presentation JSON or weak prefix/length fingerprints.

`RECEIPT` holds original item IDs, already recovered IDs and the latest domain execution receipt. Validate counts, uniqueness and membership, and compare original IDs with the intact hashed snapshot. Target compensation and recovered-item updates are atomic. Receipt data is execution/audit metadata, not another recovery payload.

Complete typed values must preserve blanks, zeros, dates/times, numeric precision and binary data. The current direct-table adapter rejects unsupported deep/floating fields, non-character-like keys and SQL NULL loss rather than fabricating recoverable data.

## Authorization, conflicts and CTS

The authenticated user/client owns each record; IDs alone grant no rights. Other-owner access requires the configured journal table authorization. Domain table/client/system checks are independent. Protected journal/settings/client tables cannot be customized through this adapter.

Journal E_TABLE protection serializes recovery and purge on an ID. Domain E_TABLE and row/database protection remain through target/receipt commit; existing-row locks and conditional writes protect against races. Do not hold locks waiting for a person. Release domain protection and journal locks on successful and failed exits; do not hide a known outcome with a cleanup exception.

For customize, DDIC delivery-class eligibility does not replace business APIs. CTS uses a pre-existing owned modifiable Q task under a W request, exact complete fixed-width keys and the verified no-new-request/no-DB-commit API mode. Unsupported key encodings or wildcard/truncated keys fail. Enhancements and native LUW behavior still need separate runtime evidence; command integration tests use local/no-transport mode.

## Retention and privacy

Default retention is 90 days from the original successful commit, with 100 items and a 1 MiB complete payload. Existing SAP `TVARVC` parameter `ZABGAGT_RECOVERY_DAYS` (`TYPE=P`, `NUMB=0000`) accepts 1–36500 days or `UNTIL_ADMIN_PURGE`; malformed/ambiguous settings fail closed. No per-table policy table or agent-editable cutoff is needed. Later settings do not shorten existing records.

Expiry immediately blocks new recovery even before physical housekeeping. Administrator-only housekeeping defaults to dry-run, locks/rechecks each timed candidate, clears only payload, keeps metadata/receipt/status and reports failures. Untimed records are not automatic candidates; no arbitrary early-purge option or hold workflow is exposed. A trusted scheduler may invoke housekeeping independently, never as an untrusted PR stage.

Description remains in history; there is no separate notes parameter or response field. Historical snapshot bytes, including any old notes, are not rewritten: verify their original hash and recover them normally. `APPLIED_AT` is the single operation timestamp, set after the domain change and before atomic commit; retention and history ordering use it. Recovery does not change it. History reads audit columns only, with own-user/client filtering, stable applied-time/binary-ID paging and no payload scan. Do not disclose snapshot data in ordinary command output or shared logs. Normal SAP backups may retain older data.

## Contracts and verification

The backend advertises `list`, `show`, `recover`, `housekeeping` and supported domain operations. Customize records changes through `record_set` / `record_delete`. Recovery uses the original `operation_id`, optional stable `item_ids`, and transport or local-mode options. Unsupported actions and flags are rejected before writing.

Verification must cover atomic target/journal rollback, immutable capture, complete keys/typed values, successful record, direct all/subset recovery, no-overwrite conflicts, duplicate recovery, changed policy/schema, corrupted payload/outcome, expiry/purge races, ownership, bounded metadata history, description validation, historical snapshot compatibility, privacy and uncertain responses. Native ABAP, mocked CLI and real local fixture checks are different evidence. Builds, lint, tests and exact-commit CI belong in the final verification reference; documentation itself is not runtime proof.
