---
layout: default
title: Conflict Detection
nav_order: 1
parent: pull - Pull & Activate
grand_parent: Development Commands
---

# pull Command - Conflict Detection

## Overview

Conflict detection prevents silent overwrites when an ABAP object has been modified locally (in ADT/SE80) since the last pull, or when switching to a branch whose content has diverged. It is **enabled by default** — every pull checks for conflicts and aborts if any are found.

---

## The Problem

Without conflict detection, `pull` calls abapGit's `deserialize()` unconditionally:

```
1. Developer pulls from git → starts editing object in ADT
2. Developer runs pull again → ADT edits are silently overwritten
```

Or across branches:

```
1. Developer pulls branch b1 (baseline recorded)
2. Developer switches to branch b2 (different content for the same object)
3. Developer runs pull → b2 content overwrites b1 without warning
```

---

## Three Conflict Types

### LOCAL\_EDIT

The system object was modified in ADT/SE80 after the last pull, but git content is unchanged. Pulling would silently overwrite local edits.

```
Pull (baseline SHA recorded)
  → Object edited in ADT                  ← system diverged from baseline
  → Pull same branch again → LOCAL_EDIT conflict
```

### SYSTEM\_EDIT

Both the ABAP system and git were modified since the last pull. Both sides diverged.

```
Pull (baseline SHA recorded)
  → Object edited in ADT                  ← system diverged
  → Someone pushes a new version to git   ← git also diverged
  → Pull again → SYSTEM_EDIT conflict
```

### BRANCH\_SWITCH

Switching to a branch whose content differs from what was last pulled, **and** a different user performed the last pull. Only fires when another developer's pull is at risk of being silently overridden.

```
Developer A pulls branch b1 (baseline: branch=b1, sha=abc, last_pulled_by=A)
  → Developer B pulls branch b2 where same object has sha=xyz
  → BRANCH_SWITCH conflict (last_pulled_by=A ≠ sy-uname=B)
```

Same-user branch switches pass through only when the earlier content checks find no conflicting local change. `SYSTEM_EDIT` is checked first and protects your own edits too:

```
You pull branch b1 (baseline: branch=b1, sha=abc, last_pulled_by=YOU)
  → You pull branch b2 (different content)
  → No conflict — intentional branch switch by same user
```

---

## How It Works

### Tracking Table: `ZABGAGT_OBJ_META`

After every successful pull, a baseline is written to this transparent table:

| Field | Type | Description |
|-------|------|-------------|
| `obj_type` (key) | `tadir-object` | Object type (CLAS, INTF, …) |
| `obj_name` (key) | `tadir-obj_name` | Object name |
| `devclass` | `devclass` | Package (refreshed from TADIR on every pull — handles package moves) |

> **DEVC objects excluded** — `package.devc.xml` always parses to `obj_type=DEVC, obj_name=PACKAGE` regardless of which repository it belongs to. Storing it would cause spurious BRANCH_SWITCH conflicts when different users pull different repositories on a shared system. Package description text has no code worth protecting, so DEVC is skipped entirely.
| `last_git_sha` | `string(40)` | HMAC-SHA1 fingerprint of pulled content; comparable DD04V for supported DTEL files |
| `last_branch` | `string(255)` | Branch that was pulled |
| `last_pulled_at` | `timestampl` | When the pull happened |
| `last_pulled_by` | `syuname` | Who performed the pull |
| `sys_changed_by` | `syuname` | Legacy cached pull user, not the actual editor; not used for editor attribution |

### Detection Logic

Remote or local source-read exceptions abort before deserialization. Pull reports the read failure without importing objects or advancing their baselines; it does not treat a failed read as empty or unchanged content. `--conflict-mode ignore` does not bypass these read guards.

Before calling `deserialize()`, for each file being pulled:

```
Require a valid 40-hex-digit baseline before any idempotency shortcut.
Hash/crypto failures abort; there is no length/content fallback.

current_sha     = HMAC-SHA1( incoming git file content )
local_sha       = HMAC-SHA1( current ABAP system content, via get_files_local() )

git_changed     = current_sha ≠ last_git_sha      (git changed since last pull)
sys_changed     = local_sha   ≠ last_git_sha       (system changed since last pull)
branch_switched = current_branch ≠ last_branch
different_user  = last_pulled_by ≠ sy-uname

Idempotent exit (checked first):
  local_sha = current_sha → system already has the incoming content → skip all checks

SYSTEM_EDIT:    git_changed AND sys_changed
BRANCH_SWITCH:  git_changed AND branch_switched AND different_user
LOCAL_EDIT:     sys_changed AND NOT git_changed

Safe (no conflict):
  - git changed only, same branch           → fast-forward update
  - branch switched, same SHA              → branches have identical content
  - branch switched, same user             → allowed only after content checks
  - local_sha = current_sha (any scenario) → idempotent pull, system already up to date
  - no baseline (first pull)               → skipped, baseline created after pull
```

### Why Content SHA (Not Timestamps)

VRSD (SAP version management) is only updated when objects are added to transport requests. Objects in local packages (prefix `$`) never get VRSD entries, making timestamp-based detection unreliable. Content SHA comparison works for all package types. The fingerprint is for change detection, not authentication.

### Fingerprint Compatibility and Limits

The existing HMAC-SHA1 algorithm, fixed key and metadata schema are retained. Valid fingerprints from earlier successful pulls remain comparable; there is no new hash algorithm or table migration.

Historical `sha_...` length/content fallbacks, empty values and malformed fingerprints cannot establish a trustworthy baseline. They are not a new SHA algorithm version: valid historical HMAC-SHA1 fingerprints remain compatible. Normal conflict-checked pulls abort before import, even when current Git and native content match. The error identifies the stored format as `legacy fallback`, `empty` or `malformed`; it does not claim that a `LOCAL_EDIT` or `SYSTEM_EDIT` occurred.

### Recover an Untrusted Baseline

Example:

```text
Untrusted conflict baseline for CLAS ZCL_MY_CLASS (legacy fallback); cannot verify local edits. No import. Review Git/SAP; approve file-scoped --conflict-mode ignore.
```

1. Read the metadata for the named object and compare the selected Git revision with the active SAP source and any class companion files. Do not infer safety from the last pull user or timestamp.
2. Preserve any SAP edits before proceeding. Only after explicit review and approval, run one recovery for the selected object bundle:

   ```bash
   abapgit-agent pull --files src/zcl_my_class.clas.abap --conflict-mode ignore
   ```

   Use the actual repository path. This bypasses content conflict checks for the selected bundle and can overwrite SAP edits; it does not bypass source guards or activation.
3. Confirm successful import/activation, then verify that the named object's `LAST_GIT_SHA` is a valid 40-hex fingerprint. Metadata is refreshed only after a successful pull; failed or cancelled pulls do not establish a new baseline. Return to normal conflict checking for subsequent pulls.

Do not clear the table, bulk-fill baselines from current native content or set a permanent global ignore policy to migrate old values. `upgrade --match` also uses normal pull and does not bypass an untrusted baseline. Its CLI/API version warning is separate from this conflict-protection error; updating the health version label alone does not verify the whole backend.

Git and native serialization are compared with object-specific source policy. For simple elementary CHAR DTEL files containing only DD04V, typed comparison preserves meaningful fields and accounts for omitted default OUTPUTLEN, field ordering, technical change timestamps and the unrecognized PARAMID element that abapGit discards. Explicit nondefault OUTPUTLEN and the actual MEMORYID field remain protected. Unknown fields, duplicate fields, overflow, domain/conversion-exit definitions, translations, longtexts and other business nodes stay exact rather than being discarded.

Successful pulls store the comparable DD04V fingerprint for these supported DTEL files. Raw legacy content remains a baseline candidate; an unchanged comparable Git/native pair still uses the existing idempotency shortcut, only after validating the baseline. An old handcrafted baseline that cannot be matched safely can still conflict and requires object-specific review, not an automatic reset. The HMAC algorithm and metadata schema do not change.

Other serializer-only differences can produce conservative false conflicts; no blanket whitespace normalization or same-user bypass is applied. This is not a transaction lock or an atomic guarantee against edits made between the conflict check and deserialization. Coordinate imports with other editors when that matters.

Crypto failures now report their cause and abort instead of returning a weak fingerprint. If the installed crypto API fails, pulls remain blocked until that failure is resolved. No post-import native checkpoint or abapGit API change is required by this design.

### Bootstrap Behavior (First Pull)

No baseline exists → baseline comparison is skipped, but hashing is preflighted before import → source guards and import/activation still run → baseline written only after success.

For BDEF/SRVD/DDLX, exactly one native source per identity is required. Missing, duplicate or malformed sources and required local read/UTF-8 failures abort before deserialization, even on the first pull or with `--conflict-mode ignore`. Canonical and legacy SRVD files together count as duplicate source.

Protection follows the installed abapGit serialized source version; it is not universal active/inactive draft protection. Complete CLAS main/local/test conflict bundles and behavior-pool auto-selection are outside this scope.

| Pull # | Baseline exists? | Conflict detection |
|--------|------------------|--------------------|
| 1st | No | Baseline comparison skipped — baseline created only after successful pull |
| 2nd+ | Yes | Active |

---

## Output

### Conflict Aborted

```
⚠️  Pull aborted — 1 conflict(s) detected

────────────────────────────────────────────────────────────────────────────────
Pull aborted — 1 conflict(s) detected

Object:        CLAS ZCL_MY_CLASS
Conflict type: LOCAL_EDIT
Local content differs from the baseline; editor unknown (last pull by DEVELOPER1)
Git content unchanged — pull would overwrite local edits

To override: abapgit-agent pull --conflict-mode ignore
```

```
Object:        CLAS ZCL_MY_CLASS
Conflict type: SYSTEM_EDIT
Git changed:   abc1234... → def5678...
Local content differs from the baseline; editor unknown (last pull by DEVELOPER1)
```

```
Object:        CLAS ZCL_MY_CLASS
Conflict type: BRANCH_SWITCH
Branch:        main → feature/my-branch
Git changed:   abc1234... → xyz9876...
Last pull by DEVELOPER1 (different user) — unexpected branch state
```

### No Conflicts

Pull proceeds as normal — no additional output. Baseline is silently updated after each successful pull.

---

## Implementation Files

| File | Description |
|------|-------------|
| `abap/zabgagt_obj_meta.tabl.xml` | Metadata tracking table |
| `abap/zif_abgagt_conflict_detector.intf.abap` | Conflict detector interface |
| `abap/zcl_abgagt_conflict_detector.clas.abap` | Core detection logic |
| `abap/zcl_abgagt_conflict_detector.clas.testclasses.abap` | ABAP unit tests |
| `abap/zif_abgagt_agent.intf.abap` | `iv_conflict_mode` added to `pull()` |
| `abap/zcl_abgagt_agent.clas.abap` | Conflict check + metadata store in `pull()`; generic source-policy delegation |
| `abap/zif_abgagt_source_file_policy.intf.abap` | Generic source-file policy interface |
| `abap/zcl_abgagt_source_file_policy.clas.abap` | Native source identity/read validation, including RAP policy |
| `abap/zcl_abgagt_command_pull.clas.abap` | `conflict_mode` in params struct |
| `src/commands/pull.js` | `--conflict-mode` flag |
| `tests/integration/conflict-runner.js` | Six scenarios in the dedicated conflict repository, plus owned-fixture cleanup in `finally` |

---

## Configuration

### CLI Flag (highest priority)

```bash
abapgit-agent pull --conflict-mode ignore   # bypass for this run
abapgit-agent pull --conflict-mode abort    # force on for this run
```

### Project Config (`.abapgit-agent.json`)

Set the default mode for all developers on a project:

```json
{
  "conflictDetection": {
    "mode": "ignore",
    "reason": "Single-developer project — conflict detection not needed"
  }
}
```

| Field | Values | Default | Description |
|-------|--------|---------|-------------|
| `mode` | `"abort"`, `"ignore"` | `"abort"` | Default conflict detection behaviour |
| `reason` | string | `null` | Optional explanation (not currently shown in output) |

### Precedence

```
CLI --conflict-mode flag  >  .abapgit-agent.json conflictDetection.mode  >  "abort"
```

---

## Key Behaviors

1. **Always on by default** — `abort` is the default; use `--conflict-mode ignore` or project config to bypass
2. **First pull skips baseline comparison** — hashing is still preflighted before import; source guards, deserialization and activation still apply; success is not guaranteed
3. **Per-object tracking** — each object has its own baseline
4. **Content SHA, not timestamps** — works for all package types including local `$` packages
5. **Store after success only** — baseline never updated when pull fails or is aborted
6. **DEVCLASS auto-refreshed** — `devclass` is read from TADIR on every pull; package moves are handled automatically
7. **Idempotent pulls require a trusted baseline** — after baseline validation, matching system/incoming content (`local_sha = current_sha`) skips content conflict checks. Hash failures and weak historical fingerprints still abort.
8. **BRANCH_SWITCH is user-aware** — only fires when a *different* user last pulled from another branch (unexpected shared-system state). The earlier `SYSTEM_EDIT` check still protects changes made by the same user.
9. **DEVC objects are never tracked** — `package.devc.xml` is skipped in both conflict detection and metadata storage to prevent cross-repo false positives on shared systems.
