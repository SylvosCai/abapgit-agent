---
layout: default
title: lint - Static Analysis
nav_order: 6
parent: Development Commands
---

# lint Command

## Overview

Run abaplint static analysis on changed ABAP files. Scopes the check to only the files that
changed (relative to a base branch or the last commit) so feedback is fast even in large repos.
There is no `--all` option: both upstream and embedded checks stay scoped to changed or
explicitly selected files, avoiding repository-wide checks in large repositories.

Does **not** require an ABAP connection — analyzes local source files. `npx` may need network access to download abaplint.

### RAP Lint Boundaries

Native BDEF/DDLX changes use parser/static checks and XML companions; SRVD has no source parser. abaplint **2.120.103** was verified, not established as a universal minimum. Omitted parser rules are enabled for selected types while explicit `false` remains respected. Engine failures/missing reports fail rather than fabricate a clean result. This is not native SAP semantic validation. See the [support matrix](../commands.md#rap-source-support).

## Command

```bash
# Lint changed files (auto-detected from git)
abapgit-agent lint

# Lint changed files relative to a specific base branch
abapgit-agent lint --base main

# Lint specific files explicitly
abapgit-agent lint --files src/zcl_my_class.clas.abap,src/zcl_my_class.clas.testclasses.abap

# Use a custom abaplint config file
abapgit-agent lint --config path/to/.abaplint.json

# Output results in CheckStyle XML format (for CI reporting)
abapgit-agent lint --outformat checkstyle --outfile reports/abaplint-results.xml
```

## Prerequisites

- `.abaplint.json` must exist in the project root (or pass `--config`)
- `npx` must be available (Node.js installed)
- No ABAP connection required
- BDEF parsing requires an abaplint version with `bdef_parser_error` (verified with **2.120.103**). The command uses `@latest`; an incompatible cached version or missing report fails visibly.

## Parameters

| Parameter | Required | Default | Description |
|-----------|----------|---------|-------------|
| `--config` | No | `.abaplint.json` | Path to abaplint config file |
| `--base` | No | auto-detected | Base branch for git diff (e.g. `main`) |
| `--files` | No | auto-detected | Comma-separated list of `.abap`, `.asddls`, `.bdef.asbdef` or `.ddlx.asddlxs` sources |
| `--outformat` | No | — | Output format (e.g. `checkstyle`) |
| `--outfile` | No | — | Write output to this file instead of stdout |

---

## Embedded Keyword-Only Check

This opt-in check is delivered with `abapgit-agent`, not installed as a custom abaplint
plugin. Enable it in the same `.abaplint.json` used locally and in CI:

```json
{
  "global": { "files": "/src/**/*.abap" },
  "rules": { "keyword_case": false },
  "abapgitAgent": {
    "keywordCase": {
      "enabled": true,
      "ignoreGlobalDefinitions": true
    }
  }
}
```

- `enabled` defaults to `false`. Repositories without this setting keep normal abaplint
  rules. Unknown agent settings and non-boolean values fail visibly.
- When enabled, the agent removes the `abapgitAgent` section from the temporary config
  passed to upstream abaplint and disables upstream `keyword_case` for that invocation.
  The repository config is never rewritten; all other rules remain enabled as configured.
- A bundled, pinned `@abaplint/core` parser distinguishes grammar keyword nodes from
  identifier nodes. Keywords must be uppercase; identifiers such as `SalesOrderID`, CDS
  view names and implementation method names are not case-checked. Comments, literals
  and string-template text are not scanned as keywords.
- `ignoreGlobalDefinitions` defaults to `true`: skip global class/interface definition
  sections and global CLASS IMPLEMENTATION/ENDCLASS boundaries. Local definitions and
  method bodies are still checked. Set it to `false` to check those global sections too.
- Only `.abap` files are checked by the embedded rule. DDLS/BDEF/DDLX retain their upstream
  parser/rules. Expanded macros and native SQL are not keyword-checked; unparseable ABAP
  fails with a parser diagnostic instead of being silently treated as clean.
- Diagnostics use `abapgit-agent.keyword_case`, retain exact file/line/column positions,
  and merge into the normal text/Checkstyle report. All offending keyword tokens are
  reported: there is no hidden ten-entry cap and no automatic source rewriting.
- Existing global exclusions and `global.noIssues` are respected. Dependency sources are
  available to upstream abaplint for resolution, but only selected/changed sources are
  reported by either checker.
- Both engines' warnings are displayed but only error-severity findings fail the command.
  Tool errors, missing/non-Checkstyle reports and embedded parser failures remain fatal.

The pinned parser requires **Node.js 22 or newer when this feature is enabled**. It is an
optional package dependency to avoid raising the Node.js requirement for existing commands;
installations using `--omit=optional` cannot enable this check and fail with an actionable
message. Upstream abaplint is still invoked through `npx @abaplint/cli@latest`.

### Delivery and CI

Upgrade the installed agent on developer machines and Jenkins, then enable the setting in
an ABAP repository. Jenkins defaults to `lintScope: 'changed'`, using the existing `--files`
path; reusable lint stages also use changed files. The pre-existing explicit
`lintScope: 'full'` remains an upstream-only compatibility mode, not the embedded checker
path. Jenkins should gate error severity, not all warnings. Deploy the agent before the
corresponding shared-library change. Plain `npx abaplint` cannot run the
embedded rule; use the agent entry point for enforcement.

Verification requires real parser fixtures (keywords versus identifiers/comments/literals,
SQL, generated/local definitions, more than ten findings, parse failures) plus command
integration tests for opt-in stripping, scopes, merged XML, warnings and failure cleanup.
Mocked Jenkins tests verify routing and gates; they are not native Jenkins/SAP evidence.

## File Detection

When `--files` is not given, changed files are detected automatically:

| Context | Detection Method |
|---------|-----------------|
| CI with `CHANGE_TARGET` env var set (PR build) | `git diff origin/$CHANGE_TARGET...HEAD -- '*.abap' '*.asddls' '*.asbdef' '*.asddlxs'` |
| `--base <branch>` given | `git diff <branch>...HEAD -- '*.abap' '*.asddls' '*.asbdef' '*.asddlxs'` |
| Local with uncommitted changes | `git diff HEAD -- '*.abap' '*.asddls' '*.asbdef' '*.asddlxs'` |
| Local with no uncommitted changes | `git diff HEAD~1 HEAD -- '*.abap' '*.asddls' '*.asbdef' '*.asddlxs'` |

Detected files are filtered to those that exist on disk — deleted files that appear in git diff
output are excluded. Supported file types:
- `.abap` — all ABAP source files (CLAS, INTF, PROG, FUGR, ENHO, etc.)
- `.asddls` — CDS view / view entity sources (DDLS)
- `.bdef.asbdef` — RAP behavior definitions (BDEF)
- `.ddlx.asddlxs` — CDS metadata extensions (DDLX)

SRVD (`.srvdsrv`/`.assrvd`) and DCLS (`.asdcls`) sources are not parsed by abaplint and remain excluded. Source recognition is not native SAP semantic validation.

---

## How It Works

1. Resolve supported ABAP/DDLS/BDEF/DDLX sources to lint (from `--files` or git diff)
2. Load the abaplint config (`.abaplint.json` by default). For selected BDEF/DDLX sources, enable `bdef_parser_error`/`cds_parser_error` when omitted; explicit rule settings are respected.
3. Override `global.files` with selected sources, their XML companions and existing ABAP dependencies. This includes RAP sources even when the original glob only matched `.abap`.
4. Write the scoped config to a temporary `.abaplint-local.json`
5. Run `npx @abaplint/cli@latest` in checkstyle mode to a temp file, then filter output to only the originally changed files (dependency files are included for cross-reference resolution but their issues are suppressed)
6. Print results as human-readable text (or write checkstyle XML if `--outformat checkstyle`)
7. Delete the temporary config and raw output files
8. When opted in, run the embedded keyword-only parser on the selected ABAP files and merge its diagnostics
9. Exit with non-zero if error-severity issues were found in selected files, or either engine could not complete safely

---

## Output

### No Issues

```
Linting 2 file(s):
  src/zcl_my_class.clas.abap
  src/zcl_my_class.clas.testclasses.abap

(abaplint output — no issues reported)
```

### With Issues

```
Linting 1 file(s):
  src/zcl_my_class.clas.abap

src/zcl_my_class.clas.abap(42): keyword_case: Expected upper case keyword
src/zcl_my_class.clas.abap(87): prefer_inline: use inline declaration
```

### No Changed Files

```
No changed lintable ABAP/CDS/RAP sources found — nothing to lint.
```

### CheckStyle output (CI)

```bash
abapgit-agent lint --base main --outformat checkstyle --outfile reports/abaplint-results.xml
```

Produces a standard CheckStyle XML file consumable by Jenkins, GitHub Actions, etc.

---

## Error Handling

| Error | Message |
|-------|---------|
| Config not found | `Error: abaplint config not found: <path>` |
| No config at default path | `Error: abaplint config not found: .abaplint.json` — `Run from the project root, or pass --config <path>.` |
| abaplint crashes, uses an incompatible rule, or produces no report | `abaplint failed to produce a usable report: <diagnostic>` — exits non-zero |

---

## When to Use

Use `lint` as part of the development workflow after making changes, before committing:

```
syntax → lint → commit → push → pull --sync-xml
```

`lint` complements `syntax`:
- `syntax` — checks ABAP syntax by sending the file to the ABAP system (requires connection)
- `lint` — checks static analysis rules offline (no connection needed, catches style/quality issues)

`lint` is also used by CI pipelines to report abaplint findings per pull request.

---

## Example — Daily Workflow

```bash
# 1. Edit ABAP file
# 2. Check syntax against ABAP system
abapgit-agent syntax --files src/zcl_my_class.clas.abap

# 3. Run static analysis offline
abapgit-agent lint

# 4. Commit and push
git add src/zcl_my_class.clas.abap
git commit -m "feat: ..."
git push

# 5. Pull and activate
abapgit-agent pull --files src/zcl_my_class.clas.abap --sync-xml
```

## Example — CI Pipeline

```bash
# Lint only files changed in this PR (CHANGE_TARGET is set automatically by Jenkins)
abapgit-agent lint --outformat checkstyle --outfile reports/abaplint-results.xml
```
