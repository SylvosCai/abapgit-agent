---
layout: default
title: All Commands Overview
nav_order: 1
parent: Reference
---

# Commands Overview

All available CLI commands for abapGit Agent.

See [Object Types and Command Support](reference/object-command-support.md) for supported commands by object type.

> **Shortcut Alias:** Use `abgagt` as a shorter alternative to `abapgit-agent`:
> ```bash
> abgagt pull
> abgagt ref "CORRESPONDING"
> abgagt status
> ```

## Command Reference

### ABAP Integration Commands (Require ABAP Connection)

| Command | Status | Description |
|---------|--------|-------------|
| [init](setup/init-command.md) | ✅ | Initialize local configuration (supports --update) |
| [create](setup/create-command.md) | ✅ | Create online repository in ABAP |
| [delete](setup/delete-command.md) | ✅ | Delete abapGit repository from ABAP |
| [drop](development/drop-command.md) | ✅ | Physically delete a single ABAP object from the system |
| [import](setup/import-command.md) | ✅ | Import objects from ABAP package to git (`--branch` to target a specific branch) |
| [pull](development/pull-command.md) | ✅ | Pull and activate objects in ABAP |
| [syntax](development/syntax-command.md) | ✅ | Check syntax of local source files (BEFORE commit) |
| [inspect](development/inspect-command.md) | ✅ | Syntax check activated ABAP objects (AFTER pull) |
| [tree](explore/tree-command.md) | ✅ | Display package hierarchy tree |
| [list](explore/list-command.md) | ✅ | List ABAP objects in package |
| [unit](development/unit-command.md) | ✅ | Run AUnit tests |
| [view](explore/view-command.md) | ✅ | View ABAP object source code from system |
| [where](explore/where-command.md) | ✅ | Where-used list - find object references |
| [preview](explore/preview-command.md) | ✅ | Preview table/CDS view data |
| [dump](explore/dump-command.md) | ✅ | Query short dumps (ST22) from ABAP system |
| [slg1](explore/slg1-command.md) | ✅ | Read application logs and complete, ordered messages |
| [debug](development/debug-command.md) | ✅ | Interactive ABAP debugger via ADT REST API |
| [run](development/run-command.md) | ✅ | Execute ABAP program (`--program`) or class implementing `IF_OO_ADT_CLASSRUN` (`--class`) |
| [transport](development/transport-command.md) | ✅ | List, create, check, and release SAP transport requests |
| [customize](development/customize-command.md) | ✅ | Apply and record recoverable set/delete changes to SAP customizing entries (delivery class C/E) |
| [operation](development/operation-command.md) | ✅ | Find recorded changes, inspect snapshots and recover directly; manage housekeeping |
| [so10](development/so10-command.md) | ✅ | Manage SAPscript standard texts (SO10) |
| [hana](development/hana-command.md) | ✅ | Manage HANA repository views (`view deploy/import/list/drop/preview`), query the HANA catalog (`schema list/tables/fields`), and preview raw tables (`table preview`) |
| [status](utility/status-command.md) | ✅ | Status check - verify config and repo existence |
| [health](utility/health-command.md) | ✅ | Health check |
| [upgrade](utility/upgrade-command.md) | ✅ | Upgrade CLI and/or ABAP backend |

### Offline Commands (No ABAP Connection Required)

| Command | Status | Description |
|---------|--------|-------------|
| [exclude](setup/exclude-command.md) | ✅ | Remove git-tracked files matching `exclude` config (patterns + unsupportedTypes) from git (ABAP objects untouched) |
| [lint](development/lint-command.md) | ✅ | Static analysis on changed sources, with opt-in embedded keyword-only checks (no ABAP connection) |
| [guide](utility/guide-command.md) | ✅ | Show full bundled ABAP development guide |
| [ref](utility/ref-command.md) | ✅ | Search ABAP reference repositories (topics, patterns, export) |

### Central Configuration Commands (POSIX)

Implemented on this feature branch, not yet released. Windows central mode fails closed. See the [Central Systems and Credentials architecture and verification limits](architecture/central-systems-client-logons.md). All listed metadata operations are local and require no SAP connection or credential retrieval.

| Command | Status | Description |
|---------|--------|-------------|
| [system](setup/system-command.md) | Implemented | `create`, `list`: add/list reusable central system endpoints |
| [logon](setup/logon-command.md) | Implemented | `create`, `list`, `current`, `use`: add clients and inspect/save client selection; global `--logon-client` override |
| [credential](utility/credential-command.md) | Implemented | `create` Git profiles, `register` custom helpers, `adapters` metadata listing; file-provider passwords maintained manually |

---

## Quick Start

### New Project Setup

```bash
# 1. Initialize local configuration
abapgit-agent init --package ZMY_PACKAGE

# 2. Choose one .abapGitAgent format:
#    legacy flat credentials, or central system/client/gitProfile references
vim .abapGitAgent

# 3. Commit and push new files to git
git add . && git commit -m "Initial commit" && git push origin main

# 4. Create online repository in ABAP
abapgit-agent create

# 5. Import objects from ABAP package to git
abapgit-agent import

# 6. Pull new objects imported from ABAP package
git pull origin main

# 7. Activate in ABAP
abapgit-agent pull
```

### Update Existing Project

```bash
# Update files (CLAUDE.md, copilot-instructions.md, guidelines) to latest version
abapgit-agent init --update
```

---

## Daily Development

```bash
# Force clean re-installation of a broken object
abapgit-agent drop --files src/zcl_my_class.clas.abap --pull

# Pull changes from git and activate in ABAP (auto-detects git remote)
abapgit-agent pull

# Pull specific files only (faster for small changes)
abapgit-agent pull --files src/zcl_my_class.clas.abap

# Force pull through a conflict (e.g. deliberate branch switch)
abapgit-agent pull --files src/zcl_my_class.clas.abap --conflict-mode ignore

# Syntax check LOCAL source BEFORE commit (fast, no pull needed)
abapgit-agent syntax --files src/zcl_my_class.clas.abap

# Run abaplint static analysis on changed files (offline, no ABAP connection)
abapgit-agent lint
abapgit-agent lint --base main                          # diff against specific branch
abapgit-agent lint --files src/zcl_my_class.clas.abap   # explicit files

# Syntax check ACTIVATED code AFTER pull (uses Code Inspector)
abapgit-agent inspect --files src/zcl_my_class.clas.abap

# Run unit tests
abapgit-agent unit --files src/zcl_my_test.clas.testclasses.abap

# Display package hierarchy
abapgit-agent tree --package '$MY_PACKAGE'

# List objects in package with filtering
abapgit-agent list --package '$MY_PACKAGE'
abapgit-agent list --package '$MY_PACKAGE' --type CLAS,INTF
abapgit-agent list --package '$MY_PACKAGE' --name 'ZCL_*'

# View object definitions (classes, interfaces, tables, data elements)
abapgit-agent view --objects ZCL_MY_CLASS
abapgit-agent view --objects SFLIGHT --type TABL
abapgit-agent view --objects ZCL_MY_CLASS --full          # all sections, clean source
abapgit-agent view --objects ZCL_MY_CLASS --full --lines  # with dual line numbers for debugging

# Find where an object is used (where-used list)
abapgit-agent where --objects ZCL_SUT_AUNIT_RUNNER
abapgit-agent where --objects ZIF_ABGAGT_COMMAND
abapgit-agent where --objects ZCL_AGENT --type CLAS

# Preview table/CDS view data
abapgit-agent preview --objects SFLIGHT
abapgit-agent preview --objects ZC_MY_CDS_VIEW --type DDLS

# Query short dumps (ST22) - investigate runtime errors
abapgit-agent dump --date TODAY
abapgit-agent dump --user DEVELOPER --date TODAY --detail 1

# Execute an ABAP program or class (IF_OO_ADT_CLASSRUN) — no SAP GUI needed
abapgit-agent run --program ZMY_REPORT
abapgit-agent run --class ZCL_MY_RUNNER

# Debug ABAP code interactively via ADT
abapgit-agent debug set --files abap/zcl_my_class.clas.abap:42
abapgit-agent debug attach                    # human REPL mode
abapgit-agent debug attach --json             # scripted AI mode (emits JSON, starts daemon)
abapgit-agent debug stack --json
abapgit-agent debug vars --json
abapgit-agent debug step --type over --json
abapgit-agent debug step --type continue --json

# Check configuration
abapgit-agent status

# Verify ABAP connection
abapgit-agent health

# Prepare customizing changes; target entries are not yet changed
abapgit-agent customize ZAPP_CONFIG --set CONFIG_KEY=FEATURE_X CONFIG_VALUE=X --no-transport
abapgit-agent customize ZAPP_CONFIG --delete --key CONFIG_KEY=FEATURE_X --no-transport

# Find historical operations by object type and name without remembering their IDs
abapgit-agent operation list --object-type TABU --object-name ZAPP_CONFIG

# Inspect the recorded snapshot explicitly
abapgit-agent operation show --id <operation-id> --preview

# Recover directly on the original ID, without another commit step
abapgit-agent operation recover --id <operation-id> --no-transport

# Manage HANA repository views (.attributeview / .calculationview)
abapgit-agent hana view list   --package com.example.myapp
abapgit-agent hana view deploy --file hana/com/example/myapp/SalesAnalytics.calculationview --force
abapgit-agent hana view import --package com.example.myapp
abapgit-agent hana view drop    --file hana/com/example/myapp/SalesAnalytics.calculationview
abapgit-agent hana view preview --file hana/com/example/myapp/SalesAnalytics.calculationview --limit 20

# Query the HANA catalog (find schemas, tables, columns before authoring views)
abapgit-agent hana schema list   --filter '%CORE%'
abapgit-agent hana schema tables --schema SAP_FRA_CORE_S4 --filter 'T001%'
abapgit-agent hana schema fields --schema SAP_FRA_CORE_S4 --table T001

# Preview rows from a raw HANA table (input data of a view)
abapgit-agent hana table preview --schema SAP_FRA_CORE_S4 --table T001 --limit 10
abapgit-agent hana table preview --logical-schema FRA_CORE_ERP --table T001  # resolved via DB_SCHEMA_MAP
```

### Offline Reference

```bash
# Read the full bundled ABAP development guide
abapgit-agent guide

# Print only the path to the guide file
abapgit-agent guide --path

# Search for ABAP syntax patterns (no ABAP connection needed)
abapgit-agent ref "CORRESPONDING"
abapgit-agent ref "FILTER #"
abapgit-agent ref "CX_SY_"

# View specific topic documentation
abapgit-agent ref --topic exceptions
abapgit-agent ref --topic sql
abapgit-agent ref --topic unit-tests
abapgit-agent ref --topic internal-tables

# List all available topics
abapgit-agent ref --list-topics

# List all reference repositories
abapgit-agent ref --list-repos

# Get JSON output for scripting
abapgit-agent ref "VALUE #(" --json
```

---

## Command Workflow

```
┌─────────────────────────────────────────────────┐
│  init                                           │
│  └── Creates .abapGitAgent, CLAUDE.md, /src/   │
└─────────────────────────────────────────────────┘
                        │
                        ▼
┌─────────────────────────────────────────────────┐
│  git add && git commit && git push              │
│  └── Push initial files to git                  │
└─────────────────────────────────────────────────┘
                        │
                        ▼
┌─────────────────────────────────────────────────┐
│  create                                         │
│  └── Creates online repo in ABAP               │
└─────────────────────────────────────────────────┘
                        │
                        ▼
┌─────────────────────────────────────────────────┐
│  import                                         │
│  └── Stages, commits, pushes objects to git    │
└─────────────────────────────────────────────────┘
                        │
                        ▼
┌─────────────────────────────────────────────────┐
│  git pull                                       │
│  └── Pull imported objects from ABAP package   │
└─────────────────────────────────────────────────┘
                        │
                        ▼
┌─────────────────────────────────────────────────┐
│  pull                                          │
│  └── Activates objects in ABAP                  │
└─────────────────────────────────────────────────┘
```

### Repository Lifecycle

```bash
# Create online repository in ABAP
abapgit-agent create

# Delete repository from ABAP (uses current git remote)
abapgit-agent delete
```

---

## Common Options

### Global Parameters

All commands read configuration from:
- `.abapGitAgent` file in current directory
- Environment variables (`ABAP_HOST`, `ABAP_USER`, `ABAP_PROTOCOL`, etc.)

### RAP Source Support

BDEF (behavior definitions), SRVD (service definitions) and DDLX (CDS metadata extensions) have native source support. This is not full RAP lifecycle/diagnostic support; matching CLI and backend versions and the required SAP dependencies are needed. See [object-file handling architecture](architecture/object-file-handling.md) for the shared file-to-object routing and safety policies.

| Command | BDEF | SRVD | DDLX |
|---------|------|------|------|
| `import`, full `pull` | Supported | Supported | Supported |
| Selective `pull` | Native source selector | Native source selector | Native source selector |
| `drop` | Native/XML identity | Native/XML identity | Native/XML identity |
| `view` | Active source | Active source | Active source |
| `syntax` | Native SAP supplied-source check | Native SAP supplied-source check | Native SAP supplied-source check |
| `lint` | Parser/static checks | No source parser | Parser/static checks |
| `list`, `tree` | Generic TADIR listing/package counts | Generic TADIR listing/package counts | Generic TADIR listing/package counts |
| `where` target | Unsupported | Unsupported | Unsupported |
| `inspect` | SCI variant/system-specific | No verified source-check coverage | No verified source-check coverage |

`tree` is not a RAP BO/dependency graph. A zero-finding SCI result does not prove that the object was checked. SRVB has no dedicated command/publication support; upstream abapGit repository handling is a separate capability.

For selective RAP pull, use the native source filename, not its XML companion. Exactly one native source per object is required, including when using legacy SRVD naming. Dependencies and separate behavior implementation classes are not selected automatically. See [pull safety](development/pull-conflict-detection.md) and [syntax](development/syntax-command.md).

RAP filename selectors decode `#namespace#name` and enforce a 30-character decoded-name limit. This is an agent selector limit, not a universal SAP naming limit.

### File Patterns

| Pattern | Description |
|---------|-------------|
| `zcl_my_class.clas.abap` | ABAP class source |
| `zif_my_intf.intf.abap` | ABAP interface source |
| `zcl_my_test.clas.testclasses.abap` | ABAP test class |
| `zc_my_view.ddls.asddls` | CDS View/Entity |
| `zr_my_bo.bdef.asbdef` + `.bdef.xml` | RAP behavior declaration and metadata; implementation CLAS is separate |
| `zui_my_service.srvd.srvdsrv` + `.srvd.xml` | Service definition and metadata; legacy `.srvd.assrvd` also accepted |
| `zr_my_annotations.ddlx.asddlxs` + `.ddlx.xml` | CDS metadata extension and metadata |
| `zmy_table.tabl.xml` | Table definition (XML-only) |
| `zmy_prog.prog.abap` | ABAP program |
