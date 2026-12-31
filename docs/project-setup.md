---
layout: default
title: Project Setup
nav_order: 2
parent: Getting Started
---

# Project Setup

Configure abapgit-agent for an ABAP git repository.

## Quick Start

```bash
# Run from the git repository root
abapgit-agent init --package ZMY_PACKAGE

# Configure .abapGitAgent using one format below

# Verify the connection
abapgit-agent health

# Create the online repository if it does not already exist in abapGit
abapgit-agent create

# Pull from git to SAP
abapgit-agent pull
```

## Prerequisites

- Complete the [installation](install.md)
- Run from the root of a git repository with an `origin` remote
- Know the target ABAP package and source folder

---

## Step 1: Initialize the Repository

```bash
abapgit-agent init --package ZMY_PACKAGE
```

Optional parameters:

- `--folder /src/` (default: `/src/`)
- `--folder-logic PREFIX` (default: `PREFIX`, or use `FULL`)

This command:

- Creates `.abapGitAgent`, `.abapgit.xml`, and `.abapgit-agent.json`
- Creates the configured source folder
- Adds `.abapGitAgent` to `.gitignore`
- Creates AI instruction stubs and `guidelines/objects.local.md`

Standard guidelines remain bundled with the CLI and are available through `abapgit-agent guide` and `abapgit-agent ref`.

`init` creates the backward-compatible legacy flat template. See the [init command](setup/init-command.md) for repository settings.

## Step 2: Choose a Connection Format

Both formats use the ignored repository-local `.abapGitAgent`. Do not combine `system` with flat SAP endpoint/account fields, or `gitProfile` with flat Git account fields.

### Legacy Flat Format

Edit the file created by `init`. Credentials remain in this repository's ignored file:

```json
{
  "host": "your-sap-system.com",
  "sapport": 443,
  "client": "100",
  "user": "TECH_USER",
  "password": "your-password",
  "language": "EN",
  "protocol": "https",
  "gitUsername": "github-username",
  "gitPassword": "github-token",
  "package": "ZMY_PACKAGE",
  "folder": "/src/",
  "folderLogic": "PREFIX"
}
```

See `.abapGitAgent.example` in the repository root.

HTTPS certificates are verified by default; `verifiedTls` does not need to be set. For a private or enterprise CA, set `"caFile": "/path/to/ca-bundle.pem"`, or use Node's `NODE_EXTRA_CA_CERTS` environment variable. Set `"verifiedTls": false` only if verification must be skipped; it disables verification and prints a warning.

### Central Reference Format

Reusable endpoints and provider credentials live in the private personal catalog. The repository keeps aliases and project settings:

```json
{
  "system": "DEV",
  "client": "100",
  "gitProfile": "work-git",
  "package": "ZMY_PACKAGE",
  "folder": "/src/",
  "folderLogic": "PREFIX"
}
```

Create the catalog entries:

```bash
abapgit-agent system create DEV --host your-sap-system.com --port 443
abapgit-agent logon create 100 --system DEV --provider file --user TECH_USER
abapgit-agent credential create work-git --origin https://github.com \
  --provider file --user github-username
```

These commands create metadata only. For `file` providers, add the secret to the private catalog entry, then replace the repository's flat connection fields with `system`, `client`, and `gitProfile`.

Compare `examples/configuration/central/repository.abapGitAgent.json` and `examples/configuration/central/systems.json`. See [Central Systems and Credentials](architecture/central-systems-client-logons.md) for provider and private-file rules.

Repository settings such as `package`, `folder`, `folderLogic`, `workflow`, `referenceFolder`, `testRepos`, and `clientSettings` remain in `.abapGitAgent` in either format.

## Step 3: Verify the Connection

```bash
abapgit-agent health
```

A successful response includes:

```json
{
  "status": "OK",
  "version": "1.x.x"
}
```

## Step 4: Connect and Synchronize the Repository

Create the online repository unless it already exists in the abapGit UI:

```bash
abapgit-agent create
```

Then choose the source of truth:

- **Git repository** — pull and activate its sources in SAP:
  ```bash
  abapgit-agent pull
  ```
- **Existing SAP package** — stage, commit, and push its objects to git:
  ```bash
  abapgit-agent import --message "Initial import from ZMY_PACKAGE"
  ```

See [create](setup/create-command.md), [pull](development/pull-command.md), and [import](setup/import-command.md) for details.
