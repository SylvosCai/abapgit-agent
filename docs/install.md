---
layout: default
title: Installation
nav_order: 1
parent: Getting Started
---

# Installation

Install the ABAP backend once per SAP system and the CLI on each developer machine.

## Prerequisites

### ABAP System

- SAP user with permission to deploy ABAP objects and maintain SICF services
- [abapGit developer version](https://docs.abapgit.org/user-guide/getting-started/install.html#install-developer-version)

### Local Machine

- Node.js 18+
- Git

---

## Step 1: Deploy the ABAP Backend

Clone this repository with the abapGit developer version and pull it into your agent package. The repository's `.abapgit.xml` deploys the objects from `/abap/`.

## Step 2: Create the SICF Service

1. Run transaction `SICF`
2. Navigate to `/sap/bc/z_abapgit_agent`
3. If it doesn't exist:
   - Right-click `/sap/bc` → **Create Element**
   - **Service Name**: `z_abapgit_agent`
4. Add `ZCL_ABGAGT_REST_HANDLER` to the service's **Handler List**
5. Save and activate the service

## Step 3: Install the CLI

```bash
npm install -g abapgit-agent
abapgit-agent --version
```

For local development of abapgit-agent:

```bash
cd abapgit-agent
npm install
npm link
```

## Next Step

Continue with [Project Setup](project-setup.md) to configure an ABAP repository and verify the backend connection.

For REST endpoint details, see the [API reference](api.md).
