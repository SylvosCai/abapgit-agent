---
nav_exclude: true
---

# abapGit Agent — CLI Tool Development

This is the **abapgit-agent** Node.js CLI project. It has two development surfaces:

- **Node.js CLI** (`src/`, `tests/`) — commands, utils, tests
- **ABAP backend** (`abap/`) — REST handlers, command classes, viewers

## ABAP Development

Run the full ABAP development guide before writing any ABAP code:

```bash
abapgit-agent guide --ai
```

**Never pipe `abapgit-agent guide --ai` or `abapgit-agent ref` through `head`, `tail`, or any truncation command. Always read the full output.**

### Recovery from agent-introduced syntax errors

- Fix errors you introduced locally, verify supplied-source syntax where possible, and push the repair to the same feature branch; no extra approval is needed to publish your own syntax repair.
- If the error prevents agent `pull` from loading, stop retries and send the maintainer the branch, affected object and verified repair. The maintainer will pull directly in abapGit; limit recovery to the affected bundle to preserve unrelated objects.
- Do not use an automatic conflict override or metadata reset. Resume native checks after the maintainer confirms activation.

## Finding Your Way Around

| Task | Start here |
|---|---|
| Understand what commands exist | `docs/commands.md` |
| Read a command's spec | `docs/<category>/<name>-command.md` |
| Fix a CLI bug | `src/commands/<name>.js` + `tests/unit/<name>-command.test.js` |
| Improve docs | `docs/<category>/<name>-command.md` (Jekyll) or `README.md` |
| Understand ABAP architecture | `docs/architecture/` |

## Node.js Development Workflow

```bash
npm test                          # Unit tests (Jest, no ABAP needed)
abapgit-agent <command>           # Manual test

# Integration tests (require .abapGitAgent)
npm run test:setup                # One-time: clone test repos + activate ABAP objects
npm run test:all                  # Full suite
npm run test:cmd                  # CLI command tests only
npm run test:drop                 # drop command tests only
npm run test:customize            # customize command tests only
npm run test:aunit                # ABAP unit tests only
```

See [docs/integration-tests.md](docs/integration-tests.md) for the full integration test guide.

Releases are manual maintainer work: agents must not run release/unrelease scripts (including dry runs), bump release versions, create/push release tags or publish packages.

## Docs Development (Jekyll)

The documentation site uses **Just the Docs** (Jekyll). Config is in `_config.yml` at the repo root — always start Jekyll from the root, not from `docs/`:

```bash
# Start local docs server
bundle exec jekyll serve --livereload --host localhost

# Site is served at: http://localhost:4000/abapgit-agent/
```

## Adding a New Command

Complete these stages in order. Do not implement a new command until the maintainer has reviewed and explicitly approved its spec.

### 1. Write and approve the spec

- Before drafting `docs/<category>/<name>-command.md`, read `docs/setup/init-command.md`, `docs/setup/create-command.md` and `docs/development/pull-command.md` in full. Follow their concise command-reference style and choose sections appropriate to the command; do not impose a fixed section list. Use category-appropriate Jekyll front matter; `parent:` must match the category page's title exactly.
- Describe usage, prerequisites, options/defaults, execution flow, output, errors and relevant behavior in plain language, with generic examples. Include request/response contracts where needed—not discussion history, feature-request rationale or an implementation plan.
- Keep implementation status, progress, investigation evidence and verification results in a temporary work file, not the spec. Define expected behavior in the spec; track acceptance checks and object-matrix relevance in the work file.
- Before maintainer review, check style against the references, consistency of parameters/examples/responses, JSON and front matter. Resolve feedback before implementation; do not advertise the command as available until it is implemented.

### 2. Implement the approved command

- Reuse existing command patterns, helpers and APIs. Implement the CLI and any necessary backend changes together against the approved contracts; do not add backend classes merely because the command calls SAP.
- Add `src/commands/<name>.js`, exporting `{ name, description, requiresAbapConfig, execute(args, context) }`, and register it in `src/commands/index.js`. Handle `--help` / `-h` before validation or system access.
- Where new backend handlers are needed, follow `docs/architecture/`, include their `.clas.abap` and `.clas.xml` files, and register them in `abap/zcl_abgagt_cmd_factory.clas.abap` and `abap/zcl_abgagt_rest_handler.clas.abap` as appropriate.
- Add `tests/unit/<name>-command.test.js` using existing command tests as the pattern, plus backend tests and fixtures where needed. Cover the spec's meaningful behavior and failure cases.

### 3. Verify against the spec

- Run affected unit suites and check help, validation, output and errors against the acceptance criteria.
- For object-type-dependent commands, follow `tests/unit/object-command-support.test.js`, `tests/helpers/object-command-support.js` and existing command suites. Test shared behavior and meaningful boundaries, not every type × command cell; run the matrix and affected suites.
- Use `docs/integration-tests.md` for authorized runtime checks. Distinguish mocked results from native SAP verification and report unmet criteria or checks that could not be run; do not claim unsupported verification.

### 4. Finalize documentation

- Reconcile the spec with the command's actual contract and capability limits. Keep implementation and verification status in the temporary work file, not the command reference.
- Add the command to `docs/commands.md`. For object-type-dependent commands, update `docs/reference/object-command-support.md`, the single support matrix, and rerun its checks after editing it.
- Update `README.md` only when the command changes the quick start or a highlighted workflow; do not duplicate the full command list there.
