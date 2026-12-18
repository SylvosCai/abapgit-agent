---
layout: default
title: Release Tooling
parent: Architecture
grand_parent: Reference
nav_order: 5
---

# Release Tooling

Design of the repository's maintainer-operated release tooling, including release-note generation and tag-triggered publication. This is an implementation reference, not an instruction for agents to perform a release.

**Releases are manual maintainer work.** Agents must not execute release/unrelease scripts, including dry runs, bump release versions, create/push release tags or publish packages. Tooling changes are verified through mocked tests, not by running the release workflow.

## Components and Responsibilities

| Component | Responsibility |
|-----------|----------------|
| `scripts/release.js` | Current package release entry point: calculates the version, drafts notes, asks for confirmation and attempts local release changes and push |
| `scripts/release.sh` | Separate interactive shell helper; not the package release entry point and not equivalent to the Node.js flow |
| External AI CLI | Receives commit summaries and optional guidance; returns release-note Markdown |
| `tests/unit/release-script.test.js` | Verifies release-note integration with mocked filesystem, subprocesses and process exit |
| `.github/workflows/release.yml` | On pushed `v*` tags, runs tests, attempts npm publication and creates a GitHub release |

`package.json` maps its release script to `scripts/release.js`. Release tooling is repository maintenance, not an `abapgit-agent` application command.

## Release Flow

The current Node.js implementation has these phases:

1. **Prepare.** Read `package.json`; select a patch, minor or major increment; determine the remote from Git's remote listing.
2. **Draft notes.** Select the latest version-sorted `v*` tag, or `HEAD~10` if none exists. Read commit subjects and bodies since that point, truncate each body to 500 characters, and pass the resulting prompt to the external AI CLI when commits exist.
3. **Review boundary.** Write `.release-notes-draft.md`, display the notes and summary, and ask the maintainer for confirmation. The maintainer can edit the draft before confirming; the script rereads it afterward. An empty answer or `y` proceeds; other answers cancel.
4. **Local release changes.** Update the version string in the ABAP health resource and insert the new notes into `RELEASE_NOTES.md`. Attempt the npm version update without npm-created tags, stage the health resource/notes/package files, create a release commit, then create a version tag.
5. **Push.** Attempt to push the selected remote's `master` branch and explicit version tag.
6. **Publication workflow.** A pushed `v*` tag triggers GitHub Actions. The workflow installs dependencies, runs unit tests, conditionally publishes to npm, extracts the first release-note section and creates the GitHub release.

The ABAP health-resource edit is a local repository-file change; the script does not itself activate that file in SAP.

### Files Affected

| File | Effect |
|------|--------|
| `.release-notes-draft.md` | Written before confirmation; cleanup attempted on dry-run exit, cancellation and completion |
| `abap/zcl_abgagt_resource_health.clas.abap` | Embedded version string updated when the expected pattern exists |
| `RELEASE_NOTES.md` | New section inserted, preserving existing front matter when present |
| `package.json`, `package-lock.json` | Updated through the npm version subprocess |
| Git commit/tag and remote refs | Attempted after confirmation |

The notes history is read from `HEAD:RELEASE_NOTES.md`, not from the working copy. Pre-existing edits to this file therefore are not the basis for the new history. Existing staged changes may also enter the release commit: the script stages its selected files but does not isolate the index.

## Release-Note AI Integration

### Command Selection

The default external command is `pi --print --no-tools --no-session --no-context-files`. A nonblank, trimmed `ABGAGT_RELEASE_NOTES_AI_COMMAND` replaces it; unset or blank values retain Pi. The old proposed `RELEASE_NOTES_AI_COMMAND` variable is ignored.

The script reads this setting from the process environment, not `.env` or `.abapGitAgent`. Pi is installed and authenticated separately; its runtime requirements are independent of this package's Node engine range. Another configured AI CLI must accept the prompt on stdin and emit only release-note Markdown on stdout, with diagnostics on stderr.

### Data and Trust Boundary

The script passes commit subjects, truncated bodies, the new version and optional `--hint` guidance through stdin. They are not interpolated into the shell command. The command override itself is **trusted shell configuration**, executed by `execSync`; it is not an untrusted user input or a sandbox.

Commit content and guidance can reach the AI CLI's configured provider. The maintainer is responsible for choosing a provider permitted for that repository content. Disabling Pi tools/context files does not make the invocation offline or certify provider permissions.

The prompt requests user-facing categories, brief bullets, a version heading and a closing separator. These are instructions to the AI, not an enforced output schema: stdout is trimmed but the Markdown is not structurally validated. Human review is still necessary.

### Failure and Fallback

The AI subprocess has a **120,000 ms** timeout. On invocation failure, the script logs an error code/status rather than the full command exception and uses plain notes containing the version and “See commit history for changes.” It does not automatically invoke Claude or another AI provider.

No commits skips the AI invocation and uses the same fallback. Failure while collecting commit history also falls back. A successful subprocess with empty or malformed output is not treated as an invocation failure.

## Safety Boundaries and Current Limits

### Dry Run Is Not Side-Effect-Free

Dry run stops before confirmation and release mutations, but still reads Git history, invokes the configured AI when commits exist, and writes/deletes `.release-notes-draft.md`. It can therefore contact a provider and overwrite a pre-existing draft. Cleanup errors are ignored. Agents must use mocked tests instead.

### Release Is Not Atomic

Several mutation failures are caught and logged while later phases continue: npm version update, commit creation, tag creation and push. The final “Release completed!” output does not prove that all steps succeeded. There is no automatic rollback or end-to-end remote/publication verification.

Other current boundaries:

- A missing ABAP version pattern emits a warning rather than stopping the release.
- An existing version tag at HEAD is skipped. A tag at another commit is also skipped with a warning, not moved or rejected as a fatal error.
- Remote selection is based on substring checks in the remote listing, preferring `public` in the mixed enterprise/public setup and otherwise falling back to `origin`; it does not verify the destination's policy or permissions.
- Push names `master` explicitly; the script does not first verify that the current branch is `master`.
- The latest version-sorted tag is not explicitly checked for ancestry relative to HEAD.
- The publication workflow's npm check compares the tag version against the version returned by its npm lookup, rather than establishing that every historical version has been checked.

These describe existing implementation limits, not safeguards proven by the mocked test suite. Maintainers must independently verify versions, commit/tag identities, remote destination and publication results; the tooling must not bypass repository protections.

## Publication Boundary

The checked-in GitHub Actions workflow uses Node.js **24**, installs with `npm ci` and runs `npm test` before publication. It grants `contents: write` and `id-token: write`, attempts `npm publish` unless its version check reports an existing version, then creates the GitHub release.

A successful local push is not proof of npm publication or GitHub-release creation. Likewise, the workflow file's permissions do not prove that trusted publishing, repository settings or external credentials are correctly configured. Those require live verification outside this design document.

## Verification

`tests/unit/release-script.test.js` demonstrates the safe maintenance-test pattern. It mocks `fs`, `child_process.execSync` and process exit; its helper exercises the dry-run path without running real release subprocesses or writing real drafts.

Covered assertions include:

- Pi default, blank override fallback and custom-command trimming
- Ignoring the obsolete environment-variable name
- Prompt transport on stdin, literal commit/hint shell-like text and the two-minute timeout
- Draft write/cleanup behavior through mocks
- AI failure fallback without logging private command arguments
- No AI invocation when there are no commits
- No version, staging, commit, release-tag or push subprocess on the tested dry-run path

These tests do **not** prove the confirmed mutation path, real Pi/provider behavior, Git remote/ref correctness, npm publication, GitHub Actions execution or SAP activation. Design review must distinguish checked-in behavior and mocked evidence from live verification.

## Source References

- `scripts/release.js` — current release implementation
- `tests/unit/release-script.test.js` — mocked release-note integration tests
- `.github/workflows/release.yml` — tag-triggered publication workflow

The shell helper and unrelease tooling are separate maintenance surfaces; their behavior is not certified by the Node.js release-note tests.
