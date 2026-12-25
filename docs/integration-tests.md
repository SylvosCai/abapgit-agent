---
layout: default
title: Integration Tests
parent: Reference
nav_order: 4
---

# Integration Test Guide

Integration tests run the abapgit-agent CLI end-to-end against a real ABAP system.
The test suite automatically clones required repositories and activates ordinary
test objects. Subsequent runs skip setup that is already in place. Conflict
fixtures are different: installation is maintainer-owned; setup verifies the
Git bundle, and the runner verifies installed SAP identities before any changes.

## Exclusive Jenkins execution

The agent Jenkinsfile opts into the shared library's
`abapResource: 'abapgit-agent-ci-fixtures'`. The CI-test job uses the same resource:
different branch/PR builds may prepare and lint in parallel, then wait before
Activate. The lock covers backend activation, ABAP checks and the complete
`npm run test:all` hook, including automatic fixture setup and existing cleanup.
JS-only builds also lock their final hook. Tests are not skipped when busy.

Deploy the updated shared library before the consumer Jenkinsfiles and ensure
Jenkins Lockable Resources is installed. With this option the 30-minute setting
applies separately to preparation and protected execution, not queue waiting.
Waiting retains the allocated agent; checkout and credential resolution are
outside these phase budgets. The lock is controller-wide, not cross-controller.
Every other job that deploys this backend or changes these fixtures must use the
same resource; a local CLI run is not protected by Jenkins.

Cancellation releases the Jenkins lock but does not necessarily stop remote
SAP work or restore fixture state. Check for outstanding jobs and a healthy
baseline before resuming after an abort; never force-unlock an active test.

## Prerequisites

| Requirement | Notes |
|---|---|
| Node.js ≥ 18 | `node --version` |
| Configured ABAP system | BAS/on-premise with abapgit-agent ABAP backend installed |
| `.abapGitAgent` in project root | Created by `abapgit-agent init`; must contain valid credentials |
| Write access to test repos | Your own forks of the `github.com/SylvosCai/abgagt-*` reference repos — the public repos are read-only for external users. See [Test Repo Access Requirements](#test-repo-access-requirements). |

`.abapGitAgent` minimum fields needed for integration tests:

```json
{
  "host": "your-sap-system.com",
  "sapport": 443,
  "protocol": "https",
  "client": "100",
  "user": "TECH_USER",
  "password": "your-password",
  "language": "EN",
  "gitUsername": "git-user",
  "gitPassword": "git-token"
}
```

## Quick Start

```bash
# First run — setup + all tests (takes ~5 min):
npm run test:all

# Setup only (verify prerequisites are in place, then stop):
npm run test:setup

# Unit tests only (no ABAP system needed):
npm test
```

On **first run** `npm run test:all` prints a setup phase that:
1. Clones each test repo to `/tmp/abgagt-*-test/`
2. Registers it in the ABAP system (`create`)
3. Activates ordinary test objects (`pull --conflict-mode ignore`)
4. Verifies the dedicated conflict repository's refs and seven-file bundle without
   installing or resetting its SAP objects

On **subsequent runs** setup detects that the ABAP objects are already active and
skips all registration/activation steps — adding only a few seconds overhead.

## Test Suites

| Suite | Command | What it tests | ABAP package |
|---|---|---|---|
| Unit (Jest) | `npm test` | JavaScript code, no ABAP needed | — |
| AUnit | `npm run test:aunit` | ABAP test classes | project package |
| Command | `npm run test:cmd` | Standard CLI command cases | project package (see note) |
| SO10 | `npm run test:so10` | Standard text lifecycle and optional cross-client COPY | — (clone-only repo; no ABAP package) |
| Pull workflow | `npm run test:pull` | Git ref switching (tags/branches) | `$ABGAGT_PULL_TEST` |
| Full pull | `npm run test:full-pull` | Pull without `--files` | `$ABGAGT_PULL_TEST` |
| Conflict detection | `npm run test:conflict` | Six real pull conflict scenarios and finally cleanup | `$ABGAGT_CF_TEST` |
| Sync-XML | `npm run test:sync-xml` | `--sync-xml` flag end-to-end | `$ABGAGT_PULL_TEST` |
| XML-only | `npm run test:xml-only` | TABL/DTEL/TTYP via `.xml` files | `$ABGAGT_PULL_TEST` |
| Drop | `npm run test:drop` | `drop` command per object type | `$ABGAGT_DROP_TEST` |
| Customize | `npm run test:customize` | `customize` command (C-class tables) | `$ABGAGT_CUS_TST` |
| Lifecycle | `npm run test:lifecycle` | `init → create → import → delete` | `$ABGAGT_LIFECYCLE_TEST` |
| Run | `npm run test:cmd -- --command=run` | `run --program` and `run --class` | `$ABGAGT_RUN_TEST` |
| Exclude | `npm run test:exclude` | `exclude` command — pattern + unsupportedTypes filtering | `$ABGAGT_EXCL_TEST` |
| Syntax (FUGR) | `npm run test:cmd -- --command=syntax` | FUGR function group syntax checks | `$ABGAGT_SYNTAX_TEST` |
| Syntax (RAP) | `npm run test:cmd:syntax` | Eight BDEF/SRVD/DDLX cases: valid/invalid source, active-source preservation, legacy SRVD, XML rejection | `$ABGAGT_DROP_TEST` |
| JUnit output | `npm run test:junit` | `--junit-output` flag | `$ABGAGT_UNIT_TEST` |
| Debug | `npm run test:debug` | Breakpoint management (ADT) | `$ABGAGT_DEBUG_TEST` |
| HANA | `npm run test:hana` | `hana view/schema/table` commands against a real HANA tenant | — (HANA-only repo; no ABAP package) |
| DTEL SCRLEN | `npm run test:dtel-scrlen` | `pull` correctly fails (exit 1, ❌) and surfaces the cause when a DTEL's SCRTEXT exceeds its SCRLEN | `$ABGABT_PULL_TEST` (uses fixture branch `test/dtel-scrlen` of `abgagt-pull-test`) |

### Sync-XML fixture cleanup

The Sync-XML runner uses a disposable clone of `testRepos.pull` and records the
starting SHA of `feature/sync-xml-test` before creating test commits. Timestamp
changes remain necessary to exercise deserialization and nonempty commit amends.
Those commits are temporary: `finally` restores the exact starting SHA using an
explicit expected-tip lease, then verifies the remote SHA. Cleanup refuses an
unknown writer's tip and a failed cleanup fails the suite. Main, tags and other
branches are not reset. This prevents future history growth; it does not remove
previously accumulated commits or reset the SAP objects.

### Conflict command fixtures

`tests/integration/conflict-runner.js` requires `testRepos.conflict` in
`.abapGitAgent`, independently of `testRepos.pull`. There is no built-in conflict
repository URL. In CI, set it in Jenkins's managed job configuration; the hook
forwards the entire `testRepos` section to `.abapGitAgent`. Missing or blank
configuration fails before Git or SAP access when conflict is selected; other
explicit suites do not require it. The fixture's default branch is `main` (BASE).

Register the dedicated repository in package `$ABGAGT_CF_TEST` and install
`ZCL_ABGAGT_CI_CF_STATE`, `ZIF_ABGAGT_CI_CF_STATE`, `ZABGAGT_CI_CF_ST` and
`ZCL_ABGAGT_CI_CF_EDIT` before execution. Both the package and object names are
separate from the existing pull fixtures. A package already versioned by another
repository cannot be reused: leave its registration and objects untouched.
Confirm the new identities are unused, or are owned conflict-test fixtures;
never replace unknown existing objects to satisfy setup. The runner verifies all four
object/package identities, source markers on the class/interface and editor, and the exact
three-field table schema before any pull or helper execution.

Setup clones to `os.tmpdir()/abgagt-conflict-test`, checks the configured origin,
fetches refs and verifies the seven fixture source/XML files at `main` and all
three scenario refs. No package descriptor or ordinary pull fixture is required.
Conflict setup never registers, installs or overrides SAP objects. It runs only
when conflict is selected (including default `test:all`), or during explicit
`test:setup`; Jest-only and other explicit suites do not require this bundle.
`--no-setup` bypasses Git setup, not the runner's SAP ownership checks.

The repository must provide `test/conflict-command-base`, `test/conflict-command-git` and `test/conflict-command-partial`. The partial ref deliberately references a missing type in the class while changing the interface; it must produce a real interface-success/class-failure import, not an all-object preflight rejection. SAP retains the attempted failed-class source: the test asserts that a normal repair reports `SYSTEM_EDIT` only for that class without changing either checkpoint, then explicitly replaces only the owned failed class and verifies a clean normal pull.

Six scenarios verify unchanged source/canonical XML, Git-only changes, SAP-only changes, changes on both sides, explicit owned-fixture ignore, and partial-success checkpoints. Assertions inspect structured CLI results, actual active source and read-only `ZABGAGT_OBJ_META` entries. Unknown or failed previews cannot count as absence. The final cleanup restores only the three named fixtures to the base ref and removes the isolated local workspace; it does not drop objects or erase checkpoints.

The SAP-edit cases call `abapgit-agent run --class ZCL_ABGAGT_CI_CF_EDIT --json`. This helper modifies only the dedicated class's `GET_VERSION` method, checks its package/authorization/source marker, and never updates checkpoint records. Agents need explicit authorization for this named execution before running the native suite. Mocked runner regressions do not establish SAP correctness. Conflict detection is
a first-class default `test:all` group, in addition to the existing default
suites; `test:conflict` selects it alone. Execution requires authorization for the
named helper, including in Jenkins. Do not run concurrently against the same
fixtures. A prerequisite or earlier scenario failure leaves later cases explicitly
blocked/not run; cleanup runs from `finally` only after ownership is verified.
A successful report has six named scenarios plus one cleanup, not seven conflict
scenarios.

> **Note:** Most command tests use objects in the project package. Exceptions: `run` requires `$ABGAGT_RUN_TEST`, `syntax` FUGR tests require `$ABGAGT_SYNTAX_TEST`, RAP syntax/view cases use `$ABGAGT_DROP_TEST`, `junit` requires `$ABGAGT_UNIT_TEST`, `debug` requires `$ABGAGT_DEBUG_TEST`, and `exclude` requires `$ABGAGT_EXCL_TEST` — all are set up automatically by the setup phase. The `hana` suite is different: its test repo (`abgagt-hta-test`) holds only HANA artifacts (`.calculationview` etc.), so setup just clones it — the HANA tenant connection comes from your `.abapGitAgent` and the test deploys/drops via the `hana` command itself.

### Running a single command suite

```bash
npm run test:cmd -- --command=syntax   # syntax command only
npm run test:cmd -- --command=pull     # pull command only
npm run test:cmd -- --command=view
npm run test:cmd -- --command=debug
# etc.
```

With prerequisites already available, `npm run test:cmd:syntax -- --no-setup` runs the syntax cases without cloning, registering, or activating repositories. RAP source files come from the existing drop-test clone under `os.tmpdir()`. Generated invalid/legacy/XML inputs use separate temporary directories and are removed after each case; missing fixtures fail rather than skip.

Command verifiers receive `verify(stdout, { exitCode, stderr })` on both zero and nonzero exits. RAP negatives require exit 1 **and** the intended structured diagnostic, so an authentication failure or crash cannot count as a successful negative test. Older one-argument verifiers remain supported. Setup, verification, and cleanup failures fail the case; demo mode runs the same hooks.

### Customize recovery lifecycle

```bash
npm run test:customize
```

Requires the installed recovery/customize backend, the `ZABGAGT_CUS_TST` fixture from the customize test repository, appropriate SAP table/client authorizations and shared recovery defaults. No per-table policy entry is required. Fixture installation is a separate setup step; the command runner verifies its exact client/key/value schema before any row changes. It does not import/drop tables, change shared SAP settings or create transports.

Nine cases cover atomic direct recording, complete snapshots, direct and repeated recovery, set-update recovery, recreated-key conflicts, descriptions in JSON history/summary/preview and human list/show, batch subset recovery, all-or-none recovery conflicts, invalid input and finally cleanup. Records without a case-specific description receive `Direct customize integration test`, including cleanup records. Each run uses fresh owned keys and an isolated local configuration. Cleanup is exercised as a test case from `finally`, even if an earlier case is interrupted. It deletes only the run's own keys through direct recording and verifies absence; unrelated rows and journals remain untouched. Failed cleanup reports the owned keys and fails the suite. Failed previews cannot count as missing rows. These tests write fixture data when explicitly run; they never use prepare/commit/review flags or change approval settings.

`tests/unit/customize-runner.test.js` verifies orchestration with simulated processes only. It is not native SAP or independent human-confirmation evidence. Command integration tests use `--no-transport` exclusively and do not look up transports or test CTS; CTS coverage belongs in separate backend tests.

### SLG1 read-only command tests

```bash
npm run test:cmd -- --command=slg1 --no-setup
```

Requires an installed SLG1 backend and a test user authorized to read the selected logs. Seven cases cover help, invalid arguments, header/message JSON contracts, exact log lookup and pagination. They share a closed seven-day UTC window ending yesterday and use returned log numbers, never fixed production counts, users or message text. No logs are created/deleted and no SAP setup or activation is needed with `--no-setup`.

Empty searches pass the empty-result contract. Nonempty lookup and next-page coverage are explicitly **SKIPPED**, not counted as passes, when the sample has no messages or second page. A log expiring between search and lookup also skips that dependent case. Cross-request totals and duplicate checks are not asserted because SLG1 provides no snapshot; each response still must satisfy its own counts, identities and ordering. Deterministic rendering/grouping coverage remains in ABAP tests; guaranteed nonempty real-system coverage would require a separately authorized fixture.

Command cases may supply `skip()` returning a reason before execution, or a verifier may return `{ skipped: true, reason }` after execution. Both synchronous and demo runners report skips separately from passes.

### SO10 Lifecycle

```bash
npm run test:so10                         # SO10 suite only
node tests/run-all.js --so10              # equivalent direct selection
npm run test:cmd -- --command=so10        # command-filter selection
```

The suite requires an installed SO10 backend and explicit authorization to modify
`TEXT / ZABGAGT_SO10_TEST / ST / E` in the configured development client. It manages
its own disposable fixture clone without global setup, ABAP registration or activation.

The lifecycle checks CREATE, IMPORT, UPDATE, same-account source changes, conflict
rejection, explicit ignore and Git-protected DROP. Fresh CLI sessions verify content
and cleanup. The suite preserves committed fixture files, never pushes, uses no CTS
operations and does not automate SAP GUI edits.

**CTS coverage:** The SO10 API ABAP Unit tests exercise the real
`TR_EC_CUST_ORIG_LANG` reference binding with `CT_KEYS TYPE TREDT_KEYS`, while
mocking its downstream processing and transport writes. They reject an empty-key
E071K table and verify the API supplies a compatible default-key table. This is
native parameter-contract coverage, not an end-to-end transport recording test.
A real CTS check needs separately approved text/task fixtures in the target logon
client; verify the exact `R3TR TEXT` entry in E071, unchanged text content and lock
release. Never retry a business task automatically after an unknown outcome.

**Optional COPY:** Configure an approved, existing read-only source in ignored
`.abapGitAgent`:

```json
{
  "testSo10": {
    "copySource": {
      "client": "000",
      "key": {
        "object": "TEXT",
        "name": "APPROVED_EXISTING_TEXT",
        "id": "ST",
        "language": "E"
      }
    }
  }
}
```

Use a real source key approved for this test, not the placeholder above. COPY preserves
the full key and writes only to an absent text/baseline in the development client.
The runner imports and commits the copy in its disposable local clone for DROP cleanup,
then verifies that the source content and baseline are unchanged. It never creates test
texts in another client or switches the HTTP logon. Without `copySource`, the five COPY
checks are reported as not run; the ten development-only checks still run.

Preexisting content/baselines and partial outcomes fail closed, without destructive
reset or automatic retry. The local per-host/client lock is not distributed across
machines. See [SO10 Test Fails](#so10-test-fails) before rerunning a failed suite.

### RAP Lint and Fixture Evidence

`tests/unit/lint-command.test.js` exercises BDEF/DDLX selection, XML companions, scoped parser rules, explicit-false overrides and engine/report failures. Real parser smoke checks used abaplint 2.120.103; these are static checks, not SAP semantic/BO tests. CI detection regressions are documented in the companion CI repository.

Setup's sentinel object does not prove every RAP fixture is active: confirm the required BDEF/SRVD/DDLX identities and native source when running their cases. `--no-setup` skips setup only; other suites can still pull, drop or mutate repositories/SAP. Eight RAP syntax cases are specific scenario coverage, not all RAP types/variants or line/branch coverage.

## Test Repo Access Requirements

Most integration suites **write** to their test repos during execution (branch
creation, pushes, abapGit registrations). These suites require:

- **Read access is not enough** — `gitUsername`/`gitPassword` must have **push access** to
  the configured test repo URLs.
- The `github.com/SylvosCai/abgagt-*` repos are **public reference implementations**.
  They are not writable by external contributors, so you cannot run the full integration
  suite against them directly.
- **You must fork the repos** (or host your own copies) and configure your forks via
  `testRepos` in `.abapGitAgent`.

Conflict needs Git read access to its dedicated repository and all three refs;
it never pushes. SAP fixture installation and the named helper authorization are
separate prerequisites, not granted by repository access.

SO10 is clone-only and needs only Git read access. Its default fixture is
`https://github.tools.sap/I045696/abgagt-so10-test.git`; override `testRepos.so10`
if that URL is not accessible. A replacement must preserve the committed
`so10.repoId` (`abgagt.so10.test`), managed lifecycle payload and update/system-edit
variants. It has no `.abapgit.xml` or ABAP package.

### Forking the reference repos

1. Fork each repo on GitHub into your own account or organisation:
   - `github.com/SylvosCai/abgagt-pull-test`
   - `github.com/SylvosCai/abgagt-drop-test`
   - `github.com/SylvosCai/abgagt-customize-test`
   - `github.com/SylvosCai/abgagt-lifecycle-test`
   - `github.com/SylvosCai/abgagt-debug-test`
   - `github.com/SylvosCai/abgagt-run-test`
   - `github.com/SylvosCai/abgagt-syntax-test`
   - `github.com/SylvosCai/abgagt-unit-test`
   - `github.com/SylvosCai/abgagt-pull-type-test`
   - `github.com/SylvosCai/abgagt-exclude-test`
   - `github.com/SylvosCai/abgagt-hta-test`

2. Add a `testRepos` section to `.abapGitAgent` pointing to your forks
   (this file is gitignored and never committed):

```json
{
  "testRepos": {
    "pull":      "https://github.com/your-org/abgagt-pull-test.git",
    "conflict":  "https://github.com/your-org/abgagt-conflict-test.git",
    "drop":      "https://github.com/your-org/abgagt-drop-test.git",
    "customize": "https://github.com/your-org/abgagt-customize-test.git",
    "lifecycle": "https://github.com/your-org/abgagt-lifecycle-test.git",
    "debug":     "https://github.com/your-org/abgagt-debug-test.git",
    "run":       "https://github.com/your-org/abgagt-run-test.git",
    "syntax":    "https://github.com/your-org/abgagt-syntax-test.git",
    "unit":      "https://github.com/your-org/abgagt-unit-test.git",
    "pullType":  "https://github.com/your-org/abgagt-pull-type-test.git",
    "exclude":   "https://github.com/your-org/abgagt-exclude-test.git",
    "hana":      "https://github.com/your-org/abgagt-hta-test.git",
    "so10":      "https://github.tools.sap/your-org/abgagt-so10-test.git"
  }
}
```

Any key that is absent falls back to its default URL, so you only need to specify
repos you are overriding.

3. Ensure `gitUsername`/`gitPassword` in `.abapGitAgent` have **push access** to repos
   that their suites push. SO10 is clone-only and needs only Git read access.

## Synchronizing test repository copies

Run the development utility from an abapgit-agent checkout (Node.js 18+, Git, OpenSSH and `gh`; POSIX):

```bash
node scripts/sync-test-repos.js --config /path/to/.abapGitAgent
node scripts/sync-test-repos.js --config /path/to/.abapGitAgent --repo conflict
```

Dry-run is the default. `--repo` selects one **configuration key**. Sources are read dynamically from that file's `testRepos`; only remote Enterprise commits are used, never local working-tree content. Destinations are existing `git@github.com:SylvosCai/<source-repository-name>.git` copies. Missing repositories/read failures are errors, not empty repositories. The script never creates repositories, changes visibility/default branches, or updates existing working trees/remotes.

### Credential selection

- With `gitProfile`, the utility passes only the Git binding to the existing central catalog/provider resolver. It enforces the profile's HTTPS origin and never initializes a SAP connection. Profile/provider failures stop initialization; there is no fallback to native or flat credentials.
- Without a profile, configured `gitUsername`/`gitPassword` (or legacy `GIT_USERNAME`/`GIT_PASSWORD` environment fields) require both values and an explicit `testRepoSync.legacyOrigin`. Otherwise the utility uses native Git authentication. Native helpers must already work noninteractively under the executing OS user. URL rewrites that change the configured recipient/repository are refused, including native Git rewrites.
- Resolved source credentials are supplied only to Enterprise Git children through a process-scoped helper. They are not written to URLs, arguments, Git configuration or reports. Redirects are disabled and HTTPS verification is enforced. Credential values must be single-line for Git's helper protocol.
- Destination Git uses existing SSH configuration/ssh-agent with batch mode and host-key checking. It receives neither source credentials nor credential-provider environment. GitHub metadata uses **separately stored** `gh --hostname github.com` authentication, not Enterprise token environment variables. Authenticate `gh` for GitHub.com separately before running.

An optional existing SSH host alias can select a specific identity without changing global settings:

```json
{
  "testRepoSync": {
    "sshHost": "github-sylvos"
  }
}
```

That alias must resolve to `github.com` or `ssh.github.com`. For legacy flat credentials only, add `"legacyOrigin": "https://your-enterprise-host"` in the same section. The destination owner is always **SylvosCai**, not Sylvos.

### Public commit identity

Configure the identity for your own fixture commits independently of Git authentication:

```json
{
  "testRepoSync": {
    "publicIdentity": {
      "name": "Sylvos Cai",
      "email": "sylvos.cai@sap.com"
    }
  }
}
```

The email selects user-owned author and committer fields separately, case-insensitively. Newly reachable commits with that email must use the configured name in each matching field. Other contributors retain their identities. Mismatches block the entire repository, even with an approved snapshot; findings identify the commit and role without echoing arbitrary identity text. Deleted historical commits are checked too.

Missing identity configuration blocks new publication during dry-run; `--apply` rejects it before initializing credentials or contacting remotes. An already synchronized repository can still be checked read-only. This guard neither rewrites commits nor changes their email/signature. Create commits correctly upstream: do not derive author names from an Enterprise login or SSH identity. Keeping the same embedded name/email on both hosts preserves exact SHAs; GitHub account linkage and signature badges are separate email/key settings, not prerequisites for this name check.

### Read → compare → review → apply → verify

The utility processes repositories sequentially in disposable bare directories. It reads all branches/tags, fetches public target refs **before** private source refs (avoiding private-commit negotiation with GitHub.com), and classifies unchanged/new/fast-forward/non-fast-forward/changed-tag/target-only refs. Target-only refs are retained. Any divergence, changed existing tag or publication finding blocks the whole repository.

Newly reachable commits/objects are reviewed, including deleted historical content and annotated tags. The built-in scan blocks sensitive configuration/key paths, credential patterns and confidentiality markers; it has bounded object/output sizes. This is a screening aid, **not a complete confidentiality audit**: review the reported Enterprise commits and tag objects before approving publication. Existing public copies are not permission to publish new Enterprise content. Findings cannot be bypassed with an approval file.

Keep plans/approval files in private local storage, not in the repository. Dry-run writes a JSON plan to stdout, including per-repository `changes`, `history` and an `approval` snapshot with `reviewed: false`. To apply, first obtain explicit source/destination/history approval, then put the approved entries into a separate file:

```json
{
  "version": 1,
  "repositories": [
    {
      "key": "conflict",
      "source": "https://your-enterprise-host/owner/abgagt-conflict-test.git",
      "target": "git@github.com:SylvosCai/abgagt-conflict-test.git",
      "fingerprint": "copy the exact fingerprint from the reviewed dry-run",
      "reviewed": true
    }
  ]
}
```

Do not set `reviewed: true` before approval. The fingerprint binds the exact source/destination, all advertised refs, visibility/default branch, newly reachable history and public identity policy. Source/ref/metadata/policy changes require a new dry-run and approval.

```bash
node scripts/sync-test-repos.js --config /path/to/.abapGitAgent --repo conflict --apply --approval /path/to/approved-scope.json
```

Apply uses explicit new-ref/branch-fast-forward refspecs with exact expected-target leases, followed by a per-repository atomic push. The `--force-with-lease=<ref>:<expected-SHA>` mechanism protects races; it is not used to permit non-fast-forwards. There is no blanket mirror/force, deletion, changed-tag update, non-atomic fallback or protection bypass. Remote SHAs and metadata are verified after pushing. Push failures are not retried automatically and must be inspected before retrying.

Results distinguish `planned`, `unchanged`, `applied`, `blocked` and `error`. Dry-run returns zero for a complete unblocked plan; apply returns zero only when requested synchronization is complete. Blocked/read-failed/uncertain repositories yield nonzero even if other repositories succeeded. Each Git/SSH/API process has a 60-second timeout; provider lookup uses the existing bounded resolver. There are no automatic retries.

### Scheduler prerequisites

The script is independently runnable by a scheduler; no schedule is installed. Use an explicit config path and the scheduler OS user's `HOME`, executable `PATH`, central catalog (`ABAP_SYSTEMS_PATH` if needed), provider access and `SSH_AUTH_SOCK`/SSH identity. Bitwarden-backed profiles require that user's accessible, unlocked local service; CLI adapters must already be executable noninteractively. The same user needs stored GitHub.com `gh` API authentication separately from SSH access, and an explicit `testRepoSync.publicIdentity` policy for publication. Set/check the approved Git author and committer identity in fixture-producing jobs; a personal global Git setting can be overridden by disposable repositories or command-local settings. Missing/locked authentication fails rather than prompting or silently changing routes. Do not put passwords/tokens in scheduled command arguments. Decide cadence and unattended-apply policy separately; a reviewed snapshot is not evergreen approval for future Enterprise commits.

## Skipping Auto-Setup

If you manage test prerequisites manually (e.g. in CI where setup already ran
in a prior stage), pass `--no-setup` to skip the setup phase:

```bash
npm run test:all -- --no-setup
```

## Retained test results

Every unified test invocation (except setup-only) replaces its owned
`reports/ci-tests/` directory and writes `summary.json` and per-group JUnit XML,
including on test, setup or runner failure. `npm test` alone keeps its existing
Jest behavior; the CLI `unit --json` and `unit --junit-output` contracts are
unchanged. Reports are ignored by Git.

The console uses emoji **and text**: ✅ passed, ❌ failed, ⏭️ skipped,
⚪ not selected, 🚫 blocked/not run, and ⚠️ incomplete evidence. Skipped cases
retain reasons; an unselected suite has no fabricated cases. Missing selected
results and failed setup cannot become a green 0/0 run.

- Jest cases and file counts come from its structured JSON, not console text.
  Missing, malformed, empty or inconsistent expected data fails reporting.
- Full AUnit retains method names, test-class identities and execution times from
  `unit --json`, and reuses the unit command's JUnit emitter. Method counts and
  discovered parent-class counts are separate. Zero methods on an expected active
  class fails; verify its test include XML against `abapgit-agent ref` rather than
  accepting the CLI's no-tests placeholder.
- Command Tests includes standard cases and lifecycle, pull, full-pull, Sync-XML,
  XML-only and async-pull children. Parent counts include each child once; a child
  executed here is not also labelled as an unselected standalone suite. Separate
  explicitly selected invocations are separate execution attempts.
- Group duration is inclusive of child workflows. Unified-run wall time is
  measured independently, including setup and waits; it is not the sum of groups.
  Missing case timings remain absent. Count-only runners explicitly state their
  limits instead of inventing case names or skip counts.

The report identifies the agent SHA and **Additional Tests** scope. Full AUnit
and earlier changed-ABAP checks are separate phases, even when they execute the
same method. Static checks remain separate; no unique-coverage total is claimed.
JUnit names use `jest`, `full-aunit` and `cli-sap` phase/group prefixes;
`cli-sap.cmd.pull` distinguishes a nested pull attempt from `cli-sap.pull`
selected standalone. Reporting
errors appear as `runner evidence` errors, not real ABAP methods or passing cases.
Diagnostics are bounded, XML-escaped and strip controls, credential fields,
URLs and raw structured response bodies; reports do not retain runner snapshots
or raw HTTP output. The temporary raw Jest JSON is removed after collection.

Jenkins archives only `reports/ci-tests/summary.json` and `reports/ci-tests/*.xml`
and publishes those XML files once in the hook's `finally`, inside the existing
fixture lock. Earlier unit/static reports are not republished. A publication
failure cannot replace the original test failure; missing expected JUnit reports
fail publication. Installation failure before the unified runner starts, or
abrupt agent/controller loss, can leave no complete summary: a failed/incomplete
build is not evidence that selected tests ran.

## CI Environment Variables

`npm run test:all` includes SO10 by default and reports it under **SO10 Tests**.
Jenkins forwards managed-file `testRepos` overrides and optional `testSo10.copySource`
settings to the test configuration. The named fixture and COPY source require the
same execution authorization as local runs.

In CI pipelines you can override git credentials for test repos that live under
a different account than the main project:

| Variable | Purpose |
|---|---|
| `TEST_GIT_USR` | Git username injected into test repo `.abapGitAgent` |
| `TEST_GIT_PSW` | Git password/token injected into test repo `.abapGitAgent` |

## Troubleshooting

### Setup fails with "cannot clone repo"

- Check that the repo URL is reachable and your `gitUsername`/`gitPassword` have read access.
- If using `testRepos` overrides, verify the URL is correct.
- Stale clones at `/tmp/abgagt-*-test/` with a broken `.git/` are auto-detected and re-cloned.

### Setup fails with "create failed"

- The ABAP system may not have the required package (e.g. `$ABGAGT_DROP_TEST`).
  The `$` prefix means it is a local (non-transportable) package — create it manually
  in SE80 or via `abapgit-agent tree --package '$'`.
- Check that the ABAP backend version supports all commands (`abapgit-agent health`).

### Pull / drop / customize tests fail after setup succeeded

Run setup standalone to verify the key object is active:

```bash
npm run test:setup
```

If it reports `already active` but tests still fail, the object may exist but be
in an error state. Use `abapgit-agent inspect` or SE80 to investigate.

### Lifecycle test: "create failed"

The lifecycle test creates and deletes an abapGit repo registration on each run.
If a previous run crashed mid-test the registration may already exist. The
`lifecycle-runner.js` detects this and calls `delete` automatically before
re-running `create`.

It uses a disposable clone and captures the starting `main` SHA before its
first-commit setup reset. All runner pushes use exact expected-tip leases.
Import commits are attributed only when their parent matches the expected tip
and their message contains this run's unique identifier. `finally` restores the
starting SHA and verifies it; unknown writers, failed reads or cleanup failures
fail the run. Other refs and preexisting history remain unchanged. This prevents
future fixture divergence; it does not reconcile already-diverged public history.

### SO10 Test Fails

Do not reset preexisting texts or baselines to make the suite pass. Inspect the
failure artifacts and obtain authorization for any required recovery before rerunning.
Artifacts retain Git state, not credentials; temporary configs use mode `0600` and
owned per-call session caches are removed. The local lock is never automatically stolen.

### Debug tests: breakpoint line numbers wrong

Debug tests use hardcoded ADT-verified line numbers. If the `abgagt-debug-test`
objects were modified after the test was written, Group A tests will fail.
Re-run setup (`npm run test:setup`) to ensure the latest object versions are active,
then check the failing test's expected line against `view --full --lines` output.
