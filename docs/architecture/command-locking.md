---
layout: default
title: Command Locking
parent: Architecture
grand_parent: Reference
nav_order: 4
---

# Command Locking

A common execution layer for commands that need exclusive access to shared SAP
state. Pull is the motivating case, but acquisition, waiting and cleanup belong
to the command infrastructure, not individual REST resources or CLI commands.

## Problem

Concurrent repository operations can fail with:

```text
Requested object EZABAPGIT is currently locked by user <USER>
```

The abapGit persistence paths below acquire locks without waiting. Pull writes
both repository metadata and SAP-user preferences:

- Two jobs targeting the same repository can contend on repository metadata.
- Two jobs targeting different repositories can still contend on the shared
  user record when they use the same SAP user.
- abapGit commits during preparation and deserialization, releasing its
  persistence locks before the complete operation finishes. These locks do not
  prevent branch changes from interleaving across two pulls.

Relevant source paths:

| Source | Relevant behavior |
|--------|-------------------|
| `abap/zcl_abgagt_agent.clas.abap` | Pull configures credentials, resolves the repository, selects the branch and deserializes; credential configuration persists user preferences |
| abapGit `src/persist/zcl_abapgit_persistence_db.clas.abap` | `ENQUEUE_EZABAPGIT` has no waiting request; persistence updates acquire locks |
| abapGit `src/persist/zcl_abapgit_persistence_user.clas.abap` | Preference updates serialize and persist the whole SAP-user record |
| abapGit `src/repo/zcl_abapgit_repo.clas.abap` | Internal commits release persistence locks |

The upstream paths are relative to the abapGit repository. Verify the abapGit
version, persistence table and enqueue definition in the target SAP system;
source-level behavior alone does not identify the lock key in a particular
failure.

## Goals and non-goals

Goals:

- Serialize agent operations that mutate overlapping shared state.
- Let competing jobs wait without replaying partially executed operations.
- Use the same policy for synchronous requests and background jobs.
- Hold admission across internal commits and release on every exit path.
- Keep existing command business logic, accepted-job responses and CLI polling.

Non-goals:

- Replace abapGit persistence locks, SAP object locks or transport checks.
- Coordinate SAP GUI abapGit, ADT or other tools that do not use this layer.
- Retry arbitrary HTTP POST requests or commands after partial writes.
- Provide a persistent queue, FIFO ordering or unrestricted parallel writers.
- Change RAP functionality or its command/object-file support contracts.

## Common layer and command opt-in

```mermaid
---
config:
  htmlLabels: false
---
flowchart TD
    accTitle: Shared command locking layer
    accDescr: REST and background execution share a policy-aware service. Protected commands acquire one system-wide gate before execution; unprotected commands bypass acquisition. The service releases the gate after protected execution, including failures.
    CLI["CLI request"] --> REST["REST resource base"]
    REST -->|Synchronous execution| Service["Shared execution service"]
    REST -->|Schedule once| Scheduler["Existing background scheduler"]
    Scheduler --> Executor["Generic background executor"]
    Executor --> Service
    Service --> Policy{"Command opts into locking?"}
    Policy -->|No| Plain["Execute without repository gate"]
    Policy -->|Yes| Gate["Acquire system-wide writer gate"]
    Gate -->|Admitted| Protected["Load current state and execute once"]
    Protected --> Release["Release on return or handled error"]
    Release --> Result["Return command result or failure"]
    Plain --> Result
    Gate -.-> Scope["Shared across SAP clients, users and repositories"]
```

The shared service owns admission and cleanup. Commands declare their policy;
they do not implement their own wait loops. Acquisition failures and timeout
routing are expanded in the execution-flow diagram below.

`zcl_abgagt_command_executor` is the shared execution service. The empty
`zif_abgagt_lockable` interface opts a command into the writer gate.
`zif_abgagt_lock` is the injectable acquisition/release seam used by focused
ABAP tests; its production provider is `zcl_abgagt_lock`.

| Part | Responsibility |
|------|----------------|
| `zif_abgagt_lockable` | Declares that the command requires the repository-writer gate; no waiting or enqueue code in commands |
| `zcl_abgagt_command_executor` | Resolves policy, acquires the gate, executes the command once and releases the gate |
| Standard `E_TABLE` enqueue with a fixed agent key | Provides cross-session, cross-client and cross-application-server exclusion without custom DDIC dependencies |
| REST resource base | Uses the execution service; schedules a busy synchronous request as a background job when allowed |
| Generic background executor | Uses the same execution service with bounded waiting and existing status reporting |

Commands without the interface retain their existing execution behavior. Do not
add a generic registry of arbitrary lock types or configurable lock keys in the
design.

`pull`, `import`, `create` and `delete` are abapGit persistence writers. Include
`drop` because its abapGit object deletion overlaps pull's object lifecycle,
even though it is not a direct repository-persistence writer.

### Command coverage

Gate membership follows the command's shared-state mutations, including its
helper and upstream call chains. Factory registration in
`abap/zcl_abgagt_cmd_factory.clas.abap` alone does not establish whether a command
needs the gate. Arbitrary code invoked by plugins or tests is outside this
coordination contract.

| Backend command(s) | Gate? | Rationale |
|--------------------|-------|----------------|
| `pull` | Yes | Agent credential setters persist user state; branch selection and deserialization update repository state |
| `import` | Yes | Persists user credentials, selects branch, refreshes and pushes through abapGit |
| `create` | Yes | Persists user credentials and calls repository service `new_online` |
| `delete` | Yes | Repository service `delete` removes repository/checksum/data state and may update user favorites |
| `drop` | Yes | Agent calls `zcl_abapgit_objects=>delete` and TADIR deletion; serialize against pull/import object access |
| `status` | No | `get_repo_from_url` lists/instantiates stored repositories and reads key/package; constructors and name getters do not write or refresh remote state |
| `tree`, `view`, `preview`, `list`, `where` | No | Metadata, source viewers and SQL reads, not abapGit persistence |
| `syntax` | No | Native syntax/checker paths; the DCLS checker mentions abapGit in a comment but uses SAP check-only APIs |
| `inspect`, `inspect_doc` | No | SCI/checker operations and documentation; SCI may save its own inspection state, not abapGit persistence |
| `dump` | No | Runtime dump reads |
| `transport` | No | CTS operations and their own locks, not abapGit persistence |
| `customize` | No | Customizing/table writes and CTS, not abapGit persistence |
| `so10` | No | Native text operations use `ENQUEUE_ESSSTXT` and a separate sync store; an abapGit exception type is not evidence of a persistence lock |
| `unit` | No | ABAP Unit/coverage infrastructure, not an agent abapGit persistence writer; invoked test code can perform arbitrary operations outside this guarantee |
| `hana` | No | HTA/HOT deployment and HANA metadata paths, not abapGit persistence |

Exclusion from this gate does not mean a command is write-free or cannot
encounter another SAP lock. In particular, this is not a universal
object/deployment lock coordinating all commands that can modify SAP state.

The CLI `upgrade` command invokes pull, and pull's XML-sync path invokes pull
again; each backend pull needs admission. Local-only CLI commands do not acquire
SAP locks. Direct resource execution also exists in
`abap/zcl_abgagt_resource_transport.clas.abap` for transport GET; it is outside
this gate but must use the shared service if transport opts in.

Re-audit membership when adding a command or changing a helper to persist
abapGit state. Read-only `status` is not guaranteed a transactional snapshot
while a writer runs; do not silently promote it to a writer gate without a
separate consistency requirement.

Both `abap/zcl_abgagt_resource_base.clas.abap` and
`abap/z_abgagt_bg_executor.prog.abap` invoke the shared service. Scheduling a job
does not reserve a lock for its later execution. The scheduler publishes the
initial job status before `JOB_CLOSE`, so a fast command's terminal status
cannot be overwritten by a late HTTP-side initialization.

Any other production caller that invokes a protected command directly must use
the same service. Internal agent helpers are not automatically protected when
called outside that boundary; audit callers rather than claiming universal
protection. Command construction and request validation must not load mutable
repository/user snapshots or perform writes before admission.

## Lock scope

Use **one repository-writer gate per SAP system**, shared across clients, agent
users and repositories. Do not reuse or forcibly release `EZABAPGIT` locks.

The abapGit table definition `deps/zabapgit.tabl.xml` has keys `TYPE`
and `VALUE`, with **no `MANDT` field**. Its lock definition in
`test/src/ezabapgit.enqu.xml` also keys only `TYPE` and `VALUE`. Persistence is
therefore cross-client with this schema. A client-specific gate would
leave cross-client contention unprotected. The new gate's enqueue key must not
vary with `sy-mandt`; verify the actual deployed table and lock definitions.

Use standard `ENQUEUE_E_TABLE` / `DEQUEUE_E_TABLE` with
`TABNAME = 'ZABAPGIT'`, `VARKEY = 'ABGAGT_REPOSITORY_WRITER'`, exclusive mode
and `_SCOPE = '1'`. The standard lock uses the client-independent `RSTABLE`
key structure, not an abapGit persistence-row lock. It performs no database
lookup or write and does not require a custom table or enqueue definition.
All protected invocations must use this exact logical key; do not derive it
from the repository, user or client. External abapGit operations do not
participate in this gate.

A repository-only gate would not address shared SAP-user preferences. Separate
user and repository locks introduce ordering and deadlock concerns. A single
writer gate is the smallest conservative design while commands
still persist both kinds of state.

Trade-off: independent repository writes also serialize. If measured throughput
later requires parallelism, first audit or remove unnecessary shared-user writes,
then design narrower resource keys and deterministic acquisition order. That is
outside this design.

## Execution flow

```mermaid
---
config:
  htmlLabels: false
---
flowchart TD
    accTitle: Protected command admission and execution
    accDescr: A protected request follows existing background selection. Synchronous contention schedules once unless force sync is required. Background execution waits within a configured deadline. Busy timeout and infrastructure failures never start command execution.
    Request["Validated protected request"] --> Mode{"Existing background decision"}
    Mode -->|Background| Schedule["Schedule one job and return HTTP 202"]
    Mode -->|Synchronous| Try{"Immediate acquisition result"}
    Try -->|Acquired| Execute["Load fresh state and execute once"]
    Try -->|Busy| Forced{"force_sync required?"}
    Try -->|System failure| Infra["Infrastructure error; no execution"]
    Forced -->|Yes| Busy["REPOSITORY_BUSY; no execution"]
    Forced -->|No| Schedule
    Schedule -->|Job starts| Wait["Publish waiting message and attempt admission"]
    Wait --> Outcome{"Acquisition result"}
    Outcome -->|Acquired| Execute
    Outcome -->|System failure| Infra
    Outcome -->|Busy| Deadline{"Wait deadline reached?"}
    Deadline -->|No| Retry["Bounded wait; no busy spinning"]
    Retry --> Wait
    Deadline -->|Yes| Busy
    Execute --> Cleanup["Release gate on return or handled error"]
    Cleanup --> Result["Normal synchronous response or terminal job result"]
```

The background branch does not reserve the gate at scheduling time. Only the
actual execution session acquires it. A scheduling failure returns an error
instead of an accepted-job response.

Preserve the current background-decision precedence, including `force_sync`.
Contention may cause a background fallback only when synchronous execution is
not explicitly required. Already-background jobs wait in place; they must never
schedule another copy of themselves.

The background wait budget defaults to **300 seconds** and is configurable as
described below. Measure it against an elapsed-time deadline
from the first background acquisition attempt. Waiting must use bounded
acquisition attempts without busy-spinning. The provider makes nonwaiting
enqueue attempts (`_WAIT = abap_false`); the service waits up to one second
between busy attempts and checks an elapsed timestamp deadline before retrying.
`WAIT` may commit, but it only runs before admission and command mutation.
Verify the enqueue lifetime on the target system; `_WAIT` alone would not
enforce the configured deadline.

Report `Waiting for another repository operation` through existing job status
and progress. Admission waiting is not activation progress. Use the current
status mechanism rather than introducing a separate durable queue or new job
state unless that mechanism proves insufficient.

The CLI polls the same accepted job. Its existing polling deadline is separate
from the admission budget and operation duration; a polling timeout does not
cancel or prove failure of the SAP job. Audit all affected commands' accepted-job
handling before enabling contention fallback, including commands that previously
always returned synchronous results.

## Configurable admission timeout

Set the admission timeout in project configuration:

```json
{
  "locking": {
    "waitTimeoutSeconds": 600
  }
}
```

Use this property in `.abapgit-agent.json`. For a single invocation:

```bash
abapgit-agent pull --lock-wait-timeout 900
```

Precedence: invocation override, then project setting, then the **300-second**
default. Apply the same option to each gated CLI command and forward it through
wrappers such as `upgrade`; no independent per-command defaults are needed.

Accepted range: integer seconds **1–3600**. Reject missing flag values,
nonintegers, negative values, zero and values above the bound before scheduling
or mutation. Zero does not mean unlimited waiting; forced synchronous execution
already provides immediate busy behavior. The backend must enforce the same
validation for non-CLI callers and default omitted values to 300 seconds.

Carry the resolved value as shared execution metadata through the REST boundary
and background scheduler into the original job. Do not rely on CLI-only waiting,
add timeout fields independently to every command's business parameters, or
reread project configuration while a queued job is running.

The CLI sends `X-ABGAGT-Lock-Wait-Seconds` only on protected command POSTs.
The REST resource validates it and passes `iv_wait_seconds` to the scheduler;
the executor receives `p_wait`. HTTP 202 responses expose
`lockWaitTimeoutSeconds`, including the server default for non-CLI clients.
The metadata is separate from the serialized business request (`p_data`).

This is a **lock-admission timeout**, not an HTTP timeout, execution-duration
limit or cancellation timer. Existing `timeouts` configuration controls HTTP
requests and remains separate. The busy error should report the effective wait
value, not hard-code 300 seconds.

For protected background jobs, extend the existing CLI polling budget by the
effective admission budget. For example, the current shared poller permits
approximately 600 seconds; a 900-second admission budget needs approximately
1500 seconds of total polling, using a rounded-up attempt count at the existing
poll interval. This preserves the previous execution polling allowance rather
than replacing it with the lock-wait value. Scheduling delays and exceptionally
long execution can still exhaust that budget; retain the job identifier and do
not claim cancellation. A server response should expose the effective admission
budget so clients can account for server defaults without guessing.

## CLI behavior while waiting

```mermaid
---
config:
  htmlLabels: false
---
sequenceDiagram
    accTitle: CLI feedback during lock contention
    accDescr: A second job waits while another writer owns the gate. The CLI polls the accepted job and displays waiting. After release, that same job acquires the gate, executes and reports completion. Admission timeout produces a busy failure without execution.
    participant CLI as CLI and terminal
    participant REST as REST resource
    participant Job as Background job and execution service
    participant Gate as System-wide writer gate
    participant Other as Other repository command
    Note over Gate,Other: Other command already owns the gate
    CLI->>REST: Submit protected command
    REST-->>CLI: HTTP 202 and jobNumber
    Note over CLI: Display scheduled message
    REST->>Job: Start the one scheduled job
    Job->>Gate: Attempt acquisition
    Gate-->>Job: Busy
    Job->>Job: Publish running status and waiting message
    CLI->>REST: Poll the same jobNumber
    REST-->>CLI: 0 percent, waiting message
    Note over CLI: Display waiting, not activation
    alt Other command releases before admission deadline
        Other->>Gate: Release
        Job->>Gate: Acquire
        Gate-->>Job: Acquired
        Job->>Job: Publish starting message, load fresh state
        CLI->>REST: Poll the same jobNumber
        REST-->>CLI: 0 percent, starting message
        Note over CLI: Refresh because the message changed
        Job->>Job: Execute once, internal commits retain gate
        Job->>Gate: Release after execution
        Job->>Job: Publish terminal result
        CLI->>REST: Poll the same jobNumber
        REST-->>CLI: Terminal command result
    else Admission deadline expires
        Job->>Job: Publish terminal REPOSITORY_BUSY failure
        CLI->>REST: Poll the same jobNumber
        REST-->>CLI: Busy failure and effective timeout
        Note over CLI: Show clear error, nonzero exit
    end
```

Polling reads the existing job-status mechanism; it does not restart execution
or contact the enqueue service directly. The starting message is observable on
the next poll, not a separate job or percentage increase.

Normal terminal output must make admission waiting visible; a silent or frozen
activation bar is not sufficient. Pull output:

```text
Pull scheduled as background job...
Waiting for another repository operation...
Repository lock acquired; starting pull...
[========                      ] Deserializing objects...
```

Use the existing polling interval (normally two seconds) and progress renderer.
The backend publishes waiting and admission messages through the current
`MESSAGE` field while retaining a supported nonterminal status such as `running`.
Do not introduce a `waiting` status that existing pollers would mistake for job
completion. Waiting remains at zero operation progress; it must not imply that
activation has started or invent an estimated queue position or completion time.

The shared poller refreshes when **either percentage or message changes**, so
`Waiting...` becomes `Starting...` even when both have zero progress. Unchanged
polls do not emit duplicate progress output.

Pull and import use neutral scheduling announcements. Create, delete and drop
use the shared `completeCommand` helper to poll a contention-scheduled job;
their normal synchronous result paths remain unchanged.

The initial acceptance message covers the interval before the background job
starts and can publish its lock-wait status. A waiting message therefore becomes
visible on the first poll that observes admission contention, not necessarily
in the original POST response.

On admission timeout, print a clear error such as:

```text
Repository busy: could not acquire the execution lock within 300 seconds.
```

Return a nonzero exit code. With `force_sync`, report busy immediately without
claiming that a background job was queued. With `--json`, suppress human progress
messages and preserve machine-readable terminal success/failure output, including
the busy code. JSON consumers do not receive an interactive wait display.

A CLI polling timeout or interruption must not claim that the SAP job was
cancelled. Preserve the job identifier for diagnosis; server-side cancellation
is outside this design. Add tests for message-only transitions, unchanged polls,
JSON silence and busy failures in addition to the existing percentage updates.

## Lock lifetime and cleanup

The gate must remain held through credential writes, branch selection, conflict
checks, deserialization, activation and result construction. Load fresh state
only after admission; waiting with a previously cached user snapshot risks
lost preference updates even after writes are serialized.

Use dialog-owner enqueue semantics (`_SCOPE = '1'`) so internal `COMMIT WORK`
does not release the gate. Verify this lifetime in both HTTP and background
execution on the target system. The gate must not be transferred to an update
task or depend on abapGit's dummy update task.

The shared service owns cleanup:

- Release after a normal return, including a conflict-abort result.
- Release before propagating a handled execution exception.
- Release only locks acquired by this invocation; acquisition failure must not
  trigger a dequeue of someone else's gate.
- Verify that terminated sessions/jobs release their owner locks.
- Never clear another session's locks or use lock deletion as a retry strategy.

Do not rely on object destruction for cleanup. Reject or avoid nested protected
execution within one session: an inner invocation must not release an outer
invocation's gate. The initial layer is a top-level execution boundary, not a
reentrant lock manager.

Holding the gate does not make the operation transactional. Existing internal
commits may leave partial changes after an execution error; retain current error
reporting and never automatically replay that operation.

## Failure contract

| Condition | Behavior |
|-----------|----------|
| Gate unavailable to synchronous request | Background fallback when permitted; otherwise `REPOSITORY_BUSY` |
| Background admission deadline expires | Terminal `REPOSITORY_BUSY` failure, without starting command execution |
| Enqueue infrastructure/system failure | Immediate distinct execution error; do not treat as normal contention |
| External abapGit, object or transport lock | Preserve the original error; no whole-command retry |
| Command fails after admission | Release the gate and preserve the command failure |
| Background scheduling fails | Return scheduling failure, not an accepted-job response |

`REPOSITORY_BUSY` is a machine-readable error code in the existing failure
envelope, accompanied by a human-readable message. `LOCK_SYSTEM_FAILURE`,
`INVALID_LOCK_TIMEOUT` and `LOCK_REENTRANT` distinguish other admission failures.
Synchronous admission errors use the existing HTTP 400 failure envelope;
background failures publish the same code in the terminal job `result` JSON,
which the CLI preserves when polling throws. Nonzero CLI exit behavior remains. Do not
expose credentials, raw request payloads or unnecessary lock-owner details.

## Components and integration boundaries

- Opt-in interface, execution service and enqueue definition, with their
  abapGit serialization files and focused ABAP tests.
- Repository-changing commands: opt-in declarations and any pre-admission state
  loading that the audit identifies.
- `abap/zcl_abgagt_resource_base.clas.abap`: shared execution and safe
  contention-to-background handoff.
- `abap/z_abgagt_bg_executor.prog.abap`: shared execution, bounded admission
  waiting and terminal failure handling.
- Existing background status/progress helpers: reuse for waiting messages.
- `src/config.js`, shared CLI option parsing/request execution metadata and
  backend/scheduler validation: resolve and carry the configurable wait budget.
- CLI accepted-job/polling paths and tests for each affected command; include
  pull callers such as upgrade and XML-sync re-pull in the compatibility audit.
  Extend polling by the effective admission budget without changing HTTP timeouts.
- Command/background documentation: explain waiting, forced synchronous behavior
  and the difference between polling timeout and job termination.

No upstream abapGit fork, new Node dependency, arbitrary cooldown or blanket retry
in `src/utils/abap-http.js` is required.

## Verification and rollout gates

Focused automated checks:

1. Protected commands acquire before execution; unprotected commands do not.
2. Success, conflict abort and exceptions release exactly the acquired gate.
3. Busy synchronous requests schedule exactly once; `force_sync` never schedules.
4. Background contention waits in the original job and honors the deadline.
5. System failures are distinct from foreign-lock contention.
6. CLI polling handles accepted responses and terminal busy failures correctly;
   message-only transitions refresh the display, unchanged polls do not spam,
   and JSON mode emits no human progress text.

Real SAP verification, not replaced by mocks:

1. Concurrent pulls of one repository, including different branches, serialize
   without branch interleaving.
2. Concurrent operations on different repositories under one SAP user do not
   compete for the shared user record or overwrite stale user snapshots.
3. Different SAP users and different SAP clients share the system-wide gate;
   confirm the deployed client-independent persistence and enqueue definitions.
4. Pull versus each other opted-in command uses the same gate.
5. Internal commits and progress/status updates do not release the gate.
6. Aborted, failed and terminated jobs leave no stale owner lock.
7. Wait expiry occurs before command mutation, and read-only commands remain
   available while a writer runs.
8. An external-tool lock still produces an accurate original error.

Also test timeout precedence, frontend/backend range validation, omitted-value
defaults, scheduler propagation and adjusted polling budgets. These settings
must not change HTTP timeouts or introduce unlimited waiting.

Verify the standard enqueue/dequeue functions first. Deploy the lock interfaces,
exception and provider while production admission is disabled, then verify native
ownership, commit lifetime, exclusion and cleanup. Enable the execution service
only after the provider is active and verified; deploy command opt-ins and
scheduler/resource changes in dependency order. Keep a known-good unlocked
execution-service revision available for independent recovery. Pull must not be
the only means of repairing its own deployment dependencies.

Clients that omit the wait header use the backend default. Released `pull` and
`import` clients can consume their existing background-job protocol; keep the
job-status `error_message` field and its `errorMessage` compatibility alias.
Older `create`, `delete` and `drop` clients cannot consume scheduled-job replies:
without the header these commands remain synchronous and return an accurate
`REPOSITORY_BUSY` error on contention rather than an unsupported `202` response.
New clients sending the header can use bounded background waiting for all five
protected commands. Older clients retain their own polling budgets.

Before rollout, confirm the deployed persistence behavior, the audited command
opt-ins, lock lifetime and every affected CLI's background compatibility. Keep the
existing test-suite lock cooldown until these checks demonstrate that removing
it is safe; this document alone is not evidence.

## Related architecture

- [Background Job Architecture](background-job-architecture.md)
- [Object File Handling](object-file-handling.md)
