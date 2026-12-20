---
layout: default
title: slg1 - Read Application Logs
nav_order: 9
parent: Explore Commands
---

# slg1 Command

Read persisted SAP application logs from transaction SLG1 without opening SAP GUI. Search log headers and optionally retrieve every associated message with complete rendered text, log identity and original order.

**Use this command to:**
- Search application logs by object, subobject, user and date/time range
- Read a specific persisted log by its log number
- Retrieve complete, grouped messages for investigations and scripting
- Page through matching logs without silently dropping messages

Read existing logs only. No logging activation, creation, modification, deletion, transport, business-data writes or business-LUW commit. Archived-log retrieval and live tailing are not supported.

This command reads logs, not ABAP repository object types, so the object-command support matrix does not apply.

## Command

```bash
abapgit-agent slg1 [options]
```

See [Parameters](#parameters) for supported options and defaults, and
[Examples](#examples) for common workflows.

## Prerequisite

- Valid `.abapGitAgent` connection configuration
- Backend support for the `slg1` endpoint
- API user authorized to read the requested application logs in the configured SAP client
- Persisted logs and message texts still available in SAP

## Parameters

| Parameter | Required | Description |
|-----------|----------|-------------|
| `--object` | No | Exact application-log object; normalized to uppercase |
| `--subobject` | No | Exact subobject; normalized to uppercase |
| `--user` | No | Exact log creator username; normalized to uppercase |
| `--date` | No | `TODAY`, `YESTERDAY`, `YYYYMMDD`, `YYYY-MM-DD`, or inclusive `date..date` range; defaults to the last 7 calendar days including today in the resolved timezone |
| `--time` | No | `HH:MM`, `HH:MM:SS`, or inclusive `time..time` range; requires explicit `--date` |
| `--timezone` | No | IANA timezone for filtering and human-readable display; defaults to local system timezone; supports `UTC` |
| `--log-number` | No | Exact persisted log number as a digit string; mutually exclusive with object, subobject, user, date and time filters |
| `--messages` | No | Include all persisted messages for each returned log; defaults to headers only |
| `--limit` | No | Maximum **logs** per page; default 100, range 1–500 |
| `--offset` | No | Matching **logs** to skip; default 0, integer from 0 to 2147483647 |
| `--json` | No | Print only the JSON result on stdout, without banners or progress output |
| `--help`, `-h` | No | Show usage before validation, configuration loading or network access |

---

## Tasks

### 1. Parse Arguments

- Handle help first, then validate all parameters.
- Combine object, subobject and user filters with AND; support exact values only, not wildcards.
- Reject unknown options, missing values, invalid dates/times/timezones, reversed ranges and invalid pagination values; do not silently clamp or ignore them.
- Resolve timezone from `--timezone`, otherwise `Intl.DateTimeFormat().resolvedOptions().timeZone`.
- Resolve explicit or default dates and convert the interval to inclusive UTC `ts_from` / `ts_to` bounds (`YYYYMMDDhhmmss`). See Timezone Conversion below.
- Keep log numbers as strings, preserving leading zeros. Exact-log lookup omits search filters and timestamp bounds.

### 2. Load Configuration

Read `.abapGitAgent` using the existing configuration and authenticated client flow.

### 3. Fetch CSRF Token

```text
GET /health (with X-CSRF-Token: fetch)
```

### 4. Make Application-Log Request

**Endpoint:** `POST /sap/bc/z_abapgit_agent/slg1`

**Search request body:**

```json
{
  "object": "APP_LOG",
  "subobject": "PROCESS",
  "user": "DEMO_USER",
  "ts_from": "20260115080000",
  "ts_to": "20260115090000",
  "messages": true,
  "limit": 100,
  "offset": 0
}
```

Search requests always carry explicit UTC bounds, including resolved default dates. Omitted object, subobject and user fields apply no corresponding filter.

**Exact-log request body:**

```json
{
  "log_number": "00000000000000000001",
  "messages": true,
  "limit": 100,
  "offset": 0
}
```

The backend validates the request, applies standard SAP read authorizations, searches persisted logs and selects a page ordered by log number ascending. When `messages` is true, load and read every persisted message for each selected log using standard BAL APIs and render its full text. Do not manually decode `BALDAT` storage records.

### 5. Display Results

Group messages beneath their log number and preserve persisted message order. Print full text without truncating paths or hiding high-detail messages. Display timestamps in the resolved timezone and show returned/total/remaining log counts and the next offset. In JSON mode, write diagnostics only to stderr.

---

## Output

### Header List (default)

```text
  Application Logs (1 of 1 returned) [UTC]

  Log Number            Date        Time      Object   Subobject  User
  1                     2026-01-15  08:00:00  APP_LOG  PROCESS  DEMO_USER

  Use --messages to include message text
  Remaining logs: 0
```

### Messages (`--messages`)

Messages start with an emoji severity indicator, followed by the message number
and full text. Known types do not repeat the SAP code in brackets. Human-readable
message numbers omit leading zeros and are right-aligned to the widest number in
each log. Log numbers also omit leading zeros in human-readable headers and the
headers-only table; `--log-number` accepts these abbreviated identifiers. JSON
retains original identifiers with leading zeros, message types and text.

| SAP message type | Indicator | Meaning |
|------------------|-----------|---------|
| `I` | ℹ️ | Information |
| `S` | ✅ | Success |
| `W` | ⚠️ | Warning |
| `E` | ❌ | Error |
| `A` | 🛑 | Abort |
| `X` | 💥 | Fatal |

Unrecognized types use ❔ alongside their literal `[type]`. JSON output keeps
`MESSAGE_TYPE` and all original message fields unchanged; it does not add emoji.

```text
  Application Logs (1 of 1 returned) [UTC]

  Log 1 | APP_LOG/PROCESS | DEMO_USER | 2026-01-15 08:00:00
    ℹ️ 1  Processing started
    ✅ 2  Processing completed

  Messages returned: 2
  Remaining logs: 0
```

A complete log header stays on one line when it fits. On narrower terminals,
only the object/subobject and user move below; the timestamp remains attached to
the displayed log identifier:

```text
  Log 1 | 2026-01-15 08:00:00
    APP_LOG/PROCESS | DEMO_USER
    ℹ️   1  Processing started
    ⚠️  10  Processing warning
    ✅ 123  Processing completed
```

One blank line separates logs. Unknown severities retain their literal `[type]`
next to ❔; severity padding keeps number and text columns aligned within the log.
When output is redirected or terminal width is unavailable, headers use the
single-line layout without truncation.

### Terminal Width

Message text uses the terminal's available columns after the severity and
right-aligned message-number prefix. There is no fixed 80-column text area or truncated message
column. Wrapping accounts for the display width of emoji and Unicode characters.

On a terminal, long lines wrap at the detected screen width, preferring word or
path-separator boundaries when possible. Continuation lines align with the start
of the message text. Existing line breaks and blank lines in
the stored text remain visible; long paths wrap without dropping characters. When
terminal width is unavailable, too narrow for the prefix and a character, or output
is redirected, no width-based line breaks are inserted. JSON output is unaffected.
Ambiguous-width Unicode characters are treated as one column.

For example, a wide terminal keeps this message on one line:

```text
    ℹ️ 3  Path[0]: /documents/projects/annual-review/working-papers/attachments/request-details.xml
```

A 60-column terminal wraps the same text with aligned continuation lines:

```text
    ℹ️ 3  Path[0]: /documents/projects/annual-review/
          working-papers/attachments/request-details.xml
```

Messages remain separate records in their original log and order. Short stored
messages are not joined or padded to fill the screen, and separate `Path[offset]`
messages are not combined automatically.

### Pagination

```text
  Application Logs (100 of 250 returned) [UTC]

  Remaining logs: 150
  Use --offset 100 with the same filters to see more
```

### JSON Output (`--json`)

```json
{
  "SUCCESS": true,
  "COMMAND": "SLG1",
  "MESSAGE": "1 application log(s) returned",
  "TOTAL": 1,
  "RETURNED": 1,
  "OFFSET": 0,
  "LIMIT": 100,
  "REMAINING": 0,
  "NEXT_OFFSET": null,
  "MESSAGES_INCLUDED": true,
  "MESSAGE_COUNT": 2,
  "LANGUAGE": "E",
  "LOGS": [
    {
      "LOG_NUMBER": "00000000000000000001",
      "OBJECT": "APP_LOG",
      "SUBOBJECT": "PROCESS",
      "USER": "DEMO_USER",
      "EXTERNAL_NUMBER": "",
      "DATE": "20260115",
      "TIME": "080000",
      "SERVER_TIMEZONE": "UTC",
      "UTC_TIMESTAMP": "20260115080000",
      "MESSAGE_COUNT": 2,
      "MESSAGES": [
        {
          "LOG_NUMBER": "00000000000000000001",
          "MESSAGE_NUMBER": "000001",
          "MESSAGE_TYPE": "I",
          "MESSAGE_ID": "DEMO",
          "MESSAGE_NO": "001",
          "MESSAGE_V1": "",
          "MESSAGE_V2": "",
          "MESSAGE_V3": "",
          "MESSAGE_V4": "",
          "PROBLEM_CLASS": "4",
          "DETAIL_LEVEL": "9",
          "TEXT": "Processing started"
        },
        {
          "LOG_NUMBER": "00000000000000000001",
          "MESSAGE_NUMBER": "000002",
          "MESSAGE_TYPE": "S",
          "MESSAGE_ID": "DEMO",
          "MESSAGE_NO": "002",
          "MESSAGE_V1": "",
          "MESSAGE_V2": "",
          "MESSAGE_V3": "",
          "MESSAGE_V4": "",
          "PROBLEM_CLASS": "4",
          "DETAIL_LEVEL": "9",
          "TEXT": "Processing completed"
        }
      ]
    }
  ],
  "ERROR": ""
}
```

---

## Response Structure

### Response Fields

| Field | Meaning |
|-------|---------|
| `SUCCESS`, `COMMAND`, `MESSAGE`, `ERROR` | Standard command result; `COMMAND` is `SLG1` |
| `TOTAL` | All matching, authorized logs before pagination |
| `RETURNED` | Logs in this page |
| `OFFSET`, `LIMIT` | Requested log pagination values |
| `REMAINING` | `max(TOTAL - OFFSET - RETURNED, 0)` |
| `NEXT_OFFSET` | `OFFSET + RETURNED` when another page exists; otherwise `null` |
| `MESSAGES_INCLUDED` | Whether message retrieval was requested |
| `MESSAGE_COUNT` | Messages returned **in this page**, not across all matches; zero in header-only mode |
| `LANGUAGE` | SAP logon language used to render text |
| `LOGS` | Log headers ordered by persisted log number ascending; nested messages when requested |

Each header retains `LOG_NUMBER`, `OBJECT`, `SUBOBJECT`, `USER`, `EXTERNAL_NUMBER`, original SAP `DATE` / `TIME`, `SERVER_TIMEZONE` and an unambiguous `UTC_TIMESTAMP`. In message mode it also contains `MESSAGE_COUNT` and `MESSAGES`; omit both in header-only mode. A top-level zero message count in header-only mode does not claim that the logs contain no messages.

### Message Identity and Order

Each message carries its `LOG_NUMBER` and original persisted `MESSAGE_NUMBER`, along with message type/severity, ID, number, all four variables, problem class, detail level and complete rendered `TEXT`. SAP identifiers and metadata with leading zeros remain strings; counts and offsets are numbers.

For message kinds without T100 metadata, retain empty ID/number/variables as appropriate and still return full text and applicable metadata. Preserve free text, variable substitution, Unicode, whitespace and multiline text. `TEXT` is SLG1's displayed message text, not the separate SAP long-text help document. Render in the configured SAP logon language and compare to SLG1 in that same language.

Do not filter out informational or high-detail messages, sort by severity/text, deduplicate repeated messages, or combine text fragments stored as separate messages. Their boundaries and persisted order matter.

### Pagination

Page by **logs**, not messages. Each selected log includes all its messages when requested; never split a log across pages or silently cap message counts/text length. Exact-log lookup uses the same envelope. An offset at or beyond the end returns an empty page with the correct total, zero remaining and `NEXT_OFFSET: null`.

Offset pagination is not a cross-request snapshot. Use a closed date/time interval and unchanged filters when collecting all pages. Concurrent insertion/deletion can change totals and offsets; stable-snapshot pagination is not supported.

### Timezone Conversion

- A date without a time selects `00:00:00` through `23:59:59`.
- A single `HH:MM` selects that minute through second `59`; a single `HH:MM:SS` selects that second. Range endpoints without seconds use `00` for the start and `59` for the end.
- Date/time bounds define one continuous interval, not a recurring daily window: start date at start time through end date at end time. For an overnight window, specify both dates.
- Interpret input in the resolved timezone and convert to UTC instants. Reject ambiguous/nonexistent daylight-saving local times rather than choosing silently; users can provide UTC instead.
- Do not assume `BALHDR` date/time fields are UTC. The backend must account for SAP storage semantics and system timezone, including day boundaries, before applying the exact UTC interval. Verify against SLG1 on the target system.
- JSON retains server-local SAP header dates/times and timezone, plus UTC timestamps; human-readable output uses the requested timezone.

---

## Error Handling

| Error | Required behavior/message |
|-------|---------------------------|
| Invalid input | Fail before network access with the invalid parameter identified |
| No read authorization | Fail with `Not authorized to read application logs`; do not expose unauthorized headers, messages or counts |
| Selected log disappears or cannot be loaded/read | Fail the entire page with its offset and selected log-number range. Include the affected log identity when SAP provides it reliably; a batch-load failure may not identify one offending log. Do not return an incomplete successful page |
| Message text cannot be rendered | Fail with the affected log/message identity; do not substitute blank text or silently omit the message |
| Backend lacks command support | Fail clearly with `Installed backend does not support slg1` |
| No matching logs or unknown log number | Successful empty result, subject to normal authorization checks |

Failures produce `SUCCESS: false` and a nonzero CLI exit status. No matches returns `TOTAL: 0` and `LOGS: []`. Authorization, load/read and rendering failures must not masquerade as successful complete retrieval. Diagnostics go to stderr in JSON mode.

### Invalid Parameter

```bash
abapgit-agent slg1 --limit 0
```

Error output on stderr:

```text
Error: --limit must be an integer between 1 and 500
```

Exit status: `1`. No request is sent.

### No Read Authorization

```bash
abapgit-agent slg1 --object APP_LOG --messages
```

Error output on stderr:

```text
Error: Not authorized to read application logs
```

Exit status: `1`. No log headers, messages or counts are displayed.

With `--json`, the failure result on stdout is:

```json
{
  "SUCCESS": false,
  "COMMAND": "SLG1",
  "MESSAGE": "Application-log retrieval failed",
  "ERROR": "Not authorized to read application logs"
}
```

Exit status remains `1`; diagnostics stay on stderr.

---

## Examples

```bash
# Search recent log headers (default: last 7 calendar days, limit 100)
abapgit-agent slg1 --object APP_LOG --subobject PROCESS

# Include complete messages
abapgit-agent slg1 --object APP_LOG --subobject PROCESS --messages

# Retrieve messages from a closed time interval
abapgit-agent slg1 \
  --object APP_LOG --subobject PROCESS --user DEMO_USER \
  --date 20260115 --time 08:00:00..09:00:00 --timezone UTC \
  --messages --json

# Continue with the same filters on the next page
abapgit-agent slg1 \
  --object APP_LOG --subobject PROCESS --user DEMO_USER \
  --date 20260115 --time 08:00:00..09:00:00 --timezone UTC \
  --messages --offset 100 --limit 100 --json

# Search a date/time range
abapgit-agent slg1 --object APP_LOG --date 2026-01-01..2026-01-15 \
  --time 08:00..18:00 --timezone UTC

# Read an exact log, preserving leading zeros
abapgit-agent slg1 --log-number 00000000000000000001 --messages --json

# Search today or yesterday
abapgit-agent slg1 --object APP_LOG --date TODAY --timezone UTC
abapgit-agent slg1 --object APP_LOG --date YESTERDAY --time 08:00..18:00

# Export a page of messages
abapgit-agent slg1 --object APP_LOG --date 20260115 --messages --json > logs.json

# Help without configuration or a SAP connection
abapgit-agent slg1 --help
```
