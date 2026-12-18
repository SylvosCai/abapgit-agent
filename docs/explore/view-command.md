---
layout: default
title: view - View Definitions
nav_order: 2
parent: Explore Commands
---

# view Command Requirements

## Overview

View ABAP object source code directly from the ABAP system. This command retrieves and displays source code for objects that may not exist locally in your git repository, enabling developers to understand class definitions, method signatures, structure components, and data element types without pulling the entire object.

**This is the PRIMARY way to explore unfamiliar ABAP objects.**

## Use Cases

- **Understand unfamiliar code**: View a class definition from a dependency package
- **Check method signatures**: See method parameters and return types before calling
- **Inspect data structures**: View table or structure field definitions
- **Review interface definitions**: Check interface methods and constants
- **Quick reference**: Look up definitions without opening SE80 or ADT
- **View source includes**: View method implementations from where command references
- **View program source**: View full program or include source code

## Command

```bash
# View single object (auto-detect type from TADIR)
abapgit-agent view --objects ZCL_MY_CLASS
abapgit-agent view --objects ZIF_MY_INTERFACE
abapgit-agent view --objects ZMY_TABLE

# View with explicit type
abapgit-agent view --objects ZCL_MY_CLASS --type CLAS
abapgit-agent view --objects ZIF_MY_INT --type INTF
abapgit-agent view --objects ZMY_STRUCT --type STRU
abapgit-agent view --objects ZMY_TABLE --type TABL
abapgit-agent view --objects ZMY_DTEL --type DTEL
abapgit-agent view --objects ZMY_TTYP --type TTYP
abapgit-agent view --objects ZC_MY_CDS_VIEW --type DDLS
abapgit-agent view --objects ZMY_DOMAIN --type DOMA
abapgit-agent view --objects ZMY_MSG_CLASS --type MSAG
abapgit-agent view --objects ZMY_FUNC_GROUP --type FUGR
abapgit-agent view --objects ZMY_ACCESS_CTRL --type DCLS
abapgit-agent view --objects ZMY_SUSO --type SUSO
abapgit-agent view --objects ZR_MY_BO --type BDEF
abapgit-agent view --objects ZUI_MY_SERVICE --type SRVD
abapgit-agent view --objects ZR_MY_BO --type DDLX

# View multiple objects
abapgit-agent view --objects ZCL_CLASS1,ZCL_CLASS2,ZIF_INTERFACE1

# View source include (from where command output)
abapgit-agent view --objects ZCL_ABGAGT_COMMAND_UNIT=======CM007

# View method implementation
abapgit-agent view --objects ZCL_ABGAGT_AGENT=============CM012

# View unit test class
abapgit-agent view --objects ZCL_MY_CLASS=============CCAU

# View program source
abapgit-agent view --objects ZMY_PROGRAM --type PROG

# View with FULL source (all sections, clean readable code)
# Use this to read and understand logic, or for AI code analysis
abapgit-agent view --objects ZCL_MY_CLASS --full

# View FULL source with dual line numbers (for setting breakpoints / debugging)
# Classes with active ENHO: injected hook lines shown with G numbers; BP hint
# skips the ENHO block and points to the first original executable line.
abapgit-agent view --objects ZCL_MY_CLASS --full --lines

# View ENHO (Enhancement Object) hook sections
# Shows hook source with section-local [N] line numbers (no BP hint).
# To debug inside an ENHO hook, use view on the TARGET CLASS instead.
abapgit-agent view --objects ZCAIS_DBG_ENHO --type ENHO --full

# Lowercase names and types are supported
abapgit-agent view --objects zcl_my_class --type clas

# Output as JSON (for scripting/AI processing)
abapgit-agent view --objects ZCL_MY_CLASS --json

# Full source as JSON (clean sections array, no pre-rendered numbers)
abapgit-agent view --objects ZCL_MY_CLASS --full --json
abapgit-agent view --objects ZCL_MY_CLASS --full --lines --json
```

## RAP Active Source

BDEF, SRVD and DDLX viewers read active native source only. There is no inactive fallback. Ordinary source output uses `source`; `--full` uses `sections[].lines`. BDEF/DDLX may share an object name, so specify `--type`. This is source viewing, not a RAP BO/dependency browser. See the [support matrix](../commands.md#rap-source-support).

A genuinely absent object has `NOT_FOUND: true`. If an existing object's active source or native API cannot be read, the object has `ERROR`, the result has `SUCCESS: false`, and the CLI exits nonzero. `--json` emits one JSON result without a human banner, including on failure.

## Prerequisite

- `.abapGitAgent` exists with valid credentials
- Object must exist in the ABAP system

## Parameters

| Parameter | Required | Description |
|-----------|----------|-------------|
| `--objects` | Yes | Comma-separated list of object names (e.g., `ZCL_MY_CLASS,ZIF_MY_INTERFACE`) |
| `--type` | No | Object type (CLAS, INTF, TABL, STRU, DTEL, TTYP, DDLS, STOB, PROG, DOMA, MSAG, FUGR, DCLS, ENHO, SUSO, BDEF, SRVD, DDLX). Auto-detected from TADIR if not specified; use explicit type for same-name BDEF/DDLX objects |
| `--full` | No | Return all sections (definition + all method implementations) as clean readable source. For CLAS: shows CU/CO/CP/CM*/CCDEF/CCIMP/CCAU sections plus any active ENHO hook lines injected into CM sections. For INTF/PROG/DDLS: shows full source |
| `--lines` | No | Add dual line numbers to `--full` output: `G [N]  code` where G is assembled-source global line and [N] is include-relative. Also adds breakpoint hints to method headers. Only meaningful with `--full` |
| `--json` | No | Emit JSON response data. The current CLI may print a `Viewing ... object(s)` banner before the payload; scripts must account for it |

---

## Tasks

### 1. Validate Parameters

- `--objects` must be specified
- Object names are converted to uppercase automatically

### 2. Load Configuration

Read `.abapGitAgent` for credentials

### 3. Fetch CSRF Token

```bash
GET /health (with X-CSRF-Token: fetch)
```

### 4. Make View Request

**Endpoint:** `POST /view`

**Request Body:**
```json
{
  "objects": ["ZCL_MY_CLASS", "ZIF_MY_INTERFACE"],
  "type": "CLAS"
}
```

### 5. Display Results

---

## Output

### Class Full Source (`--full`)

When `--full` is specified for a class, the output shows all sections (definition + all method implementations) as clean readable source:

```
  * ---- Section: Public Section (CU) ----
  CLASS zcl_my_class DEFINITION PUBLIC FINAL CREATE PUBLIC.
    PUBLIC SECTION.
      METHODS:
        constructor IMPORTING iv_host TYPE string,
        execute RETURNING VALUE(rv_result) TYPE string.
    PRIVATE SECTION.
      DATA mv_host TYPE string.
  ENDCLASS.

  * ---- Section: Protected Section (CO) ----
  ...
  * ---- Section: Private Section (CP) ----
  ...
  * ---- Method: CONSTRUCTOR (CM001) ----
  METHOD constructor.
    mv_host = iv_host.
  ENDMETHOD.
  * ---- Method: EXECUTE (CM002) ----
  METHOD execute.
    DATA lv_x TYPE i.
    lv_x = 1.
    rv_result = CONV string( lv_x ).
  ENDMETHOD.
  * ---- Section: Local Definitions (from .clas.locals_def.abap) ----
  ...
  * ---- Section: Unit Test (from .clas.testclasses.abap) ----
  ...
```

### Class Full Source with Line Numbers (`--full --lines`)

Adding `--lines` renders dual line numbers on every line and adds a ready-to-use breakpoint hint to each method header:

- **G** (left, no brackets): assembled-source global line → use directly with `debug set --objects ZCL_FOO:G` or `debug set --files src/zcl_foo.clas.abap:G`
- **[N]** (brackets): include-relative, restarts at 1 per method — useful for code navigation only
- **Method header hint**: automatically points to the first executable statement (skips `METHOD`, blank lines, comments, and `DATA`/`FINAL`/`TYPES`/`CONSTANTS` declarations, including multi-line `DATA:` blocks and inline `DATA(x) =` forms)

**Regular CM\* methods** use assembled-source global line numbers:

```
  * ---- Method: CONSTRUCTOR (CM001) — breakpoint: debug set --objects ZCL_MY_CLASS:14 ----
    13 [  1]    METHOD constructor.
    14 [  2]      mv_host = iv_host.
    15 [  3]    ENDMETHOD.
  * ---- Method: EXECUTE (CM002) — breakpoint: debug set --objects ZCL_MY_CLASS:19 ----
    17 [  1]    METHOD execute.
    18 [  2]      DATA lv_x TYPE i.
    19 [  3]      lv_x = 1.
    20 [  4]      rv_result = CONV string( lv_x ).
    21 [  5]    ENDMETHOD.
```

**Unit test methods (CCAU) and local class methods (CCIMP)** live in separate ADT sub-includes. Their sections show section-local line numbers and a `--include` hint per method:

```
  * ---- Section: Unit Test (from .clas.testclasses.abap) ----
  * ---- Method: SETUP — breakpoint: debug set --objects ZCL_MY_CLASS:12 --include testclasses ----
    10    METHOD setup.
    11      DATA lv_x TYPE i.
    12      mo_cut = NEW #( ).
    13    ENDMETHOD.

  * ---- Section: Local Implementations (from .clas.locals_imp.abap) ----
  * ---- Method: ZIF_FOO~DO_SOMETHING — breakpoint: debug set --objects ZCL_MY_CLASS:5 --include locals_imp ----
     3    METHOD zif_foo~do_something.
     4      DATA lv_x TYPE i.
     5      lv_x = iv_input.
     6    ENDMETHOD.
```

Line numbers in sub-include sections are **section-local** (matching the `.clas.testclasses.abap` / `.clas.locals_imp.abap` file), not assembled-source globals. The `--include` flag value mirrors the abapGit file suffix.

**Classes with active ENHO hook enhancements** — `--full --lines` injects the active ENHO hook lines directly into the CM section so you can see the runtime code layout. The BP hint uses **base-source coordinates** (subtracting injected lines) because ADT validates breakpoints against the non-injected `/source/main`:

```
  * ---- Method: COMPUTE (CM001) — breakpoint: debug set --objects ZCL_CAIS_DBG_TRIGGER:33 ----
    29 [  1]    METHOD compute.
    30 [  2]  *"* ENHO: ZCAIS_DBG_ENHO (BEGIN)
    31 [  3]    DATA lv_enho_marker TYPE i.
    32 [  4]    lv_enho_marker = iv_a * iv_b.
    33 [  5]  *"* ENHO END
    34 [  6]      " compute: add two integers...
    35 [  7]      DATA lv_sum TYPE i.
    36 [  8]
    37 [  9]      lv_sum = iv_a + iv_b.
    38 [ 10]      rv_result = lv_sum.
    39 [ 11]    ENDMETHOD.
```

The first executable original line is `lv_sum = iv_a + iv_b.` at runtime G=37, but its position in ADT's base source (without the 4 injected ENHO lines) is G=33 (37 − 4). The hint says `:33`, not `:37`. ADT accepts `:33` and the breakpoint fires correctly inside the ENHO-affected method.

> **ENHO body lines (G 30–32 in the example) cannot be used as breakpoints.** Setting a BP at those G numbers returns "Not registered on server" — ADT's base source has no ENHO lines. The BP hint already points past the ENHO block to the first original executable line.

**Viewing an ENHO object directly** (`view --objects <ENHO> --full --lines`) shows the hook sections with section-local `[N]` line numbers only — no `G` column and no BP hint, because ENHO objects have no assembled-source coordinate system. To debug code inside an ENHO hook, view the **target class** with `--full --lines` instead.

**How global line numbers are computed:** Node.js reads the local `.clas.abap` file (own classes) or fetches `/sap/bc/adt/oo/classes/<name>/source/main` from ADT (library classes), then scans for `METHOD <name>.` to determine each method's start line.

**Setting a breakpoint from the output:**

```bash
# Regular CM* method — copy hint directly from the method header
abapgit-agent debug set --objects ZCL_MY_CLASS:19

# Unit test method
abapgit-agent debug set --objects ZCL_MY_CLASS:12 --include testclasses

# Local class method
abapgit-agent debug set --objects ZCL_MY_CLASS:5 --include locals_imp
```

Non-CLAS source types (including INTF/PROG/DDLS/BDEF/SRVD/DDLX): single section, section-local line numbers only (no `[N]` brackets).

#### Using `--full` vs `--full --lines`

| Goal | Command |
|---|---|
| Read and understand class logic | `view --objects ZCL_MY_CLASS --full` |
| Set a breakpoint in a method | `view --objects ZCL_MY_CLASS --full --lines` |
| AI code analysis / review | `view --objects ZCL_MY_CLASS --full` |

### Class Definition (default, public section only)

```
📖 ZCL_MY_CLASS (Class)
   Class ZCL_MY_CLASS in $PACKAGE_NAME

CLASS zcl_my_class DEFINITION PUBLIC.

  PUBLIC SECTION.
    INTERFACES: if_interface.

    METHODS:
      constructor
        IMPORTING
          !iv_name TYPE string OPTIONAL,
      get_value
        RETURNING
          VALUE(rv_result) TYPE string.
ENDCLASS.
```

### Interface Definition (INTF)

```
📖 ZIF_MY_INTERFACE (Interface)
   Interface ZIF_MY_INTERFACE in $PACKAGE_NAME

INTERFACE zif_my_interface PUBLIC.

  CONSTANTS:
    gc_value TYPE string VALUE 'test'.

  METHODS:
    process
      IMPORTING
        !iv_data TYPE any
      RETURNING
        VALUE(rv_result) TYPE abap_bool,
    get_status
      RETURNING
        VALUE(rv_status) TYPE string.

ENDINTERFACE.
```

### Table Definition (TABL)

```
📖 SFLIGHT (Table)
   Table SFLIGHT in SAPBC_DATAMODEL

TABLE SFLIGHT:
|------------------+-----+----------+----------+--------------------------------+--------------------------------------------------------------|
| Field            | Key | Type     |   Length | Data Elem                      | Description                                                  |
|------------------+-----+----------+----------+--------------------------------+--------------------------------------------------------------|
| MANDT            | X   | CLNT     |        3 | MANDT                          | Client                                                      |
| CARRID           | X   | CHAR     |        3 | S_CARR_ID                      | Airline Code                                                |
| CONNID           | X   | NUMC     |        4 | S_CONN_ID                      | Connection Number                                            |
| FLDATE           | X   | DATS     |        8 | S_DATE                         | Flight Date                                                 |
| PRICE            |     | CURR     |       16 | S_PRICE                        | Airfare                                                     |
| CURRENCY         |     | CUKY     |        5 | S_CURR                         | Airline Currency                                             |
|------------------+-----+----------+----------+--------------------------------+--------------------------------------------------------------|
```

### Structure Definition (STRU)

```
📖 SFLIGHT (Structure)
   Structure SFLIGHT in SAPBC_DATAMODEL

STRUCTURE SFLIGHT:
|------------------+-----+----------+----------+--------------------------------+--------------------------------------------------------------|
| Field            | Key | Type     |   Length | Data Elem                      | Description                                                  |
|------------------+-----+----------+----------+--------------------------------+--------------------------------------------------------------|
| MANDT            | X   | CLNT     |        3 | MANDT                          | Client                                                      |
| CARRID           | X   | CHAR     |        3 | S_CARR_ID                      | Airline Code                                                |
|------------------+-----+----------+----------+--------------------------------+--------------------------------------------------------------|
```

### Data Element Definition (DTEL)

```
📖 S_CARR_ID (Data Element)
   Airline Code

DATA ELEMENT S_CARR_ID:
┌────────────────────┬──────────────────────────────────────────┐
│ Property           │ Value                                    │
├────────────────────┼──────────────────────────────────────────┤
│ Data Type          │ CHAR                                     │
│ Length             │ 3                                        │
│ Description        │ Airline Code                             │
│ Domain             │ S_CARR_ID                                │
└────────────────────┴──────────────────────────────────────────┘
```

### Table Type Definition (TTYP)

```
📖 DDL2DDICWARNINGS (Table Type)
   Table Type DDL2DDICWARNINGS in SDDL_BASIC_FUNCTIONS

   Line Type: DDL2DDICERR
   Access Mode: STANDARD
   Key Definition: WITH KEY
```

### Domain Definition (DOMA)

```
📖 XFELD (Domain)
   Checkbox

DOMAIN XFELD:
┌────────────────────┬──────────────────────────────────────────┐
│ Property           │ Value                                    │
├────────────────────┼──────────────────────────────────────────┤
│ DATA_TYPE          │ Type: CHAR                               │
│ LENGTH             │ Length: 1                                │
│ VALUE_1            │ X: Selected                              │
│ VALUE_2            │  : Not Selected                          │
└────────────────────┴──────────────────────────────────────────┘
```

Fixed domain values appear as `VALUE_<n>` rows with `low - high: text` format (or just `low: text` for single values). Conversion exit and value table rows appear when set on the domain.

### Message Class Definition (MSAG)

```
📖 SY (Message Class)
   System messages

MESSAGE CLASS SY:
┌────────────────────┬──────────────────────────────────────────────────────────────┐
│ Property           │ Value                                                        │
├────────────────────┼──────────────────────────────────────────────────────────────┤
│ 001                │ 001: Object & does not exist                                 │
│ 002                │ 002: Object & already exists                                 │
│ COUNT              │ Total messages: 2                                            │
└────────────────────┴──────────────────────────────────────────────────────────────┘
```

Each message appears as a `<number>: <text>` row (English first, any language as fallback). The last row shows the total count.

### Function Group Definition (FUGR)

```
📖 SUSR (Function Group)
   Function Group SUSR in SUSR

FUNCTION GROUP SUSR:
┌────────────────────────────────────┬──────────────────────────────────────────────┐
│ Property                           │ Value                                        │
├────────────────────────────────────┼──────────────────────────────────────────────┤
│ SUSR_USER_ADDRESS_READ             │ SUSR_USER_ADDRESS_READ: Read User Address    │
│ SUSR_USER_ADDRESS_WRITE [RFC]      │ SUSR_USER_ADDRESS_WRITE [RFC]: Write User... │
│ COUNT                              │ Function modules: 2                          │
└────────────────────────────────────┴──────────────────────────────────────────────┘
```

RFC-enabled modules are marked `[RFC]`; `[RFC-Start]` marks update-task RFC modules. The last row shows the total count.

### Access Control Definition (DCLS)

```
📖 SEPM_E_SALESORDER (Access Control)
   Access Control SEPM_E_SALESORDER in S_EPM_CDS_REF

@MappingRole: true
define role SEPM_E_SalesOrder {
  grant select on SEPM_E_SalesOrder
    where (SalesOrderID) = aspect pfcg_auth(SD_SALES, VKORG, ACTVT, '03');
}
```

The DCL source is shown inline (same as `--full` for other types). On systems without `CL_ACM_DCL_HANDLER_FACTORY` (pre-7.40), only the TADIR metadata (package) is returned and `SOURCE` is empty.

### Authorization Object Definition (SUSO)

```
📖 AUD_SCOPEM (Authorization Object)
   SAP Audit Management Scope
  AUTH OBJECT AUD_SCOPEM:
┌──────────────────┬────────────────────────────────────────────┐
│ Property         │ Value                                      │
├──────────────────┼────────────────────────────────────────────┤
│ Object class     │ AUD                                        │
│ Field 1          │ ACTVT                                      │
│ Field 2          │ BO_SERVICE                                 │
│ Field 3          │ AUD_GROUP                                  │
└──────────────────┴────────────────────────────────────────────┘

  Allowed activities (3):
    Activity 02 - Change
    Activity 03 - Display
    Activity 16 - Execute
```

Properties shown: object class and authorization fields (FIEL1–FIEL0, non-empty only), followed by the allowed activities from TACTZ with text descriptions from TACT.

### CDS View Definition (DDLS)

```
📖 ZC_MY_CDS_VIEW (CDS View)
   CDS View ZC_MY_CDS_VIEW in $PACKAGE

@AbapCatalog.sqlViewName: 'ZCMYVIEW'
@AbapCatalog.compiler.compareFilter: true
@AccessControl.authorizationCheck: #NOT_REQUIRED
@EndUserText.label: 'My CDS View'
define view ZC_MY_CDS_VIEW as select from tdevc
{
  key devclass as Devclass,
      parentcl as ParentPackage,
      ctext    as Description
}
where devclass not like '$%'
```

### Structured Object Definition (STOB)

STOB (Structured Object) objects are automatically generated by CDS views. The viewer uses the `DDDDLSRC02BT` table to find the corresponding DDLS name and displays the CDS view source.

```
📖 ZC_MY_ENTITY (Structured Object (from CDS View ZC_MY_CDS_VIEW))
   Structured Object ZC_MY_ENTITY in $PACKAGE (CDS View: ZC_MY_CDS_VIEW)

@EndUserText.label: 'My Entity'
@AbapCatalog.sqlViewName: 'ZCMYENTITY'
@ClientHandling.type: #CLIENT_DEPENDENT
@AccessControl.authorizationCheck: #NOT_REQUIRED
define view ZC_MY_CDS_VIEW as select from my_table
{
    key id as Id,
    name as Name,
    status as Status
}
```

### Source Include / Program (PROG)

```
📖 ZCL_ABGAGT_COMMAND_UNIT=======CM007 (Program)
   Program ZCL_ABGAGT_COMMAND_UNIT=======CM007

METHOD constructor.
  super->constructor( ).
  mo_util = zcl_abgagt_util=>get_instance( ).
ENDMETHOD.
```

### Multiple Objects

```
📖 Viewing 3 Objects

1️⃣  ZCL_CLASS1 (Class)
    └─ Class ZCL_CLASS1 in $PACKAGE

2️⃣  ZIF_INTERFACE1 (Interface)
    └─ Interface ZIF_INTERFACE1 in $PACKAGE

3️⃣  ZMY_TABLE (Table)
    └─ Table ZMY_TABLE in $PACKAGE
```

### JSON Output (Pure Scripting)

```json
{
  "SUCCESS": true,
  "COMMAND": "VIEW",
  "MESSAGE": "Retrieved 1 object(s)",
  "OBJECTS": [
    {
      "NAME": "ZCL_MY_CLASS",
      "TYPE": "CLAS",
      "TYPE_TEXT": "Class",
      "DESCRIPTION": "Class ZCL_MY_CLASS in $PACKAGE",
      "SOURCE": "CLASS zcl_my_class DEFINITION PUBLIC.\n  ...",
      "DEFINITION": "",
      "COMPONENTS": []
    }
  ],
  "SUMMARY": {
    "TOTAL": 1,
    "BY_TYPE": ["CLAS"]
  },
  "ERROR": ""
}
```

### JSON Output with `--full` flag

When `--full` is specified, the response includes a `sections` array instead of `source`. Line number rendering is done client-side by Node.js from this clean JSON:

```json
{
  "SUCCESS": true,
  "COMMAND": "VIEW",
  "MESSAGE": "Retrieved 1 object(s)",
  "OBJECTS": [
    {
      "NAME": "ZCL_MY_CLASS",
      "TYPE": "CLAS",
      "TYPE_TEXT": "Class",
      "DESCRIPTION": "Class ZCL_MY_CLASS in $PACKAGE",
      "SECTIONS": [
        { "SUFFIX": "CU",    "DESCRIPTION": "Public Section",      "LINES": ["CLASS zcl_my_class DEFINITION ...", "  PUBLIC SECTION.", "  ..."] },
        { "SUFFIX": "CO",    "DESCRIPTION": "Protected Section",   "LINES": ["  PROTECTED SECTION.", "  ..."] },
        { "SUFFIX": "CP",    "DESCRIPTION": "Private Section",     "LINES": ["  PRIVATE SECTION.", "  DATA mv_host TYPE string.", "ENDCLASS."] },
        { "SUFFIX": "CM001", "DESCRIPTION": "Class Method", "METHOD_NAME": "CONSTRUCTOR", "LINES": ["METHOD constructor.", "  mv_host = iv_host.", "ENDMETHOD."] },
        { "SUFFIX": "CM002", "DESCRIPTION": "Class Method", "METHOD_NAME": "EXECUTE",     "LINES": ["METHOD execute.", "  DATA lv_x TYPE i.", "  lv_x = 1.", "ENDMETHOD."] },
        { "SUFFIX": "CCDEF", "DESCRIPTION": "Local Definitions",   "FILE": "locals_def",  "LINES": [] },
        { "SUFFIX": "CCIMP", "DESCRIPTION": "Local Implementations","FILE": "locals_imp", "LINES": ["CLASS lcl_helper IMPLEMENTATION.", "ENDCLASS."] },
        { "SUFFIX": "CCAU",  "DESCRIPTION": "Unit Test",           "FILE": "testclasses", "LINES": [] }
      ],
      "COMPONENTS": []
    }
  ],
  "SUMMARY": { "TOTAL": 1, "BY_TYPE": ["CLAS"] },
  "ERROR": ""
}
```

The `FILE` field (when present) signals that the section comes from a separate git file (`.clas.locals_def.abap`, `.clas.locals_imp.abap`, `.clas.testclasses.abap`). Empty sections (no source found) still appear with empty `LINES` arrays so the client knows they exist.

---

## Response Structure

### JSON Response Schema

```json
{
  "SUCCESS": boolean,
  "COMMAND": "VIEW",
  "MESSAGE": "string",
  "OBJECTS": [
    {
      "NAME": "string",
      "TYPE": "CLAS|INTF|TABL|STRU|DTEL|TTYP|DDLS|STOB|PROG|DOMA|MSAG|FUGR|DCLS|ENHO|SUSO",
      "TYPE_TEXT": "string",
      "DESCRIPTION": "string",
      "DOMAIN": "string",           // For DTEL: domain name
      "DOMAIN_TYPE": "string",      // For DTEL/DOMA: ABAP data type (CHAR, NUMC, etc.)
      "DOMAIN_LENGTH": number,      // For DTEL/DOMA: field length
      "DOMAIN_DECIMALS": number,    // For DTEL/DOMA: decimal places
      "SOURCE": "string",           // Full source (CLAS/INTF/DDLS/STOB/DCLS) — omitted when sections present
      "SECTIONS": [                 // Present when --full is used for supported source viewers, including BDEF/SRVD/DDLX
        {
          "SUFFIX": "string",       // CU, CO, CP, CM001..CMxxx, CCDEF, CCIMP, CCAU, asdcls
          "DESCRIPTION": "string",  // Human-readable section label
          "METHOD_NAME": "string",  // Present for CM* sections only
          "FILE": "string",         // Present for CCDEF/CCIMP/CCAU — name of separate git file
          "LINES": ["string"]       // Source lines (no line numbers — calculated client-side)
        }
      ],
      "NOT_FOUND": boolean,         // true if object does not exist
      "COMPONENTS": [              // For TABL/STRU: field list; for DTEL/DOMA/TTYP/MSAG/FUGR/SUSO: property rows
        {
          "FIELD": "string",
          "KEY": boolean,
          "TYPE": "string",
          "LENGTH": number,
          "DATAELEMENT": "string",
          "DESCRIPTION": "string"
        }
      ]
    }
  ],
  "SUMMARY": {
    "TOTAL": number,
    "BY_TYPE": ["string"]
  },
  "ERROR": "string"
}
```

---

## Error Handling

| Error | Message |
|-------|---------|
| Object not found | `Object not found: ZCL_NONEXISTENT` |
| Invalid object type | `Unsupported object type: INVALID` |

### Error Output

```
❌ Object not found: ZCL_NONEXISTENT
```

---

## Object Type Detection

### Auto-Detection Rules

| Object Name Pattern | Default Type |
|---------------------|--------------|
| `ZCL_*` or `zcl_*` | CLAS (Class) |
| `ZIF_*` or `zif_*` | INTF (Interface) |
| `ZTY_*` or `zty_*` | DTEL (Data Element) |
| `ZS__*` or `zs__*` | DTEL (Data Element) |
| Other `Z*` | CLAS (default fallback) |
| Source include (len >= 32) | PROG (treat as program) |

### Supported Object Types

| Type Code | Type Text | Description |
|-----------|-----------|-------------|
| `CLAS` | Class | Global ABAP class |
| `INTF` | Interface | Global interface |
| `TABL` | Table | Database table |
| `STRU` | Structure | Structure type |
| `DTEL` | Data Element | Data element/domain type |
| `TTYP` | Table Type | Table type definition |
| `DDLS` | CDS View | CDS View/Entity definition |
| `STOB` | Structured Object | CDS-generated structured object |
| `PROG` | Program | ABAP program/include source |
| `DOMA` | Domain | Domain definition with fixed values |
| `MSAG` | Message Class | Message class with all message texts |
| `FUGR` | Function Group | Function group with function module list |
| `DCLS` | Access Control | CDS access control (DCL source) |
| `ENHO` | Enhancement | Enhancement object hook sections |
| `BDEF` | Behavior Definition | Active native RAP declaration; implementation CLAS separate |
| `SRVD` | Service Definition | Active native service exposure source |
| `DDLX` | Metadata Extension | Active native CDS annotations |
| `SUSO` | Authorization Object | Authorization object (SU21) — fields, object class, and allowed activities |
| `PINF` | Package Interface | Package interface definition |

See the [object-type/command matrix](../reference/object-command-support.md) for support across commands.

---

## Example

```bash
# View a class definition (public section)
abapgit-agent view --objects ZCL_ABGAGT_AGENT

# View FULL class source — clean, all sections (for reading / AI analysis)
abapgit-agent view --objects ZCL_ABGAGT_AGENT --full

# View FULL class source with line numbers (for setting breakpoints)
abapgit-agent view --objects ZCL_ABGAGT_AGENT --full --lines

# View interface
abapgit-agent view --objects ZIF_ABGAGT_COMMAND

# View table structure
abapgit-agent view --objects SFLIGHT --type TABL

# View data element
abapgit-agent view --objects S_CARR_ID --type DTEL

# View CDS view definition
abapgit-agent view --objects ZC_MY_CDS_VIEW --type DDLS

# View domain (fixed values, conversion exit)
abapgit-agent view --objects XFELD --type DOMA

# View message class (all message texts)
abapgit-agent view --objects SY --type MSAG

# View function group (function module list)
abapgit-agent view --objects SUSR --type FUGR

# View access control (DCL source)
abapgit-agent view --objects SEPM_E_SALESORDER --type DCLS

# View authorization object (SUSO)
abapgit-agent view --objects AUD_SCOPEM --type SUSO

# View source include (from where command output)
abapgit-agent view --objects ZCL_ABGAGT_COMMAND_UNIT=======CM007

# View method implementation
abapgit-agent view --objects ZCL_ABGAGT_AGENT=============CM012

# View unit test class
abapgit-agent view --objects ZCL_MY_CLASS=============CCAU

# View program source
abapgit-agent view --objects ZMY_PROGRAM --type PROG

# View multiple objects
abapgit-agent view --objects ZCL_CONFIG,ZIF_LOGGER,ZCL_UTILS

# JSON for programmatic use
abapgit-agent view --objects ZCL_MY_CLASS --json

# Lowercase support
abapgit-agent view --objects zcl_my_class
abapgit-agent view --objects sflight --type tabl
```

---

## Implementation

### ABAP Tables Used

| Table | Purpose |
|-------|---------|
| **TADIR** | Object directory (devclass, object type) |
| **SEOCLASS** | Class/interface metadata |
| **SEOCOMPODF** | Component definitions |
| **DD02L** | Table/structure definitions |
| **DD03L** | Table/structure fields |
| **DD04L** | Data element definitions |
| **DD40L** | Table type definitions |
| **DDDDLSRC02BT** | STOB to DDLS mapping |
| **DD01V** | Domain definitions (DOMA) |
| **DD07V** | Domain fixed values (DOMA) |
| **T100A** | Message class header (MSAG) |
| **T100** | Message texts (MSAG) |
| **TFDIR** | Function module directory (FUGR) |
| **TFTIT** | Function module short texts (FUGR) |
| **ACM_S_DCLSRC** | Access control source — via `CL_ACM_DCL_HANDLER_FACTORY` (DCLS) |
| **TOBJ** | Authorization object records with fields FIEL1–FIEL0 (SUSO) |
| **TOBJT** | Authorization object texts (SUSO) |
| **TACTZ** | Allowed activity values per authorization object (SUSO) |
| **TACTT** | Activity text descriptions (SUSO) |

### Class Source Retrieval (CLAS)

```abap
" Get class info from TADIR
SELECT SINGLE obj_name, devclass FROM tadir
  INTO (lv_obj_name, lv_devclass)
  WHERE obj_name = iv_name
    AND object = 'CLAS'.

" Get public section source
CALL METHOD cl_oo_classname_service=>get_pubsec_name
  EXPORTING clsname = lv_name
  RECEIVING result = lv_prog.

READ REPORT lv_prog INTO lt_source.
```

### Interface Source Retrieval (INTF)

```abap
" Get interface info from TADIR
SELECT SINGLE obj_name, devclass FROM tadir
  INTO (lv_obj_name, lv_devclass)
  WHERE obj_name = iv_name
    AND object = 'INTF'.

" Get interface section source
CALL METHOD cl_oo_classname_service=>get_intfsec_name
  EXPORTING clsname = lv_name
  RECEIVING result = lv_prog.

READ REPORT lv_prog INTO lt_source.
```

### Table/Structure Retrieval (TABL/STRU)

```abap
" Get fields from DD03L
SELECT fieldname, keyflag AS key, datatype AS type, leng AS length,
       rollname AS dataelement, ddtext AS description
  FROM dd03l
  INTO TABLE lt_components
  WHERE tabname = iv_name
    AND as4local = 'A'
  ORDER BY position.
```

### Data Element Retrieval (DTEL)

```abap
" Get domain info from DD04V
SELECT SINGLE rollname, ddtext, datatype, leng, decimals
  FROM dd04v
  INTO (lv_domain, lv_desc, lv_type, lv_len, lv_decimals)
  WHERE rollname = iv_name.
```

### Table Type Retrieval (TTYP)

```abap
" Get TTYP details from DD40L
SELECT SINGLE rowtype accessmode keydef FROM dd40l
  INTO (lv_linetype, lv_tabprottype, lv_keydef)
  WHERE typename = iv_name
    AND as4local = 'A'.

" Convert codes to text:
" - Access mode: T=STANDARD, S=SORTED, H=HASHED
" - Key definition: D=WITH KEY, N=NO KEY
```

### CDS View Retrieval (DDLS)

```abap
" Use DDL handler to read CDS view source
lo_handler = cl_dd_ddl_handler_factory=>create( ).

" First try to read inactive version (get_state = 'M')
TRY.
    lo_handler->read(
      EXPORTING
        name       = lv_ddls_name
        get_state  = 'M'
      IMPORTING
        ddddlsrcv_wa = ls_ddlsrcv ).

    IF ls_ddlsrcv-source IS NOT INITIAL.
      lv_found = abap_true.
    ENDIF.

  CATCH cx_dd_ddl_check.
    " Ignore - will try active version
ENDTRY.

" If no inactive version, try active version
IF lv_found = abap_false.
  TRY.
      lo_handler->read(
        EXPORTING
          name       = lv_ddls_name
          get_state  = 'A'
        IMPORTING
          ddddlsrcv_wa = ls_ddlsrcv ).
    CATCH cx_dd_ddl_check.
      " Not found
  ENDTRY.
ENDIF.

" Source code is in ls_ddlsrcv-source
```

### Structured Object Retrieval (STOB)

STOB objects are automatically generated by CDS views. The viewer finds the corresponding DDLS name using the `DDDDLSRC02BT` table and delegates to the DDLS viewer.

```abap
" Find corresponding DDLS name from DDDDLSRC02BT
" STRUCOBJN = STOB name, DDLNAME = corresponding DDLS source
SELECT SINGLE ddlname FROM ddddlsrc02bt
  INTO lv_ddls_name
  WHERE strucobjn = lv_obj_name
    AND as4local = 'A'.

IF sy-subrc <> 0.
  " Try inactive version
  SELECT SINGLE ddlname FROM ddddlsrc02bt
    INTO lv_ddls_name
    WHERE strucobjn = lv_obj_name
      AND as4local = 'M'.
ENDIF.

" Delegate to DDLS viewer to get CDS view source
IF lv_ddls_name IS NOT INITIAL.
  lo_factory = zcl_abgagt_viewer_factory=>get_instance( ).
  lo_viewer = lo_factory->get_viewer( 'DDLS' ).
  ls_ddls_info = lo_viewer->get_info( CONV string( lv_ddls_name ) ).

  " Copy source from DDLS viewer result
  rs_info-source = ls_ddls_info-source.
ENDIF.
```

### Domain Retrieval (DOMA)

```abap
" Get domain definition from DD01V (active, English first)
SELECT SINGLE datatype leng decimals ddtext convexit valfield
  FROM dd01v
  INTO (lv_datatype, lv_leng, lv_decimals, lv_ddtext, lv_convexit, lv_valfield)
  WHERE domname    = iv_name
    AND as4local   = 'A'
    AND ddlanguage = 'E'.

" Get fixed values from DD07V
SELECT valpos domvalue_l domvalue_h ddtext
  INTO TABLE lt_values
  FROM dd07v
  WHERE domname    = iv_name
    AND as4local   = 'A'
    AND ddlanguage = 'E'
  ORDER BY valpos.
```

### Message Class Retrieval (MSAG)

```abap
" Get message class description from T100A
SELECT SINGLE stext FROM t100a INTO lv_stext WHERE arbgb = iv_name.

" Get all messages (English first, any language fallback)
SELECT msgnr sprsl text INTO TABLE lt_msgs
  FROM t100
  WHERE arbgb = iv_name AND sprsl = 'E'
  ORDER BY msgnr.
```

### Function Group Retrieval (FUGR)

```abap
" Get function module list with short texts (single join, no DB in loop)
SELECT tfdir~funcname tfdir~remote tftit~stext
  INTO TABLE lt_funcs
  FROM tfdir
  LEFT OUTER JOIN tftit ON tftit~funcname = tfdir~funcname
                        AND tftit~spras    = 'E'
  WHERE tfdir~area = iv_name
  ORDER BY tfdir~funcname.
```

### Access Control Retrieval (DCLS)

```abap
" Read DCL source via dynamic call (only on systems with ACM)
CALL METHOD ('CL_ACM_DCL_HANDLER_FACTORY')=>('CREATE')
  RECEIVING ro_handler = lo_handler.

CREATE DATA lr_data TYPE ('ACM_S_DCLSRC').
ASSIGN lr_data->* TO <ls_data>.

CALL METHOD lo_handler->('READ')
  EXPORTING iv_dclname = iv_name
  IMPORTING es_dclsrc  = <ls_data>.

" Source is in component SOURCE of ACM_S_DCLSRC
ASSIGN COMPONENT 'SOURCE' OF STRUCTURE <ls_data> TO <lv_source>.
```

The entire block is wrapped in `CATCH cx_root` so the viewer degrades gracefully on systems without ACM.

### Source Include Detection (Auto-detect from Where Command)

When the object name looks like a source code include (from `where` command output), the view command attempts to read it directly as a program:

```abap
" Auto-detect source include names (from where command output)
" Examples: ZCL_CLASS=============CM007, ZCL_CLASS=============CCAU
DATA lv_name_len TYPE i.
lv_name_len = strlen( iv_name ).

" If name looks like a source include (>= 32 chars), try to read directly
IF lv_name_len >= 32.
  READ REPORT iv_name INTO lt_source.
  IF sy-subrc = 0.
    " Success - this is a source include or program
    " Return as PROG type
    rs_info-name = iv_name.
    rs_info-type = 'PROG'.
    rs_info-type_text = 'Program'.
    CONCATENATE LINES OF lt_source INTO rs_info-source
      SEPARATED BY cl_abap_char_utilities=>newline.
    RETURN.
  ENDIF.
ENDIF.
```

### Program Source Retrieval (PROG)

For explicit PROG type requests or detected source includes:

```abap
" Program Source Retrieval (PROG)
" Source includes from where command can be read directly

READ REPORT iv_name INTO lt_source.
IF sy-subrc = 0.
  rs_info-name = iv_name.
  rs_info-type = 'PROG'.
  rs_info-type_text = 'Program'.
  rs_info-description = |Program { iv_name }|.
  CONCATENATE LINES OF lt_source INTO rs_info-source
    SEPARATED BY cl_abap_char_utilities=>newline.
ENDIF.
```

### Authorization Object Retrieval (SUSO)

```abap
" Get auth object record from TOBJ
SELECT SINGLE * FROM tobj
  INTO @ls_tobj
  WHERE objct = @iv_name.

" Get description from TOBJT
SELECT SINGLE ttext FROM tobjt
  INTO @lv_ttext
  WHERE object = @iv_name
    AND langu  = 'E'.

" Get allowed activities from TACTZ with text from TACT
SELECT brobj, actvt FROM tactz
  INTO TABLE @DATA(lt_tactz)
  WHERE brobj = @iv_name
  ORDER BY actvt.
```

### Include Name Patterns

Source includes are identified by their name pattern (returned by `where` command):

| Include Type | Example | Description |
|-------------|---------|-------------|
| Method | `ZCL_CLASS=============CM007` | Method implementation (35 chars) |
| Test Class | `ZCL_CLASS=============CCAU` | Unit test class (34 chars) |
| Public Section | `ZCL_CLASS=============CU` | Public section (32 chars) |
| Protected | `ZCL_CLASS=============CO` | Protected section (32 chars) |
| Private | `ZCL_CLASS=============CP` | Private section (32 chars) |
| Local Impl | `ZCL_CLASS=============CCIMP` | Local implementations (34 chars) |
| Local Def | `ZCL_CLASS=============CCDEF` | Local definitions (34 chars) |
| Interface | `ZIF_INTERFACE============IU` | Interface section (32 chars) |

The class name portion is always padded to 30 characters with `=` signs.
