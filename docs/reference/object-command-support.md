---
layout: default
title: Object Types and Command Support
nav_order: 6
parent: Reference
---

# Object Types and Command Support

## Supported Object Types

**✅ Yes · ❌ No · ➖ Not relevant**

✅ means the agent implements handling or routing for the type, either dedicated or generic. It does not guarantee successful execution on every SAP system. ➖ means the command is not object-type-specific, not that support is unknown or untested.

| Type | Description | [view](../explore/view-command.md) | [syntax](../development/syntax-command.md) | [lint](../development/lint-command.md) | [inspect](../development/inspect-command.md) | [where](../explore/where-command.md) | [preview](../explore/preview-command.md) | [unit](../development/unit-command.md) | [run](../development/run-command.md) | [import](../setup/import-command.md) | [pull](../development/pull-command.md) | [drop](../development/drop-command.md) | [list](../explore/list-command.md) | [tree](../explore/tree-command.md) |
|------|-------------|------|--------|------|---------|-------|---------|------|-----|--------|------|------|------|------|
| `BDEF` | Behavior definition | ✅ | ✅ | ✅ | ✅ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `CLAS` | Global class | ✅ | ✅ | ✅ | ✅ | ✅ | ❌ | ✅ | ✅ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `DCLS` | CDS access control | ✅ | ✅ | ❌ | ✅ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `DDLS` | CDS view/entity | ✅ | ✅ | ✅ | ✅ | ❌ | ✅ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `DDLX` | CDS metadata extension | ✅ | ✅ | ✅ | ✅ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `DEVC` | Package | ❌ | ❌ | ❌ | ✅ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `DOMA` | Domain | ✅ | ❌ | ❌ | ❌ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `DTEL` | Data element | ✅ | ❌ | ❌ | ❌ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ❌ | ✅ | ➖ |
| `ENHO` | Enhancement implementation | ✅ | ✅ | ✅ | ✅ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `FUGR` | Function group | ✅ | ✅ | ✅ | ✅ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `INTF` | Global interface | ✅ | ✅ | ✅ | ✅ | ✅ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `MSAG` | Message class | ✅ | ❌ | ❌ | ❌ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `PINF` | Package interface | ✅ | ❌ | ❌ | ❌ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `PROG` | Program/include | ✅ | ✅ | ✅ | ✅ | ✅ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `SRVB` | Service binding | ❌ | ❌ | ❌ | ✅ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `SRVD` | Service definition | ✅ | ✅ | ❌ | ✅ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `STOB` | CDS-generated structured object | ✅ | ❌ | ❌ | ✅ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `STRU` | Structure | ✅ | ❌ | ❌ | ✅ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `SUSO` | Authorization object | ✅ | ❌ | ❌ | ❌ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `TABL` | Table/structure definition | ✅ | ❌ | ❌ | ❌ | ❌ | ✅ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |
| `TTYP` | Table type | ✅ | ❌ | ❌ | ❌ | ❌ | ❌ | ❌ | ❌ | ✅ | ✅ | ✅ | ✅ | ➖ |

## Essential Limits

- **Repository commands:** `import`, `pull`, `drop` and `list` handle types generically by default; this table is not their whitelist. Project exclusions and safeguards apply. `import`, `pull` and `drop` also require the installed abapGit serializer/handler and SAP prerequisites. Generated STRU/STOB objects may require the owning TABL/DDLS object; DEVC follows abapGit's package constraints. `tree` reports package hierarchy and counts rather than operating on individual object types.
- **Pull and drop:** Selective RAP pull requires exactly one native source per object, not an XML selector. Dependencies and implementation classes are not selected automatically. `drop --pull` also requires native RAP source; deletion and re-pull are not atomic. DTEL deletion is disabled; edit its XML and use `pull` instead. Optional `exclude.unsupportedTypes` can filter selected files, including SRVB; it is not an always-on type restriction.
- **Source checks:** `syntax` needs local native source, not XML alone. `lint` checks `.abap`, `.asddls`, `.bdef.asbdef` and `.ddlx.asddlxs`; BDEF/DDLX need compatible abaplint. DCLS/SRVD are excluded. These lint checks are not native SAP semantic validation. RAP `view` returns active source; SRVB has no dedicated validation/publication support.
- **Inspect:** ✅ means routing to dedicated DDLS validation or generic SCI, not guaranteed source-check coverage. It checks activated objects, not local uncommitted source. ❌ marks types whose normal XML selectors are skipped. A zero-finding result does not prove source was checked; use `syntax` for supplied RAP source.
- **Preview and execution:** TABL structures cannot be previewed. `unit` selects test classes, including those testing CDS/RAP objects. `run` needs an executable report or a class implementing `IF_OO_ADT_CLASSRUN`, not a standalone include.

## Related Documentation

- [All Commands Overview](../commands.md)
- [RAP Source Support](../commands.md#rap-source-support)
- [Object/File Handling](../architecture/object-file-handling.md)
