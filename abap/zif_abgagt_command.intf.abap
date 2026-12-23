"! <p class="shorttext synchronized">Command Interface for ABAP Git Agent</p>
INTERFACE zif_abgagt_command PUBLIC.

  CONSTANTS:
    gc_pull TYPE string VALUE 'PULL',
    gc_inspect TYPE string VALUE 'INSPECT',
    gc_inspect_doc TYPE string VALUE 'INSP_DOC',
    gc_create TYPE string VALUE 'CREATE',
    gc_delete TYPE string VALUE 'DELETE',
    gc_status TYPE string VALUE 'STATUS',
    gc_import TYPE string VALUE 'IMPORT',
    gc_tree TYPE string VALUE 'TREE',
    gc_view TYPE string VALUE 'VIEW',
    gc_preview TYPE string VALUE 'PREVIEW',
    gc_list TYPE string VALUE 'LIST',
    gc_where TYPE string VALUE 'WHERE',
    gc_syntax TYPE string VALUE 'SYNTAX',
    gc_dump TYPE string VALUE 'DUMP',
    gc_slg1 TYPE string VALUE 'SLG1',
    gc_transport TYPE string VALUE 'TRANSPORT',
    gc_drop TYPE string VALUE 'DROP',
    gc_customize TYPE string VALUE 'CUSTOMIZE',
    gc_operation TYPE string VALUE 'OPERATION',
    gc_so10 TYPE string VALUE 'SO10',
    gc_unit TYPE string VALUE 'UNIT',
    gc_hana        TYPE string VALUE 'HANA'.

  "! Get the name of this command
  "! @parameter rv_name | Command name constant (e.g., 'PULL', 'SYNTAX')
  METHODS get_name
    RETURNING VALUE(rv_name) TYPE string.

  "! Execute the command
  "! @parameter is_param | Generic request parameters (structure varies by command)
  "! @parameter rv_result | JSON-encoded result string
  METHODS execute
    IMPORTING is_param TYPE data OPTIONAL
    RETURNING VALUE(rv_result) TYPE string.

ENDINTERFACE.
