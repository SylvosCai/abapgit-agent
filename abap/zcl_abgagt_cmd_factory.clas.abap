CLASS zcl_abgagt_cmd_factory DEFINITION PUBLIC CREATE PRIVATE.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_cmd_factory.
    CLASS-METHODS get_instance
      RETURNING VALUE(ro_factory) TYPE REF TO zif_abgagt_cmd_factory.
  PRIVATE SECTION.
    METHODS constructor.
    TYPES: BEGIN OF ty_command_map,
             command TYPE string,
             class_name TYPE string,
           END OF ty_command_map.
    DATA mt_command_map TYPE TABLE OF ty_command_map.
ENDCLASS.

CLASS zcl_abgagt_cmd_factory IMPLEMENTATION.
  METHOD get_instance.
    DATA lo_factory TYPE REF TO zcl_abgagt_cmd_factory.
    lo_factory = NEW #( ).
    ro_factory = lo_factory.
  ENDMETHOD.

  METHOD constructor.
    " Build command to class name mapping
    mt_command_map = VALUE #(
      ( command = zif_abgagt_command=>gc_pull    class_name = 'ZCL_ABGAGT_COMMAND_PULL' )
      ( command = zif_abgagt_command=>gc_inspect class_name = 'ZCL_ABGAGT_COMMAND_INSPECT' )
      ( command = zif_abgagt_command=>gc_inspect_doc class_name = 'ZCL_ABGAGT_COMMAND_INSPECT_DOC' )
      ( command = zif_abgagt_command=>gc_create class_name = 'ZCL_ABGAGT_COMMAND_CREATE' )
      ( command = zif_abgagt_command=>gc_delete class_name = 'ZCL_ABGAGT_COMMAND_DELETE' )
      ( command = zif_abgagt_command=>gc_status class_name = 'ZCL_ABGAGT_COMMAND_STATUS' )
      ( command = zif_abgagt_command=>gc_import class_name = 'ZCL_ABGAGT_COMMAND_IMPORT' )
      ( command = zif_abgagt_command=>gc_tree   class_name = 'ZCL_ABGAGT_COMMAND_TREE' )
      ( command = zif_abgagt_command=>gc_view   class_name = 'ZCL_ABGAGT_COMMAND_VIEW' )
      ( command = zif_abgagt_command=>gc_preview class_name = 'ZCL_ABGAGT_COMMAND_PREVIEW' )
      ( command = zif_abgagt_command=>gc_list   class_name = 'ZCL_ABGAGT_COMMAND_LIST' )
      ( command = zif_abgagt_command=>gc_where   class_name = 'ZCL_ABGAGT_COMMAND_WHERE' )
      ( command = zif_abgagt_command=>gc_syntax class_name = 'ZCL_ABGAGT_COMMAND_SYNTAX' )
      ( command = zif_abgagt_command=>gc_dump      class_name = 'ZCL_ABGAGT_COMMAND_DUMP' )
      ( command = zif_abgagt_command=>gc_slg1      class_name = 'ZCL_ABGAGT_COMMAND_SLG1' )
      ( command = zif_abgagt_command=>gc_transport class_name = 'ZCL_ABGAGT_COMMAND_TRANSPORT' )
      ( command = zif_abgagt_command=>gc_drop      class_name = 'ZCL_ABGAGT_COMMAND_DROP' )
      ( command = zif_abgagt_command=>gc_customize class_name = 'ZCL_ABGAGT_COMMAND_CUSTOMIZE' )
      ( command = zif_abgagt_command=>gc_operation class_name = 'ZCL_ABGAGT_COMMAND_OPERATION' )
      ( command = zif_abgagt_command=>gc_so10 class_name = 'ZCL_ABGAGT_COMMAND_SO10' )
      ( command = zif_abgagt_command=>gc_unit        class_name = 'ZCL_ABGAGT_COMMAND_UNIT' )
      ( command = zif_abgagt_command=>gc_hana        class_name = 'ZCL_ABGAGT_COMMAND_HANA' )
    ).
  ENDMETHOD.

  METHOD zif_abgagt_cmd_factory~get_command.
    " Find class name for command
    READ TABLE mt_command_map WITH KEY command = iv_command
      ASSIGNING FIELD-SYMBOL(<ls_map>).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    " Create command instance dynamically
    CREATE OBJECT ro_command TYPE (<ls_map>-class_name).
  ENDMETHOD.

ENDCLASS.
