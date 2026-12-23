CLASS zcl_abgagt_resource_operation DEFINITION PUBLIC FINAL
  INHERITING FROM zcl_abgagt_resource_base CREATE PUBLIC.
  PUBLIC SECTION.
    METHODS if_rest_resource~get REDEFINITION.
    METHODS if_rest_resource~post REDEFINITION.
  PROTECTED SECTION.
    METHODS get_command_constant REDEFINITION.
    METHODS get_command_name REDEFINITION.
    METHODS create_request_data REDEFINITION.
ENDCLASS.

CLASS zcl_abgagt_resource_operation IMPLEMENTATION.
  METHOD get_command_constant.
    rv_constant = zif_abgagt_command=>gc_operation.
  ENDMETHOD.
  METHOD get_command_name.
    rv_name = 'Operation'.
  ENDMETHOD.
  METHOD create_request_data.
    CREATE DATA rr_request_data TYPE zcl_abgagt_command_operation=>ty_params.
  ENDMETHOD.
  METHOD if_rest_resource~post.
    TRY.
        DATA(ls_params) = zcl_abgagt_command_operation=>parse_params(
          mo_request->get_entity( )->get_string_data( ) ).
        " Recovery is synchronous; the service owns operation locks.
        DATA(lo_command) = NEW zcl_abgagt_command_operation( ).
        DATA(lv_result) = lo_command->zif_abgagt_command~execute( ls_params ).
        return_success( lv_result ).
      CATCH zcx_abapgit_exception INTO DATA(lx_request).
        return_error( iv_error = lx_request->get_text( ) iv_code = 'INVALID_REQUEST' ).
      CATCH cx_root INTO DATA(lx_error).
        return_error( iv_error = lx_error->get_text( ) iv_code = 'EXECUTION_ERROR' ).
    ENDTRY.
  ENDMETHOD.
  METHOD if_rest_resource~get.
    TYPES: BEGIN OF ty_command,
             command TYPE string,
             operations TYPE string_table,
           END OF ty_command.
    DATA: BEGIN OF ls_capabilities,
            success TYPE abap_bool,
            protocol_version TYPE i,
            actions TYPE string_table,
            features TYPE string_table,
            supported_commands TYPE STANDARD TABLE OF ty_command WITH EMPTY KEY,
          END OF ls_capabilities.
    ls_capabilities-success = abap_true.
    ls_capabilities-protocol_version = 2.
    ls_capabilities-features = VALUE #( ( `annotations` ) ).
    ls_capabilities-actions = VALUE #( ( `list` ) ( `show` ) ( `recover` ) ( `housekeeping` ) ).
    TRY.
        " Advertise domain support only after the installed command implements the adapter.
        DATA(lo_command) = zcl_abgagt_cmd_factory=>get_instance( )->get_command( zif_abgagt_command=>gc_customize ).
        IF lo_command IS INSTANCE OF zif_abgagt_recoverable.
          ls_capabilities-supported_commands = VALUE #( ( command = 'customize' operations = VALUE #( ( `set` ) ( `delete` ) ) ) ).
        ENDIF.
        return_success( /ui2/cl_json=>serialize( data = ls_capabilities
          pretty_name = /ui2/cl_json=>pretty_mode-low_case ) ).
      CATCH cx_root INTO DATA(lx_error).
        return_error( iv_error = lx_error->get_text( ) iv_code = 'UNSUPPORTED_OPERATION' ).
    ENDTRY.
  ENDMETHOD.
ENDCLASS.
