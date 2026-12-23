CLASS zcl_abgagt_resource_customize DEFINITION PUBLIC FINAL
  INHERITING FROM zcl_abgagt_resource_base CREATE PUBLIC.
  PUBLIC SECTION.
    METHODS if_rest_resource~post REDEFINITION.
  PROTECTED SECTION.
    METHODS get_command_constant REDEFINITION.
    METHODS get_command_name REDEFINITION.
    METHODS create_request_data REDEFINITION.
ENDCLASS.

CLASS zcl_abgagt_resource_customize IMPLEMENTATION.
  METHOD get_command_constant.
    rv_constant = zif_abgagt_command=>gc_customize.
  ENDMETHOD.
  METHOD get_command_name.
    rv_name = 'Customize'.
  ENDMETHOD.
  METHOD create_request_data.
    CREATE DATA rr_request_data TYPE zcl_abgagt_command_customize=>ty_customize_params.
  ENDMETHOD.
  METHOD if_rest_resource~post.
    TRY.
        DATA(ls_params) = zcl_abgagt_command_customize=>parse_params( mo_request->get_entity( )->get_string_data( ) ).
        DATA(lo_command) = NEW zcl_abgagt_command_customize( ).
        " Preparation is synchronous and never applies table changes.
        return_success( lo_command->zif_abgagt_command~execute( ls_params ) ).
      CATCH zcx_abapgit_exception INTO DATA(lx_request).
        return_error( iv_error = lx_request->get_text( ) iv_code = 'INVALID_REQUEST' ).
      CATCH cx_root INTO DATA(lx_error).
        return_error( iv_error = lx_error->get_text( ) iv_code = 'EXECUTION_ERROR' ).
    ENDTRY.
  ENDMETHOD.
ENDCLASS.
