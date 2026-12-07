CLASS lcl_client_policy DEFINITION ABSTRACT INHERITING FROM zcl_abgagt_resource_base.
  PUBLIC SECTION.
    CLASS-METHODS must_sync
      IMPORTING iv_command TYPE string iv_header TYPE string DEFAULT ''
      RETURNING VALUE(rv_sync) TYPE abap_bool.
ENDCLASS.
CLASS lcl_client_policy IMPLEMENTATION.
  METHOD must_sync.
    rv_sync = requires_legacy_sync( iv_command = iv_command iv_wait_header = iv_header ).
  ENDMETHOD.
ENDCLASS.

CLASS lcl_json_response DEFINITION FINAL INHERITING FROM zcl_abgagt_resource_base.
  PUBLIC SECTION.
    METHODS respond IMPORTING iv_json TYPE string
      RETURNING VALUE(ro_response) TYPE REF TO if_rest_response.
    METHODS scheduled IMPORTING is_info TYPE zif_abgagt_bg_scheduler=>ty_job_info
      RETURNING VALUE(ro_response) TYPE REF TO if_rest_response.
  PROTECTED SECTION.
    METHODS get_command_constant REDEFINITION.
    METHODS get_command_name REDEFINITION.
    METHODS create_request_data REDEFINITION.
ENDCLASS.
CLASS lcl_json_response IMPLEMENTATION.
  METHOD get_command_constant.
    rv_constant = 'TEST'.
  ENDMETHOD.
  METHOD get_command_name.
    rv_name = 'Test "<&>"'.
  ENDMETHOD.
  METHOD create_request_data.
    CREATE DATA rr_request_data TYPE string.
  ENDMETHOD.
  METHOD respond.
    mo_response = NEW cl_rest_response( ).
    return_success( iv_result = iv_json iv_http_status = cl_rest_status_code=>gc_success_accepted ).
    ro_response = mo_response.
  ENDMETHOD.
  METHOD scheduled.
    mo_response = NEW cl_rest_response( ).
    return_job_scheduled( is_info ).
    ro_response = mo_response.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_client_policy DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS legacy_sync FOR TESTING.
    METHODS existing_async FOR TESTING.
    METHODS current_client FOR TESTING.
    METHODS json_response FOR TESTING RAISING cx_root.
    METHODS scheduled_json FOR TESTING RAISING cx_root.
    METHODS invalid_json FOR TESTING RAISING cx_root.
ENDCLASS.
CLASS ltcl_client_policy IMPLEMENTATION.
  METHOD json_response.
    DATA(lv_json) = `{"CaseSensitive":"</script><script>alert(1)</script>","error_message":"<&>","errorMessage":"中文","jobNumber":"00001234"}`.
    DATA(lo_response) = NEW lcl_json_response( )->respond( lv_json ).
    cl_abap_unit_assert=>assert_equals( act = lo_response->get_status( ) exp = 202 ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_response->get_header_field( 'X-Content-Type-Options' ) exp = 'nosniff' ).
    DATA(lo_entity) = lo_response->get_entity( ).
    lo_entity->get_content_type( IMPORTING ev_media_type = DATA(lv_media_type) ).
    cl_abap_unit_assert=>assert_equals( act = lv_media_type exp = 'application/json' ).
    cl_abap_unit_assert=>assert_equals( act = lo_entity->get_string_data( ) exp = lv_json ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_entity->get_binary_data( ) exp = cl_abap_codepage=>convert_to( source = lv_json ) ).
  ENDMETHOD.
  METHOD invalid_json.
    DATA(lt_invalid) = VALUE string_table( ( `{"bad":}` ) ( `<root/>` ) ( `{"valid":true} trailing` ) ).
    LOOP AT lt_invalid INTO DATA(lv_invalid).
      TRY.
          DATA(lo_response) = NEW lcl_json_response( )->respond( lv_invalid ).
          cl_abap_unit_assert=>fail( |Invalid JSON accepted with status { lo_response->get_status( ) }| ).
        CATCH cx_sy_no_handler.
      ENDTRY.
    ENDLOOP.
  ENDMETHOD.
  METHOD scheduled_json.
    DATA(lo_response) = NEW lcl_json_response( )->scheduled(
      VALUE #( job_name = 'Job "<&>"' job_number = '00001234' ) ).
    DATA: BEGIN OF ls_result,
            success TYPE abap_bool,
            command TYPE string,
            status TYPE string,
            job_name TYPE string,
            job_number TYPE string,
            lock_wait_timeout_seconds TYPE i,
          END OF ls_result.
    /ui2/cl_json=>deserialize(
      EXPORTING json = lo_response->get_entity( )->get_string_data( )
                pretty_name = /ui2/cl_json=>pretty_mode-camel_case
      CHANGING data = ls_result ).
    cl_abap_unit_assert=>assert_equals( act = lo_response->get_status( ) exp = 202 ).
    cl_abap_unit_assert=>assert_true( ls_result-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-command exp = 'Test "<&>"' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-status exp = 'accepted' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-job_name exp = 'Job "<&>"' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-job_number exp = '00001234' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-lock_wait_timeout_seconds exp = 300 ).
  ENDMETHOD.
  METHOD legacy_sync.
    cl_abap_unit_assert=>assert_true( lcl_client_policy=>must_sync( 'CREATE' ) ).
    cl_abap_unit_assert=>assert_true( lcl_client_policy=>must_sync( 'DELETE' ) ).
    cl_abap_unit_assert=>assert_true( lcl_client_policy=>must_sync( 'DROP' ) ).
  ENDMETHOD.
  METHOD existing_async.
    cl_abap_unit_assert=>assert_false( lcl_client_policy=>must_sync( 'PULL' ) ).
    cl_abap_unit_assert=>assert_false( lcl_client_policy=>must_sync( 'IMPORT' ) ).
  ENDMETHOD.
  METHOD current_client.
    cl_abap_unit_assert=>assert_false(
      lcl_client_policy=>must_sync( iv_command = 'CREATE' iv_header = '300' ) ).
  ENDMETHOD.
ENDCLASS.
