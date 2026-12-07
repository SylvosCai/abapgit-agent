*"*"use source
*"*"Local Interface:
*"**********************************************************************
CLASS zcl_abgagt_resource_base DEFINITION PUBLIC ABSTRACT
                           INHERITING FROM cl_rest_resource
                           CREATE PUBLIC.

  PUBLIC SECTION.

    METHODS if_rest_resource~post REDEFINITION.
    METHODS if_rest_resource~get REDEFINITION.

  PROTECTED SECTION.

    METHODS get_command_constant ABSTRACT
      RETURNING VALUE(rv_constant) TYPE string.

    METHODS get_command_name ABSTRACT
      RETURNING VALUE(rv_name) TYPE string.

    METHODS create_request_data ABSTRACT
      RETURNING VALUE(rr_request_data) TYPE REF TO data.

    METHODS get_bg_config
      RETURNING VALUE(rs_config) TYPE zif_abgagt_bg_decision=>ty_bg_config.

    CLASS-METHODS requires_legacy_sync
      IMPORTING iv_command TYPE string iv_wait_header TYPE string
      RETURNING VALUE(rv_sync) TYPE abap_bool.

    METHODS parse_request
      IMPORTING iv_json TYPE string
      EXPORTING es_request TYPE any.

    METHODS validate_request
      IMPORTING is_request TYPE data
      RETURNING VALUE(rv_valid) TYPE abap_bool.

    METHODS get_error_message
      IMPORTING is_request TYPE data
      RETURNING VALUE(rv_message) TYPE string.

    METHODS return_error
      IMPORTING iv_error TYPE string
                iv_code TYPE string OPTIONAL.

    METHODS return_success
      IMPORTING iv_result TYPE string
                iv_http_status TYPE i DEFAULT cl_rest_status_code=>gc_success_ok.

    METHODS write_json
      IMPORTING iv_json TYPE string iv_http_status TYPE i.

    METHODS return_job_scheduled
      IMPORTING is_job_info TYPE zif_abgagt_bg_scheduler=>ty_job_info
                iv_wait_seconds TYPE i DEFAULT 300.

ENDCLASS.

CLASS zcl_abgagt_resource_base IMPLEMENTATION.

  METHOD if_rest_resource~post.
    " Get request body
    DATA lv_json TYPE string.
    DATA lr_request TYPE REF TO data.
    DATA lo_decision TYPE REF TO zif_abgagt_bg_decision.
    DATA lo_scheduler TYPE REF TO zif_abgagt_bg_scheduler.
    DATA ls_job_info TYPE zif_abgagt_bg_scheduler=>ty_job_info.

    lv_json = mo_request->get_entity( )->get_string_data( ).
    lr_request = create_request_data( ).

    ASSIGN lr_request->* TO FIELD-SYMBOL(<ls_request>).

    TRY.
        " Parse request
        parse_request(
          EXPORTING iv_json = lv_json
          IMPORTING es_request = <ls_request> ).

        " Validate request
        IF validate_request( <ls_request> ) = abap_false.
          return_error( get_error_message( <ls_request> ) ).
          RETURN.
        ENDIF.

        " Get command from factory
        DATA(lo_factory) = zcl_abgagt_cmd_factory=>get_instance( ).
        DATA(lv_constant) = get_command_constant( ).
        DATA(lo_command) = lo_factory->get_command( lv_constant ).

        IF lo_command IS NOT BOUND.
          return_error( get_command_name( ) && ' command not found' ).
          RETURN.
        ENDIF.

        " ========================================
        " Decision: Should run in background?
        " ========================================
        lo_decision = NEW zcl_abgagt_bg_decision( ).

        DATA(lv_wait_header) = mo_request->get_header_field( iv_name = 'X-ABGAGT-Lock-Wait-Seconds' ).
        DATA(lv_wait_seconds) = zcl_abgagt_command_executor=>validate_wait( lv_wait_header ).
        DATA(ls_bg_config) = get_bg_config( ).
        IF requires_legacy_sync( iv_command = lo_command->get_name( )
                                 iv_wait_header = lv_wait_header ) = abap_true.
          ls_bg_config-force_sync = abap_true.
        ENDIF.
        DATA(lv_run_in_bg) = lo_decision->should_run_in_background(
          io_command      = lo_command
          is_request_data = <ls_request>
          is_config       = ls_bg_config
        ).

        IF lv_run_in_bg = abap_false.
          TRY.
              DATA(lv_result) = NEW zcl_abgagt_command_executor( )->execute(
                io_command = lo_command is_param = <ls_request>
                iv_wait_seconds = lv_wait_seconds ).
              return_success( lv_result ).
              RETURN.
            CATCH zcx_abgagt_lock INTO DATA(lx_busy).
              IF lx_busy->code <> 'REPOSITORY_BUSY' OR ls_bg_config-force_sync = abap_true.
                RAISE EXCEPTION lx_busy.
              ENDIF.
              lv_run_in_bg = abap_true.
          ENDTRY.
        ENDIF.

        IF lv_run_in_bg = abap_true.
          " ========================================
          " Background Execution Path
          " ========================================
          lo_scheduler = NEW zcl_abgagt_bg_scheduler( ).

          ls_job_info = lo_scheduler->schedule_command(
            iv_command_type = lv_constant
            is_command_data = <ls_request>
            iv_wait_seconds = lv_wait_seconds
          ).

          " Return 202 Accepted with job info
          return_job_scheduled( is_job_info = ls_job_info iv_wait_seconds = lv_wait_seconds ).
        ENDIF.

      CATCH zcx_abgagt_lock INTO DATA(lx_lock).
        return_error( iv_error = lx_lock->get_text( ) iv_code = lx_lock->code ).
      CATCH cx_root INTO DATA(lx_exception).
        return_error( lx_exception->get_text( ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD requires_legacy_sync.
    " Released create/delete/drop clients cannot consume a scheduled-job response.
    rv_sync = xsdbool( iv_wait_header IS INITIAL AND
      ( iv_command = 'CREATE' OR iv_command = 'DELETE' OR iv_command = 'DROP' ) ).
  ENDMETHOD.

  METHOD parse_request.

    /ui2/cl_json=>deserialize(
      EXPORTING
        json = iv_json
      CHANGING
        data = es_request ).

  ENDMETHOD.

  METHOD validate_request.
    " Default implementation - to be overridden by subclass
    rv_valid = abap_true.
  ENDMETHOD.

  METHOD get_error_message.
    " Default implementation - to be overridden by subclass
  ENDMETHOD.

  METHOD return_error.
    DATA: BEGIN OF ls_error,
            success TYPE abap_bool,
            command TYPE string,
            error TYPE string,
            code TYPE string,
          END OF ls_error.
    ls_error-command = get_command_name( ).
    ls_error-error = iv_error.
    ls_error-code = iv_code.
    DATA(lv_json_resp) = /ui2/cl_json=>serialize(
      data = ls_error pretty_name = /ui2/cl_json=>pretty_mode-camel_case ).

    write_json( iv_json = lv_json_resp iv_http_status = cl_rest_status_code=>gc_client_error_bad_request ).
  ENDMETHOD.

  METHOD return_success.
    write_json( iv_json = iv_result iv_http_status = iv_http_status ).
  ENDMETHOD.

  METHOD write_json.
    " Validate the whole document before treating it as an already-serialized JSON fragment.
    TRY.
        DATA(lo_reader) = cl_sxml_string_reader=>create( cl_abap_codepage=>convert_to( source = iv_json ) ).
        lo_reader->next_node( ).
        IF lo_reader->xml_type <> if_sxml=>co_xt_json.
          RAISE EXCEPTION TYPE cx_sxml_parse_error.
        ENDIF.
        WHILE lo_reader->node_type <> if_sxml_node=>co_nt_final.
          lo_reader->next_node( ).
        ENDWHILE.
      CATCH cx_sxml_parse_error INTO DATA(lx_json).
        RAISE EXCEPTION TYPE cx_sy_no_handler EXPORTING previous = lx_json.
    ENDTRY.
    DATA lv_document TYPE /ui2/cl_json=>json.
    lv_document = iv_json.
    DATA(lv_response) = /ui2/cl_json=>serialize( data = lv_document ).
    " JSON is UTF-8 data; prevent browsers from treating it as executable HTML or script.
    DATA(lo_entity) = mo_response->create_entity( ).
    lo_entity->set_content_type( iv_media_type = if_rest_media_type=>gc_appl_json ).
    mo_response->set_header_field( iv_name = 'X-Content-Type-Options' iv_value = 'nosniff' ).
    lo_entity->set_binary_data( cl_abap_codepage=>convert_to( source = lv_response ) ).
    mo_response->set_status( iv_http_status ).
  ENDMETHOD.

  METHOD get_bg_config.
    " Default configuration - subclasses can override
    " to force background or synchronous execution
    CLEAR rs_config.
  ENDMETHOD.

  METHOD return_job_scheduled.
    " Return HTTP 202 Accepted with job information
    DATA lv_job_number_str TYPE string.
    DATA: BEGIN OF ls_response,
            success TYPE abap_bool,
            command TYPE string,
            status TYPE string,
            job_name TYPE string,
            job_number TYPE string,
            lock_wait_timeout_seconds TYPE i,
            message TYPE string,
          END OF ls_response.

    " Convert job number to string with leading zeros
    lv_job_number_str = is_job_info-job_number.
    CALL FUNCTION 'CONVERSION_EXIT_ALPHA_INPUT'
      EXPORTING
        input  = lv_job_number_str
      IMPORTING
        output = lv_job_number_str.

    ls_response-success = abap_true.
    ls_response-command = get_command_name( ).
    ls_response-status = 'accepted'.
    ls_response-job_name = is_job_info-job_name.
    ls_response-job_number = lv_job_number_str.
    ls_response-lock_wait_timeout_seconds = iv_wait_seconds.
    ls_response-message = 'Command scheduled for background execution'.
    DATA(lv_json_resp) = /ui2/cl_json=>serialize(
      data = ls_response pretty_name = /ui2/cl_json=>pretty_mode-camel_case ).
    write_json( iv_json = lv_json_resp iv_http_status = cl_rest_status_code=>gc_success_accepted ).
  ENDMETHOD.

  METHOD if_rest_resource~get.
    " Handle job status queries via GET with jobNumber parameter
    DATA lv_job_number TYPE btcjobcnt.
    DATA lo_status_mgr TYPE REF TO zif_abgagt_job_status_mgr.
    DATA ls_status TYPE zif_abgagt_job_status_mgr=>ty_job_status.
    DATA lv_json_resp TYPE string.

    TRY.
        " Get jobNumber from query parameter
        DATA(lo_request) = mo_request.
        DATA(lv_query) = lo_request->get_uri_query_parameter( iv_name = 'jobNumber' ).

        IF lv_query IS INITIAL.
          return_error( 'jobNumber query parameter is required' ).
          RETURN.
        ENDIF.

        lv_job_number = lv_query.

        " Get status from status manager
        lo_status_mgr = NEW zcl_abgagt_bg_status_mgr( ).
        ls_status = lo_status_mgr->get_status( lv_job_number ).

        IF ls_status-job_number IS INITIAL.
          return_error( 'Job not found' ).
          RETURN.
        ENDIF.

        " Keep snake-case fields and provide the error alias used by released CLIs.
        TYPES BEGIN OF ty_compatible_status.
          INCLUDE TYPE zif_abgagt_job_status_mgr=>ty_job_status.
        TYPES error_message_compat TYPE string.
        TYPES END OF ty_compatible_status.
        DATA(ls_wire_status) = CORRESPONDING ty_compatible_status( ls_status ).
        ls_wire_status-error_message_compat = ls_status-error_message.
        /ui2/cl_json=>serialize(
          EXPORTING
            data        = ls_wire_status
            pretty_name = /ui2/cl_json=>pretty_mode-low_case
            name_mappings = VALUE #( ( abap = 'ERROR_MESSAGE_COMPAT' json = 'errorMessage' ) )
          RECEIVING
            r_json      = lv_json_resp
        ).

        " Return status
        write_json( iv_json = lv_json_resp iv_http_status = cl_rest_status_code=>gc_success_ok ).

      CATCH cx_root INTO DATA(lx_error).
        return_error( lx_error->get_text( ) ).
    ENDTRY.
  ENDMETHOD.

ENDCLASS.
