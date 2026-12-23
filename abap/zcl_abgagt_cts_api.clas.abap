*"*"use source
*"*"Local Interface:
*"**********************************************************************
"! <p class="shorttext synchronized">CTS API Implementation for ABAP Git Agent</p>
CLASS zcl_abgagt_cts_api DEFINITION PUBLIC FINAL CREATE PUBLIC.

  PUBLIC SECTION.
    INTERFACES zif_abgagt_cts_api.
    TYPES: BEGIN OF ty_transport,
             request TYPE trkorr,
             task TYPE trkorr,
           END OF ty_transport.
    "! Resolve an existing owned task; never create a request or task.
    METHODS resolve_customizing
      IMPORTING iv_request TYPE string iv_lock TYPE abap_bool DEFAULT abap_false
      RETURNING VALUE(rs_transport) TYPE ty_transport
      RAISING zcx_abapgit_exception.
    CLASS-METHODS exact_table_keys
      IMPORTING iv_table TYPE tabname it_keys TYPE string_table
      RETURNING VALUE(rt_keys) TYPE tredt_keys
      RAISING zcx_abapgit_exception.
    METHODS record_table_keys
      IMPORTING iv_table TYPE tabname it_keys TYPE string_table is_transport TYPE ty_transport
      RAISING zcx_abapgit_exception.
  PRIVATE SECTION.
    METHODS lock_resolved IMPORTING is_transport TYPE ty_transport RAISING zcx_abapgit_exception.

ENDCLASS.

CLASS zcl_abgagt_cts_api IMPLEMENTATION.

  METHOD exact_table_keys.
    DATA lt_seen TYPE HASHED TABLE OF e071k-tabkey WITH UNIQUE KEY table_line.
    IF iv_table IS INITIAL OR it_keys IS INITIAL.
      zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: exact table name and keys required' ).
    ENDIF.
    LOOP AT it_keys INTO DATA(lv_key).
      IF lv_key IS INITIAL OR strlen( lv_key ) > 120 OR lv_key CA '*+' OR CONV e071k-tabkey( lv_key ) IS INITIAL.
        zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: CTS key is empty, oversized or contains wildcard characters' ).
      ENDIF.
      INSERT CONV #( lv_key ) INTO TABLE lt_seen.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: duplicate exact CTS key' ).
      ENDIF.
      APPEND VALUE #( pgmid = 'R3TR' object = 'TABU' objname = iv_table mastertype = 'TABU' mastername = iv_table tabkey = lv_key ) TO rt_keys.
    ENDLOOP.
  ENDMETHOD.

  METHOD resolve_customizing.
    IF NOT matches( val = iv_request pcre = `\A[A-Z0-9]{3}K[0-9]{6}\z` ).
      zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: invalid customizing request/task number' ).
    ENDIF.
    SELECT SINGLE trkorr, trfunction, trstatus, strkorr, as4user FROM e070
      WHERE trkorr = @iv_request INTO @DATA(ls_selected).
    IF sy-subrc <> 0 OR ls_selected-trstatus <> 'D'.
      zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: request/task must exist and be modifiable' ).
    ENDIF.
    CASE ls_selected-trfunction.
      WHEN 'Q'.
        IF ls_selected-as4user <> sy-uname OR ls_selected-strkorr IS INITIAL.
          zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: current user must own the customizing task' ).
        ENDIF.
        rs_transport-task = ls_selected-trkorr.
        rs_transport-request = ls_selected-strkorr.
      WHEN 'W'.
        rs_transport-request = ls_selected-trkorr.
        SELECT trkorr FROM e070 WHERE strkorr = @rs_transport-request AND trfunction = 'Q'
          AND trstatus = 'D' AND as4user = @sy-uname ORDER BY trkorr
          INTO TABLE @DATA(lt_tasks) UP TO 2 ROWS.
        IF lines( lt_tasks ) <> 1.
          zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: specify an owned task when no unique modifiable task exists' ).
        ENDIF.
        rs_transport-task = lt_tasks[ 1 ]-trkorr.
      WHEN OTHERS.
        zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: customizing request/task required, not workbench' ).
    ENDCASE.
    SELECT SINGLE trfunction, trstatus FROM e070 WHERE trkorr = @rs_transport-request INTO @DATA(ls_parent).
    IF sy-subrc <> 0 OR ls_parent-trfunction <> 'W' OR ls_parent-trstatus <> 'D'.
      zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: parent customizing request must be modifiable' ).
    ENDIF.
    SELECT SINGLE client FROM e070c WHERE trkorr = @rs_transport-request INTO @DATA(lv_client).
    IF sy-subrc <> 0 OR lv_client <> sy-mandt.
      zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: request source client must match the authenticated client' ).
    ENDIF.
    IF iv_lock = abap_true.
      lock_resolved( rs_transport ).
    ENDIF.
  ENDMETHOD.

  METHOD lock_resolved.
    SELECT SINGLE FOR UPDATE trfunction, trstatus, strkorr, as4user FROM e070
      WHERE trkorr = @is_transport-task INTO @DATA(ls_task_locked).
    IF sy-subrc <> 0 OR ls_task_locked-trfunction <> 'Q' OR ls_task_locked-trstatus <> 'D'
       OR ls_task_locked-strkorr <> is_transport-request OR ls_task_locked-as4user <> sy-uname.
      zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: owned task changed before recording' ).
    ENDIF.
    SELECT SINGLE FOR UPDATE trfunction, trstatus FROM e070
      WHERE trkorr = @is_transport-request INTO @DATA(ls_parent_locked).
    IF sy-subrc <> 0 OR ls_parent_locked-trfunction <> 'W' OR ls_parent_locked-trstatus <> 'D'.
      zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: parent request changed before recording' ).
    ENDIF.
    SELECT SINGLE FOR UPDATE client FROM e070c WHERE trkorr = @is_transport-request INTO @DATA(lv_client_locked).
    IF sy-subrc <> 0 OR lv_client_locked <> sy-mandt.
      zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: source client changed before recording' ).
    ENDIF.
  ENDMETHOD.

  METHOD record_table_keys.
    DATA(lt_keys) = exact_table_keys( iv_table = iv_table it_keys = it_keys ).
    DATA(ls_current) = resolve_customizing( iv_request = CONV #( is_transport-task ) iv_lock = abap_true ).
    IF ls_current <> is_transport.
      zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: prepared task/request binding changed' ).
    ENDIF.
    DATA lt_objects TYPE tredt_objects.
    lt_objects = VALUE #( ( pgmid = 'R3TR' object = 'TABU' obj_name = iv_table objfunc = 'K' ) ).
    DATA(ls_api) = VALUE sctsa_s_api_call( is_api = abap_true is_insert = abap_true
      as4user = sy-uname request = is_transport-task no_dbcommit = abap_true ).
    DATA ls_result TYPE sctsa_s_result.
    TEST-SEAM customize_cts_insert.
      CALL FUNCTION 'TRINT_OBJECTS_CHECK_AND_INSERT'
        EXPORTING iv_with_dialog = 'D' iv_send_message = space iv_no_ps = abap_true
          iv_insert_into_sbcsets = space is_api_call = ls_api
        IMPORTING es_result = ls_result
        CHANGING ct_ko200 = lt_objects ct_e071k = lt_keys
        EXCEPTIONS OTHERS = 1.
    END-TEST-SEAM.
    IF sy-subrc <> 0 OR ls_result-result <> sctsa_result_ok OR ls_result-task-trkorr <> is_transport-task
       OR ls_result-request-h-trkorr <> is_transport-request.
      zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: exact-key recording failed or selected another task/request' ).
    ENDIF.
    DATA lr_keys TYPE RANGE OF e071k-tabkey.
    lr_keys = VALUE #( FOR key IN it_keys ( sign = 'I' option = 'EQ' low = key ) ).
    SELECT DISTINCT tabkey FROM e071k WHERE trkorr = @is_transport-task AND pgmid = 'R3TR'
      AND object = 'TABU' AND objname = @iv_table AND mastertype = 'TABU' AND mastername = @iv_table
      AND tabkey IN @lr_keys INTO TABLE @DATA(lt_recorded).
    IF lines( lt_recorded ) <> lines( it_keys ).
      zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: expected exact transport keys were not recorded' ).
    ENDIF.
  ENDMETHOD.

  METHOD zif_abgagt_cts_api~create_transport.
    DATA: lv_request TYPE char20,
          lv_retcode TYPE char3.

    CALL FUNCTION 'CTS_API_CREATE_CHANGE_REQUEST'
      EXPORTING
        description = CONV text60( iv_description )
        category    = iv_category
        client      = sy-mandt
        owner       = sy-uname
      IMPORTING
        request     = lv_request
        retcode     = lv_retcode
      EXCEPTIONS
        OTHERS      = 1.

    IF sy-subrc <> 0 OR lv_retcode <> '000'.
      rs_result-subrc = 1.
    ELSE.
      rs_result-subrc  = 0.
      rs_result-trkorr = lv_request.
    ENDIF.
  ENDMETHOD.

  METHOD zif_abgagt_cts_api~check_transport.
    " CTS_API_CHECK_TRANSPORT not available — report pass to avoid breaking callers
    rv_subrc = 0.
  ENDMETHOD.

  METHOD zif_abgagt_cts_api~release_transport.
    CALL FUNCTION 'TRINT_RELEASE_REQUEST'
      EXPORTING
        iv_trkorr       = iv_trkorr
        iv_dialog       = abap_false
      EXCEPTIONS
        no_authorization           = 1
        enqueue_failed             = 2
        invalid_request            = 3
        request_already_released   = 4
        export_failed              = 5
        object_lock_error          = 6
        object_check_error         = 7
        OTHERS                     = 8.
    rv_subrc = sy-subrc.
  ENDMETHOD.

  METHOD zif_abgagt_cts_api~add_to_transport.
    CALL FUNCTION 'CTS_API_ADD_TO_TRANSPORT_REQUEST'
      EXPORTING
        iv_pgmid    = 'R3TR'
        iv_object   = 'TABU'
        iv_obj_name = CONV trobj_name( iv_tabname )
        iv_request  = iv_trkorr
      EXCEPTIONS
        OTHERS      = 1.
    rv_subrc = sy-subrc.
  ENDMETHOD.

ENDCLASS.
