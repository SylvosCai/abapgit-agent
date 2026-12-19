CLASS zcl_abgagt_command_slg1 DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_command.
    TYPES:
      BEGIN OF ty_params,
        object TYPE string,
        subobject TYPE string,
        user TYPE string,
        log_number TYPE string,
        ts_from TYPE string,
        ts_to TYPE string,
        messages TYPE abap_bool,
        limit TYPE string,
        offset TYPE string,
      END OF ty_params,
      BEGIN OF ty_header,
        log_number TYPE string,
        object TYPE string,
        subobject TYPE string,
        user TYPE string,
        external_number TYPE string,
        date TYPE string,
        time TYPE string,
        server_timezone TYPE string,
        utc_timestamp TYPE string,
      END OF ty_header,
      BEGIN OF ty_message,
        log_number TYPE string,
        message_number TYPE string,
        message_type TYPE string,
        message_id TYPE string,
        message_no TYPE string,
        message_v1 TYPE string,
        message_v2 TYPE string,
        message_v3 TYPE string,
        message_v4 TYPE string,
        problem_class TYPE string,
        detail_level TYPE string,
        text TYPE string,
      END OF ty_message,
      ty_messages TYPE STANDARD TABLE OF ty_message WITH EMPTY KEY,
      ty_headers TYPE STANDARD TABLE OF ty_header WITH EMPTY KEY.
    TYPES:
      BEGIN OF ty_log.
        INCLUDE TYPE ty_header.
    TYPES:
        message_count TYPE i,
        messages TYPE ty_messages,
      END OF ty_log,
      ty_logs TYPE STANDARD TABLE OF ty_log WITH EMPTY KEY,
      BEGIN OF ty_result,
        success TYPE abap_bool,
        command TYPE string,
        message TYPE string,
        total TYPE i,
        returned TYPE i,
        offset TYPE i,
        limit TYPE i,
        remaining TYPE i,
        next_offset TYPE REF TO i,
        messages_included TYPE abap_bool,
        message_count TYPE i,
        language TYPE string,
        logs TYPE REF TO data,
        error TYPE string,
      END OF ty_result.
    CLASS-METHODS validate_params IMPORTING is_params TYPE ty_params
      RETURNING VALUE(rv_error) TYPE string.
  PRIVATE SECTION.
    METHODS authorized IMPORTING VALUE(iv_object) TYPE balobj_d VALUE(iv_subobject) TYPE balsubobj
      RETURNING VALUE(rv_authorized) TYPE abap_bool.
    METHODS retrieve IMPORTING is_params TYPE ty_params
      RETURNING VALUE(rs_result) TYPE ty_result.
    METHODS read_message IMPORTING is_handle TYPE balmsghndl iv_log_number TYPE string
      EXPORTING es_message TYPE ty_message ev_error TYPE string.
ENDCLASS.

CLASS zcl_abgagt_command_slg1 IMPLEMENTATION.
  METHOD zif_abgagt_command~get_name.
    rv_name = 'SLG1'.
  ENDMETHOD.

  METHOD validate_params.
    IF strlen( to_upper( is_params-object ) ) > 20 OR strlen( to_upper( is_params-subobject ) ) > 20
        OR strlen( to_upper( is_params-user ) ) > 12.
      rv_error = 'Object/subobject must fit 20 characters and user 12 characters'.
    ELSEIF is_params-object CA '*+?% ' OR is_params-subobject CA '*+?% '
        OR is_params-user CA '*+?% '.
      rv_error = 'Object, subobject and user must be exact values without wildcards or whitespace'.
    ELSEIF contains( val = |{ is_params-object }{ is_params-subobject }{ is_params-user }| regex = '[[:space:]]' ).
      rv_error = 'Object, subobject and user must not contain whitespace'.
    ELSEIF is_params-messages <> abap_true AND is_params-messages <> abap_false.
      rv_error = 'Messages must be a boolean'.
    ELSEIF is_params-limit IS NOT INITIAL AND
        ( strlen( is_params-limit ) > 3 OR is_params-limit CN '0123456789' ).
      rv_error = 'Limit must be an integer between 1 and 500'.
    ELSEIF is_params-offset IS NOT INITIAL AND
        ( strlen( is_params-offset ) > 10 OR is_params-offset CN '0123456789' ).
      rv_error = 'Offset must be a non-negative integer no greater than 2147483647'.
    ENDIF.
    IF rv_error IS NOT INITIAL.
      RETURN.
    ENDIF.
    IF is_params-limit IS NOT INITIAL AND
        ( CONV i( is_params-limit ) < 1 OR CONV i( is_params-limit ) > 500 ).
      rv_error = 'Limit must be an integer between 1 and 500'.
    ELSEIF is_params-offset IS NOT INITIAL AND CONV int8( is_params-offset ) > 2147483647.
      rv_error = 'Offset must be a non-negative integer no greater than 2147483647'.
    ELSEIF is_params-log_number IS NOT INITIAL.
      IF strlen( is_params-log_number ) > 20 OR is_params-log_number CN '0123456789'.
        rv_error = 'Log number must be a digit string of at most 20 characters'.
      ELSEIF is_params-object IS NOT INITIAL OR is_params-subobject IS NOT INITIAL
          OR is_params-user IS NOT INITIAL OR is_params-ts_from IS NOT INITIAL
          OR is_params-ts_to IS NOT INITIAL.
        rv_error = 'Log number cannot be combined with search filters'.
      ENDIF.
    ELSEIF strlen( is_params-ts_from ) <> 14 OR strlen( is_params-ts_to ) <> 14
        OR is_params-ts_from CN '0123456789' OR is_params-ts_to CN '0123456789'
        OR is_params-ts_from > is_params-ts_to.
      rv_error = 'Search requires an ordered pair of 14-digit UTC timestamps'.
    ELSE.
      TRY.
          DATA(lv_from) = CONV timestamp( is_params-ts_from ).
          DATA(lv_to) = CONV timestamp( is_params-ts_to ).
          CONVERT TIME STAMP lv_from TIME ZONE 'UTC' INTO DATE DATA(lv_date) TIME DATA(lv_time).
          IF sy-subrc <> 0 OR lv_date IS INITIAL.
            rv_error = 'Invalid UTC timestamp'.
          ENDIF.
          CONVERT TIME STAMP lv_to TIME ZONE 'UTC' INTO DATE lv_date TIME lv_time.
          IF sy-subrc <> 0 OR lv_date IS INITIAL.
            rv_error = 'Invalid UTC timestamp'.
          ENDIF.
        CATCH cx_root.
          rv_error = 'Invalid UTC timestamp'.
      ENDTRY.
    ENDIF.
  ENDMETHOD.

  METHOD authorized.
    " BAL search/load do not perform S_APPL_LOG authorization checks.
    TEST-SEAM authorization.
      IF iv_object IS INITIAL.
        AUTHORITY-CHECK OBJECT 'S_APPL_LOG'
          ID 'ALG_OBJECT' DUMMY ID 'ALG_SUBOBJ' DUMMY ID 'ACTVT' FIELD '03'.
      ELSEIF iv_subobject IS INITIAL.
        AUTHORITY-CHECK OBJECT 'S_APPL_LOG'
          ID 'ALG_OBJECT' FIELD iv_object ID 'ALG_SUBOBJ' DUMMY ID 'ACTVT' FIELD '03'.
      ELSE.
        AUTHORITY-CHECK OBJECT 'S_APPL_LOG'
          ID 'ALG_OBJECT' FIELD iv_object ID 'ALG_SUBOBJ' FIELD iv_subobject ID 'ACTVT' FIELD '03'.
      ENDIF.
    END-TEST-SEAM.
    rv_authorized = xsdbool( sy-subrc = 0 ).
  ENDMETHOD.

  METHOD zif_abgagt_command~execute.
    DATA(ls_params) = CORRESPONDING ty_params( is_param ).
    DATA ls_result TYPE ty_result.
    ls_result-error = validate_params( ls_params ).
    IF ls_result-error IS INITIAL.
      TRY.
          ls_result = retrieve( ls_params ).
        CATCH cx_root INTO DATA(lx_error).
          ls_result-error = lx_error->get_text( ).
      ENDTRY.
    ENDIF.
    IF ls_result-error IS NOT INITIAL.
      DATA: BEGIN OF ls_failure,
              success TYPE abap_bool,
              command TYPE string,
              message TYPE string,
              error TYPE string,
            END OF ls_failure.
      ls_failure-command = 'SLG1'.
      ls_failure-message = 'Application-log retrieval failed'.
      ls_failure-error = ls_result-error.
      rv_result = /ui2/cl_json=>serialize( data = ls_failure ).
    ELSE.
      rv_result = /ui2/cl_json=>serialize( data = ls_result ).
    ENDIF.
  ENDMETHOD.

  METHOD retrieve.
    rs_result-command = 'SLG1'.
    rs_result-limit = COND #( WHEN is_params-limit IS INITIAL THEN 100 ELSE CONV i( is_params-limit ) ).
    rs_result-offset = COND #( WHEN is_params-offset IS INITIAL THEN 0 ELSE CONV i( is_params-offset ) ).
    rs_result-messages_included = is_params-messages.
    rs_result-language = sy-langu.
    DATA(lv_object) = CONV balobj_d( to_upper( is_params-object ) ).
    DATA(lv_subobject) = CONV balsubobj( to_upper( is_params-subobject ) ).
    IF authorized( iv_object = lv_object iv_subobject = lv_subobject ) = abap_false.
      rs_result-error = 'Not authorized to read application logs'.
      RETURN.
    ENDIF.
    DATA lv_timezone TYPE timezone.
    TEST-SEAM system_timezone.
      CALL FUNCTION 'GET_SYSTEM_TIMEZONE'
        IMPORTING timezone = lv_timezone
        EXCEPTIONS OTHERS = 1.
    END-TEST-SEAM.
    IF sy-subrc <> 0 OR lv_timezone IS INITIAL.
      rs_result-error = 'SAP system timezone is unavailable'.
      RETURN.
    ENDIF.
    DATA ls_filter TYPE bal_s_lfil.
    IF is_params-log_number IS NOT INITIAL.
      ls_filter-lognumber = VALUE #( ( sign = 'I' option = 'EQ'
        low = |{ is_params-log_number WIDTH = 20 ALIGN = RIGHT PAD = '0' }| ) ).
    ELSE.
      DATA(lv_from) = CONV timestamp( is_params-ts_from ).
      DATA(lv_to) = CONV timestamp( is_params-ts_to ).
      CONVERT TIME STAMP lv_from TIME ZONE lv_timezone INTO DATE ls_filter-date_time-date_from.
      CONVERT TIME STAMP lv_to TIME ZONE lv_timezone INTO DATE ls_filter-date_time-date_to.
      " Broaden local dates across DST transitions; apply exact UTC bounds below.
      IF ls_filter-date_time-date_from > '00010101'.
        ls_filter-date_time-date_from = ls_filter-date_time-date_from - 1.
      ENDIF.
      IF ls_filter-date_time-date_to < '99991231'.
        ls_filter-date_time-date_to = ls_filter-date_time-date_to + 1.
      ENDIF.
      ls_filter-date_time-time_to = '235959'.
      IF lv_object IS NOT INITIAL.
        ls_filter-object = VALUE #( ( sign = 'I' option = 'EQ' low = lv_object ) ).
      ENDIF.
      IF lv_subobject IS NOT INITIAL.
        ls_filter-subobject = VALUE #( ( sign = 'I' option = 'EQ' low = lv_subobject ) ).
      ENDIF.
      IF is_params-user IS NOT INITIAL.
        ls_filter-aluser = VALUE #( ( sign = 'I' option = 'EQ' low = to_upper( is_params-user ) ) ).
      ENDIF.
    ENDIF.
    DATA lt_found TYPE balhdr_t.
    TEST-SEAM search.
      CALL FUNCTION 'BAL_DB_SEARCH'
        EXPORTING i_s_log_filter = ls_filter
        IMPORTING e_t_log_header = lt_found
        EXCEPTIONS log_not_found = 1 OTHERS = 2.
    END-TEST-SEAM.
    IF sy-subrc > 1.
      rs_result-error = 'Application-log search failed'.
      RETURN.
    ENDIF.
    DATA lt_headers TYPE ty_headers.
    DATA lt_selected TYPE balhdr_t.
    LOOP AT lt_found INTO DATA(ls_found).
      DATA lv_timestamp TYPE timestamp.
      CONVERT DATE ls_found-aldate TIME ls_found-altime INTO TIME STAMP lv_timestamp TIME ZONE lv_timezone.
      IF sy-subrc <> 0.
        rs_result-error = 'Cannot convert application-log timestamp'.
        RETURN.
      ENDIF.
      DATA lv_dst_stamp TYPE timestamp.
      DATA lv_std_stamp TYPE timestamp.
      CONVERT DATE ls_found-aldate TIME ls_found-altime DAYLIGHT SAVING TIME abap_true
        INTO TIME STAMP lv_dst_stamp TIME ZONE lv_timezone.
      DATA(lv_dst_status) = sy-subrc.
      CONVERT DATE ls_found-aldate TIME ls_found-altime DAYLIGHT SAVING TIME abap_false
        INTO TIME STAMP lv_std_stamp TIME ZONE lv_timezone.
      DATA(lv_ambiguous) = xsdbool( sy-subrc = 0 AND lv_dst_status = 0 AND lv_dst_stamp <> lv_std_stamp ).
      IF is_params-log_number IS INITIAL AND ( lv_timestamp < lv_from OR lv_timestamp > lv_to )
          AND ( lv_ambiguous = abap_false
            OR ( ( lv_dst_stamp < lv_from OR lv_dst_stamp > lv_to )
              AND ( lv_std_stamp < lv_from OR lv_std_stamp > lv_to ) ) ).
        CONTINUE.
      ENDIF.
      IF lv_ambiguous = abap_true.
        rs_result-error = 'Application-log timestamp is ambiguous in the SAP system timezone'.
        RETURN.
      ENDIF.
      IF authorized( iv_object = CONV #( ls_found-object ) iv_subobject = CONV #( ls_found-subobject ) ) = abap_false.
        rs_result-error = 'Not authorized to read application logs'.
        RETURN.
      ENDIF.
      APPEND ls_found TO lt_selected.
      APPEND VALUE #( log_number = ls_found-lognumber object = ls_found-object subobject = ls_found-subobject
        user = ls_found-aluser external_number = ls_found-extnumber date = ls_found-aldate time = ls_found-altime
        server_timezone = lv_timezone utc_timestamp = |{ lv_timestamp WIDTH = 14 PAD = '0' }| ) TO lt_headers.
    ENDLOOP.
    rs_result-total = lines( lt_headers ).
    DATA lt_page TYPE ty_headers.
    DATA lt_logs TYPE ty_logs.
    DATA(lv_start) = CONV int8( rs_result-offset ) + 1.
    DATA(lv_end) = nmin( val1 = CONV int8( rs_result-offset ) + rs_result-limit val2 = rs_result-total ).
    IF lv_start <= lv_end.
      DATA(lv_first) = CONV i( lv_start ).
      DATA(lv_last) = CONV i( lv_end ).
      lt_page = VALUE #( FOR ls_page IN lt_headers FROM lv_first TO lv_last ( ls_page ) ).
    ENDIF.
    IF is_params-messages = abap_true AND lt_page IS NOT INITIAL.
      DATA(lt_numbers) = VALUE bal_t_logn( FOR ls_page_header IN lt_page
        ( CONV #( ls_page_header-log_number ) ) ).
      DATA lt_handles TYPE bal_t_logh.
      DATA lt_messages TYPE bal_t_msgh.
      DATA(lv_page_context) = |offset { rs_result-offset }, logs { lt_page[ 1 ]-log_number }| &&
        |..{ lt_page[ lines( lt_page ) ]-log_number }|.
      TEST-SEAM load.
        CALL FUNCTION 'BAL_DB_LOAD'
          EXPORTING i_t_lognumber = lt_numbers i_lock_handling = 0 i_exception_if_already_loaded = abap_true
            i_do_not_load_messages = abap_false
          IMPORTING e_t_log_handle = lt_handles e_t_msg_handle = lt_messages
          EXCEPTIONS OTHERS = 1.
      END-TEST-SEAM.
      DATA(lv_load_status) = sy-subrc.
      IF lv_load_status <> 0 OR lines( lt_handles ) <> lines( lt_page ).
        rs_result-error = COND #( WHEN lv_load_status <> 0 AND sy-msgid = 'BL' AND sy-msgno = '215'
            AND line_exists( lt_numbers[ table_line = CONV #( sy-msgv1 ) ] )
          THEN |Cannot load log { sy-msgv1 } ({ lv_page_context }): already loaded|
          ELSE |Cannot load logs ({ lv_page_context })| ).
        RETURN.
      ENDIF.
      LOOP AT lt_page INTO DATA(ls_header).
        DATA(ls_log) = CORRESPONDING ty_log( ls_header ).
        DATA(ls_selected) = lt_selected[ lognumber = CONV #( ls_header-log_number ) ].
        IF NOT line_exists( lt_handles[ table_line = ls_selected-log_handle ] ).
          rs_result-error = |Log identity changed while reading { ls_header-log_number }|.
          RETURN.
        ENDIF.
        DATA(lt_log_messages) = VALUE bal_t_msgh( FOR ls_page_message IN lt_messages
          WHERE ( log_handle = ls_selected-log_handle ) ( ls_page_message ) ).
        IF lines( lt_log_messages ) <> CONV i( ls_selected-msg_cnt_al ).
          rs_result-error = |Incomplete message load for log { ls_header-log_number }|.
          RETURN.
        ENDIF.
        LOOP AT lt_log_messages INTO DATA(ls_handle).
          read_message( EXPORTING is_handle = ls_handle iv_log_number = ls_header-log_number
            IMPORTING es_message = DATA(ls_message) ev_error = rs_result-error ).
          IF rs_result-error IS NOT INITIAL.
            RETURN.
          ENDIF.
          APPEND ls_message TO ls_log-messages.
        ENDLOOP.
        ls_log-message_count = lines( ls_log-messages ).
        rs_result-message_count = rs_result-message_count + ls_log-message_count.
        APPEND ls_log TO lt_logs.
      ENDLOOP.
      IF rs_result-message_count <> lines( lt_messages ).
        rs_result-error = 'Message belongs to another log while reading the selected page'.
        RETURN.
      ENDIF.
    ENDIF.
    rs_result-returned = lines( lt_page ).
    rs_result-remaining = nmax( val1 = rs_result-total - rs_result-offset - rs_result-returned val2 = 0 ).
    IF rs_result-remaining > 0.
      rs_result-next_offset = NEW i( rs_result-offset + rs_result-returned ).
    ENDIF.
    IF is_params-messages = abap_true.
      CREATE DATA rs_result-logs TYPE ty_logs.
      rs_result-logs->* = lt_logs.
    ELSE.
      CREATE DATA rs_result-logs TYPE ty_headers.
      rs_result-logs->* = lt_page.
    ENDIF.
    rs_result-message = |{ rs_result-returned } application log(s) returned|.
    rs_result-success = abap_true.
  ENDMETHOD.

  METHOD read_message.
    CLEAR: es_message, ev_error.
    DATA ls_raw TYPE bal_s_msg.
    " Fresh full loads keep MSGS_ON_DB false; no unload occurs before these reads.
    TEST-SEAM read_raw.
      CALL FUNCTION 'BAL_LOG_MSG_READ'
        EXPORTING i_s_msg_handle = is_handle i_langu = sy-langu
        IMPORTING e_s_msg = ls_raw
        EXCEPTIONS msg_not_found = 2 OTHERS = 1. "#EC CI_IMUD_NESTED
    END-TEST-SEAM.
    DATA(lv_read_status) = sy-subrc.
    IF lv_read_status = 1.
      ev_error = |Cannot read log { iv_log_number } message { is_handle-msgnumber }|.
      RETURN.
    ENDIF.
    DATA lv_text TYPE string.
    IF lv_read_status = 2 AND ls_raw-msgv4 = '%_E'.
      DATA lv_otr_template TYPE sotr_text-text.
      DATA lv_parameter TYPE bal_s_par-parvalue.
      DATA lv_otr_length TYPE i.
      DATA lv_parameter_length TYPE i.
      DESCRIBE FIELD lv_otr_template LENGTH lv_otr_length IN CHARACTER MODE.
      DESCRIBE FIELD lv_parameter LENGTH lv_parameter_length IN CHARACTER MODE.
      " BAL's OTR mapping uses four parameter chunks plus a padding slot.
      DATA(lv_exception_capacity) = lv_otr_length * lv_parameter_length * 5.
      DATA lr_exception_text TYPE REF TO data.
      CREATE DATA lr_exception_text TYPE c LENGTH lv_exception_capacity.
      ASSIGN lr_exception_text->* TO FIELD-SYMBOL(<lv_exception_text>).
      TEST-SEAM read_exception.
        CALL FUNCTION 'BAL_LOG_EXCEPTION_READ'
          EXPORTING i_s_msg_handle = is_handle i_langu = sy-langu
          IMPORTING e_txt_msg = <lv_exception_text>
          EXCEPTIONS OTHERS = 1. "#EC CI_IMUD_NESTED
      END-TEST-SEAM.
      IF sy-subrc = 0.
        lv_text = <lv_exception_text>.
      ENDIF.
    ELSEIF lv_read_status = 0.
      TEST-SEAM render_text.
        " BAL's free-text sentinel has no T100 dependency; other texts must exist.
        DATA lv_template TYPE t100-text.
        DATA lv_template_length TYPE i.
        IF ls_raw-msgid <> 'BL' OR ls_raw-msgno <> '001'.
          SELECT SINGLE text FROM t100 WHERE sprsl = @sy-langu
            AND arbgb = @ls_raw-msgid AND msgnr = @ls_raw-msgno INTO @lv_template.
          IF sy-subrc = 0.
            DESCRIBE FIELD lv_template LENGTH lv_template_length IN CHARACTER MODE.
          ENDIF.
        ELSE.
          sy-subrc = 0.
        ENDIF.
        IF sy-subrc = 0.
          " TYPE C rejects STRING; bound every possible template/variable expansion.
          DATA lv_variable_length TYPE i.
          DESCRIBE FIELD ls_raw-msgv1 LENGTH lv_variable_length IN CHARACTER MODE.
          DATA(lv_capacity) = nmax( val1 = 4 * lv_variable_length
            val2 = lv_template_length * lv_variable_length ).
          DATA lr_text TYPE REF TO data.
          CREATE DATA lr_text TYPE c LENGTH lv_capacity.
          ASSIGN lr_text->* TO FIELD-SYMBOL(<lv_bal_text>).
          CALL FUNCTION 'BAL_DSP_TXT_MSG_READ'
            EXPORTING i_langu = sy-langu i_msgid = ls_raw-msgid i_msgno = ls_raw-msgno
              i_msgv1 = ls_raw-msgv1 i_msgv2 = ls_raw-msgv2 i_msgv3 = ls_raw-msgv3 i_msgv4 = ls_raw-msgv4
            IMPORTING e_message_text = <lv_bal_text>
            EXCEPTIONS OTHERS = 1.
          IF sy-subrc = 0.
            lv_text = <lv_bal_text>.
          ENDIF.
        ENDIF.
      END-TEST-SEAM.
    ELSE.
      sy-subrc = 1.
    ENDIF.
    IF sy-subrc <> 0 OR ( lv_read_status = 2 AND lv_text IS INITIAL ).
      ev_error = |Cannot render log { iv_log_number } message { is_handle-msgnumber }|.
      RETURN.
    ENDIF.
    es_message = VALUE #( log_number = iv_log_number message_number = is_handle-msgnumber
      message_type = ls_raw-msgty message_id = ls_raw-msgid message_no = ls_raw-msgno
      message_v1 = ls_raw-msgv1 message_v2 = ls_raw-msgv2 message_v3 = ls_raw-msgv3 message_v4 = ls_raw-msgv4
      problem_class = ls_raw-probclass detail_level = ls_raw-detlevel text = lv_text ).
  ENDMETHOD.
ENDCLASS.
