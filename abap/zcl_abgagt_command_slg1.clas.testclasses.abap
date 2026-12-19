CLASS ltc_slg1 DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PUBLIC SECTION.
    CLASS-DATA headers TYPE balhdr_t.
    CLASS-DATA handles TYPE bal_t_msgh.
    CLASS-DATA deny_all TYPE abap_bool.
    CLASS-DATA deny_object TYPE string.
    CLASS-DATA load_error TYPE abap_bool.
    CLASS-DATA render_error TYPE abap_bool.
    CLASS-DATA wrong_identity TYPE abap_bool.
    CLASS-DATA search_calls TYPE i.
    CLASS-DATA search_filter TYPE bal_s_lfil.
    CLASS-DATA load_calls TYPE i.
    CLASS-DATA load_numbers TYPE bal_t_logn.
    CLASS-DATA extra_handle TYPE abap_bool.
    CLASS-DATA foreign_message_handle TYPE abap_bool.
    CLASS-DATA already_loaded TYPE abap_bool.
    CLASS-DATA timezone TYPE timezone.
  PRIVATE SECTION.
    TYPES:
      BEGIN OF ty_response,
        success TYPE abap_bool,
        total TYPE i,
        returned TYPE i,
        remaining TYPE i,
        message_count TYPE i,
        next_offset TYPE REF TO i,
        logs TYPE zcl_abgagt_command_slg1=>ty_logs,
        error TYPE string,
      END OF ty_response.
    METHODS setup.
    METHODS request IMPORTING iv_messages TYPE abap_bool DEFAULT abap_true
      iv_limit TYPE string DEFAULT '100' iv_offset TYPE string DEFAULT '0'
      iv_log_number TYPE string OPTIONAL
      iv_ts_from TYPE string DEFAULT '20260115000000'
      iv_ts_to TYPE string DEFAULT '20260115235959'
      RETURNING VALUE(rv_json) TYPE string.
    METHODS validation FOR TESTING.
    METHODS short_log_number FOR TESTING.
    METHODS complete_ordered_messages FOR TESTING.
    METHODS mixed_log_messages FOR TESTING.
    METHODS headers_only FOR TESTING.
    METHODS page_totals FOR TESTING.
    METHODS page_offset FOR TESTING.
    METHODS extra_loaded_handle FOR TESTING.
    METHODS foreign_message FOR TESTING.
    METHODS max_offset FOR TESTING.
    METHODS no_matches FOR TESTING.
    METHODS denied_before_search FOR TESTING.
    METHODS denied_outside_page FOR TESTING.
    METHODS load_failure FOR TESTING.
    METHODS already_loaded_log FOR TESTING.
    METHODS incomplete_load FOR TESTING.
    METHODS changed_identity FOR TESTING.
    METHODS render_failure FOR TESTING.
    METHODS ambiguous_server_time FOR TESTING.
    METHODS unrelated_ambiguous_time FOR TESTING.
    METHODS ambiguous_exact_log FOR TESTING.
ENDCLASS.

CLASS ltc_slg1 IMPLEMENTATION.
  METHOD setup.
    CLEAR: deny_all, deny_object, load_error, render_error, wrong_identity, search_calls, search_filter,
      load_calls, load_numbers, extra_handle, foreign_message_handle, already_loaded.
    timezone = 'UTC'.
    headers = VALUE #( ( lognumber = '00000000000000000002' object = 'APP_LOG' subobject = 'PROCESS'
      aluser = 'DEMO_USER' aldate = '20260115' altime = '080000' log_handle = 'HANDLE2' msg_cnt_al = '000002' )
      ( lognumber = '00000000000000000001' object = 'APP_LOG' subobject = 'PROCESS'
      aluser = 'DEMO_USER' aldate = '20260115' altime = '080001' log_handle = 'HANDLE1' msg_cnt_al = '000002' ) ).
    handles = VALUE #( ( msgnumber = '000005' ) ( msgnumber = '000003' ) ).
    TEST-INJECTION authorization.
      sy-subrc = COND #( WHEN ltc_slg1=>deny_all = abap_true OR
        ( ltc_slg1=>deny_object IS NOT INITIAL AND iv_object = ltc_slg1=>deny_object ) THEN 4 ELSE 0 ).
    END-TEST-INJECTION.
    TEST-INJECTION system_timezone.
      lv_timezone = ltc_slg1=>timezone.
      sy-subrc = 0.
    END-TEST-INJECTION.
    TEST-INJECTION search.
      ltc_slg1=>search_calls = ltc_slg1=>search_calls + 1.
      ltc_slg1=>search_filter = ls_filter.
      lt_found = ltc_slg1=>headers.
      sy-subrc = 0.
    END-TEST-INJECTION.
    TEST-INJECTION load.
      ltc_slg1=>load_calls = ltc_slg1=>load_calls + 1.
      ltc_slg1=>load_numbers = lt_numbers.
      LOOP AT lt_numbers INTO DATA(lv_fixture_number).
        DATA(ls_fixture) = ltc_slg1=>headers[ lognumber = lv_fixture_number ].
        INSERT COND #( WHEN ltc_slg1=>wrong_identity = abap_true THEN 'OTHER' ELSE ls_fixture-log_handle )
          INTO TABLE lt_handles.
        lt_messages = VALUE #( BASE lt_messages FOR ls_fixture_message IN ltc_slg1=>handles
          WHERE ( log_handle = space OR log_handle = ls_fixture-log_handle )
          ( log_handle = ls_fixture-log_handle msgnumber = ls_fixture_message-msgnumber ) ).
      ENDLOOP.
      IF ltc_slg1=>extra_handle = abap_true.
        INSERT CONV balloghndl( 'EXTRA' ) INTO TABLE lt_handles.
      ENDIF.
      IF ltc_slg1=>foreign_message_handle = abap_true.
        INSERT VALUE #( log_handle = 'OTHER' msgnumber = '000001' ) INTO TABLE lt_messages.
      ENDIF.
      CLEAR: sy-msgid, sy-msgno, sy-msgv1.
      IF ltc_slg1=>already_loaded = abap_true.
        sy-msgid = 'BL'.
        sy-msgno = '215'.
        sy-msgv1 = lt_numbers[ 1 ].
      ENDIF.
      sy-subrc = COND #( WHEN ltc_slg1=>load_error = abap_true OR ltc_slg1=>already_loaded = abap_true
        THEN 1 ELSE 0 ).
    END-TEST-INJECTION.
    TEST-INJECTION read_raw.
      ls_raw = VALUE #( msgty = 'I' msgid = 'DEMO' msgno = '001' msgv1 = 'Variable'
        msgv2 = 'Two' msgv3 = 'Three' msgv4 = 'Four' probclass = '4' detlevel = '9' ).
      sy-subrc = 0.
    END-TEST-INJECTION.
    TEST-INJECTION render_text.
      lv_text = |Path[{ is_handle-msgnumber }]: /ä/{ repeat( val = 'long/' occ = 100 ) }|
        && cl_abap_char_utilities=>newline && '  tail'.
      sy-subrc = COND #( WHEN ltc_slg1=>render_error = abap_true THEN 1 ELSE 0 ).
    END-TEST-INJECTION.
  ENDMETHOD.

  METHOD request.
    DATA(ls_params) = VALUE zcl_abgagt_command_slg1=>ty_params( messages = iv_messages
      log_number = iv_log_number limit = iv_limit offset = iv_offset ).
    IF iv_log_number IS INITIAL.
      ls_params-ts_from = iv_ts_from.
      ls_params-ts_to = iv_ts_to.
    ENDIF.
    rv_json = NEW zcl_abgagt_command_slg1( )->zif_abgagt_command~execute( ls_params ).
  ENDMETHOD.

  METHOD validation.
    DATA(ls_params) = VALUE zcl_abgagt_command_slg1=>ty_params( ts_from = '20260115000000' ts_to = '20260115235959' ).
    cl_abap_unit_assert=>assert_initial( zcl_abgagt_command_slg1=>validate_params( ls_params ) ).
    ls_params-limit = '0'.
    cl_abap_unit_assert=>assert_not_initial( zcl_abgagt_command_slg1=>validate_params( ls_params ) ).
    ls_params-limit = '500'.
    ls_params-offset = '2147483648'.
    cl_abap_unit_assert=>assert_not_initial( zcl_abgagt_command_slg1=>validate_params( ls_params ) ).
    ls_params-offset = '2147483647'.
    cl_abap_unit_assert=>assert_initial( zcl_abgagt_command_slg1=>validate_params( ls_params ) ).
    ls_params-log_number = '00001'.
    cl_abap_unit_assert=>assert_not_initial( zcl_abgagt_command_slg1=>validate_params( ls_params ) ).
    CLEAR: ls_params-ts_from, ls_params-ts_to.
    cl_abap_unit_assert=>assert_initial( zcl_abgagt_command_slg1=>validate_params( ls_params ) ).
    ls_params-object = 'A*'.
    cl_abap_unit_assert=>assert_not_initial( zcl_abgagt_command_slg1=>validate_params( ls_params ) ).
  ENDMETHOD.

  METHOD short_log_number.
    DELETE headers INDEX 2.
    DATA(ls_response) = VALUE ty_response( ).
    /ui2/cl_json=>deserialize( EXPORTING
      json = request( iv_log_number = '1' iv_messages = abap_false ) CHANGING data = ls_response ).
    cl_abap_unit_assert=>assert_true( ls_response-success ).
    cl_abap_unit_assert=>assert_equals( act = search_filter-lognumber[ 1 ]-low exp = '00000000000000000001' ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 1 ]-log_number exp = '00000000000000000001' ).
  ENDMETHOD.

  METHOD complete_ordered_messages.
    DATA(ls_response) = VALUE ty_response( ).
    /ui2/cl_json=>deserialize( EXPORTING json = request( ) CHANGING data = ls_response ).
    cl_abap_unit_assert=>assert_true( ls_response-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-total exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-message_count exp = 4 ).
    cl_abap_unit_assert=>assert_equals( act = load_calls exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lines( load_numbers ) exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 1 ]-log_number exp = '00000000000000000001' ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 1 ]-messages[ 1 ]-message_number exp = '000003' ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 1 ]-messages[ 2 ]-message_number exp = '000005' ).
    DATA(ls_message) = ls_response-logs[ 1 ]-messages[ 1 ].
    cl_abap_unit_assert=>assert_equals( act = ls_message-log_number exp = ls_response-logs[ 1 ]-log_number ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-message_no exp = '001' ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-message_v4 exp = 'Four' ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-detail_level exp = '9' ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-problem_class exp = '4' ).
    cl_abap_unit_assert=>assert_true( xsdbool( strlen( ls_message-text ) > 500 ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( ls_message-text CS cl_abap_char_utilities=>newline ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( ls_message-text CS '/ä/' ) ).
    cl_abap_unit_assert=>assert_initial( ls_response-next_offset ).
  ENDMETHOD.

  METHOD mixed_log_messages.
    headers[ 2 ]-msg_cnt_al = '000001'.
    INSERT VALUE #( lognumber = '00000000000000000003' object = 'APP_LOG'
      aldate = '20260115' altime = '080002' log_handle = 'HANDLE3' msg_cnt_al = '000000' ) INTO TABLE headers.
    handles = VALUE #( ( log_handle = 'HANDLE1' msgnumber = '000005' )
      ( log_handle = 'HANDLE1' msgnumber = '000003' ) ( log_handle = 'HANDLE2' msgnumber = '000009' ) ).
    DATA ls_response TYPE ty_response.
    /ui2/cl_json=>deserialize( EXPORTING json = request( ) CHANGING data = ls_response ).
    cl_abap_unit_assert=>assert_true( act = ls_response-success msg = ls_response-error ).
    cl_abap_unit_assert=>assert_equals( act = load_calls exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lines( load_numbers ) exp = 3 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-message_count exp = 3 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 1 ]-message_count exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 2 ]-message_count exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 3 ]-message_count exp = 0 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 1 ]-messages[ 1 ]-message_number exp = '000003' ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 1 ]-messages[ 2 ]-message_number exp = '000005' ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 2 ]-messages[ 1 ]-message_number exp = '000009' ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 1 ]-messages[ 1 ]-log_number
      exp = ls_response-logs[ 1 ]-log_number ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 2 ]-messages[ 1 ]-log_number
      exp = ls_response-logs[ 2 ]-log_number ).
    cl_abap_unit_assert=>assert_true( xsdbool( ls_response-logs[ 1 ]-messages[ 1 ]-text CS 'Path[000003]' ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( ls_response-logs[ 2 ]-messages[ 1 ]-text CS 'Path[000009]' ) ).
    cl_abap_unit_assert=>assert_initial( ls_response-logs[ 3 ]-messages ).
  ENDMETHOD.

  METHOD headers_only.
    DATA(lv_json) = request( iv_messages = abap_false ).
    cl_abap_unit_assert=>assert_equals( act = load_calls exp = 0 ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"MESSAGES":' ) ).
  ENDMETHOD.

  METHOD page_totals.
    DATA(ls_response) = VALUE ty_response( ).
    /ui2/cl_json=>deserialize( EXPORTING json = request( iv_limit = '1' ) CHANGING data = ls_response ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-total exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-returned exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-remaining exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-next_offset->* exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-message_count exp = 2 ).
  ENDMETHOD.

  METHOD page_offset.
    DATA ls_response TYPE ty_response.
    /ui2/cl_json=>deserialize( EXPORTING json = request( iv_limit = '1' iv_offset = '1' )
      CHANGING data = ls_response ).
    cl_abap_unit_assert=>assert_true( act = ls_response-success msg = ls_response-error ).
    cl_abap_unit_assert=>assert_equals( act = load_calls exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lines( load_numbers ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = load_numbers[ 1 ] exp = '00000000000000000002' ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 1 ]-log_number exp = '00000000000000000002' ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-message_count exp = 2 ).
  ENDMETHOD.

  METHOD extra_loaded_handle.
    extra_handle = abap_true.
    DATA(lv_json) = request( ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'Cannot load logs' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"LOGS"' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"TOTAL"' ) ).
  ENDMETHOD.

  METHOD foreign_message.
    foreign_message_handle = abap_true.
    DATA(lv_json) = request( ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'Message belongs to another log' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"LOGS"' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"TOTAL"' ) ).
  ENDMETHOD.

  METHOD max_offset.
    DATA(ls_response) = VALUE ty_response( ).
    /ui2/cl_json=>deserialize( EXPORTING json = request( iv_offset = '2147483647' ) CHANGING data = ls_response ).
    cl_abap_unit_assert=>assert_true( ls_response-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-returned exp = 0 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-remaining exp = 0 ).
    cl_abap_unit_assert=>assert_initial( ls_response-next_offset ).
    cl_abap_unit_assert=>assert_equals( act = load_calls exp = 0 ).
  ENDMETHOD.

  METHOD no_matches.
    CLEAR headers.
    DATA(ls_response) = VALUE ty_response( ).
    /ui2/cl_json=>deserialize( EXPORTING json = request( ) CHANGING data = ls_response ).
    cl_abap_unit_assert=>assert_true( ls_response-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-total exp = 0 ).
  ENDMETHOD.

  METHOD denied_before_search.
    deny_all = abap_true.
    DATA(lv_json) = request( ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'Not authorized to read application logs' ) ).
    cl_abap_unit_assert=>assert_equals( act = search_calls exp = 0 ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"TOTAL"' ) ).
  ENDMETHOD.

  METHOD denied_outside_page.
    headers[ 2 ]-object = 'HIDDEN'.
    deny_object = 'HIDDEN'.
    DATA(lv_json) = request( iv_limit = '1' ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'Not authorized to read application logs' ) ).
    cl_abap_unit_assert=>assert_equals( act = load_calls exp = 0 ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"LOGS"' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"TOTAL"' ) ).
  ENDMETHOD.

  METHOD load_failure.
    load_error = abap_true.
    DATA(lv_json) = request( iv_limit = '1' iv_offset = '1' ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'Cannot load logs' ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'offset 1' ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS '00000000000000000002..00000000000000000002' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"LOGS"' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"TOTAL"' ) ).
  ENDMETHOD.

  METHOD already_loaded_log.
    already_loaded = abap_true.
    DATA(lv_json) = request( ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'Cannot load log 00000000000000000001' ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'already loaded' ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'offset 0' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"LOGS"' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"TOTAL"' ) ).
  ENDMETHOD.

  METHOD incomplete_load.
    DELETE handles INDEX 1.
    DATA(lv_json) = request( ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'Incomplete message load' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"TOTAL"' ) ).
  ENDMETHOD.

  METHOD changed_identity.
    wrong_identity = abap_true.
    DATA(lv_json) = request( ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'Log identity changed' ) ).
  ENDMETHOD.

  METHOD render_failure.
    render_error = abap_true.
    DATA(lv_json) = request( ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'Cannot render log' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"LOGS"' ) ).
  ENDMETHOD.

  METHOD ambiguous_server_time.
    timezone = 'CET'.
    headers[ 1 ]-aldate = '20261025'.
    headers[ 1 ]-altime = '023000'.
    DATA(lv_json) = request( iv_ts_from = '20261025000000' iv_ts_to = '20261025010000' ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'timestamp is ambiguous' ) ).
  ENDMETHOD.

  METHOD unrelated_ambiguous_time.
    timezone = 'CET'.
    headers[ 1 ]-aldate = '20261025'.
    headers[ 1 ]-altime = '023000'.
    headers[ 2 ]-aldate = '20261026'.
    headers[ 2 ]-altime = '120000'.
    DATA ls_response TYPE ty_response.
    /ui2/cl_json=>deserialize( EXPORTING
      json = request( iv_ts_from = '20261026000000' iv_ts_to = '20261026235959' )
      CHANGING data = ls_response ).
    cl_abap_unit_assert=>assert_true( act = ls_response-success msg = ls_response-error ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-total exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-message_count exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = ls_response-logs[ 1 ]-log_number exp = '00000000000000000002' ).
    cl_abap_unit_assert=>assert_equals( act = load_calls exp = 1 ).
  ENDMETHOD.

  METHOD ambiguous_exact_log.
    timezone = 'CET'.
    DELETE headers INDEX 2.
    headers[ 1 ]-aldate = '20261025'.
    headers[ 1 ]-altime = '023000'.
    DATA(lv_json) = request( iv_log_number = '1' ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'timestamp is ambiguous' ) ).
    cl_abap_unit_assert=>assert_equals( act = load_calls exp = 0 ).
  ENDMETHOD.
ENDCLASS.

CLASS ltc_slg1_text DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PUBLIC SECTION.
    CLASS-DATA raw TYPE bal_s_msg.
    CLASS-DATA is_exception TYPE abap_bool.
    CLASS-DATA exception_text TYPE string.
    CLASS-DATA exception_error TYPE abap_bool.
  PRIVATE SECTION.
    TYPES: BEGIN OF ty_response,
             success TYPE abap_bool,
             logs TYPE zcl_abgagt_command_slg1=>ty_logs,
             error TYPE string,
           END OF ty_response.
    METHODS setup.
    METHODS rendered_text RETURNING VALUE(rv_text) TYPE string.
    METHODS free_text FOR TESTING.
    METHODS t100_text FOR TESTING.
    METHODS exception_receiver FOR TESTING.
    METHODS exception_message FOR TESTING.
    METHODS exception_failure FOR TESTING.
    METHODS otr_substitution FOR TESTING.
ENDCLASS.

CLASS ltc_slg1_text IMPLEMENTATION.
  METHOD setup.
    CLEAR: is_exception, exception_text, exception_error.
    raw = VALUE #( msgty = 'I' msgid = 'BL' msgno = '001' probclass = '4' detlevel = '9'
      msgv1 = repeat( val = 'a' occ = 50 ) msgv2 = repeat( val = 'b' occ = 50 )
      msgv3 = repeat( val = 'c' occ = 50 ) msgv4 = repeat( val = 'd' occ = 50 ) ).
    TEST-INJECTION authorization.
      sy-subrc = 0.
    END-TEST-INJECTION.
    TEST-INJECTION system_timezone.
      lv_timezone = 'UTC'.
      sy-subrc = 0.
    END-TEST-INJECTION.
    TEST-INJECTION search.
      lt_found = VALUE #( ( lognumber = '00000000000000000001' object = 'APP_LOG'
        aldate = '20260115' altime = '080000' log_handle = 'HANDLE1' msg_cnt_al = '000001' ) ).
      sy-subrc = 0.
    END-TEST-INJECTION.
    TEST-INJECTION load.
      lt_handles = VALUE #( ( CONV balloghndl( 'HANDLE1' ) ) ).
      lt_messages = VALUE #( ( log_handle = 'HANDLE1' msgnumber = '000001' ) ).
      sy-subrc = 0.
    END-TEST-INJECTION.
    TEST-INJECTION read_raw.
      ls_raw = ltc_slg1_text=>raw.
      sy-subrc = COND #( WHEN ltc_slg1_text=>is_exception = abap_true THEN 2 ELSE 0 ).
    END-TEST-INJECTION.
    TEST-INJECTION read_exception.
      <lv_exception_text> = ltc_slg1_text=>exception_text.
      sy-subrc = COND #( WHEN ltc_slg1_text=>exception_error = abap_true THEN 1 ELSE 0 ).
    END-TEST-INJECTION.
    " Ordinary formatters are real; exception wrapper is injected below.
  ENDMETHOD.

  METHOD rendered_text.
    DATA(ls_params) = VALUE zcl_abgagt_command_slg1=>ty_params(
      ts_from = '20260115000000' ts_to = '20260115235959' messages = abap_true ).
    DATA(lv_json) = NEW zcl_abgagt_command_slg1( )->zif_abgagt_command~execute( ls_params ).
    DATA ls_response TYPE ty_response.
    /ui2/cl_json=>deserialize( EXPORTING json = lv_json CHANGING data = ls_response ).
    cl_abap_unit_assert=>assert_true( act = ls_response-success msg = ls_response-error ).
    rv_text = ls_response-logs[ 1 ]-messages[ 1 ]-text.
  ENDMETHOD.

  METHOD free_text.
    DATA(lv_expected) = CONV string( raw-msgv1 ) && raw-msgv2 && raw-msgv3 && raw-msgv4.
    cl_abap_unit_assert=>assert_equals( act = rendered_text( ) exp = lv_expected ).
    cl_abap_unit_assert=>assert_equals( act = strlen( lv_expected ) exp = 200 ).
  ENDMETHOD.

  METHOD t100_text.
    raw-msgid = '00'.
    raw-msgno = '398'.
    DATA lv_expected TYPE string.
    MESSAGE ID raw-msgid TYPE 'S' NUMBER raw-msgno
      WITH raw-msgv1 raw-msgv2 raw-msgv3 raw-msgv4 INTO lv_expected.
    cl_abap_unit_assert=>assert_equals( act = rendered_text( ) exp = lv_expected ).
  ENDMETHOD.

  METHOD exception_message.
    is_exception = abap_true.
    raw-msgty = 'E'.
    raw-msgv4 = '%_E'.
    exception_text = |Failure: /ä/{ repeat( val = 'long/' occ = 100 ) }|
      && cl_abap_char_utilities=>newline && '  tail'.
    DATA(ls_params) = VALUE zcl_abgagt_command_slg1=>ty_params(
      ts_from = '20260115000000' ts_to = '20260115235959' messages = abap_true ).
    DATA ls_response TYPE ty_response.
    /ui2/cl_json=>deserialize( EXPORTING
      json = NEW zcl_abgagt_command_slg1( )->zif_abgagt_command~execute( ls_params )
      CHANGING data = ls_response ).
    cl_abap_unit_assert=>assert_true( act = ls_response-success msg = ls_response-error ).
    cl_abap_unit_assert=>assert_equals( act = lines( ls_response-logs ) exp = 1 ).
    DATA(ls_message) = ls_response-logs[ 1 ]-messages[ 1 ].
    cl_abap_unit_assert=>assert_equals( act = ls_message-text exp = exception_text ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-log_number exp = ls_response-logs[ 1 ]-log_number ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-message_number exp = '000001' ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-message_type exp = raw-msgty ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-message_id exp = raw-msgid ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-message_no exp = raw-msgno ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-message_v1 exp = raw-msgv1 ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-message_v2 exp = raw-msgv2 ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-message_v3 exp = raw-msgv3 ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-message_v4 exp = '%_E' ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-problem_class exp = raw-probclass ).
    cl_abap_unit_assert=>assert_equals( act = ls_message-detail_level exp = raw-detlevel ).
  ENDMETHOD.

  METHOD exception_failure.
    is_exception = abap_true.
    exception_error = abap_true.
    raw-msgv4 = '%_E'.
    DATA(ls_params) = VALUE zcl_abgagt_command_slg1=>ty_params(
      ts_from = '20260115000000' ts_to = '20260115235959' messages = abap_true ).
    DATA(lv_json) = NEW zcl_abgagt_command_slg1( )->zif_abgagt_command~execute( ls_params ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'Cannot render log' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"LOGS"' ) ).
  ENDMETHOD.

  METHOD otr_substitution.
    " Use any existing single-parameter OTR text, not an application-specific ID.
    SELECT concept, text FROM sotr_text WHERE langu = 'E' AND text LIKE '&%&'
      INTO TABLE @DATA(lt_templates).
    DATA lv_textid TYPE baltxtid.
    LOOP AT lt_templates INTO DATA(ls_template).
      DATA(lv_template) = CONV string( ls_template-text ).
      FIND REGEX '^&([[:alnum:]_]{1,10})&$' IN lv_template SUBMATCHES DATA(lv_name).
      IF sy-subrc = 0.
        lv_textid = ls_template-concept.
        EXIT.
      ENDIF.
    ENDLOOP.
    cl_abap_unit_assert=>assert_not_initial( act = lv_textid msg = 'No English single-parameter OTR fixture' ).
    DATA(lv_value) = |Failure: /ä/line{ cl_abap_char_utilities=>newline }  tail|.
    DATA(lt_parameters) = VALUE bal_t_par(
      ( parname = 'PARA00011' parvalue = CONV #( lv_name ) )
      ( parname = 'VALU00011' parvalue = CONV #( lv_value ) ) ).
    DATA lr_text TYPE REF TO data.
    CREATE DATA lr_text TYPE c LENGTH 95625.
    ASSIGN lr_text->* TO FIELD-SYMBOL(<lv_text>).
    CALL FUNCTION 'BAL_DSP_TXT_EXC_READ'
      EXPORTING i_langu = 'E' i_textid = CONV baltxtid( lv_textid ) i_msg_par = lt_parameters
      IMPORTING e_exception_text = <lv_text>.
    cl_abap_unit_assert=>assert_equals( act = CONV string( <lv_text> ) exp = lv_value ).
  ENDMETHOD.

  METHOD exception_receiver.
    DATA(lv_capacity) = 255 * 75 * 5.
    DATA lr_text TYPE REF TO data.
    CREATE DATA lr_text TYPE c LENGTH lv_capacity.
    ASSIGN lr_text->* TO FIELD-SYMBOL(<lv_text>).
    DATA(ls_handle) = VALUE balmsghndl( log_handle = 'MISSING' msgnumber = '000001' ).
    CALL FUNCTION 'BAL_LOG_EXCEPTION_READ'
      EXPORTING i_s_msg_handle = ls_handle i_langu = sy-langu
      IMPORTING e_txt_msg = <lv_text>
      EXCEPTIONS OTHERS = 1.
    cl_abap_unit_assert=>assert_equals( act = sy-subrc exp = 1 ).
  ENDMETHOD.
ENDCLASS.
