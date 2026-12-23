CLASS ltcl_cts_resolution DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    CLASS-DATA environment TYPE REF TO if_osql_test_environment.
    DATA api TYPE REF TO zcl_abgagt_cts_api.
    CLASS-METHODS class_setup.
    CLASS-METHODS class_teardown.
    METHODS setup.
    METHODS owned_task FOR TESTING RAISING zcx_abapgit_exception.
    METHODS unique_parent_task FOR TESTING RAISING zcx_abapgit_exception.
    METHODS invalid_requests FOR TESTING.
    METHODS ambiguous_tasks FOR TESTING.
    METHODS wrong_client FOR TESTING.
    METHODS exact_key_headers FOR TESTING RAISING zcx_abapgit_exception.
    METHODS unsafe_keys FOR TESTING.
    METHODS record_no_commit_mode FOR TESTING RAISING zcx_abapgit_exception.
    METHODS record_wrong_task FOR TESTING.
    METHODS record_missing_key FOR TESTING.
ENDCLASS.
CLASS ltcl_cts_resolution IMPLEMENTATION.
  METHOD class_setup.
    environment = cl_osql_test_environment=>create( i_dependency_list = VALUE #( ( 'E070' ) ( 'E070C' ) ( 'E071K' ) ) ).
  ENDMETHOD.
  METHOD class_teardown.
    environment->destroy( ).
  ENDMETHOD.
  METHOD setup.
    environment->clear_doubles( ).
    DATA(lv_foreign_user) = sy-uname.
    lv_foreign_user(1) = COND #( WHEN sy-uname(1) = 'X' THEN 'Y' ELSE 'X' ).
    cl_abap_unit_assert=>assert_differs( act = lv_foreign_user exp = sy-uname ).
    DATA lt_requests TYPE STANDARD TABLE OF e070 WITH EMPTY KEY.
    lt_requests = VALUE #( ( trkorr = 'DEVK900001' trfunction = 'W' trstatus = 'D' as4user = sy-uname )
      ( trkorr = 'DEVK900002' trfunction = 'Q' trstatus = 'D' as4user = sy-uname strkorr = 'DEVK900001' )
      ( trkorr = 'DEVK900003' trfunction = 'K' trstatus = 'D' as4user = sy-uname )
      ( trkorr = 'DEVK900004' trfunction = 'Q' trstatus = 'D' as4user = lv_foreign_user strkorr = 'DEVK900001' )
      ( trkorr = 'DEVK900005' trfunction = 'W' trstatus = 'R' as4user = sy-uname ) ).
    environment->insert_test_data( i_data = lt_requests ).
    DATA lt_clients TYPE STANDARD TABLE OF e070c WITH EMPTY KEY.
    lt_clients = VALUE #( ( trkorr = 'DEVK900001' client = sy-mandt ) ).
    environment->insert_test_data( i_data = lt_clients ).
    api = NEW #( ).
  ENDMETHOD.
  METHOD owned_task.
    DATA(ls_transport) = api->resolve_customizing( 'DEVK900002' ).
    cl_abap_unit_assert=>assert_equals( act = ls_transport-task exp = 'DEVK900002' ).
    cl_abap_unit_assert=>assert_equals( act = ls_transport-request exp = 'DEVK900001' ).
  ENDMETHOD.
  METHOD unique_parent_task.
    DATA(ls_transport) = api->resolve_customizing( 'DEVK900001' ).
    cl_abap_unit_assert=>assert_equals( act = ls_transport-task exp = 'DEVK900002' ).
  ENDMETHOD.
  METHOD invalid_requests.
    DATA(lt_invalid) = VALUE string_table( ( `DEVK900003` ) ( `DEVK900004` ) ( `DEVK900005` ) ( `DEVK999999` ) ( `DEVK900001X` ) ( `` ) ).
    LOOP AT lt_invalid INTO DATA(lv_request).
      TRY.
          api->resolve_customizing( lv_request ).
          cl_abap_unit_assert=>fail( 'Invalid request/task must not be accepted' ).
        CATCH zcx_abapgit_exception INTO DATA(lx_error).
          cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'TRANSPORT_ERROR:*' ).
      ENDTRY.
    ENDLOOP.
  ENDMETHOD.
  METHOD ambiguous_tasks.
    DATA(ls_task) = VALUE e070( trkorr = 'DEVK900006' trfunction = 'Q' trstatus = 'D' as4user = sy-uname strkorr = 'DEVK900001' ).
    INSERT e070 FROM @ls_task.
    TRY.
        api->resolve_customizing( 'DEVK900001' ).
        cl_abap_unit_assert=>fail( 'Do not choose an ambiguous task or create a new one' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'TRANSPORT_ERROR:*' ).
    ENDTRY.
  ENDMETHOD.
  METHOD wrong_client.
    DATA(lv_other_client) = COND e070c-client( WHEN sy-mandt = '999' THEN '998' ELSE '999' ).
    UPDATE e070c SET client = @lv_other_client WHERE trkorr = 'DEVK900001'.
    TRY.
        api->resolve_customizing( 'DEVK900002' ).
        cl_abap_unit_assert=>fail( 'Wrong client must fail' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'TRANSPORT_ERROR:*' ).
    ENDTRY.
  ENDMETHOD.
  METHOD exact_key_headers.
    DATA(lt_keys) = zcl_abgagt_cts_api=>exact_table_keys( iv_table = 'ZCFG' it_keys = VALUE #( ( `300A ` ) ( `300B ` ) ) ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_keys ) exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = lt_keys[ 1 ]-pgmid exp = 'R3TR' ).
    cl_abap_unit_assert=>assert_equals( act = lt_keys[ 1 ]-object exp = 'TABU' ).
    cl_abap_unit_assert=>assert_equals( act = lt_keys[ 1 ]-objname exp = 'ZCFG' ).
    cl_abap_unit_assert=>assert_equals( act = lt_keys[ 1 ]-mastertype exp = 'TABU' ).
    cl_abap_unit_assert=>assert_equals( act = lt_keys[ 1 ]-mastername exp = 'ZCFG' ).
    cl_abap_unit_assert=>assert_equals( act = lt_keys[ 1 ]-tabkey exp = CONV e071k-tabkey( `300A ` ) ).
  ENDMETHOD.
  METHOD unsafe_keys.
    DATA(lt_invalid) = VALUE string_table( ( `` ) ( `   ` ) ( `300*` ) ( `300+` ) ( repeat( val = `A` occ = 121 ) ) ).
    LOOP AT lt_invalid INTO DATA(lv_key).
      TRY.
          zcl_abgagt_cts_api=>exact_table_keys( iv_table = 'ZCFG' it_keys = VALUE #( ( lv_key ) ) ).
          cl_abap_unit_assert=>fail( 'Unbounded or ambiguous key must fail' ).
        CATCH zcx_abapgit_exception INTO DATA(lx_error).
          cl_abap_unit_assert=>assert_not_initial( lx_error->get_text( ) ).
      ENDTRY.
    ENDLOOP.
    TRY.
        zcl_abgagt_cts_api=>exact_table_keys( iv_table = 'ZCFG' it_keys = VALUE #( ( `300A` ) ( `300A` ) ) ).
        cl_abap_unit_assert=>fail( 'Duplicate keys must fail' ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'TRANSPORT_ERROR:*' ).
    ENDTRY.
  ENDMETHOD.
  METHOD record_no_commit_mode.
    TEST-INJECTION customize_cts_insert.
      cl_abap_unit_assert=>assert_equals( act = ls_api-is_api exp = abap_true ).
      cl_abap_unit_assert=>assert_equals( act = ls_api-is_insert exp = abap_true ).
      cl_abap_unit_assert=>assert_equals( act = ls_api-no_dbcommit exp = abap_true ).
      cl_abap_unit_assert=>assert_initial( ls_api-new_request ).
      cl_abap_unit_assert=>assert_equals( act = ls_api-request exp = 'DEVK900002' ).
      ls_result-result = sctsa_result_ok.
      ls_result-request-h-trkorr = 'DEVK900001'.
      ls_result-task-trkorr = 'DEVK900002'.
      DATA(ls_entry) = lt_keys[ 1 ].
      ls_entry-trkorr = 'DEVK900002'.
      INSERT e071k FROM @ls_entry.
    END-TEST-INJECTION.
    api->record_table_keys( iv_table = 'ZCFG' it_keys = VALUE #( ( `300A` ) )
      is_transport = VALUE #( request = 'DEVK900001' task = 'DEVK900002' ) ).
  ENDMETHOD.
  METHOD record_wrong_task.
    TEST-INJECTION customize_cts_insert.
      ls_result-result = sctsa_result_ok.
      ls_result-request-h-trkorr = 'DEVK900001'.
      ls_result-task-trkorr = 'DEVK900999'.
      sy-subrc = 0.
    END-TEST-INJECTION.
    TRY.
        api->record_table_keys( iv_table = 'ZCFG' it_keys = VALUE #( ( `300A` ) )
          is_transport = VALUE #( request = 'DEVK900001' task = 'DEVK900002' ) ).
        cl_abap_unit_assert=>fail( 'Do not accept a substituted transport task' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'TRANSPORT_ERROR:*' ).
    ENDTRY.
  ENDMETHOD.
  METHOD record_missing_key.
    TEST-INJECTION customize_cts_insert.
      ls_result-result = sctsa_result_ok.
      ls_result-request-h-trkorr = 'DEVK900001'.
      ls_result-task-trkorr = 'DEVK900002'.
      sy-subrc = 0.
    END-TEST-INJECTION.
    TRY.
        api->record_table_keys( iv_table = 'ZCFG' it_keys = VALUE #( ( `300A` ) )
          is_transport = VALUE #( request = 'DEVK900001' task = 'DEVK900002' ) ).
        cl_abap_unit_assert=>fail( 'Successful API status without the exact key must fail' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'TRANSPORT_ERROR:*' ).
    ENDTRY.
  ENDMETHOD.
ENDCLASS.
