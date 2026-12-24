"* Local tests for metadata inspection and direct same-ID recovery.
CLASS ltcl_operation DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    CONSTANTS gc_id TYPE string VALUE '8ce3444a-0207-4b38-985f-04c22db1f133'.
    DATA mo_service TYPE REF TO zif_abgagt_recovery_service.
    DATA mo_command TYPE REF TO zif_abgagt_command.
    METHODS setup.
    METHODS assert_invalid IMPORTING iv_json TYPE string.
    METHODS parse_list FOR TESTING RAISING zcx_abapgit_exception.
    METHODS reject_list FOR TESTING.
    METHODS list_dispatch FOR TESTING.
    METHODS parse_show FOR TESTING RAISING zcx_abapgit_exception.
    METHODS parse_recover FOR TESTING RAISING zcx_abapgit_exception.
    METHODS reject_workflow FOR TESTING.
    METHODS reject_members FOR TESTING.
    METHODS reject_types FOR TESTING.
    METHODS reject_selection FOR TESTING.
    METHODS cleanup_default FOR TESTING RAISING zcx_abapgit_exception.
    METHODS cleanup_execute FOR TESTING RAISING zcx_abapgit_exception.
    METHODS show_dispatch FOR TESTING.
    METHODS recover_dispatch FOR TESTING.
    METHODS recover_conflict FOR TESTING.
    METHODS cleanup_dispatch FOR TESTING.
    METHODS receipt_contract FOR TESTING RAISING zcx_abapgit_exception.
    METHODS description_contract FOR TESTING RAISING zcx_abapgit_exception.
ENDCLASS.
CLASS ltcl_operation IMPLEMENTATION.
  METHOD setup.
    mo_service ?= cl_abap_testdouble=>create( 'ZIF_ABGAGT_RECOVERY_SERVICE' ).
    mo_command = NEW zcl_abgagt_command_operation( mo_service ).
  ENDMETHOD.
  METHOD assert_invalid.
    TRY.
        zcl_abgagt_command_operation=>parse_params( iv_json ).
        cl_abap_unit_assert=>fail( 'Invalid request accepted' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_true( xsdbool( lx_error->get_text( ) CS 'INVALID_REQUEST' ) ).
    ENDTRY.
  ENDMETHOD.
  METHOD parse_list.
    DATA(ls_params) = zcl_abgagt_command_operation=>parse_params( '{"action":"list","object_type":"tabu"}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_params-object_type exp = 'TABU' ).
    cl_abap_unit_assert=>assert_initial( ls_params-object_name ).
    cl_abap_unit_assert=>assert_equals( act = ls_params-limit exp = 20 ).
    ls_params = zcl_abgagt_command_operation=>parse_params( '{"action":"list","object_name":"z_cfg"}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_params-object_name exp = 'Z_CFG' ).
    ls_params = zcl_abgagt_command_operation=>parse_params( '{"action":"list","object_type":"TABU","object_name":"Z_CFG","limit":1,"before_id":"' && to_upper( gc_id ) && '"}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_params-before_id exp = gc_id ).
  ENDMETHOD.
  METHOD reject_list.
    DATA(lt_invalid) = VALUE string_table( ( `{"action":"list"}` ) ( `{"action":"list","table_name":"ZCFG"}` )
      ( `{"action":"list","object_type":"TABLE"}` ) ( `{"action":"list","object_type":"","object_name":"ZCFG"}` )
      ( `{"action":"list","object_type":"TABU","object_name":""}` ) ( `{"action":"list","object_name":"ZCFG","limit":0}` )
      ( `{"action":"list","object_name":"ZCFG","limit":101}` ) ( `{"action":"list","object_name":"ZCFG","limit":1.5}` )
      ( `{"action":"list","object_name":"ZCFG","limit":"1"}` ) ( `{"action":"list","object_name":"ZCFG","before_id":""}` ) ).
    LOOP AT lt_invalid INTO DATA(lv_json).
      assert_invalid( lv_json ).
    ENDLOOP.
  ENDMETHOD.
  METHOD list_dispatch.
    DATA(ls_expected) = VALUE zif_abgagt_recovery_service=>ty_history_result( success = abap_true object_type = 'TABU'
      items = VALUE #( ( operation_id = gc_id object_type = 'TABU' object_name = 'ZCFG' description = 'Change' item_count = 1 status = 'APPLIED' ) ) ).
    cl_abap_testdouble=>configure_call( mo_service )->returning( ls_expected ).
    mo_service->list( iv_object_type = 'TABU' iv_object_name = `` iv_limit = 20 iv_before_id = `` ).
    DATA(lv_json) = mo_command->execute( VALUE zcl_abgagt_command_operation=>ty_params( action = 'list' object_type = 'TABU' ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'Change' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS 'payload' OR lv_json CS 'preview' ) ).
    cl_abap_testdouble=>verify_expectations( mo_service ).
  ENDMETHOD.
  METHOD parse_show.
    DATA(ls_params) = zcl_abgagt_command_operation=>parse_params( '{"action":"show","operation_id":"' && to_upper( gc_id ) && '","include_preview":true}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_params-operation_id exp = gc_id ).
    cl_abap_unit_assert=>assert_true( ls_params-include_preview ).
  ENDMETHOD.
  METHOD parse_recover.
    DATA(ls_params) = zcl_abgagt_command_operation=>parse_params( '{"action":"recover","operation_id":"' && gc_id && '","item_ids":["01","item-02"],"no_transport":true}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_params-item_ids exp = VALUE zif_abgagt_recoverable=>ty_item_ids( ( `01` ) ( `item-02` ) ) ).
    cl_abap_unit_assert=>assert_true( ls_params-no_transport ).
  ENDMETHOD.
  METHOD reject_workflow.
    assert_invalid( '{"action":"commit","operation_id":"' && gc_id && '"}' ).
    assert_invalid( '{"action":"prepare_restore","source_operation_id":"' && gc_id && '"}' ).
    assert_invalid( '{"action":"restore","operation_id":"' && gc_id && '"}' ).
    assert_invalid( '{"action":"recover","operation_id":"' && gc_id && '","reviewed":true}' ).
    assert_invalid( '{"action":"recover","operation_id":"' && gc_id && '","notes":"New proposal"}' ).
    assert_invalid( '{"action":"approve"}' ).
  ENDMETHOD.
  METHOD reject_members.
    assert_invalid( '{"action":"housekeeping","dry_run":true,"dry_run":false}' ).
    assert_invalid( '{"action":"housekeeping","transport":"DEVK900001"}' ).
    assert_invalid( '{"action":"show","operation_id":"' && gc_id && '","transport":"DEVK900001"}' ).
    assert_invalid( '{"action":"recover","operation_id":"' && gc_id && '","transport":"DEVK900001","no_transport":true}' ).
  ENDMETHOD.
  METHOD reject_types.
    assert_invalid( '{"action":"housekeeping","dry_run":"false"}' ).
    assert_invalid( '{"action":"housekeeping","dry_run":null}' ).
    assert_invalid( '[]' ).
    assert_invalid( 'null' ).
    assert_invalid( '{"action":{}}' ).
    assert_invalid( '{"action":"housekeeping"' ).
  ENDMETHOD.
  METHOD reject_selection.
    DATA(lt_invalid) = VALUE string_table( ( `[]` ) ( `["01","01"]` ) ( `[1]` ) ( `[""]` ) ( `[" "]` ) ( `["item\u001f"]` ) ( `["item\u007f"]` ) ).
    LOOP AT lt_invalid INTO DATA(lv_items).
      assert_invalid( '{"action":"recover","operation_id":"' && gc_id && '","item_ids":' && lv_items && '}' ).
    ENDLOOP.
  ENDMETHOD.
  METHOD cleanup_default.
    DATA(ls_params) = zcl_abgagt_command_operation=>parse_params( '{"action":"housekeeping"}' ).
    cl_abap_unit_assert=>assert_true( ls_params-dry_run ).
  ENDMETHOD.
  METHOD cleanup_execute.
    DATA(ls_params) = zcl_abgagt_command_operation=>parse_params( '{"action":"housekeeping","dry_run":false}' ).
    cl_abap_unit_assert=>assert_false( ls_params-dry_run ).
  ENDMETHOD.
  METHOD show_dispatch.
    DATA(ls_expected) = VALUE zif_abgagt_recovery_service=>ty_result( success = abap_true operation_id = gc_id status = 'APPLIED' item_count = 1 ).
    cl_abap_testdouble=>configure_call( mo_service )->returning( ls_expected ).
    mo_service->get_status( iv_operation_id = gc_id iv_with_preview = abap_true ).
    DATA(lv_json) = mo_command->execute( VALUE zcl_abgagt_command_operation=>ty_params( action = 'show' operation_id = gc_id include_preview = abap_true ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'APPLIED' ) ).
    cl_abap_testdouble=>verify_expectations( mo_service ).
  ENDMETHOD.
  METHOD recover_dispatch.
    DATA: BEGIN OF ls_settings, transport TYPE string, no_transport TYPE abap_bool, END OF ls_settings.
    ls_settings-no_transport = abap_true.
    DATA(ls_expected) = VALUE zif_abgagt_recovery_service=>ty_result( success = abap_true operation_id = gc_id status = 'RECOVERED'
      recovered_item_ids = VALUE #( ( `01` ) ) item_count = 1 ).
    cl_abap_testdouble=>configure_call( mo_service )->returning( ls_expected ).
    mo_service->recover( iv_operation_id = gc_id it_item_ids = VALUE #( ( `01` ) ) iv_request_json = /ui2/cl_json=>serialize( data = ls_settings pretty_name = /ui2/cl_json=>pretty_mode-low_case ) ).
    DATA(lv_json) = mo_command->execute( VALUE zcl_abgagt_command_operation=>ty_params( action = 'recover' operation_id = gc_id item_ids = VALUE #( ( `01` ) ) no_transport = abap_true ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'RECOVERED' AND lv_json CS gc_id ) ).
    cl_abap_testdouble=>verify_expectations( mo_service ).
  ENDMETHOD.
  METHOD recover_conflict.
    DATA: BEGIN OF ls_settings, transport TYPE string, no_transport TYPE abap_bool, END OF ls_settings.
    ls_settings-no_transport = abap_true.
    cl_abap_testdouble=>configure_call( mo_service )->returning( VALUE zif_abgagt_recovery_service=>ty_result( code = 'RECOVERY_CONFLICT' error = 'Changed' operation_id = gc_id ) ).
    mo_service->recover( iv_operation_id = gc_id it_item_ids = VALUE zif_abgagt_recoverable=>ty_item_ids( ) iv_request_json = /ui2/cl_json=>serialize( data = ls_settings pretty_name = /ui2/cl_json=>pretty_mode-low_case ) ).
    DATA(lv_json) = mo_command->execute( VALUE zcl_abgagt_command_operation=>ty_params( action = 'recover' operation_id = gc_id no_transport = abap_true ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS 'RECOVERY_CONFLICT' ) ).
  ENDMETHOD.
  METHOD cleanup_dispatch.
    cl_abap_testdouble=>configure_call( mo_service )->returning( VALUE zif_abgagt_recovery_service=>ty_housekeeping_result( success = abap_true dry_run = abap_false purged = 2 ) ).
    mo_service->housekeeping( abap_false ).
    DATA(lv_json) = mo_command->execute( VALUE zcl_abgagt_command_operation=>ty_params( action = 'housekeeping' dry_run = abap_false ) ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS '"purged":2' ) ).
  ENDMETHOD.
  METHOD receipt_contract.
    DATA(ls_result) = VALUE zif_abgagt_recovery_service=>ty_result( success = abap_true status = 'APPLIED' item_count = 1 item_ids = VALUE #( ( `01` ) ) receipt_json = '{"affected_items":1}' ).
    DATA(lv_json) = zcl_abgagt_command_operation=>serialize_result( is_result = ls_result iv_with_preview = abap_false ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS '"receipt":{"affected_items":1}' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS 'receipt_json' OR lv_json CS 'approval' OR lv_json CS 'preview' ) ).
  ENDMETHOD.
  METHOD description_contract.
    DATA(ls_result) = VALUE zif_abgagt_recovery_service=>ty_result( success = abap_true description = 'Reason' ).
    DATA(lv_json) = zcl_abgagt_command_operation=>serialize_result( is_result = ls_result iv_with_preview = abap_false ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS '"description":"Reason"' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"notes"' ) ).
    lv_json = zcl_abgagt_command_operation=>serialize_result( is_result = ls_result iv_with_preview = abap_true ).
    cl_abap_unit_assert=>assert_true( xsdbool( lv_json CS '"description":"Reason"' ) ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"notes"' ) ).
  ENDMETHOD.
ENDCLASS.
