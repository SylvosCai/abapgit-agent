CLASS lcl_lock DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_lock.
    DATA acquired TYPE abap_bool VALUE abap_true.
    DATA calls TYPE i.
    DATA releases TYPE i.
    DATA fail TYPE abap_bool.
    DATA busy_calls TYPE i.
ENDCLASS.
CLASS lcl_lock IMPLEMENTATION.
  METHOD zif_abgagt_lock~acquire.
    calls += 1.
    IF fail = abap_true.
      RAISE EXCEPTION TYPE zcx_abgagt_lock
        EXPORTING iv_code = 'LOCK_SYSTEM_FAILURE' iv_message = 'Unavailable'.
    ENDIF.
    IF busy_calls > 0.
      busy_calls -= 1.
      RETURN.
    ENDIF.
    rv_acquired = acquired.
  ENDMETHOD.
  METHOD zif_abgagt_lock~release.
    releases += 1.
  ENDMETHOD.
ENDCLASS.

CLASS lcl_plain DEFINITION.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_command.
    DATA calls TYPE i.
    DATA fail TYPE abap_bool.
ENDCLASS.
CLASS lcl_plain IMPLEMENTATION.
  METHOD zif_abgagt_command~get_name.
    rv_name = 'TEST'.
  ENDMETHOD.
  METHOD zif_abgagt_command~execute.
    calls += 1.
    IF fail = abap_true.
      RAISE EXCEPTION TYPE zcx_abgagt_lock
        EXPORTING iv_code = 'TEST_FAILURE' iv_message = 'Command failed'.
    ENDIF.
    rv_result = '{"success":false,"conflict":true}'.
  ENDMETHOD.
ENDCLASS.
CLASS lcl_protected DEFINITION INHERITING FROM lcl_plain FINAL.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_lockable.
ENDCLASS.
CLASS lcl_protected IMPLEMENTATION.
ENDCLASS.

CLASS ltcl_command_executor DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS unlocked FOR TESTING RAISING cx_root.
    METHODS default_nongated FOR TESTING RAISING cx_root.
    METHODS releases_on_return FOR TESTING RAISING cx_root.
    METHODS releases_on_error FOR TESTING RAISING cx_root.
    METHODS busy_skips_command FOR TESTING RAISING cx_root.
    METHODS system_error FOR TESTING RAISING cx_root.
    METHODS timeout_validation FOR TESTING.
    METHODS background_retry FOR TESTING RAISING cx_root.
    METHODS background_timeout FOR TESTING RAISING cx_root.
ENDCLASS.
CLASS ltcl_command_executor IMPLEMENTATION.
  METHOD default_nongated.
    DATA(lo_command) = NEW lcl_plain( ).
    DATA(lo_executor) = NEW zcl_abgagt_command_executor( ).
    DATA(lv_result) = lo_executor->execute( io_command = lo_command is_param = '' ).
    cl_abap_unit_assert=>assert_equals( act = lv_result exp = '{"success":false,"conflict":true}' ).
    lv_result = lo_executor->execute(
      io_command = lo_command is_param = '' iv_background = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = lv_result exp = '{"success":false,"conflict":true}' ).
    cl_abap_unit_assert=>assert_equals( act = lo_command->calls exp = 2 ).
  ENDMETHOD.
  METHOD unlocked.
    DATA(lo_lock) = NEW lcl_lock( ).
    DATA(lo_command) = NEW lcl_plain( ).
    DATA(lv_result) = NEW zcl_abgagt_command_executor( lo_lock )->execute(
      io_command = lo_command is_param = '' ).
    cl_abap_unit_assert=>assert_not_initial( lv_result ).
    cl_abap_unit_assert=>assert_equals( act = lo_lock->calls exp = 0 ).
    cl_abap_unit_assert=>assert_equals( act = lo_command->calls exp = 1 ).
  ENDMETHOD.
  METHOD releases_on_return.
    DATA(lo_lock) = NEW lcl_lock( ).
    DATA(lo_command) = NEW lcl_protected( ).
    DATA(lv_result) = NEW zcl_abgagt_command_executor( lo_lock )->execute(
      io_command = lo_command is_param = '' ).
    cl_abap_unit_assert=>assert_equals( act = lv_result exp = '{"success":false,"conflict":true}' ).
    cl_abap_unit_assert=>assert_equals( act = lo_lock->calls exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lo_lock->releases exp = 1 ).
  ENDMETHOD.
  METHOD releases_on_error.
    DATA(lo_lock) = NEW lcl_lock( ).
    DATA(lo_command) = NEW lcl_protected( ).
    lo_command->fail = abap_true.
    TRY.
        DATA(lv_result) = NEW zcl_abgagt_command_executor( lo_lock )->execute(
          io_command = lo_command is_param = '' ).
        cl_abap_unit_assert=>fail( |Expected command failure, got { lv_result }| ).
      CATCH zcx_abgagt_lock INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_equals( act = lx_error->code exp = 'TEST_FAILURE' ).
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( act = lo_lock->releases exp = 1 ).
  ENDMETHOD.
  METHOD busy_skips_command.
    DATA(lo_lock) = NEW lcl_lock( ).
    lo_lock->acquired = abap_false.
    DATA(lo_command) = NEW lcl_protected( ).
    TRY.
        DATA(lv_result) = NEW zcl_abgagt_command_executor( lo_lock )->execute(
          io_command = lo_command is_param = '' ).
        cl_abap_unit_assert=>fail( |Expected busy failure, got { lv_result }| ).
      CATCH zcx_abgagt_lock INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_equals( act = lx_error->code exp = 'REPOSITORY_BUSY' ).
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( act = lo_command->calls exp = 0 ).
    cl_abap_unit_assert=>assert_equals( act = lo_lock->releases exp = 0 ).
  ENDMETHOD.
  METHOD system_error.
    DATA(lo_lock) = NEW lcl_lock( ).
    lo_lock->fail = abap_true.
    DATA(lo_command) = NEW lcl_protected( ).
    TRY.
        DATA(lv_result) = NEW zcl_abgagt_command_executor( lo_lock )->execute(
          io_command = lo_command is_param = '' iv_background = abap_true ).
        cl_abap_unit_assert=>fail( |Expected infrastructure failure, got { lv_result }| ).
      CATCH zcx_abgagt_lock INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_equals( act = lx_error->code exp = 'LOCK_SYSTEM_FAILURE' ).
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( act = lo_lock->calls exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lo_command->calls exp = 0 ).
    cl_abap_unit_assert=>assert_equals( act = lo_lock->releases exp = 0 ).
  ENDMETHOD.
  METHOD background_retry.
    DATA(lo_lock) = NEW lcl_lock( ).
    lo_lock->busy_calls = 1.
    DATA(lo_command) = NEW lcl_protected( ).
    DATA(lv_result) = NEW zcl_abgagt_command_executor( lo_lock )->execute(
      io_command = lo_command is_param = ''
      iv_background = abap_true iv_wait_seconds = 5 ).
    cl_abap_unit_assert=>assert_not_initial( lv_result ).
    cl_abap_unit_assert=>assert_equals( act = lo_lock->calls exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = lo_lock->releases exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lo_command->calls exp = 1 ).
  ENDMETHOD.
  METHOD background_timeout.
    DATA(lo_lock) = NEW lcl_lock( ).
    lo_lock->acquired = abap_false.
    DATA(lo_command) = NEW lcl_protected( ).
    TRY.
        DATA(lv_result) = NEW zcl_abgagt_command_executor( lo_lock )->execute(
          io_command = lo_command is_param = ''
          iv_background = abap_true iv_wait_seconds = 1 ).
        cl_abap_unit_assert=>fail( |Expected timeout, got { lv_result }| ).
      CATCH zcx_abgagt_lock INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_equals( act = lx_error->code exp = 'REPOSITORY_BUSY' ).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = '*within 1 seconds*' ).
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( act = lo_command->calls exp = 0 ).
    cl_abap_unit_assert=>assert_equals( act = lo_lock->releases exp = 0 ).
  ENDMETHOD.
  METHOD timeout_validation.
    cl_abap_unit_assert=>assert_equals( act = zcl_abgagt_command_executor=>validate_wait( '' ) exp = 300 ).
    cl_abap_unit_assert=>assert_equals( act = zcl_abgagt_command_executor=>validate_wait( '3600' ) exp = 3600 ).
    DATA(lt_invalid) = VALUE string_table( ( `0` ) ( `3601` ) ( `-1` ) ( `1.5` ) ( `abc` ) ).
    LOOP AT lt_invalid INTO DATA(lv_invalid).
      TRY.
          DATA(lv_seconds) = zcl_abgagt_command_executor=>validate_wait( lv_invalid ).
          cl_abap_unit_assert=>fail( |Accepted invalid timeout { lv_invalid } as { lv_seconds }| ).
        CATCH zcx_abgagt_lock INTO DATA(lx_error).
          cl_abap_unit_assert=>assert_equals( act = lx_error->code exp = 'INVALID_LOCK_TIMEOUT' ).
      ENDTRY.
    ENDLOOP.
  ENDMETHOD.
ENDCLASS.
