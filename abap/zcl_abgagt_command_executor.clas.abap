" Coordinates command admission, execution and acquired-lock cleanup.
CLASS zcl_abgagt_command_executor DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    CONSTANTS c_default_wait TYPE i VALUE 300.
    METHODS constructor IMPORTING io_lock TYPE REF TO zif_abgagt_lock OPTIONAL.
    CLASS-METHODS validate_wait
      IMPORTING iv_value TYPE string
      RETURNING VALUE(rv_seconds) TYPE i.
    METHODS execute
      IMPORTING io_command TYPE REF TO zif_abgagt_command
                is_param TYPE data
                iv_wait_seconds TYPE i DEFAULT 300
                iv_background TYPE abap_bool DEFAULT abap_false
                iv_job_number TYPE btcjobcnt OPTIONAL
                io_status_mgr TYPE REF TO zif_abgagt_job_status_mgr OPTIONAL
      RETURNING VALUE(rv_result) TYPE string
      RAISING cx_root.
  PRIVATE SECTION.
    DATA mo_lock TYPE REF TO zif_abgagt_lock.
    METHODS report
      IMPORTING iv_job_number TYPE btcjobcnt
                io_status_mgr TYPE REF TO zif_abgagt_job_status_mgr
                iv_stage TYPE string iv_message TYPE string.
ENDCLASS.

CLASS zcl_abgagt_command_executor IMPLEMENTATION.
  METHOD constructor.
    mo_lock = COND #( WHEN io_lock IS BOUND THEN io_lock
                      ELSE NEW zcl_abgagt_lock( ) ).
  ENDMETHOD.

  METHOD validate_wait.
    IF iv_value IS INITIAL.
      rv_seconds = c_default_wait.
      RETURN.
    ENDIF.
    IF strlen( iv_value ) > 4 OR iv_value CN '0123456789'.
      RAISE EXCEPTION TYPE zcx_abgagt_lock
        EXPORTING iv_code = 'INVALID_LOCK_TIMEOUT'
                  iv_message = 'Lock wait timeout must be an integer from 1 to 3600 seconds'.
    ENDIF.
    rv_seconds = CONV i( iv_value ).
    IF rv_seconds < 1 OR rv_seconds > 3600.
      RAISE EXCEPTION TYPE zcx_abgagt_lock
        EXPORTING iv_code = 'INVALID_LOCK_TIMEOUT'
                  iv_message = 'Lock wait timeout must be an integer from 1 to 3600 seconds'.
    ENDIF.
  ENDMETHOD.

  METHOD execute.
    DATA lo_policy TYPE REF TO zif_abgagt_lockable.
    TRY.
        lo_policy ?= io_command.
      CATCH cx_sy_move_cast_error.
        rv_result = io_command->execute( is_param = is_param ).
        RETURN.
    ENDTRY.
    DATA(lv_seconds) = validate_wait( |{ iv_wait_seconds }| ).
    DATA lv_start TYPE timestampl.
    DATA lv_now TYPE timestampl.
    DATA(lv_acquired) = abap_false.
    GET TIME STAMP FIELD lv_start.
    TRY.
        DO.
          IF iv_background = abap_true.
            GET TIME STAMP FIELD lv_now.
            IF cl_abap_tstmp=>subtract( tstmp1 = lv_now tstmp2 = lv_start ) >= lv_seconds.
              EXIT.
            ENDIF.
          ENDIF.
          lv_acquired = mo_lock->acquire( ).
          IF lv_acquired = abap_true OR iv_background = abap_false.
            EXIT.
          ENDIF.
          report( iv_job_number = iv_job_number io_status_mgr = io_status_mgr
                  iv_stage = 'LOCK_WAIT'
                  iv_message = 'Waiting for another repository operation...' ).
          " No command state or mutations exist before this implicit commit.
          WAIT UP TO 1 SECONDS.
        ENDDO.
        IF lv_acquired = abap_false.
          DATA(lv_message) = COND string(
            WHEN iv_background = abap_true
            THEN |Repository busy: could not acquire the execution lock within { lv_seconds } seconds.|
            ELSE 'Repository busy: another repository operation is running.' ).
          RAISE EXCEPTION TYPE zcx_abgagt_lock
            EXPORTING iv_code = 'REPOSITORY_BUSY' iv_message = lv_message.
        ENDIF.
        report( iv_job_number = iv_job_number io_status_mgr = io_status_mgr
                iv_stage = 'EXECUTION'
                iv_message = |Repository lock acquired; starting { io_command->get_name( ) }...| ).
        rv_result = io_command->execute( is_param = is_param ).
      CATCH cx_root INTO DATA(lx_error).
        IF lv_acquired = abap_true.
          mo_lock->release( ).
        ENDIF.
        RAISE EXCEPTION lx_error.
    ENDTRY.
    mo_lock->release( ).
  ENDMETHOD.

  METHOD report.
    IF io_status_mgr IS NOT BOUND OR iv_job_number IS INITIAL.
      RETURN.
    ENDIF.
    DATA lv_timestamp TYPE timestamp.
    GET TIME STAMP FIELD lv_timestamp.
    io_status_mgr->update_status( VALUE #(
      job_number = iv_job_number status = 'running' stage = iv_stage
      message = iv_message progress = 0 updated_at = lv_timestamp ) ).
  ENDMETHOD.
ENDCLASS.
