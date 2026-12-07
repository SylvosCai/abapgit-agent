CLASS zcl_abgagt_lock DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_lock.
  PRIVATE SECTION.
    CLASS-DATA gv_held TYPE abap_bool.
    DATA mv_held TYPE abap_bool.
ENDCLASS.

CLASS zcl_abgagt_lock IMPLEMENTATION.
  METHOD zif_abgagt_lock~acquire.
    IF gv_held = abap_true.
      RAISE EXCEPTION TYPE zcx_abgagt_lock
        EXPORTING iv_code = 'LOCK_REENTRANT'
                  iv_message = 'Nested repository locking is not supported'.
    ENDIF.
    CALL FUNCTION 'ENQUEUE_E_TABLE'
      EXPORTING
        mode_rstable = 'E'
        tabname = 'ZABAPGIT'
        varkey = 'ABGAGT_REPOSITORY_WRITER'
        _scope = '1'
        _wait = abap_false
      EXCEPTIONS
        foreign_lock = 1
        system_failure = 2
        OTHERS = 3.
    CASE sy-subrc.
      WHEN 0.
        mv_held = abap_true.
        gv_held = abap_true.
        rv_acquired = abap_true.
      WHEN 1.
        rv_acquired = abap_false.
      WHEN OTHERS.
        RAISE EXCEPTION TYPE zcx_abgagt_lock
          EXPORTING iv_code = 'LOCK_SYSTEM_FAILURE'
                    iv_message = 'Repository lock service failed'.
    ENDCASE.
  ENDMETHOD.

  METHOD zif_abgagt_lock~release.
    IF mv_held = abap_false.
      RETURN.
    ENDIF.
    CALL FUNCTION 'DEQUEUE_E_TABLE'
      EXPORTING
        mode_rstable = 'E'
        tabname = 'ZABAPGIT'
        varkey = 'ABGAGT_REPOSITORY_WRITER'
        _scope = '1'
        _synchron = abap_true.
    mv_held = abap_false.
    gv_held = abap_false.
  ENDMETHOD.
ENDCLASS.
