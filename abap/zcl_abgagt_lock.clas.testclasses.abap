CLASS ltcl_standard_lock DEFINITION FINAL FOR TESTING
  DURATION MEDIUM RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS native_ownership FOR TESTING RAISING cx_root.
    METHODS lock_exists RETURNING VALUE(rv_exists) TYPE abap_bool.
ENDCLASS.

CLASS ltcl_standard_lock IMPLEMENTATION.
  METHOD native_ownership.
    DATA(lo_lock) = NEW zcl_abgagt_lock( ).
    IF lo_lock->zif_abgagt_lock~acquire( ) = abap_false.
      " A concurrent run must observe the owner's exact lock without releasing it.
      cl_abap_unit_assert=>assert_true( lock_exists( ) ).
      RETURN.
    ENDIF.
    TRY.
        cl_abap_unit_assert=>assert_true( lock_exists( ) ).
        DATA(lo_unowned) = NEW zcl_abgagt_lock( ).
        lo_unowned->zif_abgagt_lock~release( ).
        cl_abap_unit_assert=>assert_true( lock_exists( ) ).
        TRY.
            DATA(lv_nested) = lo_unowned->zif_abgagt_lock~acquire( ).
            cl_abap_unit_assert=>fail( |Nested acquire returned { lv_nested } instead of rejecting| ).
          CATCH zcx_abgagt_lock INTO DATA(lx_nested).
            cl_abap_unit_assert=>assert_equals( act = lx_nested->code exp = 'LOCK_REENTRANT' ).
        ENDTRY.
        COMMIT WORK AND WAIT.
        cl_abap_unit_assert=>assert_true( lock_exists( ) ).
        " Keep the owner alive so a parallel ABAP Unit run can prove exclusion.
        WAIT UP TO 8 SECONDS.
        cl_abap_unit_assert=>assert_true( lock_exists( ) ).
      CATCH cx_root INTO DATA(lx_error).
        lo_lock->zif_abgagt_lock~release( ).
        RAISE EXCEPTION lx_error.
    ENDTRY.
    lo_lock->zif_abgagt_lock~release( ).
    cl_abap_unit_assert=>assert_false( lock_exists( ) ).
  ENDMETHOD.

  METHOD lock_exists.
    DATA: BEGIN OF ls_key,
            tabname TYPE rstable-tabname VALUE 'ZABAPGIT',
            varkey TYPE rstable-varkey VALUE 'ABGAGT_REPOSITORY_WRITER',
          END OF ls_key.
    DATA lt_entries TYPE STANDARD TABLE OF seqg3 WITH EMPTY KEY.
    CALL FUNCTION 'ENQUEUE_READ'
      EXPORTING guname = '*' garg = CONV seqg3-garg( ls_key )
      TABLES enq = lt_entries
      EXCEPTIONS communication_failure = 1 system_failure = 2 OTHERS = 3.
    cl_abap_unit_assert=>assert_subrc( ).
    rv_exists = xsdbool( line_exists( lt_entries[ gobj = 'E_TABLE' gname = 'RSTABLE' ] ) ).
  ENDMETHOD.

ENDCLASS.
