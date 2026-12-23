" Injection code is compiled before the test class definition.
CLASS lcl_recovery_test_state DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-DATA now TYPE timestampl.
    CLASS-DATA allow_admin TYPE abap_bool.
ENDCLASS.
