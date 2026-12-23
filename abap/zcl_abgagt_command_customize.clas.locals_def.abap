" Injection code compiles in production scope, before the test class definition.
CLASS lcl_customize_test_state DEFINITION FINAL.
  PUBLIC SECTION.
    CLASS-DATA cross_mode TYPE t000-ccnocliind.
    CLASS-DATA system_mode TYPE tadir-edtflag.
ENDCLASS.
