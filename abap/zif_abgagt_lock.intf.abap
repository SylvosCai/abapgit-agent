INTERFACE zif_abgagt_lock PUBLIC.
  METHODS acquire RETURNING VALUE(rv_acquired) TYPE abap_bool
    RAISING cx_root.
  METHODS release.
ENDINTERFACE.
