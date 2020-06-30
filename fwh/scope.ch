#command CLEAR SCOPE                                                       ;
      => AX_ClrScope( 0 )                                                  ;
       ; AX_ClrScope( 1 )

#xcommand SET SCOPETOP TO <value>                                          ;
      => AX_SetScope( 0, <value> )

#xcommand SET SCOPETOP TO                                                  ;
      => AX_ClrScope( 0 )

#xcommand SET SCOPEBOTTOM TO <value>                                       ;
      => AX_SetScope( 1, <value> )

#xcommand SET SCOPEBOTTOM TO                                               ;
      => AX_ClrScope( 1 )

#command SET SCOPE TO                                                      ;
      => AX_ClrScope( 0 )                                                  ;
       ; AX_ClrScope( 1 )

#command SET SCOPE TO <value>                                              ;
      => AX_SetScope( 0, <value> )                                         ;
       ; AX_SetScope( 1, <value> )
