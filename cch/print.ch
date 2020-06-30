
#command ? [<List1> [, <Listn>]]                                           ;
                                => pr(Nil,.T.,"")                          ;
                                [; pr( <List1>,.F.,"" )]                   ;
                                [; pr( <Listn>,.F.," " )]

#command ?? [<List1> [, <Listn>]]                                       ;
                                => pr(Nil,.F.,"")                       ;
                                [; pr( <List1>,.F.,""  )]               ;
                                [; pr( <Listn>,.F.," " )]
***
*  @..SAY
*

#command @ <row>, <col> SAY <xpr>                                       ;
                        [PICTURE <pic>]                                 ;
                        [COLOR <color>]                                 ;
                                                                        ;
      => nSayP( <row>, <col>, <xpr>, <pic> [, <color>] )


#command @ <row>, <col> SAY <xpr>                                       ;
                        [COLOR <color>]                                 ;
                                                                        ;
      => nSay( <row>, <col>, <xpr> [, <color>] )

#command EJECT => Eject()
