
#command @ <row>, <col> SAY <sayxpr>                                    ;
                        [<sayClauses,...>]                              ;
                        MEMO <var>                                      ;
                        [<getClauses,...>]                              ;
                                                                        ;
      => @ <row>, <col> SAY <sayxpr> [<sayClauses>]                     ;
       ; @ MEMO <var> [<getClauses>]

#command @              MEMO <var>                                      ;
                        [TOP <nTop>]                                    ;
                        [LEFT <nLeft>]                                  ;
                        [BOTTOM <nBottom>]                              ;
                        [RIGHT <nRight>]                                ;
                        [BOX   <lBox>]                                  ;
                        [EDIT <lModoEdicion>]                           ;
                        [FUNC <cFuncUser>]                              ;
                        [LONG <nLongLinea>]                             ;
                        [TAB <nTab>]                                    ;
                        [ROW <nFila>]                                   ;
                        [COL <nColu>]                                   ;
                        [WROW <nFilaV>]                                 ;
                        [WCOL <nColuV>]                                 ;
                        [WHEN <when>]                                   ;
                        [VALID <valid>]                                 ;
      => AAdd(                                                          ;
           GetList,                                                     ;
           _GET_( <var>, <"var">,,<{valid}>, <{when}>)                  ;
             )                                                          ;
       ; DispMemo(<var>,<nTop>,<nLeft>,<nBottom>,<nRight>,<lBox>,       ;
                  <nLongLinea>,<nTab>)                                  ;
       ; ATail(GetList):Reader:= {||  getmemo(<var>,                    ;
                                              <nTop>,<nLeft>,           ;
                                              <nBottom>,<nRight>,       ;
                                              <lBox>,                   ;
                                              <lModoEdicion>,           ;
                                              <cFuncUser>,              ;
                                              <nLongLinea>,             ;
                                              <nTab>,                   ;
                                              <nFila>,<nColu>,          ;
                                              <nFilaV>,<nColuV>) }


#command @ <row>, <col> SAY <sayxpr>                                    ;
                        [<sayClauses,...>]                              ;
                        MENU <var>                                      ;
                        OPC <aDatos>                                    ;
                        [<getClauses,...>]                              ;
                                                                        ;
      => @ <row>, <col> SAY <sayxpr> [<sayClauses>]                     ;
       ; @ MENU <var> OPC <aDatos> [<getClauses>]

#command @              MENU <var>                                      ;
                        OPC <aDatos>                                    ;
                        [TOP <nTop>]                                    ;
                        [LEFT <nLeft>]                                  ;
                        [LONG <nLong>]                                  ;
                        [WHEN <when>]                                   ;
                        [VALID <valid>]                                 ;
      => AAdd(                                                          ;
           GetList,                                                     ;
           _GET_( <var>, <"var">,,<{valid}>, <{when}>)                  ;
             )                                                          ;
       ; DispMenu(<var>,<aDatos>,<nTop>,<nLeft>,<nLong>)                ;
       ; ATail(GetList):Reader:= {||  getmenu(<var>,<aDatos>,           ;
                                              <nTop>,<nLeft>,           ;
                                              <nLong>) }
