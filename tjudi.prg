#include "print.ch"
#include "abm.ch"
REQUEST DBFNTXAX

Function tjudi()
local campos:= {},descris:= {},indices:= {}

cls

AX_SetRdd("DBFNTXAX")

Carred(.f.)

aAdd(campos,'{"NTARJ"          ,"L"  ,".F.",".F.",".T."}')
aAdd(campos,'{"TITULAR"        ,"L"  ,".F.",".F.",".T."}')
aAdd(campos,'{"NomCli(TITULAR)","L"  ,".F.",".F.",".T."}')
aAdd(campos,'{"FECDEUDA"       ,"M"  ,".T.",".T.",".F."}')
aAdd(campos,'{"DEUDANUE"       ,"M"  ,".T.",".T.",".F."}')
aAdd(campos,'{"FECJUDI"        ,"M"  ,".T.",".T.",".T."}')
aAdd(campos,'{"DEUDAJUDI"      ,"M"  ,".T.",".T.",".T."}')
aAdd(campos,'{"GASTOSJUDI"     ,"M"  ,".T.",".T.",".T."}')
aAdd(campos,'{"COBRANZA()"     ,"M"  ,".F.",".T.",".T."}')

aAdd(descris,'{"NUM. TARJETA"     ,""    ,""                  }')
aAdd(descris,'{"DOCUMENTO"        ,""    ,"99999999"          }')
aAdd(descris,'{"NOMBRE TITULAR"   ,""    ,"@S25"              }')
aAdd(descris,'{"FECHA;DEUDA"      ,""    ,""                  }')
aAdd(descris,'{"DEUDA;INIC."      ,""    ,"9999999.99"        }')
aAdd(descris,'{"FECHA;JUICIO"     ,""    ,""                  }')
aAdd(descris,'{"DEUDA;JUDICIAL"   ,""    ,"9999999.99"        }')
aAdd(descris,'{"GASTOS;JUDICIALES",""    ,"9999999.99"        }')
aAdd(descris,'{"COBRANZA"         ,""    ,"@!"        }')

aAdd(Indices,'{"DOCUMENTO  ",   "CAJ_TAR1",.F.,.F.}')

aj_tarj->(dbSetOrder(1))

ABM IN SITU ALIAS CAJ_TARJ                 ;
         CAMPOS Campos                     ;
         DESCRIP Descris                   ;
         INDICES Indices                   ;
         CONTROL {.F.,.F.,.F.,.F.}         ;
         ARRIBA 5                          ;
         DERECHA 2                         ;
         ABAJO 24                          ;
         IZQUIERDA 77                      ;
         BLOQUE {|modo,pos| xBloque(modo,pos)} ;
         TITULO "TARJETAS EN LEGALES"

CAJ_TARJ->(dbCommit())
aj_tarj->(dbSetOrder(1))
Return

Function Cobranza()
local rta:= 0,fecult:= ctod('')
aj_tarj->(dbSeek(str(caj_Tarj->titular),.f.))
while aj_tarj->(!Eof() .and. titular==caj_Tarj->titular)
   if aj_Tarj->codint==2
      rta+=aj_tarj->(haber-debe)
      fecult:= aj_tarj->fecmov
   endif
   aj_Tarj->(dbSkip())
enddo
Return str(rta,10,2)+' - '+dtoc(fecult)

Function xBloque(modo,pos)
if modo==0
   nRecu(1,1,3,50)
   @ 2,2 Say nomcli(titular)
endif
Return

Function nomcli(x)
return mae_cli->(cmpReturn(x,{|| NOMBRE},1,.f.))
