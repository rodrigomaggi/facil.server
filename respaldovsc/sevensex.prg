#include "print.ch"
carred(.f.)

startprn(,1)
select moroso
go top
while !Eof()
   if adh=="1349"
      if !mae_cli->(dbSeek(val(moroso->doc),.f.))
         ? doc,cred,ape,'No registrado como cliente de fama y en seven por fama'
      else
         if empty(mae_cli->sexo) .or. empty(mae_cli->tipodoc)
            ? doc,cred,ape,'No tiene el sexo y/o el tipo de documento registrado'
         endif
      endif
   endif
   dbSkip()
   work()
EndDo
eject
endPrn()
return
