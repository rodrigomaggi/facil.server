
carred(.f.)

use mc index mc1 new

select mae_cli
go top
while !Eof()
   if mc->(dbSeek(mae_cli->codigo,.f.))
      if mc->nombre <> mae_cli->nombre
         ? mc->nombre,mae_cli->nombre
      endif
   endif
   dbskip()
EndDo

