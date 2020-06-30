

//PROGRAMA PARA PONER EL ESTADO DE PROPIO en tarjetas

carred()

xred:= 1 // 1 es facil
         // 2 es credirap

/*
nUse("caj_tarj",{},.f.,.t.)
go top
While !Eof()
   caj_tarj->propio:= 'F'
   dbskip()
   work()
Enddo
caj_tarj->(nuse())
*/

nUse("caj_tarj",{"caj_tar1"},.f.,.t.)

nUse("tarjetas",{"tarjeta1","tarjeta3"},.f.,.t.)

/*
go top
While !Eof()
   tarjetas->propio:= tarjetas->(FPropio(titular))
   dbskip()
   work()
Enddo

nUse("liquida",{},.f.,.t.)
go top
While !Eof()
   liquida->propio:= liquida->(FPropio(titular))
   dbskip()
   work()
Enddo
liquida->(nuse())

nUse("auto_cup",{},.f.,.t.)
go top
While !Eof()
   tarjetas->(dbSetOrder("tarjeta3"))
   if tarjetas->(dbSeek(auto_cup->ntarj,.f.))
      tarjetas->(dbSetOrder("tarjeta1"))
      auto_cup->propio:= tarjetas->(FPropio(titular))
   else
      tarjetas->(dbSetOrder("tarjeta1"))
      auto_cup->propio:= 'F'
   endif
   dbskip()
   work()
Enddo
auto_cup->(nuse())
*/

nUse("debitos",{},.f.,.t.)
go top
While !Eof()
   debitos->propio:= debitos->(FPropio(titular))
   dbskip()
   work()
Enddo
debitos->(nuse())

return

nUse("cta_tarj",{},.f.,.t.)
go top
While !Eof()
   cta_tarj->propio:= cta_tarj->(FPropio(titular))
   dbskip()
   work()
Enddo
cta_tarj->(nuse())

nUse("aj_tarj",{},.f.,.t.)
go top
While !Eof()
   aj_tarj->propio:= 'F'
   dbskip()
   work()
Enddo
aj_tarj->(nuse())

nUse("tarjhist",{},.f.,.t.)
go top
While !Eof()
   tarjhist->propio:= tarjhist->(FPropio(titular))
   dbskip()
   work()
Enddo
tarjhist->(nuse())

nUse("cupones",{},.f.,.t.)
go top
While !Eof()
   cupones->propio:= cupones->(FPropio(titular))
   dbskip()
   work()
Enddo
cupones->(nuse())

nUse("cup_item",{},.f.,.t.)
go top
While !Eof()
   cup_item->propio:= cup_item->(FPropio(titular))
   dbskip()
   work()
Enddo
cup_item->(nuse())

Return

Function nTarj(tit)
local rn:= tarjetas->(recno())
local rta:= ''
tarjetas->(dbSeek(tit,.f.))
While tarjetas->(!eof() .and. titular==tit)
   if tarjetas->dni==tit
      rta:= tarjetas->ntarj
      exit
   endif
   tarjetas->(dbSkip())
enddo
tarjetas->(dbGoto(rn))
return rta

Function FPropio(tit)
local rta:= 'F'
xtarj:= nTarj(tit)
if xtarj='02-50-' .or. xtarj='03-50-'
   //tarjetas 02-50
   //ver si la tarjeta esta en legales o no
   caj_tarj->(dbSeek(tit+1,.t.))
   caj_tarj->(dbSkip(-1))
   if CAJ_Tarj->titular==tit
      if caj_tarj->ntarj==xTarj
         //tarjeta 02-50- en legales
         rta:= 'F'
      else
         //tarjeta 02-50 que estuvo en legales y ahora esta activa
         if xred==1
            rta:= 'N'
         else
            rta:= 'S'
         endif
      endif
   else
      //tarjeta 02-50- activa
      if xred==1
         rta:= 'N'
      else
         rta:= 'S'
      endif
   endif
else
   if caj_tarj->(dbSeek(tit,.f.))
      rta:= 'F'
   else
      if xred==1
         rta:= 'N'
      else
         rta:= 'S'
      endif
   endif
endif
Return rta

