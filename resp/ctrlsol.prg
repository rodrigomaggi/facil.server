#include "print.ch"

procedure main()

carred(.f.)
startprn(,1)
select st1
dbGotop()
While !Eof()
   vtarj:= {}
   xtitular:= st1->titular
   if verSolTarj(xtitular,@vtarj)
      for i:= 1 to len(vTarj)
         if vTarj[i,4]==2
	    sol_tarj->(dbgoto(vTarj[i,5]))
	    if sol_tarj->fecha<ctod("20/02/2006")
               ? vTarj[i,1],vTarj[i,2],vTarj[i,3],stcodtar(vTarj[i,4])
	    endif
         endif
      endfor
   endif
   select st1
   dbSkip()
enddo
eject
endprn()
return

Function verSolTarj(xdni,vTarj)
local rta:= .f.
local aTarj:= {}
local xpos
local i
sol_tarj->(dbSetOrder(3))
if sol_tarj->(dbSeek(xdni,.f.))
   while sol_tarj->(!Eof() .and. titular==xdni)
       xpos:= aScan(aTarj,{|x| x[1]==sol_tarj->nsolic .and. x[2]==sol_tarj->ntarj .and. x[3]==sol_tarj->venc})
       if xpos==0
          //                                                          solicitud
          //                                                          pedido a boretini
          //                                                          recibida de boretini
          //                                                          enviada por correo
          //
          aAdd(aTarj,{sol_tarj->nsolic,sol_tarj->ntarj,sol_tarj->venc,sol_tarj->codint,sol_tarj->(recno())})
       else
          if aTarj[xpos,5]<sol_tarj->(recno())
             aTarj[xpos,5]:= sol_tarj->(recno())
             aTarj[xpos,4]:= sol_tarj->codint
          endif
       endif
       sol_tarj->(dbskip())
   enddo
   xpv:= .t.
   for i:= 1 to len(aTarj)
      if Str(aTarj[i,4],2)$" 1^ 2^ 3^ 4^ 5^ 6^10^"
         if !(tarjetas->(cmpreturn(aTarj[i,2],,3,.f.)) .and. lstday(tarjetas->venc)==lstday(aTarj[i,3]))
            rta:= .t.
         endif
      endif
   endfor
endif
sol_tarj->(dbSetOrder(4))
//orden por adicional
if sol_tarj->(dbSeek(xdni,.f.))
   while sol_tarj->(!Eof() .and. adicional==xdni)
       xpos:= aScan(aTarj,{|x| x[1]==sol_tarj->nsolic .and. x[2]==sol_tarj->ntarj .and. x[3]==sol_tarj->venc})
       if xpos==0
          //                                                          solicitud
          //                                                          pedido a boretini
          //                                                          recibida de boretini
          //                                                          enviada por correo
          //
          aAdd(aTarj,{sol_tarj->nsolic,sol_tarj->ntarj,sol_tarj->venc,sol_tarj->codint,sol_tarj->(recno())})
       else
          if aTarj[xpos,5]<sol_tarj->(recno())
             aTarj[xpos,5]:= sol_tarj->(recno())
             aTarj[xpos,4]:= sol_tarj->codint
          endif
       endif
       sol_tarj->(dbskip())
   enddo
   xpv:= .t.
   for i:= 1 to len(aTarj)
      if Str(aTarj[i,4],2)$" 1^ 2^ 3^ 4^ 5^ 6^10^"
         if !(tarjetas->(cmpreturn(aTarj[i,2],,3,.f.)) .and. lstday(tarjetas->venc)==lstday(aTarj[i,3]))
            rta:= .t.
         endif
      endif
   endfor
endif
sol_tarj->(dbSetorder(1))
vTarj:= aTarj
return rta

Function stcodtar(x)
rta:={"SOLICITUD DE TARJETA ",;
      "PEDIDO DE IMPRESION  ",;
      "RECEPCION DE PLASTICO",;
      "ENVIO POR CORREO     ",;
      "RECEPCION DE ENVIO   ",;
      "ENVIO DEVUELTO       ",;
      "ACTIVACION DE TARJETA",;
      "EXTRAVIO             ",;
      "RENOVACION           ",;
      "SOL.DE TARJ.ADICIONAL"}
return rta[x]
