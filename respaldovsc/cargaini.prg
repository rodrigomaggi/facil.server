

carred(.f.)

While .t.
   @ 5,5 Say "TITULAR..:" Get xTitu Picture "99999999"
   @ 6,5 Say "ADICIONAL:" Get xAdic Picture "99999999"
   @ 7,5 Say "SOLICITUD:" Get xSolic Picture "9999999999" valid xSolic>0 .or. xSolic==-1
   @ 8,5 Say "FECHA SOL:" Get xFecha valid !Empty(xFecha)
   @ 8,5 Say "PLASTICO EN FACIL:" Get xPlas Picture "!" valid xPlas$"SN"
   @ 9,5 Say "TARJETA ACTIVADA:" Get xActi Picture "!" valid xActi$"SN" when xPlas=="N"
   @10,5 Say "TARJETA:" Get xTarj Picture "99-99-99999999-99" valid valitarj(xTarj,xTitu,xAdic) when whentarj(@xTarj,xTitu,xAdic)
   @11,5 Say "VENCIM.:" Get xVenc Picture "99/9999" valid !empty(ctod("01/"+xvenc))
   READ
   if lastkey()==27
      exit
   endif
   if xAdic==0
      //titular
      sol_tarj->(ndbAppend())
      sol_tarj->nproceso:= -1
      sol_tarj->nsolic:= xSolic
      sol_tarj->titular:= xTitu
      sol_tarj->fecha:= xFecha
      sol_tarj->codint:= 1
      sol_tarj->ntarj:= xtarj
      sol_tarj->venc:= lstday(ctod("01/"+xvenc))
      sol_tarj->(ndbAppend())
      sol_tarj->nproceso:= -1
      sol_tarj->nsolic:= xSolic
      sol_tarj->titular:= xTitu
      sol_tarj->fecha:= xFecha
      sol_tarj->codint:= 2
      sol_tarj->ntarj:= xtarj
      sol_tarj->venc:= lstday(ctod("01/"+xvenc))
      sol_tarj->(ndbAppend())
      sol_tarj->nproceso:= -1
      sol_tarj->nsolic:= xSolic
      sol_tarj->titular:= xTitu
      sol_tarj->fecha:= xFecha
      sol_tarj->codint:= 3
      sol_tarj->ntarj:= xtarj
      sol_tarj->venc:= lstday(ctod("01/"+xvenc))
      if xPlas=="N"
         //plastico entregado
         if xActi=="S"
            //tarjeta entregada y activada
            sol_tarj->(ndbAppend())
            sol_tarj->nproceso:= -1
            sol_tarj->nsolic:= xSolic
            sol_tarj->titular:= xTitu
            sol_tarj->fecha:= xFecha
            sol_tarj->codint:= 7
            sol_tarj->ntarj:= xtarj
            sol_tarj->venc:= lstday(ctod("01/"+xvenc))
         else
            //tarjeta entregada y no activada enviada por correo
            sol_tarj->(ndbAppend())
            sol_tarj->nproceso:= -1
            sol_tarj->nsolic:= xSolic
            sol_tarj->titular:= xTitu
            sol_tarj->fecha:= xFecha
            sol_tarj->codint:= 4
            sol_tarj->ntarj:= xtarj
            sol_tarj->venc:= lstday(ctod("01/"+xvenc))
         endif
      endif
   else
      //adicional
      sol_tarj->(ndbAppend())
      sol_tarj->nproceso:= -1
      sol_tarj->nsolic:= xSolic
      sol_tarj->titular:= xTitu
      sol_tarj->adicional:= xAdic
      sol_tarj->fecha:= xFecha
      sol_tarj->codint:= 10
      sol_tarj->ntarj:= xtarj
      sol_tarj->venc:= lstday(ctod("01/"+xvenc))
      sol_tarj->(ndbAppend())
      sol_tarj->nproceso:= -1
      sol_tarj->nsolic:= xSolic
      sol_tarj->titular:= xTitu
      sol_tarj->adicional:= xAdic
      sol_tarj->fecha:= xFecha
      sol_tarj->codint:= 2
      sol_tarj->ntarj:= xtarj
      sol_tarj->venc:= lstday(ctod("01/"+xvenc))
      sol_tarj->(ndbAppend())
      sol_tarj->nproceso:= -1
      sol_tarj->nsolic:= xSolic
      sol_tarj->titular:= xTitu
      sol_tarj->adicional:= xAdic
      sol_tarj->fecha:= xFecha
      sol_tarj->codint:= 3
      sol_tarj->ntarj:= xtarj
      sol_tarj->venc:= lstday(ctod("01/"+xvenc))
      if xPlas=="N"
         //plastico entregado
         if xActi=="S"
            //tarjeta entregada y activada
            sol_tarj->(ndbAppend())
            sol_tarj->nproceso:= -1
            sol_tarj->nsolic:= xSolic
            sol_tarj->titular:= xTitu
            sol_tarj->adicional:= xAdic
            sol_tarj->fecha:= xFecha
            sol_tarj->codint:= 7
            sol_tarj->ntarj:= xtarj
            sol_tarj->venc:= lstday(ctod("01/"+xvenc))
         else
            //tarjeta entregada y no activada enviada por correo
            sol_tarj->(ndbAppend())
            sol_tarj->nproceso:= -1
            sol_tarj->nsolic:= xSolic
            sol_tarj->titular:= xTitu
            sol_tarj->adicional:= xAdic
            sol_tarj->fecha:= xFecha
            sol_tarj->codint:= 4
            sol_tarj->ntarj:= xtarj
            sol_tarj->venc:= lstday(ctod("01/"+xvenc))
         endif
         endif
   endif

enddo



Function valitarj(xTarj,xTitu,xAdic)
if val(substr(xTarj,7,8))<>xtitu
   return .f.
endif
if left(xtarj,2)<>"10"
   return .f.
endif
if xadic==0
   if val(right(xtarj,2))<>1
      return .f.
   endif
else
   if val(right(xtarj,2))<=1
      return .f.
   endif
endif
Return .t.

Function whentarj(xTarj,xTitu,xAdic)
if xAdic==0
   xTarj:= "10-00-"+strtran(str(xTitu,8)," ","0")+"-01"
else
   xTarj:= "10-00-"+strtran(str(xTitu,8)," ","0")+"-02"
endif
Return .t.
