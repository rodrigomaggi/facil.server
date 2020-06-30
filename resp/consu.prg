#include "print.ch"
xcoefiva:= 1.5384615
//TOMAR IMPUPAGO

//PARA SACAR EL TOTAL DEL RECIBO O BIEN TOMAR EL TOTAL CTA_CTE O BIEN DEL REC_FAC

//ARMAR GRILLA DE IMPUTACION

//CUOTA,CAPITAL,INTERES,PUNITORIOS,GASTOS,GASTOSJUD,DESCUENTOS,TOTAL

carred(.f.)

while .t.
   cls
   xcod:= "   "
   xcre:= 0
   nRecu(5,5,10,70)
   @ 6,6 Say "Codigo.:" Get xcod Picture "@!"
   @ 7,6 Say "Credito:" Get xcre Picture "9999999999"
   read
   if lastkey()==27
      exit
   endif
   pCre:= xcod+str(xcre,10)
   if !mae_cred->(cmpreturn(pCre,,3,.f.))
      Error("Credito no encontrado")
      Loop
   endif
   if !impupago->(cmpreturn(pCre,,1,.f.))
      Error("Error en archivo de imputaciones")
      Loop
   endif
   CAJ_Cred->(cmpReturn(pCre,,1,.f.))
   xFec:= caj_cred->fecha
   xFecj:= caj_cred->fec2
   select impupago
   auxdbf:= getnomdbfaux("IMPU")
   copy to (auxdbf) while codop+str(nrocred) == pCre
   nuse(auxdbf,{},.f.,.t.,,"IMPUTMP")
   select imputmp
   auxntx:= getnomdbfaux("IMPU",".TXT")
   index on dtos(fecha)+recibo+str(cuota) to (auxntx)
   dbgotop()
   startprn(,1)
   setcomp(.t.)
   while !Eof()
      xpunitor:= punitorios
      xintex:= 0
      xintgr:= 0
      xgastex:= 0
      xgastgr:= 0
      xdescuentos:= descuentos
      if !empty(xFecJ) .and. Fecha>xFecJ
         xgastex:= gastosrec
      else
         xgastgr:= gastosrec
      endif
      if Empty(xFec) .or. fstDay(VencimCuot(Cuota))+13 > xFec
         xintgr:= Interes
      else
         xintex:= Interes
      endif
      if left(recibo,2)=="B3" .and. Rangos(fecha,atod({01,11,97}),atod({30,9,98}))
         xtotalgrav:= xpunitor+xintgr+xgastgr-xdescuentos
         xdescuadi:= xtotalgrav/xcoefiva
         xdescuentos+= xtotalgrav-xdescuadi
         xgastex+= xtotalgrav-xdescuadi
      endif
      ? codop,nrocred,cuota,fecha,recibo,capital,interes,punitorios,descuentos,gastosrec
      ? codop,nrocred,cuota,fecha,recibo,capital,str(xintgr+xintex,10,2),str(xpunitor,10,2),str(xdescuentos,10,2),str(xgastex+xgastgr,10,2),"(*)"
      dbSkip()
   enddo
   setcomp(.f.)
   eject
   Endprn()
   nuse()
   ferase(auxdbf)
   ferase(auxntx)
enddo

