#include "print.ch"
carred(.f.)
StartPrn(,1)
h:= 1
tcImpo:=0
tcPagos:=0
tcGastos:=0
tiImpo:=0
tiPagos:=0
tiGastos:=0
toImpo:=0
toPagos:=0
toGastos:=0
mae_Cred->(dbSetOrder(3))
cta_cte->(dbSetOrder(1))
caj_cred->(dbSetOrder(1))
caj_cred->(dbGoTop())
setComp(.t.)
while caj_cred->(!Eof())
   if !Empty(caj_Cred->Fec2)
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? "FECHA:",Date()
         ? "                                                       HOJA:",Str(h,3)
         ? "    CREDITO    ABOGADO     JUICIO    I.CUOTAS    PAGOS     GASTOS   CANCELA."
         h++
      endif
      xcredi:= caj_cred->(codop+str(nroCred))
      ? caj_cred->codop,caj_cred->nrocred,abogado->(cmpReturn(caj_cred->abogado,{|| left(nombre,10) },1,.f.))
      ?? '',caj_cred->fec2
      xCuotas:= 0
      xImpo:= 0
      xGastos:= 0
      xPagos:= 0
      xFecha:= ctod('')
      mae_Cred->(dbSeek(xCredi,.f.))
      if cta_cte->(dbSeek(xCredi,.f.))
         while cta_cte->(!Eof() .and. CodOp+Str(NroCred)==xcredi)
            if cta_cte->fecalt>=caj_cred->fec2
               //en juicio
               if cta_cte->codint==2
                  xPagos+= cta_Cte->(Haber-Debe)
               endif
            else
               if cta_cte->fecAlt>xFecha
                  xFecha:= cta_cte->fecAlt
               endif
               if cta_Cte->Cuota>xCuotas
                  xCuotas:= cta_cte->Cuota
               endif
            endif
            cta_cte->(dbSkip())
         endDo
         if xCuotas>0
            //controlar si esta cancelada al dia "xFecha" o si es un pago a cta
            xSaldo:= mae_Cred->ImpCuota
            cta_cte->(dbSeek(xCredi+Str(xCuotas,2),.f.))
            while cta_cte->(!Eof() .and. CodOp+Str(NroCred)==xcredi .and. Cuota==xCuotas)
               if cta_cte->fecAlt<=xFecha
                  xSaldo+= cta_Cte->(debe-Haber)
               endif
               cta_cte->(dbSkip())
            endDo
            if !Round(xSaldo,2)>=0.01
               // cancelada
               xCuotas++
            endif
            xCuotas:= mae_cred->cuotas-xCuotas
            xImpo:= mae_cred->ImpCuota*xCuotas
         else
            xCuotas:= mae_cred->cuotas
            xImpo:= mae_cred->ImpCuota*xCuotas
         endif
      else
         xCuotas:= mae_cred->cuotas-xCuotas
         xImpo:= mae_cred->ImpCuota*xCuotas
      endif
      ?? '',Str(xImpo,10,2),Str(xPagos,10,2),Str(xGastos,10,2),caj_cred->Cancela,caj_cred->fec3,caj_cred->fec2
      do case
         case !Empty(caj_Cred->Cancela)
            tcImpo+=xImpo
            tcPagos+=xPagos
            tcGastos+= xGastos
         case !Empty(caj_Cred->Fec3)
            tiImpo+=xImpo
            tiPagos+=xPagos
            tiGastos+= xGastos
         otherwise
            toImpo+=xImpo
            toPagos+=xPagos
            toGastos+= xGastos
      endcase
   EndIf
   caj_cred->(dbSkip())
EndDo
setComp(.f.)
Eject
?
? "TOTALES GENERALES"
? "TOTAL CUOTAS PASADAS A JUICIO:",tcImpo+tiImpo+toImpo
? "                   CANCELADAS:",tcImpo
? "                  INCOBRABLES:",tiImpo
? "                 SIN TRAMITES:",toImpo

Eject
EndPrn()
Close Data
Return

