#include "print.ch"
#include "inkey.ch"
#define ctx color ngetcolor(6)

Procedure ArreglaLI()
Error("Arreglo")

xcierre:= ctod("22/04/2002")
imputarj->(dbSetOrder(1))
cta_tarj->(dbSetOrder(1))
tarjetas->(dbSetOrder(1))
liquida->(dbSetOrder(2))
select CT1
dbgotop()
while !Eof()
   if liquida->(dbSeek(str(CT1->titular,8),.f.,.t.))
      tarjetas->(dbSeek(CT1->titular,.f.))
      liquida->(nrlock())
      liquida->Dsald_act:= liquida->Dsald_act-liquida->DGASTOS
      liquida->DGASTOS:= 0
      if cta_tarj->(dbSeek(str(CT1->titular,8)+dtos(xcierre),.f.))
         xsen:= .f.
         while cta_tarj->(!Eof() .and. titular==CT1->titular)
            if alltrim(cta_Tarj->USERID)=="CER"
               cta_tarj->(nrlock())
               replace cta_Tarj->DEBE    with 0
               xsen:= .t.
               exit
            endif
            cta_tarj->(dbSkip())
         enddo
         if !xsen
            ? "error"
         endif
      else
         ? "error"
      endif
      if imputarj->(dbSeek(str(CT1->titular,8)+dtos(xcierre),.f.))
         while imputarj->(!Eof() .and. titular==CT1->titular)
            if imputarj->moneda=="D"
               if imputarj->codint==8
                  imputarj->(nrlock())
                  replace imputarj->GASTOS    with 0
               else
                  if imputarj->codint==2
                     imputarj->(nrlock())
                     replace imputarj->ACUENTA    with imputarj->ACUENTA - imputarj->GASTOS
                     replace imputarj->GASTOS     with 0
                  endif
               endif
            endif
            imputarj->(dbSkip())
         enddo
      else
         ? "error"
      endif
   else
      ? "error"
   endif
   dbSkip()
enddo
Return

Procedure Correccion(xtotal)

//programa para corregir malas imputaciones en las cuentas de las tarjetas

 cta_Tarj->(ndbAppend())
 replace cta_Tarj->TITULAR with liquida->titular
 replace cta_Tarj->DNI     with liquida->titular
 replace cta_Tarj->NTARJ   with tarjetas->nTarj
 replace cta_Tarj->FECALT  with date()
 replace cta_Tarj->FECMOV  with date()
 replace cta_Tarj->CODINT  with 2
 replace cta_Tarj->DEBE    with 0
 replace cta_Tarj->HABER   with -xtotal
 replace cta_Tarj->NROLIQ  with liquida->nroliq
 replace cta_Tarj->NROREC  with ""
 replace cta_tarj->moneda with "D"
 cta_Tarj->(ndbAppend())
 replace cta_Tarj->TITULAR with liquida->titular
 replace cta_Tarj->DNI     with liquida->titular
 replace cta_Tarj->NTARJ   with tarjetas->nTarj
 replace cta_Tarj->FECALT  with date()
 replace cta_Tarj->FECMOV  with date()
 replace cta_Tarj->CODINT  with 2
 replace cta_Tarj->DEBE    with 0
 replace cta_Tarj->HABER   with xtotal
 replace cta_Tarj->NROLIQ  with liquida->nroliq
 replace cta_Tarj->NROREC  with ""
 replace cta_tarj->moneda with "P"
 ImputaMov(tarjetas->titular,tarjetas->ntarj,-xtotal,"","",0,," ",,"D")
 ImputaMov(tarjetas->titular,tarjetas->ntarj, xtotal,"","",0,," ",,"P")
return

Procedure ArreCuota()
aCredi:= {}
select cta_cte
set order to 2
dbSeek(dtos(date()),.f.)
While !Eof()
   xposi:=aScan(aCredi,{|x| x[1]==cta_cte->codop .and. x[2]==cta_cte->nrocred})
   if xposi==0
      aAdd(aCredi,{cta_Cte->codop,cta_cte->nrocred})
   endif
   cta_cte->(dbSkip())
Enddo
set order to 1
For xposi:= 1 to len(aCredi)
   xcodaux:= aCredi[xposi,1]
   crediaux:= aCredi[xposi,2]
   mae_cred->(cmpReturn(xcodaux+Str(CrediAux,10),,3,.f.))
   cuotasAdeuCtrl:= 0
   For I:= 1 To Mae_Cred->Cuotas
       saldcuot:= Round(SaldoCuota(I),2)
       if abs(saldCuot)>=0.01
          cuotasAdeuCtrl++
       endif
   EndFor
   if cuotasAdeuCtrl!=mae_Cred->CuotAdeu
      mae_cred->(nrLock())
      replace mae_cred->cuotAdeu with cuotasAdeuCtrl
      mae_cred->(ndbunlock())
      mae_cred->(dbCommit())
   endif
EndFor
Return

Procedure CCred()
Select Mae_cred
dbSetOrder(3)
Select Cta_Cte
dbSetOrder(1) //CODOP+STR(NROCRED,10)+STR(CUOTA,2)
While !Eof()
   xcta:= 1
   xcod:= codop
   xcre:= nrocred
   mae_cred->(dbSeek(xcod+str(xcre,10),.f.))
   While !Eof() .and. xcod==codop .and. xcre==nrocred
      if cuota>0
         if xcta<>cuota
            ? "Error",xcod,xcre,cuota
         endif
         xcta:= cuota
         xsaldocta:= mae_cred->impcuota
         While !Eof() .and. xcod==codop .and. xcre==nrocred .and. cuota==xcta
            xsaldocta+= debe-haber
            dbSkip()
         EndDo
         xsaldocta:= round(xsaldocta,2)
         if xsaldocta==0
            xcta++
         endif
      else
         dbSkip()
      endif
   enddo
EndDo
Return

Procedure PXG()
Select Cta_Cte
set order to 2
dbSeek("20020501",.t.)
while !Eof()
   if left(recibo,2)=="B3" .and. codint==3
      auxipuni:= debe*((25-cuota)/100)
      auxigto:= int(debe-auxipuni)
      auxipuni:= debe-auxigto
      cta_cte->(nrlock())
      replace cta_cte->USERID  with "TTY"
      replace cta_cte->DEBE    with auxipuni
      dato1:= cta_cte->CODIGO
      dato2:= cta_cte->CODOP
      dato3:= cta_cte->NROCRED
      dato4:= cta_cte->CUOTA
      dato5:= cta_cte->FECALT
      dato6:= cta_cte->RECIBO
      //gastos cta. devengado
      cta_cte->(ndbAppend())
      reg:= cta_cte->(Recno())
      replace cta_cte->USERID  with "QRT"
      cta_cte->CODIGO := dato1
      cta_cte->CODOP  := dato2
      cta_cte->NROCRED:= dato3
      cta_cte->CUOTA  := dato4
      cta_cte->FECALT := dato5
      cta_cte->FECMOV := dato5
      cta_cte->RECIBO := dato6
      replace cta_cte->DEBE    with auxigto
      replace cta_cte->HABER   with 0
      replace cta_cte->CODINT  with 5
   endif
   dbSkip()
   work()
EndDo
Return

Procedure SacoCer()
Local Scr:= SaveScreen()
Local I,ADatos:= {},punitAux:= 0,tDias:= tPunit:= tSaldo:= carta:= saldCuot:= 0


   mae_cred->(dbSetOrder(3))
   rec_dol->(dbSetOrder(2))
   rec_dol->(dbGoTop())
   while rec_dol->(!Eof())
      if rec_dol->(total-tomado)>0

         mae_cred->(dbSeek(rec_dol->(codop+str(nrocred)),.f.))
         Cod:= mae_cred->codop
         cre:= mae_cred->nrocred
         Mae_Oper->(cmpReturn(cod,,1,.f.))
         enaj:= en_AJC(cod,cre)
         fecrec:= rec_dol->fecha
         imprec:= rec_dol->(total-tomado)
         xrecibo:= rec_dol->recibo
         mae_cred->(nrlock())

         For I:= mae_cred->(cuotas-cuotadeu+1) to mae_cred->cuotas
             lsalgo:= .f.
             saldoCuot:= SaldoCuota(I)
             if saldocuot>0
                xgastos:= mae_cred->gastos
                dp:= 0
                xpuni:= 0
                auxvto:= max(UltPago(I),vencimcuot(I))
                xfecha:= fecrec
                if auxvto<xfecha
                   dp:= xfecha-auxvto
                   xtasa:= mae_oper->TasaInt/30*dp
                   xpuni:= round(saldoCuot*xtasa,2)
                endif
                //cargo en cuenta corriente el punitorio
                //el gasto
                //y resto el pago a cuenta hasta un total de 0
                //si sobra ese monto lo vuelvo a aplicar en la proxima cuota
                //sino salgo y veo otro recibo a cuenta
                xpuni:= round(xpuni,2)
                xgastos:= round(xgastos,2)
                imprec:= round(imprec,2)
                if xpuni<>0
                   cta_cte->(ndbAppend())
                   replace cta_cte->USERID  with "SACO CER"
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with xpuni
                   replace cta_cte->HABER   with 0
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with xfecha
                   replace cta_cte->FECMOV  with xfecha
                   replace cta_cte->CODINT  with 3
                   replace cta_cte->RECIBO  with xRecibo
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                   saldocuot+= xpuni
                endif
                if xgastos<>0
                   //gastos cta. devengado
                   cta_cte->(ndbAppend())
                   replace cta_cte->USERID  with "SACO CER"
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with xgastos
                   replace cta_cte->HABER   with 0
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with xfecha
                   replace cta_cte->FECMOV  with xfecha
                   replace cta_cte->CODINT  with 5
                   replace cta_cte->RECIBO  with xRecibo
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                   saldocuot+= xgastos
                   mae_cred->gastos:= mae_cred->gastos-xgastos
                   xgastos:= 0
                endif
                xpago:= 0
                if imprec>0
                   xpago:= min(saldocuot,imprec)
                   //pago de cuota
                   cta_cte->(ndbAppend())
                   replace cta_cte->USERID  with "SACO CER"
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with 0
                   replace cta_cte->HABER   with xpago
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with xfecha
                   replace cta_cte->FECMOV  with xfecha
                   replace cta_cte->CODINT  with 2
                   replace cta_cte->RECIBO  with xRecibo
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                   saldocuot-= xpago
                   imprec-= xpago
                endif
                /////////////
                xrecdol:= rec_dol->(recno())
                rec_dol->(nrlock())
                porc_tomado:= xpago/rec_dol->total
                rec_dol->tomado:= rec_dol->tomado+xpago
                xp:= rec_dol->pesos*porc_tomado
                xd:= rec_dol->dolar*porc_tomado
                xb:= rec_dol->bonos*porc_tomado
                tp:= rec_dol->totp*porc_tomado
                td:= rec_dol->totd*porc_tomado
                tb:= rec_dol->totb*porc_tomado
                rec_dol->(ndbAppend())
                replace rec_dol->codop   with mae_cred->codop
                replace rec_dol->nrocred with mae_cred->nrocred
                replace rec_dol->recibo  with alltrim(xrecibo)
                replace rec_dol->fecha   with xfecha
                replace rec_dol->total   with -xpago
                replace rec_dol->tomado  with -xpago
                replace rec_dol->totp    with -tp
                replace rec_dol->totd    with -td
                replace rec_dol->totb    with -tb
                replace rec_dol->pesos   with -xp
                replace rec_dol->dolar   with -xd
                replace rec_dol->bonos   with -xb
                rec_dol->(dbGoto(xrecdol))
                rec_fac->(ndbAppend())
                replace rec_fac->codop   with mae_cred->codop
                replace rec_fac->nrocred with mae_cred->nrocred
                replace rec_fac->recibo  with xrecibo
                replace rec_fac->fecha   with xfecha
                replace rec_fac->total   with xpago
                replace rec_fac->totp    with tp
                replace rec_fac->totd    with td
                replace rec_fac->totb    with tb
                replace rec_fac->pesos   with xp
                replace rec_fac->dolar   with xd
                replace rec_fac->bonos   with xb
                if enaj
                   ImputaPagos(xRecibo,.t.,0,xFecha)
                else
                   ImputaPagos(xRecibo,.f.,I,xFecha)
                EndIf
                /////////////
                saldocuot:= round(saldocuot,2)
                imprec:= round(imprec,2)
                if saldocuot<=0
                   mae_cred->cuotadeu:= mae_cred->cuotadeu-1
                endif
                if imprec<=0
                   lsalgo:= .t.
                endif
             endif
             if lsalgo
                exit
             endif
         endFor
      endif
      rec_dol->(dbSkip())
   enddo
return

Procedure ArreTot()
Select Rec_Fac
dbSetOrder(1)
dbSeek("20020107",.t.)
while !Eof()
   xrecibo:= recibo
   xtot1:= xtot2:= 0
   xrec:= 0
   while !Eof() .and. recibo==xrecibo
      if !empty(recibo2)
         xtot2+= total
      else
         xtot1+= total
         xrec:= recno()
      endif
      dbSkip()
   enddo
   if xtot2>0
      if xrec>0
         xreg:= recno()
         dbGoto(xrec)
         if total>xtot2
            nrlock()
            rec_Fac->total:= rec_fac->total-xtot2
            dbunlock()
            dbcommit()
         endif
         dbGoto(xreg)
      endif
   endif
EndDo
return

Procedure ImpuPagoaCta()
Local Scr:= SaveScreen()
Local I,ADatos:= {},punitAux:= 0,tDias:= tPunit:= tSaldo:= carta:= saldCuot:= 0

   aDatos:= {}
   Cod:= mae_cred->codop
   cre:= mae_cred->nrocred
   Mae_Oper->(cmpReturn(cod,,1,.f.))
   en_AJC(cod,cre)
   xCER:= GetCER()
   MontoCER:= round(mae_cred->impcuota*xCER,2)
   xgastos:= mae_cred->gastos
   //Agarro cuota por cuota
   aPagos:= {}
   rec_dol->(dbSetOrder(2))
   rec_dol->(dbSeek(cod+str(cre,10),.f.))
   while rec_dol->(!Eof() .and. codop==cod .and. nrocred==cre)
      if rec_dol->(total-tomado)>0
                            //  1              2                3             4                         5      6
         aAdd(aPagos,{rec_dol->(recno()),rec_dol->total,rec_dol->tomado,rec_dol->fecha,rec_dol->(total-tomado),{}})
      endif
      rec_dol->(dbSkip())
   enddo
   if len(aPagos)>0
      aCuotas:= {}
      ultcanc:= 0
      For I:= 1 to mae_cred->cuotas
          saldoCuot:= SaldoCuota(I)
          if saldocuot>0
             aAdd(aCuotas,{I,saldoCuot+MontoCER+xGastos,UltPago(I),vencimcuot(I),{},xGastos})
             xGastos:= 0
             subind:= len(aCuotas)
             xcancela:= .f.
             For p:= 1 to len(aPagos)
                sintomar:= round(aPagos[p,5],2)
                if sintomar>0
                   dp:= 0
                   xpuni:= 0
                   auxvto:= max(aCuotas[subind,3],aCuotas[subind,4])
                   xfecha:= aPagos[p,4]
                   if auxvto<xfecha
                      dp:= xfecha-auxvto
                      xtasa:= mae_oper->TasaInt/30*dp
                      xpuni:= round((aCuotas[subind,2]-aCuotas[subind,6])*xtasa,2)
                   endif
                   aCuotas[subind,2]+= xpuni
                   aCuotas[subind,3]+= xfecha
                   if round(aCuotas[subind,2],2)>sintomar
                      tomar:= sintomar
                   else
                      tomar:= round(aCuotas[subind,2],2)
                   endif
                   aCuotas[subind,2]-= tomar
                   aAdd(aCuotas[subind,5],{p,xpuni,tomar,aCuotas[subind,6]})
                   aCuotas[subind,6]:= 0
                   aPagos[p,5]-= tomar
                endif
                if round(aCuotas[subind,2],2)<=0
                   //la cuota quedo cancelada
                   xcancela:= .t.
                   ultcanc:= I
                   exit
                endif
             EndFor
             if !xcancela
                exit
             endif
          else
             ultcanc:= I
          endif
      endFor
      For subind:= 1 to len(aCuotas)
         if round(aCuotas[subind,2],2)<=0
            //es una cuota cancelada
            i:= aCuotas[subind,1]
            subpag:= len(aCuotas[subind,5])
            p:= aCuotas[subind,5,subpag,1]
            rec_dol->(dbGoto(aPagos[p,1]))
            xuf:= aPagos[p,4]
            xur:= rec_dol->recibo
            For subpag:= 1 to len(aCuotas[subind,5])
                p:= aCuotas[subind,5,subpag,1]
                rec_dol->(dbGoto(aPagos[p,1]))
                xpuni  := aCuotas[subind,5,subpag,2]
                xpagos := aCuotas[subind,5,subpag,3]
                xgastos:= aCuotas[subind,5,subpag,4]
                xFecha := xuf
                xrecibo:= xur
                xFecha2:= aPagos[p,4]
                xrecibo2:= strtran(rec_dol->recibo,"."," ")
                //////
                rec_dol->(nrlock())
                porc_tomado:= xpagos/rec_dol->total
                rec_dol->tomado:= rec_dol->tomado+xpagos
                xp:= rec_dol->pesos*porc_tomado
                xd:= rec_dol->dolar*porc_tomado
                xb:= rec_dol->bonos*porc_tomado
                tp:= rec_dol->totp*porc_tomado
                td:= rec_dol->totd*porc_tomado
                tb:= rec_dol->totb*porc_tomado
                rec_dol->(ndbAppend())
                replace rec_dol->codop   with mae_cred->codop
                replace rec_dol->nrocred with mae_cred->nrocred
                replace rec_dol->recibo  with alltrim(xrecibo)
                replace rec_dol->fecha   with xfecha
                replace rec_dol->recibo2  with alltrim(xrecibo2)
                replace rec_dol->fecha2   with xfecha2
                replace rec_dol->total   with -xpagos
                replace rec_dol->tomado  with -xpagos
                replace rec_dol->totp    with -tp
                replace rec_dol->totd    with -td
                replace rec_dol->totb    with -tb
                replace rec_dol->pesos   with -xp
                replace rec_dol->dolar   with -xd
                replace rec_dol->bonos   with -xb
                rec_fac->(ndbAppend())
                replace rec_fac->codop   with mae_cred->codop
                replace rec_fac->nrocred with mae_cred->nrocred
                replace rec_fac->recibo  with xrecibo
                replace rec_fac->fecha   with xfecha
                replace rec_fac->recibo2  with xrecibo2
                replace rec_fac->fecha2   with xfecha2
                replace rec_fac->total   with xpagos
                replace rec_fac->totp    with tp
                replace rec_fac->totd    with td
                replace rec_fac->totb    with tb
                replace rec_fac->pesos   with xp
                replace rec_fac->dolar   with xd
                replace rec_fac->bonos   with xb
                /////
                //agregar punitorios
                if xpuni<>0
                   cta_cte->(ndbAppend())
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with xpuni
                   replace cta_cte->HABER   with 0
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with xfecha
                   replace cta_cte->FECMOV  with xfecha
                   replace cta_cte->CODINT  with 3
                   replace cta_cte->RECIBO  with xRecibo
                   replace cta_cte->RECIBO2 with xRecibo2
                   replace cta_cte->FECHA2  with xFecha2
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                endif
                if xgastos<>0
                   //gastos cta. devengado
                   cta_cte->(ndbAppend())
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with xgastos
                   replace cta_cte->HABER   with 0
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with xfecha
                   replace cta_cte->FECMOV  with xfecha
                   replace cta_cte->CODINT  with 5
                   replace cta_cte->RECIBO  with xRecibo
                   replace cta_cte->RECIBO2 with xRecibo2
                   replace cta_cte->FECHA2  with xFecha2
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                endif
                if xpagos>0
                   //pago de cuota
                   cta_cte->(ndbAppend())
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with 0
                   replace cta_cte->HABER   with xpagos
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with xfecha
                   replace cta_cte->FECMOV  with xfecha
                   replace cta_cte->CODINT  with 2
                   replace cta_cte->RECIBO  with xRecibo
                   replace cta_cte->RECIBO2 with xRecibo2
                   replace cta_cte->FECHA2  with xFecha2
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                endif
                if subpag == len(aCuotas[subind,5])
                   if MontoCER>0
                      //cargo el CER
                      cta_cte->(ndbAppend())
                      replace cta_cte->CODIGO  with mae_cred->codsolic
                      replace cta_cte->DEBE    with MontoCER
                      replace cta_cte->HABER   with 0
                      replace cta_cte->CODOP   with mae_Cred->codop
                      replace cta_cte->NROCRED with mae_cred->nrocred
                      replace cta_cte->CUOTA   with I
                      replace cta_cte->FECALT  with xfecha
                      replace cta_cte->FECMOV  with xfecha
                      replace cta_cte->CODINT  with 5
                      replace cta_cte->RECIBO  with xRecibo
                      replace cta_cte->RECIBO2 with xRecibo2
                      replace cta_cte->FECHA2  with xFecha2
                      replace cta_cte->USERID  with "CER" //parche para decir que este monto es el recargo por CER
                      cta_cte->(ndbunlock())
                      aDR:= cta_cte->(getafield2())
                      imp_dol->(putafield2(aDR,1))
                      gastoscr->(ndbAppend())
                      gastoscr->CODOP   := mae_cred->codop
                      gastoscr->NROCRED := mae_cred->nrocred
                      gastoscr->MONTO   := montoCER
                      gastoscr->FECHA   := xfecha
                      gastoscr->CODIGO  := 12
                      gastoscr->GXIJ    := .f.
                   endif
                endif
                ImputaPagos(xRecibo,.f.,I,xFecha)
            EndFor
            mae_cred->(nrlock())
            mae_cred->gastos:= 0
            mae_cred->cuotadeu:= mae_cred->cuotadeu-1
         EndIf
      EndFor
   endif
return

Function vListaMoratoria()
local scr:= saveScreen(),xFec1:= xFec2:= date(),xModo:= " ",h:= 1
while .t.
   h:= 1
   nRecu(10,10,20,70)
   @ 11,11 Say "Fecha desde:" color nGetColor(6) Get xFec1 valid !Empty(xFec1)
   @ 12,11 Say "Fecha hasta:" color nGetColor(6) Get xFec2 valid xFec2>=xFec1
   @ 13,11 Say "Fecha de [C]arga/[V]encimiento:" color nGetColor(6) Get xModo Picture "!" valid xModo$"CV"
   read
   if lastkey()==27
      exit
   endif
   nind1=GetNomDbfAux("MORA",OrdBagExt())
   select moracred
   do Case
      case xModo=="C"
         morator->(dbSetOrder(3))
         morator->(dbSeek(dtos(xFec1),.t.))
         index on if(empty(codop),'zzzzz'+str(titular,8),codop+str(nrocred))+dtos(fecha) to (nind1) while fecha<=xfec2 eval work()
         xst:= "(Carga)"
      case xModo=="V"
         morator->(dbSetOrder(4))
         morator->(dbSeek(dtos(xFec1),.t.))
         index on if(empty(codop),'zzzzz'+str(titular,8),codop+str(nrocred))+dtos(fecha) to (nind1) while fecven<=xfec2 eval work()
         xst:= "(Vencimientos)"
   endCase
   go top
   startprn(,1)
   while !Eof()
      titMorator(@h,xFec1,xFec2,xst)
      SetComp(.t.)
      ? morator->codop,;
        morator->nrocred,;
        morator->titular,;
        morator->fecha,;
        morator->fecven,;
        morator->montoCR,;
        morator->montoTAR
      if !empty(morator->codop)
         if en_ajc(morator->codop,morator->nrocred)
            ?? " cancelacion:",caj_cred->cancela
         endif
         xpagos2:= 0
         morapag->(dbSetOrder(1))
         morapag->(dbSeek(morator->(CODOP+STR(NROCRED)+DTOS(FECHA)),.T.))
         while morapag->(!Eof() .and. codop==morator->codop .and. ;
                          nrocred==morator->nrocred .and. fecpago<=morator->fecven)
            ? "  Recibo:",morapag->recibo,morapag->fecpago,"pago:",morapag->monto,"descuento:",morapag->descu
            xpagos2+= morapag->monto
            morapag->(dbSkip())
         EndDo
         // control contra la cta_cte
         xpagos:= 0
         xsaldo:= 0
         cta_Cte->(dbSetOrder(1))
         cta_cte->(dbSeek(morator->(CODOP+STR(NROCRED)),.f.))
         while cta_cte->(!Eof() .and. codop==morator->codop .and. nrocred==morator->nrocred)
            if cta_cte->codint==2 .and. rangos(cta_cte->fecalt,morator->fecha,morator->fecven)
               //pagos
               xpagos+= cta_cte->(haber-debe)
            endif
            xsaldo+= cta_cte->(debe-haber)
            cta_cte->(dbSkip())
         enddo
         if abs(Round(xSaldo,2))>=0.05
            ?? "CTA.CTA",str(xSaldo,10,2)
         endif
         if xpagos-xpagos2<=-0.02
            ? " Error: en pagos   cta.cte:",xpagos,"  arch.moratorias:",xpagos2
         endif
      else
         if en_ajt(morator->titular)
            ?? " cancelacion:",caj_tarj->cancela
         endif
         morapag->(dbSetOrder(4))
         morapag->(dbSeek(morator->(STR(TITULAR)+DTOS(FECHA)),.T.))
         while morapag->(!Eof() .and. titular==morator->titular .and. fecpago<= morator->fecven)
            ? "  Recibo:",morapag->recibo,morapag->fecpago,"pago:",morapag->monto,"descuento:",morapag->descu
            morapag->(dbSkip())
         EndDo
      endif
      SetComp(.f.)
      morator->(dbSkip())
   enddo
   nuse()
   ferase(nind1)
   eject
   endprn()
enddo
restore Screen From Scr
Return

Function vtitMorator(h,xFec1,xFec2,xst)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande("LISTADO DE MORATORIAS "+xst)
   ?
   ? nNegrita("Periodo:"+dtoc(xFec1)+"-"+dtoc(xFec2)+"          Hoja:"+Str(h,3))
   ? nNegrita("Emisi¢n:"+dtoc(date()))
   SetComp(.t.)
   ? "   Cr‚dito       DNI     Fecha   Vencim. imp.cred.  imp.tarj."
   SetComp(.f.)
   h++
endif

Function vPagosMoratoria()
local scr:= saveScreen(),xFec1:= xFec2:= date(),h:= 1
while .t.
   h:= 1
   nRecu(10,10,20,70)
   @ 11,11 Say "Fecha desde:" color nGetColor(6) Get xFec1 valid !Empty(xFec1)
   @ 12,11 Say "Fecha hasta:" color nGetColor(6) Get xFec2 valid xFec2>=xFec1
   read
   if lastkey()==27
      exit
   endif
   morapag->(dbSetOrder(2))
   morapag->(dbSeek(dtos(xFec1),.t.))
   startprn(,1)
   while moraPag->(!Eof() .and. fecpago<=xFec2)
      titPMorator(@h,xFec1,xFec2)
      ? moraPag->codop,;
        moraPag->nrocred,;
        moraPag->fecpago,;
        moraPag->recibo,;
        moraPag->monto,;
        moraPag->Descu
      moraPag->(dbSkip())
   enddo
   morapag->(dbSetOrder(1))
   eject
   endprn()
enddo
restore Screen From Scr
Return

*********************
Function vPrint_Fact(cod,numcre)

if !mae_cred->(cmpReturn(cod+Str(numcre,10),,3,.f.))
   Error("CREDITO:"+AllTrim(Cod)+'-'+AllTrim(Str(numcre)),;
         "NO REGISTRADO","VERIFIQUE")
   Return
endif
if val(getenv("SUC"))==1
   //Captura("FACB1","2")
else
   //Captura("FACB2","2")
endif
//StartPrint(Lpt)
xmoneda:= "$"
if mae_oper->moneda==2
   xmoneda:= "USD"
endif
StartPrint(pFacturas,0)
SetPrc(0,0)
SetPageLenght(51)
topeform:= 1
For III:= 1 to topeform
   ?
   ?
   ? Space(50),mae_cred->fecalta
   ?
   ?
   ?
   ?
   mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
   SetComp(.t.)
   ? Space(18),mae_cli->nombre,Space(28),mae_cli->codigo
   ? Space(18),mae_cli->domicilio,Space(28),tarjetas->(cmpReturn(mae_cred->codsolic,{|| ntarj},1,.f.))
   ? Space(18),barrios->(cmpReturn(mae_cli->barrio,{|| alltrim(descrip) },1,.f.)),alltrim(mae_cli->localidad),"("+alltrim(str(mae_cli->codpost))+")"
   ?
   SetComp(.f.)
   if !empty(mae_cred->codgara)
      mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))
      SetComp(.t.)
      ? Space(18),mae_cli->nombre,Space(28),mae_cli->codigo
      ? Space(18),mae_cli->domicilio,Space(28),tarjetas->(cmpReturn(mae_cred->codgara,{|| ntarj},1,.f.))
      ? Space(18),barrios->(cmpReturn(mae_cli->barrio,{|| alltrim(descrip) },1,.f.)),alltrim(mae_cli->localidad),"("+alltrim(str(mae_cli->codpost))+")"
      SetComp(.f.)
   else
      ?
      ?
      ?
   endif
   ?
   ?
   ?
   ? "    ",padc(mae_Cred->(AllTrim(codop)+"-"+AllTrim(Str(nrocred))),15),"          ",ntot(mae_cred->horaalta),"      ",mae_cred->factura
   ?
   ?
   if !empty(mae_Cred->comercio)
      Comercio->(CmpReturn(mae_Cred->Comercio,,1,.f.))
      ? "  ",Comercio->Nombre,"          ",If(Mae_Cred->Reserva=="S","BAJO RESERVA","            "),"       ",Mae_Cred->nAutor
   else
      ?
   endif
   ?
   ?
   ? Mae_Cred->Capital,Str(Mae_Cred->((ImpCuota*Cuotas)-Capital),10,2),"  ",Mae_Cred->Cuotas,"    ",Mae_Cred->ImpCuota,"    ",FstDay(Mae_Cred->FecVto)+mae_oper->diavenc2-1,"    ",Str(Mae_Cred->(ImpCuota*Cuotas),10,2)
   ?
   ?
   ? "     Sellado de Ley",mae_cred->Sellado
   SetComp(.t.)
   ? "    El pago de Interes y Capital se generan en el vto. de cada cuota seg£n la cantidad"
   ? "    de las mismas. El atraso en dos cuotas consecutivas, faculta a reclamar  la  deuda"
   ? "    como si fuera vencida, imputando los pagos primero a capital y £ltimo a intereses,"
   ? "    e incluirme en el sistema de morosos de SEVEN.-"
   SetComp(.f.)
   ?
   ?
   ?
   ?
   SetComp(.t.)
   ? "   ",PadC(n_Whoami(Mae_Cred->UserID),25),"                         ",mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   SetComp(.f.)
   if mae_oper->puntual .and. mae_cred->porcpunt<>0
      if mae_cred->montopunt==0
         ? "   ",nComprime("Su credito goza el BENEFICIO PUNTUALIDAD. Si es pagado en termino en todas")
         ? "   ",nComprime("sus cuotas y mantiene el saldo de su FACIL CARD al dia, "+empresa+" le devol-")
         ? "   ",nComprime("vera junto con el pago de la £ltima cuota el "+str(mae_cred->porcpunt,5,2)+"% del capital otorgado.")
      else
         ? "   ",nComprime("Su credito goza el BENEFICIO PUNTUALIDAD. Si es pagado en termino en todas")
         ? "   ",nComprime("sus cuotas y mantiene el saldo de su FACIL CARD al dia, "+empresa+" le devol-")
         ? "   ",nComprime("vera junto con el pago de la £ltima cuota el monto de $"+alltrim(str(mae_cred->montopunt,10,2))+".-")
      endif
   else
      ?
      ?
      ?
   endif
   //si la operacion fue con cheque
   //imprimir el monto del cheque y hacer referencia a los descuentos.
   if !empty(mae_cred->cheque) //Mae_Cred->Pagado>1000
      IF AllTrim(mae_cred->cheque)=="BONOS"
         ? nComprime("     Pagado con BONOS: "+AllTrim(Str(Mae_Cred->bpagado,10,2))+".-")
         if Mae_Cred->PPagado<>0
            if Mae_Cred->PPagado>0
               ? nComprime("     Pagado con PESOS: "+AllTrim(Str(Mae_Cred->ppagado,10,2))+".-")
            else
               ? nComprime("     Descontar PESOS: "+AllTrim(Str(-Mae_Cred->ppagado,10,2))+".-")
            endif
         endif
         if Mae_Cred->DPagado<>0
            if Mae_Cred->DPagado>0
               ? nComprime("     Pagado con DOLARES: "+AllTrim(Str(Mae_Cred->Dpagado,10,2))+".-")
            else
               ? nComprime("     Descontar DOLARES: "+AllTrim(Str(-Mae_Cred->Dpagado,10,2))+".-")
            endif
         endif
      else
         ? nNegrita("     Monto en Cheque: "+xmoneda+AllTrim(Str(Mae_Cred->PPagado,10,2))+". Ch. N§: "+mae_cred->cheque+".-")
         if Mae_Cred->DPagado<>0
            if Mae_Cred->DPagado>0
               ? nComprime("     Pagado con DOLARES: "+AllTrim(Str(Mae_Cred->Dpagado,10,2))+".-")
            else
               ? nComprime("     Descontar DOLARES: "+AllTrim(Str(-Mae_Cred->Dpagado,10,2))+".-")
            endif
         endif
         if Mae_Cred->BPagado<>0
            if Mae_Cred->BPagado>0
               ? nComprime("     Pagado con BONOS: "+AllTrim(Str(Mae_Cred->Bpagado,10,2))+".-")
            else
               ? nComprime("     Descontar BONOS: "+AllTrim(Str(-Mae_Cred->Bpagado,10,2))+".-")
            endif
         endif
      endif
   else
      if Mae_Cred->PPagado<>0
         if Mae_Cred->PPagado>0
            ? nComprime("     Pagado con PESOS: "+AllTrim(Str(Mae_Cred->ppagado,10,2))+".-")
         else
            ? nComprime("     Descontar PESOS: "+AllTrim(Str(-Mae_Cred->ppagado,10,2))+".-")
         endif
      endif
      if Mae_Cred->DPagado<>0
         if Mae_Cred->DPagado>0
            ? nComprime("     Pagado con DOLARES: "+AllTrim(Str(Mae_Cred->Dpagado,10,2))+".-")
         else
            ? nComprime("     Descontar DOLARES: "+AllTrim(Str(-Mae_Cred->Dpagado,10,2))+".-")
         endif
      endif
      if Mae_Cred->BPagado<>0
         if Mae_Cred->BPagado>0
            ? nComprime("     Pagado con BONOS: "+AllTrim(Str(Mae_Cred->Bpagado,10,2))+".-")
         else
            ? nComprime("     Descontar BONOS: "+AllTrim(Str(-Mae_Cred->Bpagado,10,2))+".-")
         endif
      endif
   endif
   if Mae_Cred->Descontar>0.001
      ? nNegrita("     Importes descontados en recibo(s) n§"+reccob)
   endif
   Eject
endFor
EndPrint()
//EndCap("2")
Return

Function vCtrlSeven(x,aa)
local rta:= .f., aStr:= {}, docu:= rdni(x), Str:= '', scr
rta:= .f. //moroso->(cmpReturn(docu,,1,.f.))
if Rta
   Scr:= SaveScreen()
   While moroso->(!Eof()) .and. moroso->Doc==docu
         Str:= moroso->(DOC+'-'+APE+'-SEVEN-'+CRED+'-'+QUIEN+'-'+adherent->(cmpreturn(moroso->adh,{|| RAZON},1,.f.)))
         aAdd(aStr,PadR(Str,75))
         moroso->(dbSkip())
   EndDo
   if aa==nil
      nRecu(  5,2,min(6+len(aStr),maxrow()-1),3+Len(aStr[1]),aStr)
      Say("CONSULTA SEVEN",5,7)
      aChoice(6,3,min(5+len(aStr),maxrow()-2),2+Len(aStr[1]),aStr)
      Restore Screen From Scr
      rta:= Confirm("Seleccione:",{"Continuar","Abortar"})!=1
   else
      for i:= 1 to len(aStr)
          aAdd(aa,aStr[i])
      endfor
      rta:= .t.
   endif
endif
Return rta

Procedure vproccardolar()
startprn(,1)
mae_cred->(dbsetorder(3))
mae_oper->(dbGotop())
while mae_oper->(!eof())
   if mae_oper->moneda==2
      mae_cred->(dbSeek(mae_oper->codop,.f.))
      while mae_cred->(!eof() .and. codop==mae_oper->codop)
         if !mae_cred->propio$NOPROPIO
            if !cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
               if !en_ajc(mae_cred->codop,mae_cred->nrocred)
                  cod:= mae_cred->codop
                  cre:= mae_cred->nrocred
                  xok:= .f.
                  xvto:= fstday(vencimcuot(mae_cred->cuotas))
                  if xvto<ctod("01/04/2003")
                     For i:= 1 to mae_cred->cuotas
                        xvto:= fstday(vencimcuot(I))
                        if xvto>=ctod("01/02/2002")
                           xok:= .t.
                           exit
                        endif
                     endfor
                  endif
                  if xok
                     //controlar el saldo 0
                     xfup:= ctod("")
                     xsaldo:= 0
                     cta_cte->(dbSetOrder(1))
                     if cta_cte->(dbSeek(cod+str(cre,10),.f.))
                        while cta_cte->(!Eof() .and. codop==cod .and. nrocred==cre)
                           xsaldo+= cta_cte->(debe-haber)
                           if xfup < cta_cte->fecalt
                              xfup:= cta_cte->fecalt
                           endif
                           cta_cte->(dbSkip())
                        enddo
                     endif
                     xsaldo:= round(xsaldo,2)
                     if xsaldo<=0
                        if xfup < ctod("04/06/2002")
                           xok:= .f.
                        endif
                     endif
                  endif
                  if xok
                     mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
                     ? "ACT",mae_cred->codsolic,mae_cli->nombre,mae_cred->codop,mae_cred->nrocred
                  endif
               else
                  if str(caj_cred->abogado,1)$"045" .and. empty(caj_cred->fec3) .and. empty(caj_cred->cancela)
                     cod:= mae_cred->codop
                     cre:= mae_cred->nrocred
                     xok:= .f.
                     xvto:= fstday(vencimcuot(mae_cred->cuotas))
                     if xvto<ctod("01/04/2003")
                        For i:= 1 to mae_cred->cuotas
                           xvto:= fstday(vencimcuot(I))
                           if xvto>=ctod("01/02/2002")
                              xok:= .t.
                              exit
                           endif
                        endfor
                     endif
                     if xok
                        mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
                        ? "LEG",mae_cred->codsolic,mae_cli->nombre,mae_cred->codop,mae_cred->nrocred
                     endif
                  endif
               endif
            endif
         endif
         mae_cred->(dbskip())
      enddo
   endif
   mae_oper->(dbSkip())
enddo
eject
endprn()
return

Procedure vLstCartasSeven()
xfec1:= xfec2:= date()
if day(date())>=21
   limfec:= fstday(fstday(date())-1)+19
else
   limfec:= fstday(fstday(date())-1)
endif

GetCAnt()
if cierres->(!bof())
   dCierreAct:= cierres->feccierre
   dCierreAnt:= nCierre(dCierreAct,-1)
   dCierreNext:= nCierre(dCierreAct,1)
else
   Error("Error en archivo de cierres")
   Return
endif
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" Get xFec1
   @ 7,6 Say "      hasta:" Get xFec2
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   h:= 1
   carseven->(dbSetOrder(4))
   carseven->(dbSeek(dtos(xFec1),.t.))
   while carseven->(!Eof() .and. fecha <= xFec2)
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? nExpande(empresa)
         ? nNegrita("Listado de Cartas Para No Enviar")
         ? nNegrita("Periodo: "+dtoc(xFec1)+" - "+dtoc(xFec2)+"        Hoja N§ "+Str(h++,3))
         ?
         ? "CRED/TARJ     MODO NOMBRE"
      endif
      if !empty(carseven->codop)
         mae_cred->(cmpReturn(CarSeven->(codop+Str(nroCred)),,3,.f.))
         xok:= .t.
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            if !str(caj_cred->abogado,2)$"^ 0^ 4^ 5^ 6^30^"
               xok:= .f.
            endif
         endif
         if xok .and. GetMora()<=1
            ? carseven->numcarta,carseven->codop,carseven->nrocred,carseven->MODO
            if carseven->modo=="GC"
               mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))
            else
               mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
            endif
            ?? "",mae_cli->Nombre
         endif
      else
         tarjetas->(cmpReturn(CarSeven->titular,,1,.f.))
         xok:= .t.
         if en_ajt(CarSeven->titular)
            if !str(caj_tarj->abogado,2)$"^ 0^ 4^ 5^"
               xok:= .f.
            endif
         endif
         if xok .and. GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct,.t.,0.10)<=1
            if carseven->modo=="GT"
               mae_cli->(cmpreturn(tarjetas->garante,,1,.f.))
            else
               mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
            endif
            ? carseven->numcarta,str(carseven->titular,14),carseven->MODO
            ?? "",mae_cli->Nombre
         endif
      endif
      carseven->(dbskip())
   enddo
   eject
   endprn()
enddo
Return

function vBorroCartas_II()
local f:= date(),scr:= SaveScreen()
if !n_Login()
   Return
endif
if !Autorizado("CARTAS")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if confirm("Confirma anulaci¢n de cartas de mora 1,2 y 3?",{"No","Si"})!=2
   return
endif
while .t.
   xm:= " "
   nRecu(10,10,13,50)
   @ 11,11 Say "Fecha de emisi¢n de Cartas:" Color nGetColor(6) Get f Valid !empty(f)
   @ 12,11 Say "[A]ctivos/[E]xtraJudi.:" Get xM Picture "!" valid xm$"AE"
   @ 15,14 Say "ANULA CARTAS DE MORA DE CREDITOS" Color nGetColor(6)
   Read
   if lastkey()==27
      exit
   endif
   Cartas->(ordSetFocus(1))
   Cartas->(cmpReturn(dtos(f),,1,.f.))
   While Cartas->(!Eof() .and. fecha==f)
      mae_cred->(cmpReturn(Cartas->(codop+Str(nroCred)),,3,.f.))
      xaj:= en_ajc(mae_cred->codop,mae_cred->nrocred)
      ok:= .f.
      if xm=="E"
         if xaj
            ok:= .t.
         endif
      else
         if !xaj
            ok:= .t.
         endif
      endif
      if ok
         Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.))
         xxcant:= 0
         if !Cartas->nmds
            xxcant:= 1
         endif
         if mae_cred->codgara<>0 .and. mae_cred->codgara<>mae_cred->codsolic
            if !Cartas->nmdg
               xxcant++
            endif
         endif
         if xm=="E" .or. (xm=="A" .and. mae_cred->Gastos>=(mae_oper->impCarta*xxcant))
            Start_TTS()
            if xm=="A"
               mae_Cred->(nRLock())
               Replace mae_cred->Gastos with mae_cred->Gastos-(mae_oper->impCarta*xxcant)
               mae_cred->(ndbunlock())
               mae_cred->(dbCommit())
            endif
            cartas->(nRLock())
            cartas->(dbDelete())
            cartas->(ndbunlock())
            cartas->(dbCommit())
            End_TTS()
         endif
      endif
      Cartas->(dbSkip())
      work()
   EndDo
enddo
Restore Screen From Scr
Return
