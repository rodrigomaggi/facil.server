#INCLUDE "print.ch"

carred(.f.)
NOPROPIO  := "NF"
ldeudores()
return

Procedure lDeudores()
//Listado Alfabetico de Clientes
//detallando Deuda de Credito y/o Tarjeta
GetCAnt()
if cierres->(!bof())
   dCierreAct:= cierres->feccierre
   dCierreAnt:= nCierre(dCierreAct,-1)
   dCierreNext:= nCierre(dCierreAct,1)
else
   Error("Error en archivo de cierres")
   Return
endif
xcanej:= 0
xcanabo:= 0
xcanact:= 0
cmora:= 0
tmora:= 0
tcanej:= 0
tcanabo:= 0
tcanact:= 0
h:= 1
StartPrn(,1)
cierres->(dbSetOrder(2))
cierres->(dbSeek(date(),.t.))
cierres->(dbSkip(-1))
dCierreAnt:= cierres->feccierre
dVencAnt:= cierres->fecvenc
Select liquida
dbSetOrder(2)
Select mae_cli
dbSetOrder(1)
Select muni2
dbGoTop()
While !Eof()
   select mae_cli
   mae_cli->(dbSeek(muni2->documento,.f.))
   xdni:= mae_cli->codigo
   xcres:= mae_Cred->(cmpreturn(xdni,,1,.f.))
   xpvez:= .t.
   aCred:= {}
   xucred:= "ZZZZZZZZZ"
   if xcres
      mae_Cred->(cmpreturn(xdni,,1,.f.))
      while mae_Cred->(!eof() .and. CODSOLIC==xdni)
         if mae_cred->propio$"S "
            if Empty(mae_Cred->cancelado)
               if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                  if !empty(caj_cred->fec2) .and. empty(caj_cred->cancela) .and. empty(caj_cred->fec3)
                     muni2->(nrlock())
                     muni2->jcre := "S"
                     muni2->(dbunlock())
                     exit
                  endif
               endif
               for iii:= 1 to mae_cred->cuotas
                   xvtocta:= incmonth(Mae_Cred->FecVto,iii-1)
                   aAdd(aCred,{mae_cred->codop,mae_Cred->nrocred,iii,mae_cred->ImpCuota,xvtocta,ctod(''),mae_cred->ImpCuota,mae_cred->Cuotas})
               endfor
               xsaldo:= 0
               xcta:= 0
               xsaldocta:= 0
               cta_cte->(dbSetOrder(1))
               cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
               while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                  xsaldocta:= mae_cred->ImpCuota
                  xcta:= cta_Cte->cuota
                  fu:= ctod('')
                  while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                     xsaldo+= cta_cte->(debe-haber)
                     xsaldocta+= cta_cte->(debe-haber)
                     if fu<cta_cte->fecmov
                        fu:= cta_Cte->fecmov
                     endif
                     cta_cte->(dbskip())
                  enddo
                  if xcta>0
                     xxxppp:= aScan(aCred,{|x| x[1]==mae_cred->codop .and. x[2]==mae_Cred->nrocred .and. x[3]==xcta})
                     aCred[xxxppp,4]:= xsaldocta //faltaria sumarle los punitorios al dia de hoy y los gastos
                     aCred[xxxppp,6]:= fu
                  endif
               enddo
            endif
         endif
         mae_cred->(dbskip())
      enddo
      if empty(muni2->jcre)
         For iii:= 1 to len(aCred)
            if aCred[iii,4]>=0.01
               if xucred<>aCred[iii,1]+str(aCred[iii,2],10)
                  xmora:= GetMora(aCred[iii,5])
                  xucred:= aCred[iii,1]+str(aCred[iii,2],10)
                  mae_oper->(cmpreturn(aCred[iii,1],,1,.f.))
                  muni2->(nrlock())
                  for jjj:= iii to len(aCred)
                     if xucred==aCred[iii,1]+str(aCred[iii,2],10)
                        punitaux:= 0
                        muni2->(nrlock())
                        muni2->deudacre+= aCred[jjj,4]+(aCred[jjj,4]*punitaux)
                        if muni2->moracre < xmora
                           muni2->moracre:= xmora
                        endif
                        muni2->(ndbunlock())
                     endif
                  endfor
               endif
            endif
         EndFor
      endif
   endif
   //controlar tarjeta
   xliq:= .t.
   if aj:= caj_tarj->(cmpreturn(xdni,,1,.f.))
      if !empty(caj_tarj->fec2) .and. empty(caj_tarj->cancela) .and. empty(caj_tarj->fec3)
         muni2->(nrlock())
         muni2->jtar := "S"
         muni2->(dbunlock())
         xliq:= .f.
      else
         if caj_tarj->abogado==0
            xabog:= "EXTRA JUDICIAL"
         else
            xabog:= abogado->(cmpReturn(caj_tarj->abogado,{|| Str(codigo)+' - '+nombre },1,.f.))
            xliq:= str(caj_tarj->abogado,1)$"045"
         endif
      endif
   else
      xabog:= ""
   endif
   if xliq
      //veo mora de tarjeta
      xmoratar:= GetMoraTarj(xdni,dCierreNext,dCierreAct)
      /*
      liquida->(dbSeek(str(xdni+1,8),.t.))
      liquida->(dbSkip(-1))
      if liquida->titular==xdni .and. liquida->fecvenc>=dVencAnt
         IF liquida->sald_act<>0 .or. liquida->dsald_act<>0
            //saldos
            xAjuste:= 0
            xUltPago:= dCierreAnt
            xUP:= ctod('')
            xSaldo:=liquida->sald_act
            xDSaldo:=liquida->dsald_act
            xDescuAcu:= 0
            xInteres:= 0
            xIntCob:= 0
            xDInteres:= 0
            xDIntCob:= 0
            xCobroGast:= 0
            xOtrosGastos:= 0
            dPagosAcu:= 0
            dDPagosAcu:= 0
            dTasa:= param->Tasa_Tar/30
            Cta_Tarj->(ordSetFocus(1))
            Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(dCierreAnt+1),,1,.t.))
            While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=Date())
                   do case
                   Case cta_tarj->codint==2 .or. cta_tarj->codint==10
                      xUP:= Cta_Tarj->FecMov
                      if Cta_Tarj->fecMov>dVencAnt .and. Round(xSaldo,2)>0
                         xdias:= Cta_Tarj->fecmov-xUltPago
                         xInteres+= Round(xSaldo*(dTasa*xdias),2)
                         xSaldo+=Round(xSaldo*(dTasa*xDias),2)

                         xDInteres+= Round(xDSaldo*(dTasa*xdias),2)
                         xDSaldo+=Round(xDSaldo*(dTasa*xDias),2)

                         xUltPago:= Cta_Tarj->FecMov
                      else
                         xdias:= 0
                      endif
                      if Cta_Tarj->Moneda=="D"
                         dDPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
                         xDSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
                      else
                         dPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
                         xSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
                      endif
                      if Cta_Tarj->codint==10
                         xCobroGast+= Round(Cta_Tarj->(Haber-Debe),2)
                      endif
                   case Cta_Tarj->CodInt==6 // int cobrados
                      if Cta_Tarj->Moneda=="D"
                         xDIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
                      else
                         xIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
                      endif
                   case Cta_Tarj->CodInt==8 // otros gastos
                      xOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
                      xSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
                   case Cta_Tarj->CodInt==12 // descuentos
                      xSaldo-= Round(Cta_tarj->(Haber-Debe),2)
                      xDescuAcu+= Round(Cta_tarj->(Haber-Debe),2)
                   case Cta_Tarj->CodInt==13 // ajuste
                      xAjuste+= Round(Cta_tarj->(Debe-Haber),2)
                      xSaldo+= Round(Cta_tarj->(Debe-Haber),2)
                   EndCase
                Cta_Tarj->(dbSkip())
            EndDo
            dSaldoAlDia:= Round(liquida->sald_act-dPagosAcu+xInteres+xOtrosGastos-xDescuAcu+xAjuste,2)
            dDSaldoAlDia:= Round(liquida->dsald_act-dDPagosAcu+xDInteres,2)
            muni2->(nrlock())
            muni2->deudatar+= dSaldoAlDia+dDSaldoAlDia
            muni2->moratarj:= xmoratar
            muni2->(ndbunlock())
         endif
      endif
      */
      saldocta:= 0
      Cta_Tarj->(ordSetFocus(1))
      Cta_Tarj->(cmpReturn(Str(xdni,8),,1,.t.))
      While Cta_Tarj->(!Eof() .and. Titular==xdni)
         saldocta+= cta_tarj->(debe-haber)
         Cta_Tarj->(dbSkip())
      EndDo
      muni2->(nrlock())
      muni2->deudatar+= saldocta
      muni2->moratarj:= xmoratar
      muni2->(ndbunlock())
   endif
   select muni2
   dbSkip()
   work()
endDo
? "CREDITOS EJ.",str(xcanej,5),;
  "ACT",str(xcanact,5)
? "TARJETAS EJ.",str(tcanej,5),;
  "ACT",str(tcanact,5)
eject
endprn()
Return

******************
Function TDeudores(h)
if h==1 .or. prow()>80
   if h>1
      eject
   endif
   SetLpi()
   SetComp(.f.)
   ?? chr(27)+"&d@"
   ? "FACIL S.A.   LISTADO DE DEUDORES ",DATE(),TIME(),"     N�",Str(h++,3)
   SetComp(.t.)
   SetLpi(8)
   ? "DEUDOR                                  DOCUMENTO  COD CREDITO     CTA.  M.CUOTA  VENCIM. SALDO CTA. ULT.PAGO OBS"
   ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴�"
   ?? chr(27)+"&d0D"
//    12345678901234567890123456789012345678901234567890 123 1234567890 12/12 12345678 12345678 1234567890 12345678
//                                                                          TARJETA: SALDO U$S: 1234567890 12/12/12 xabog
endif
return

******************
Function Punitorios(x,t,fecven,fecult)
Return diasPunit(x,fecven,fecult)*t

******************
Function DiasPunit(x,fecven,fecult)
// nota esta forma de calcular los dias de atrazo es una politica de la empresa
if fecult<fecven
   fecult:= fstDay(fecven)
   if fecult==fstDay(date()) .or. mae_oper->diavenc2==17
      fecult:= fecult+mae_oper->diavenc2 // el dia 7 del mes en curso
   endif
   Return Date()-fecult+1
else
   Return Date()-fecult
endif


******************
Function GetMora(pvto)
local rta:= 0
if pvto<date()
   rta:= (year(date())-year(pvto))*12+(month(date())-month(pvto))
   if day(pvto)<day(date())
      rta++
   endif
endif
Return int(rta)

***************
Function GetMoraTarj(titu,dCierreNext,dCierreAct,contope)
local rta:= 0,upago,xpagos,xcie1,xcie2
local or:= liquida->(indexord())
local rrr
local xxt
btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@contope,.t.)
if contope
   xxt:= 5
else
   xxt:= 0
endif
liquida->(ordSetFocus(2))
liquida->(cmpReturn(str(titu+1,8),,2,.t.))
liquida->(dbSkip(-1))
While liquida->(!BOF() .and. titular==titu)
   if liquida->(Eval(btarj))
      exit
   endif
   liquida->(dbSkip(-1))
Enddo
rrr:= liquida->(recno())
if liquida->titular==titu .and. liquida->(Eval(btarj))
   if liquida->sald_act>xxt .and. liquida->feccierre==dCierreAct //NOTA $5 POR QUE SINO FIGURAN PERSONAS CON CENTAVOS
      xpagos:= PagosTarj(titu,dCierreNext,dCierreAct)
      if xpagos>=liquida->sald_act*0.45
         rta:= 0
      else
         rta:= 0
         if SaldoCtaTarj(titu)>0.5
            upago:= GetUltimoPago(titu)
            while liquida->(!Eof() .and. titular==titu)
               if liquida->(Eval(bTarj))
                  if liquida->fecVenc<date()
                     if liquida->sald_Act>xxt
                        xpagos:= PagosTarj(titu,dCierreNext,liquida->FecCierre)
                        if xpagos<liquida->sald_act*0.45
                           rta++
                        else
                           exit
                        endif
                     else
                        exit
                     endif
                  endif
               endif
               xxxmes:= liquida->mes-1
               xxxano:= liquida->ano
               if xxxmes==0
                  xxxmes:= 12
                  xxxano--
               endif
               dCierreNext:= liquida->FecCierre
               liquida->(dbSkip(-1))
               if !(liquida->titular==titu .and. (liquida->mes==xxxmes .and. liquida->ano==xxxano))
                  exit
               endif
               work()
            enddo
            /*
            liquida->(cmpReturn(str(titu+1,8),,2,.t.))
            liquida->(dbSkip(-1))
            */
            liquida->(dbGoto(rrr))
            if contope
               if rta==2
                  if liquida->sald_act<param->mincartb2 //10$
                     rta:= 1
                  endif
               endif
               if rta==1
                  if liquida->sald_act<param->mincartb1 // 150$
                     rta:= 0
                  endif
               endif
            endif
         endif
      endif
   endif
endif
/*
liquida->(ordSetFocus(2))
liquida->(cmpReturn(str(titu+1,8),,2,.t.))
liquida->(dbSkip(-1))
*/
liquida->(dbgoto(rrr))
liquida->(ordSetFocus(or))
Return int(Rta)

Function SaldoCtaTarj(titu)
local rta:= 0
local or:= Cta_Tarj->(indexord())
local rn:= Cta_Tarj->(recno())
local btarj:= {|| !PROPIO$NOPROPIO}
cta_tarj->(ordSetFocus(1))
cta_tarj->(cmpReturn(str(titu,8),,1,.t.,,btarj))
while cta_tarj->(!Eof() .and. cta_Tarj->titular==titu)
   if cta_tarj->(eval(btarj))
      rta+= cta_tarj->(debe-haber)
   endif
   cta_tarj->(dbSkip())
   work()
EndDo
cta_Tarj->(ordSetFocus(or))
cta_Tarj->(dbGoTo(rn))
Return Round(rta,2)

Function PagosTarj(titu,dCierreAct,dCierreAnt,xAjustes)
local xPagos:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
xAjustes:= 0
Cta_Tarj->(ordSetFocus(1))
Cta_Tarj->(cmpReturn(Str(Titu,8)+DToS(dCierreAnt+1),,1,.t.))
While Cta_Tarj->(!Eof() .and. Titular==Titu .and. fecmov<=dCierreAct)
      if cta_tarj->codint==2 .or. cta_tarj->codint==10
         xPagos+= Round(Cta_Tarj->(Haber-Debe),2)
      Endif
      if cta_tarj->codint==13
         xAjustes+= Round(Cta_Tarj->(Haber-Debe),2)
      Endif
   Cta_Tarj->(dbSkip())
EndDo
Return Round(xPagos,2)

************************************
Function GetCAnt()
Local rta:= {}
Cierres->(dBSetOrderTo(1))
Cierres->(dBGoBottom())
While cierres->(!Bof() .and. !cierres->cerrado)
   Cierres->(dBSkip(-1))
EndDo
if cierres->(!Bof())
   rta:= {cierres->ano,cierres->mes}
Else
   Cierres->(DBGoTop())
endif
Return rta

************************************
Function GetCAct()
Local rta:= {}
Cierres->(dBSetOrderTo(1))
Cierres->(dBGoBottom())
While cierres->(!Bof() .and. !cierres->cerrado)
   Cierres->(dBSkip(-1))
EndDo
if cierres->(!Bof())
   Cierres->(dBSkip())
Else
   Cierres->(DBGoTop())
endif
rta:= {cierres->ano,cierres->mes}
Return rta

********************
Function nCierre(f,n)
local rta:= f,rn,or
or:= cierres->(indexOrd())
rn:= cierres->(recno())
cierres->(dbSetOrder(2))
cierres->(dbSeek(f,.t.)) // me da el proximo cierre
cierres->(dbSkip(n))
if cierres->(Eof() .or. Bof())
   rta:= f
else
   rta:= cierres->feccierre
endif
cierres->(dbGoto(rn))
cierres->(dbSetOrder(or))
Return rta

***************
Function GetUltimoPago(titu)
local Rta:= CtoD('')
local or:= Cta_Tarj->(indexord())
local rn:= Cta_Tarj->(recno())
local btarj:= {|| !PROPIO$NOPROPIO}
cta_tarj->(ordSetFocus(1))
cta_tarj->(cmpReturn(str(titu+1,8),,1,.t.,,btarj))
cta_tarj->(dbSkip(-1))
while cta_tarj->(!Bof() .and. cta_Tarj->titular==titu)
   if cta_tarj->(eval(btarj))
      if cta_tarj->codint==2 .or. cta_tarj->codint==10
         rta:= cta_tarj->fecmov
         exit
      endif
   endif
   cta_tarj->(dbSkip(-1))
EndDo
cta_Tarj->(ordSetFocus(or))
cta_Tarj->(dbGoTo(rn))
Return rta
