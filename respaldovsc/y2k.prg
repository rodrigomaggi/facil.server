#INCLUDE "print.ch"

Procedure Main()
carred(.f.)
plaser:= GetPRN("LASER")
prndef(plaser)


ldeudores()
return

Procedure lDeudores()
//Listado Alfabetico de Clientes
//detallando Deuda de Credito y/o Tarjeta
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
dbSetOrder(2)
dbGoTop()
While !Eof()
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
                     aCred[xxxppp,4]:= xsaldocta
                     aCred[xxxppp,6]:= fu
                  endif
               enddo
            endif
         endif
         mae_cred->(dbskip())
      enddo
      For iii:= 1 to len(aCred)
         if aCred[iii,4]>=0.01 // .and. aCred[iii,5]<=ctod('31/01/2000')
            xxok:= .t.
            if aj:= caj_cred->(cmpreturn(aCred[iii,1]+Str(aCred[iii,2],10),,1,.f.))
               if caj_cred->abogado==0
                  xabog:= "EXTRA JUDICIAL"
               else
                  xabog:= abogado->(cmpReturn(caj_cred->abogado,{|| Str(codigo)+' - '+nombre },1,.f.))
                  if !str(caj_cred->abogado,1)$"45"
                     xxok:= .f.
                  endif
               endif
            else
               xabog:= ""
            endif
            if xxok
               if xucred<>aCred[iii,1]+str(aCred[iii,2],10)
                  xucred:= aCred[iii,1]+str(aCred[iii,2],10)
                  mae_oper->(cmpreturn(aCred[iii,1],,1,.f.))
                  punitaux:= 0
                  TDeudores(@h)
                  if xpvez
                     ? nNegrita(mae_cli->nombre),nNegrita(str(mae_cli->codigo))
                     xpvez:= .f.
                  else
                     ?
                  endif
                  ?? space(50-pcol()),aCred[iii,1],str(aCred[iii,2],10),str(aCred[iii,3],2)+"/"+str(aCred[iii,8],2),Str(aCred[iii,7],8,2),aCred[iii,5],Str(aCred[iii,4]+(aCred[iii,4]*punitaux),10,2),aCred[iii,6],xabog

                  if aCred[iii,1]$"PPC*PPR"
                     mae_cred->(cmpreturn(xucred,,3,.f.))
                     ?? "Cta.Punt.:",str(mae_cred->impcuota-round(mae_cred->impcuota*(mae_oper->descpunt/100),2),7,2)
                     ?? space(12)+"."
                  else
                     ?? space(30)+"."
                  endif
               endif
            endif
         endif
      EndFor
   endif
   //controlar tarjeta
   xliq:= .t.
   if aj:= caj_tarj->(cmpreturn(xdni,,1,.f.))
      if caj_tarj->abogado==0
         xabog:= "EXTRA JUDICIAL"
      else
         xabog:= abogado->(cmpReturn(caj_tarj->abogado,{|| Str(codigo)+' - '+nombre },1,.f.))
         xliq:= str(caj_tarj->abogado,1)$"045"
      endif
   else
      xabog:= ""
   endif
   if xliq
      liquida->(dbSeek(str(xdni+1,8),.t.))
      liquida->(dbSkip(-1))
      if liquida->titular==xdni .and. liquida->fecvenc>=dVencAnt
         IF liquida->sald_act<>0 .or. liquida->dsald_act<>0
            //saldos
            xAjuste:= 0
            xDAjuste:= 0
            xUltPago:= dCierreAnt
            xUP:= ctod('')
            xSaldo:=liquida->sald_act
            xDSaldo:=liquida->dsald_act
            xDescuAcu:= 0
            xDDescuAcu:= 0
            xInteres:= 0
            xIntCob:= 0
            xDInteres:= 0
            xDIntCob:= 0
            xCobroGast:= 0
            xOtrosGastos:= 0
            xDOtrosGastos:= 0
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
                      if Cta_Tarj->Moneda=="D"
                         xDOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
                         xDSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
                      else
                         xOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
                         xSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
                      endif
                   case Cta_Tarj->CodInt==12 // descuentos
                      if Cta_Tarj->Moneda=="D"
                         xDSaldo-= Round(Cta_tarj->(Haber-Debe),2)
                         xDDescuAcu+= Round(Cta_tarj->(Haber-Debe),2)
                      else
                         xSaldo-= Round(Cta_tarj->(Haber-Debe),2)
                         xDescuAcu+= Round(Cta_tarj->(Haber-Debe),2)
                      endif
                   case Cta_Tarj->CodInt==13 // ajuste
                      if Cta_Tarj->Moneda=="D"
                         xDAjuste+= Round(Cta_tarj->(Debe-Haber),2)
                         xDSaldo+= Round(Cta_tarj->(Debe-Haber),2)
                      else
                         xAjuste+= Round(Cta_tarj->(Debe-Haber),2)
                         xSaldo+= Round(Cta_tarj->(Debe-Haber),2)
                      endif
                   EndCase
                Cta_Tarj->(dbSkip())
            EndDo
            dSaldoAlDia:= Round(liquida->sald_act-dPagosAcu+xInteres+xOtrosGastos-xDescuAcu+xAjuste,2)
            dDSaldoAlDia:= Round(liquida->dsald_act-dDPagosAcu+xDInteres+xDOtrosGastos-xDDescuAcu+xDAjuste,2)
            IF dSaldoAlDia>0.01
               if xpvez
                  tdeudores(@h)
                  ? nNegrita(mae_cli->nombre),nNegrita(str(mae_cli->codigo))
                  xpvez:= .f.
               else
                  ?
               endif
               ?? space(50-pcol()),"                  TARJETA: SALDO   $:",Str(dSaldoAlDia,10,2),xUP,xabog
               ?? space(30)+"."
            ENDIF
            IF dDSaldoAlDia>0.01
               if xpvez
                  tdeudores(@h)
                  ? nNegrita(mae_cli->nombre),nNegrita(str(mae_cli->codigo))
                  xpvez:= .f.
               else
                  ?
               endif
               ?? space(50-pcol()),"                  TARJETA: SALDO U$S:",Str(dDSaldoAlDia,10,2),xUP,xabog
               ?? space(30)+"."
            endif
         endif
      endif
   endif
   dbSkip()
   work()
endDo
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
   if fecult==fstDay(date()) .or. mae_cred->diavenc2==17
      fecult:= fecult+mae_cred->diavenc2 // el dia 7 del mes en curso
   endif
   Return Date()-fecult+1
else
   Return Date()-fecult
endif

*****************************************
Procedure lAutoriz()
StartPrn(,1)
Select Tarjetas
dbSetOrder(1)
dbGoTop()
While !Eof()
   dDni:= Tarjetas->Titular
   clubpref:= clubpref(tarjetas->titular)
   ai:= {}
   tautor:= autor_dni(tarjetas->titular,@ai)
   t2autor:= 0
   aEval(ai,{|x| t2autor+= x[7]})
   calc:= CalculosTarj(tarjetas->titular,,,,,,.t.)
   tCred:= CalculosCred(tarjetas->titular)
   xPer:= GetCAct()
   if !empty(xPer)
      xPer[2]++
      if xPer[2]>12
         xPer[2]:= 1
         xPer[1]++
      endif
      tCompras:= ComprasTar(Tarjetas->Titular,xPer[2],xPer[1])
      t2Compras:= fComprasTar(Tarjetas->Titular,xPer[2],xPer[1])
   else
      tCompras:= 0
      t2Compras:= 0
   endif
   tDisp:= Round(tarjetas->LimCre-calc[6]-tAutor-tCred[1]-tCred[2]-tCompras,2)
   t2Disp:= Round(tarjetas->LimCom-calc[6]-t2Autor-tCred[3]-tCred[4]-t2Compras,2)
   ? Tarjetas->dni,tarjetas->titular,Str(tarjetas->LimCom,10,2),Str(tarjetas->LimCre,10,2),;
     Str(calc[6],10,2),Str(tAutor,10,2),Str(t2Autor,10,2),Str(tCompras,10,2),;
     Str(t2Compras,10,2),Str(tCred[1],10,2),Str(tCred[3],10,2),Str(tCred[2],10,2),;
     Str(tCred[4],10,2),Str(tDisp,10,2)
   if tDisp<0
      ?? " >> SALDO EN ROJO << "
   endif
   if clubpref
      ?? " CLUB CD "
   endif
   Select Tarjetas
   dbSkip()
EndDo
Eject
EndPrn()
Return

procedure clubpref()
return
procedure autor_dni()
return
procedure calculostarj()
return
procedure calculoscred()
return
procedure getcact()
return
procedure comprastar()
return
procedure fcomprastar()
return
