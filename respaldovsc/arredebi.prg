carred(.f.)
emite_liq()

********************
Function Emite_liq()
local ca:= select()
local dfeccierre
local dfecvencim
local dtasaint:= param->tasa_tar/30
local dmes,dano,dMesAnt,dAnoAnt,xmes,xano,xPer
local scr:= saveScreen()
local xIntCob:=0,xOtrosGastos:= 0,xAjuste:= 0
xPer:= GetCAnt()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dmes:= xPer[2]
dano:= xPer[1]
xmes:= dmes
xano:= dano
if cierres->feccierre!=date()
   Error("El cierre debe ser realizado el dia",dtoc(cierres->feccierre),"verifique!!!")
   Restore Screen From Scr
   Return
endif
/*
if cierres->cerrado
   Error("El cierre ya fue realizado","verifique!!!")
   Restore Screen From Scr
   Return
endif
*/
if Confirm("Confirma Operaci¢n:",{"Si","No"})==1
   dfeccierre:= cierres->feccierre
   dfecvencim:= cierres->fecvenc
   dmes++
   if dmes>12
      dmes:=1
      dano++
   endif
   cierres->(ordSetFocus(1))
   cierres->(dbSkip(-1))
   if cierres->(!bof())
      xCierreAnt:= cierres->FECCIERRE
      xVencAnt:=   cierres->FECVENC
      cierres->(dbSkip())
   else
      xCierreAnt:= ctod('')
      xVencAnt:=   ctod('')
   endif
   // generacion de resumenes
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   lr:= Tarjetas->(LastRec())
   cr:= 0
   While Tarjetas->(!Eof())
      cr++
      @ 10,05 Say PadR(Replicate('°',70/lr*cr),70,'²') Color "W+"
      if Tarjetas->DNI==Tarjetas->TITULAR .and. !en_Ajt(Tarjetas->Titular,,Tarjetas->nTarj)
         if liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.))
            conliq:= .t.
         else
            conliq:= .f.
         endif
         xCompras:= liquida->compras //ComprasTar(Tarjetas->Titular,dmes,dano)
         xSald_Ant:= liquida->SALD_ANT
         xIntCob:= Liquida->interescob
         xOtrosGastos:= liquida->gastos
         xDescuTarj:= liquida->descuentos
         xAjuste:= liquida->ajuste
         xIntereses:= liquida->intereses //InteresTar(Tarjetas->Titular,xCierreAnt,dFecCierre,xVencAnt,dtasaint,@xPagosAnt,xSald_Ant,@xintCob,@xOtrosGastos,@xDescuTarj,@xAjuste)
         xPagosAnt:= liquida->pagos
         tDebitos:= 0
         sigo:= .f.
         if debitos->( cmpReturn( dtos(atod({01,dmes,dano}))+Str(tarjetas->titular),,1,.t. ) )
            sigo:= .t.
            While debitos->(!Eof() .and. fecha==atod({01,dmes,dano}) .and. titular==tarjetas->titular)
               tDebitos+= debitos->importe
               debitos->(dbSkip())
            EndDo
         endif
         if !sigo
            tarjetas->(dbskip())
            loop
         endif
         xCompras:= Round(xCompras+tDebitos,2)
         hExceso:=0
         if xCompras-tarjetas->limcom>0
            hExceso:= round((xCompras-tarjetas->limcom)*param->Exceso,2)
         endif
         hSellados:= Round((xCompras+xIntereses+xIntCob+hExceso+xOtrosGastos)*param->sellado,2)
         hSaldoActual:= Round(xSald_ant-xPagosAnt+xCompras+hSellados+xIntereses+xIntCob+hExceso+xOtrosGastos+xAjuste,2)
         if Round(xCompras,2)!=0 .or. Round(xIntereses,2)!=0 .or. Round(xIntCob,2)!=0 .or. Round(xOtrosGastos,2)!=0 .or. Round(hSaldoActual,2)!=0
            if !conliq
               dNroLiq:= 'B'+AllTrim(GetEnv('SUC'))+'-'+AllTrim(Str(ActRecurso(7)))
            else
               dNroLiq:= liquida->nroliq
            endif
            if debitos->( cmpReturn( dtos(atod({01,dmes,dano}))+Str(tarjetas->titular),,1,.t. ) )
               While debitos->(!Eof() .and. fecha==atod({01,dmes,dano}) .and. titular==tarjetas->titular)
                  debitos->(nRLock())
                  Replace debitos->nroLiq with dNroLiq
                  debitos->(dbSkip())
               EndDo
            endif
            if conliq
               liquida->(nrlock())
            else
               liquida->(nDBAppend())
               replace liquida->USERID       with n_UserId()
               replace liquida->NROLIQ       with dNroLiq
               replace liquida->MES          with dMes
               replace liquida->ANO          with dAno
               replace liquida->FECCIERRE    with dFecCierre
               replace liquida->FECVENC      with dFecVencim
               replace liquida->TASAINT      with Param->tasa_Tar
               replace liquida->TITULAR      with tarjetas->titular
               replace liquida->USUARIO      with tarjetas->ntarj
               replace liquida->LIMCOM       with tarjetas->limcom
               replace liquida->SALD_ANT     with xSald_Ant
               replace liquida->PAGOS        with xPagosAnt
               replace liquida->INTERESES    with xIntereses
               replace liquida->INTERESCOB   with xIntCob
               replace liquida->GASTOS       with xOtrosGastos
               replace liquida->DESCUENTOS   with xDescuTarj
               replace liquida->AJUSTE       with xAjuste
            endif
            replace liquida->COMPRAS      with xCompras
            if liquida->(COMPRAS-LIMCOM)>0
               replace liquida->EXCESO    with liquida->(COMPRAS-LIMCOM)*param->Exceso
            endif
            replace liquida->SELLADOS     with max(liquida->(COMPRAS+INTERESES+INTERESCOB+EXCESO+GASTOS-DESCUENTOS)*param->sellado,0)
            replace liquida->SALD_ACT     with liquida->(SALD_ANT-PAGOS+COMPRAS+SELLADOS+INTERESES+INTERESCOB+EXCESO+GASTOS-DESCUENTOS+AJUSTE)
            // grabar en cta_tarj
            if !Empty(liquida->SELLADOS)
               ssella:= .f.
               cta_tarj->(dbSetOrder(1))
               cta_tarj->(dbSeek(str(tarjetas->titular)+dtos(dfeccierre),.f.))
               while cta_Tarj->(!Eof() .and. titular==tarjetas->titular .and. fecmov==dfeccierre)
                  if cta_tarj->codint==3
                     ssella:= .t.
                     exit
                  endif
                  cta_tarj->(dbskip())
               enddo
               if ssella
                  cta_tarj->(nrlock())
                  Replace cta_tarj->DEBE     with liquida->SELLADOS
               else
                  cta_tarj->(ndbappend())
                  replace cta_tarj->USERID   with n_UserId()
                  Replace cta_tarj->TITULAR  with tarjetas->titular
                  Replace cta_tarj->DNI      with tarjetas->dni
                  Replace cta_tarj->NTARJ    with tarjetas->nTarj
                  Replace cta_tarj->FECMOV   with dfeccierre
                  Replace cta_tarj->FECALT   with dfeccierre
                  Replace cta_tarj->CODINT   with 3
                  Replace cta_tarj->DEBE     with liquida->SELLADOS
                  Replace cta_tarj->NROLIQ   with dNroLiq
               endif
            endif
            if !Empty(liquida->EXCESO)
               ssella:= .f.
               cta_tarj->(dbSetOrder(1))
               cta_tarj->(dbSeek(str(tarjetas->titular)+dtos(dfeccierre),.f.))
               while cta_Tarj->(!Eof() .and. titular==tarjetas->titular .and. fecmov==dfeccierre)
                  if cta_tarj->codint==4
                     ssella:= .t.
                     exit
                  endif
                  cta_tarj->(dbskip())
               enddo
               if ssella
                  cta_tarj->(nrlock())
                  Replace cta_tarj->DEBE     with liquida->EXCESO
               else
                  cta_tarj->(ndbappend())
                  replace cta_tarj->USERID   with n_UserId()
                  Replace cta_tarj->TITULAR  with tarjetas->titular
                  Replace cta_tarj->DNI      with tarjetas->dni
                  Replace cta_tarj->NTARJ    with tarjetas->nTarj
                  Replace cta_tarj->FECMOV   with dfeccierre
                  Replace cta_tarj->FECALT   with dfeccierre
                  Replace cta_tarj->CODINT   with 4
                  Replace cta_tarj->DEBE     with liquida->EXCESO
                  Replace cta_tarj->NROLIQ   with dNroLiq
               endif
            endif
            if !Empty(Round(tDebitos,2))
               cta_tarj->(ndbappend())
               replace cta_tarj->USERID   with n_UserId()
               Replace cta_tarj->TITULAR  with tarjetas->titular
               Replace cta_tarj->DNI      with tarjetas->dni
               Replace cta_tarj->NTARJ    with tarjetas->nTarj
               Replace cta_tarj->FECMOV   with dfeccierre
               Replace cta_tarj->FECALT   with dfeccierre
               Replace cta_tarj->CODINT   with 7
               Replace cta_tarj->DEBE     with tDebitos
               Replace cta_tarj->NROLIQ   with dNroLiq
            endif
         EndIf
      EndIf
      tarjetas->(dbSkip())
   EndDo
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
   dbCommitAll() //nota este proceso fue modificado para no commit y no unlock
   ndbunlockAll() //para que sea mas rapido
endif
restore Screen From Scr
Return nil

Function en_AJT(titu,fec,xtarj)
local rta:= .f.
local btarj
btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@fec,date())
CAJ_Tarj->(ordSetFocus(1))
CAJ_Tarj->(cmpReturn(titu+1,,1,.t.))
CAJ_Tarj->(dbSkip(-1))
if CAJ_Tarj->titular==titu
   ifnil(@xTarj,caj_tarj->ntarj)
   rta:= .t.
   if !empty(caj_Tarj->cancela)
      rta:= .f.
      if caj_tarj->ntarj==xTarj
         rta:=.t.
      endif
   endif
else
   //mando al eof()
   caj_tarj->(dbGoto(lastrec()+1))
endif
Return rta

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

*********************
Function ActRecurso(x,lpt,tprn)
Local rta
//rta:= val(recursos->(cmpReturn(x,{|| nRLock(),lpt:= ObtPuertoForm(x),tprn:= ObtTparaF(x),Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),lpt:= "LPT1",tprn:= 1,Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta
