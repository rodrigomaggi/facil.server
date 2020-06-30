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
            Tarjetas->(dbSkip())
            Loop
         endif
         tdebitos:= 0
         if debitos->( cmpReturn( dtos(atod({01,dmes,dano}))+Str(tarjetas->titular),,1,.t. ) )
            While debitos->(!Eof() .and. fecha==atod({01,dmes,dano}) .and. titular==tarjetas->titular)
               tDebitos+= debitos->importe
               debitos->(dbSkip())
            EndDo
         endif
         if !Empty(liquida->SELLADOS)
            //agregar sellados
            imputarj->(ndbappend())
            imputarj->titular := tarjetas->titular
            imputarj->ntarj := tarjetas->ntarj
            imputarj->codint:= 3
            imputarj->fecha:= date()
            imputarj->liq:= liquida->nroLiq
            imputarj->venc:= date()
            imputarj->sellados:= liquida->sellados
         endif
         if !Empty(liquida->EXCESO)
            //agregar exceso
            imputarj->(ndbappend())
            imputarj->titular := tarjetas->titular
            imputarj->ntarj := tarjetas->ntarj
            imputarj->codint:= 9
            imputarj->fecha:= date()
            imputarj->liq:= liquida->nroLiq
            imputarj->venc:= date()
            imputarj->excesos:= liquida->exceso
         endif
         if !Empty(Round(tDebitos,2))
            //agregar debitos
            imputarj->(ndbappend())
            imputarj->titular := tarjetas->titular
            imputarj->ntarj := tarjetas->ntarj
            imputarj->codint:= 4
            imputarj->fecha:= date()
            imputarj->liq:= liquida->nroLiq
            imputarj->venc:= date()
            imputarj->capital:= tDebitos
         endif
         if !Empty(liquida->INTERESES)
            //agregar intereses
            imputarj->(ndbappend())
            imputarj->titular := tarjetas->titular
            imputarj->ntarj := tarjetas->ntarj
            imputarj->codint:= 5
            imputarj->fecha:= date()
            imputarj->liq:= liquida->nroLiq
            imputarj->venc:= date()
            imputarj->punitorios:= liquida->INTERESES
         endif
         ImputaMov(tarjetas->titular,tarjetas->ntarj,0,"",liquida->nroLiq,0,atod({01,07,99}))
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

**************************
Function ImputaMov(titu,xntarj,t_pago,xrec,xliq,xcup,xvenc)

   //controlar total a cuenta
   if xvenc = nil
      cierres->(dbSetOrder(2))
      cierres->(dbSeek(date(),.t.))
      xvenc:= cierres->(atod({01,mes,ano}))
      cierres->(dbSetOrder(1))
   endif
   t_capital:= 0
   t_interes:= 0
   t_gastos:= 0
   t_punitorios:= 0
   t_sellados:= 0
   t_excesos:= 0
   t_acuenta:= 0
   imputarj->(dbSeek(str(titu,8),.f.))
   while imputarj->(!Eof() .and. titular==titu)
      ok:= .t.
      if imputarj->codint==1 .and. imputarj->venc>xvenc
         ok:= .f.
      endif
      if ok
         t_capital+= imputarj->capital
         t_interes+= imputarj->interes
         t_gastos+= imputarj->gastos
         t_punitorios+= imputarj->punitorios
         t_sellados+= imputarj->sellados
         t_excesos+= imputarj->excesos
         t_acuenta+= imputarj->acuenta
      endif
      imputarj->(dbSkip())
   enddo

   if round(t_pago,2) <> 0 .or. round(t_acuenta,2) <> 0

      totacuenta:= t_acuenta

      //primero imputo el monto acuenta
      ia_capital:= 0
      ia_interes:= 0
      ia_gastos:= 0
      ia_punitorios:= 0
      ia_sellados:= 0
      ia_excesos:= 0
      ia_acuenta:= 0
      if t_acuenta > 0
         While .t.
            if t_capital > 0
               if t_capital > t_acuenta
                  ia_capital += t_acuenta
                  t_capital -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_capital += t_capital
                  t_acuenta-= t_capital
                  t_capital:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_sellados > 0
               if t_sellados > t_acuenta
                  ia_sellados += t_acuenta
                  t_sellados -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_sellados += t_sellados
                  t_acuenta-= t_sellados
                  t_sellados:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_excesos > 0
               if t_excesos > t_acuenta
                  ia_excesos += t_acuenta
                  t_excesos -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_esxcesos += t_excesos
                  t_acuenta-= t_excesos
                  t_excesos:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_gastos > 0
               if t_gastos > t_acuenta
                  ia_gastos += t_acuenta
                  t_gastos -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_gastos += t_gastos
                  t_acuenta-= t_gastos
                  t_gastos:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_interes > 0
               if t_interes > t_acuenta
                  ia_interes += t_acuenta
                  t_interes -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_interes += t_interes
                  t_acuenta-= t_interes
                  t_interes:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_punitorios > 0
               if t_punitorios > t_acuenta
                  ia_punitorios += t_acuenta
                  t_punitorios -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_punitorios += t_punitorios
                  t_acuenta-= t_punitorios
                  t_punitorios:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif
            exit
         enddo
      endif

      //ahora imputo el monto de pago
      ip_capital:= 0
      ip_interes:= 0
      ip_gastos:= 0
      ip_punitorios:= 0
      ip_sellados:= 0
      ip_excesos:= 0
      ip_acuenta:= 0
      if t_pago > 0
         While .t.
            if t_capital > 0
               if t_capital > t_pago
                  ip_capital += t_pago
                  t_capital -= t_pago
                  t_pago:= 0
                  exit
               else
                  ip_capital += t_capital
                  t_pago-= t_capital
                  t_capital:= 0
                  if t_pago <= 0
                     exit
                  endif
               endif
            endif

            if t_sellados > 0
               if t_sellados > t_pago
                  ip_sellados += t_pago
                  t_sellados -= t_pago
                  t_pago:= 0
                  exit
               else
                  ip_sellados += t_sellados
                  t_pago-= t_sellados
                  t_sellados:= 0
                  if t_pago <= 0
                     exit
                  endif
               endif
            endif

            if t_excesos > 0
               if t_excesos > t_pago
                  ip_excesos += t_pago
                  t_excesos -= t_pago
                  t_pago:= 0
                  exit
               else
                  ip_excesos += t_excesos
                  t_pago-= t_excesos
                  t_excesos:= 0
                  if t_pago <= 0
                     exit
                  endif
               endif
            endif

            if t_gastos > 0
               if t_gastos > t_pago
                  ip_gastos += t_pago
                  t_gastos -= t_pago
                  t_pago:= 0
                  exit
               else
                  ip_gastos += t_gastos
                  t_pago-= t_gastos
                  t_gastos:= 0
                  if t_pago <= 0
                     exit
                  endif
               endif
            endif

            if t_interes > 0
               if t_interes > t_pago
                  ip_interes += t_pago
                  t_interes -= t_pago
                  t_pago:= 0
                  exit
               else
                  ip_interes += t_interes
                  t_pago-= t_interes
                  t_interes:= 0
                  if t_pago <= 0
                     exit
                  endif
               endif
            endif

            if t_punitorios > 0
               if t_punitorios > t_pago
                  ip_punitorios += t_pago
                  t_punitorios -= t_pago
                  t_pago:= 0
                  exit
               else
                  ip_punitorios += t_punitorios
                  t_pago-= t_punitorios
                  t_punitorios:= 0
                  if t_pago <= 0
                     exit
                  endif
               endif
            endif
            exit
         enddo
      endif

      //agrego la imputacion

      if !((ia_capital+ip_capital)==0 .and. (ia_interes+ip_interes)==0 .and. (ia_gastos+ip_gastos)==0 .and. (ia_punitorios+ip_punitorios)==0 .and. (ia_sellados+ip_sellados)==0 .and. (ia_excesos+ip_excesos)==0 .and. (-totacuenta + (t_pago+t_acuenta))==0)
         imputarj->(ndbappend())
         imputarj->titular := titu
         imputarj->ntarj := xntarj
         imputarj->codint:= 2
         imputarj->fecha:= date()
         imputarj->recibo:= xrec
         imputarj->liq:= xliq
         imputarj->cupon:= xcup
         imputarj->venc:= date()
         imputarj->capital:= -(ia_capital+ip_capital)
         imputarj->interes:= -(ia_interes+ip_interes)
         imputarj->gastos:= -(ia_gastos+ip_gastos)
         imputarj->punitorios:= -(ia_punitorios+ip_punitorios)
         imputarj->sellados:= -(ia_sellados+ip_sellados)
         imputarj->excesos:= -(ia_excesos+ip_excesos)
         imputarj->acuenta:= -totacuenta + (t_pago+t_acuenta)
         imputarj->(ndbunlock())
         imputarj->(dbcommit())
      endif
   endif

Return
