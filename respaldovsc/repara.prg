#include "print.ch"
carred(.f.)

startprn()
select caj_Tarj
go top
While !eof()
   xtitu:= titular
   if abogado==4
      //no tiene que tener cierre de cta cte
      //ni movimientos en aj_tarj
      if aj_tarj->(dbSeek(str(xtitu,8),.f.))
         ? "ExJ Error en ",xtitu
         //borrar el movimiento
         aj_tarj->(nrlock())
         aj_tarj->(dbDelete())
      endif
      //control de cierre
      cta_tarj->(dbSeek(str(xtitu,8),.f.))
      while cta_tarj->(!eof() .and. titular==xtitu)
         if cta_tarj->codint==11
            ? "ExJ error ctatarj 11",xtitu
            //borrar el movimiento
            cta_tarj->(nrlock())
            cta_tarj->(dbDelete())
         endif
         cta_tarj->(dbSkip())
      enddo
      if Cup_Item->(cmpReturn(Str(xtitu,8),,3,.f.))
         Cup_Item->(ordSetFocus(3))
         while Cup_Item->(!Eof() .and. titular==xtitu)
            if left(cup_item->nroliq,2)=="TJ"
               ? "ExJ error cupones",xtitu
               cup_Item->(nRLock())
               Replace cup_Item->nroliq with ""
            endif
            cup_Item->(dbSkip())
         endDo
         Cup_Item->(ordSetFocus(1))
      endif
   else
      //si tiene
      if !aj_tarj->(dbSeek(str(xtitu,8),.f.))
         ? "Leg Error en ",xtitu
         //agregar el movim
         aj_tarj->(ndbAppend())
         replace aj_tarj->TITULAR  with xtitu
         replace aj_tarj->FECMOV   with caj_tarj->fecabog
         replace aj_tarj->DEBE     with caj_tarj->deuda
         replace aj_tarj->HABER    with 0
         replace aj_tarj->CODINT   with 1
         replace aj_tarj->SUCURSAL with Val(GetEnv("SUC"))
         replace aj_tarj->NROINT   with caj_tarj->NroInt
      endif
      //control de cierre
      x11:= .f.
      xsaldo:= 0
      cta_tarj->(dbSeek(str(xtitu,8),.f.))
      while cta_tarj->(!eof() .and. titular==xtitu)
         if cta_tarj->codint==11
            x11:= .t.
         else
            xsaldo+= cta_tarj->(debe-haber)
         endif
         cta_tarj->(dbSkip())
      enddo
      if !x11
         ? "Leg error ctatarj 11",xtitu
         //agregar el movimiento
         //con fecha de pase al abogado
         cta_tarj->(ndbAppend())
         Replace cta_tarj->TITULAR  with xtitu
         Replace cta_tarj->DNI      with xtitu
         Replace cta_tarj->NTARJ    with caj_tarj->nTarj
         Replace cta_tarj->FECMOV   with caj_tarj->fecAbog
         Replace cta_tarj->FECALT   with caj_tarj->fecAbog
         Replace cta_tarj->CODINT   with 11
         Replace cta_tarj->HABER    with xSaldo
      endif
      if Cup_Item->(cmpReturn(Str(xtitu,8),,3,.f.))
         Cup_Item->(ordSetFocus(3))
         while Cup_Item->(!Eof() .and. titular==xtitu)
            if empty(cup_item->nroliq)
               cup_Item->(nRLock())
               Replace cup_Item->nroliq with "TJ"+DTOC(caj_tarj->fecAbog)
            endif
            cup_Item->(dbSkip())
         endDo
         Cup_Item->(ordSetFocus(1))
      endif
   endif
   select caj_tarj
   dbSkip()
EndDo
eject
endprn()
return


**************************
Procedure reppase()
* cargas en accion judicial de tarjetas
local scr:= saveScreen(),xDNI:= 0,lpt,msaldo:= 0,Tarj:= Space(19),xCodigo:= 0,numRec:= 0,lCancela:= " ",lImprime:= " ",xMarti:= " "
local dmes:= 0,dano:= 0,saux,xDescuAcu:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
if !n_login()
   return
endif
While .t.
   nRecu(10,10,22,78)
   @ 11,11 Say "DNI:" color ngetcolor(6) Get xDNI Picture "99999999" Valid {|| xx:= ayuTarj(@xDNI,@Tarj,.t.), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx}
   Read
   if LastKey()==27
      exit
   endif
   //
   mSaldo:= 0
   xAJ:= en_ajt(xdni,,tarjetas->ntarj)
   if xAj
      xejt:= !t_en_abo()
   else
      xejt:= .f.
   endif
   if xAj .and. !xejt
      //ya esta en legales
      //y en abogado
      exit
   endif
   if !xAj .or. xejt
      // si la persona no esta el legales
      // o si aun esta en extrajudic.
      xPer:= GetCAnt()
      dCierreAnt:= cierres->FecCierre
      xPer:= GetCAct()
      dCierreAct:= cierres->FecCierre
      dFecVenc:= cierres->fecvenc
      if Empty(xPer)
         Error("No esta cargado el archivo de cierres")
         Return
      endif
      dmes:= xPer[2]
      dano:= xPer[1]
      dmes1:= dmes+1
      dano1:= dano
      if dmes1>12
         dmes1:=1
         dano1++
      endif
      // calcular importe de deuda para pasar a legales
      msaldo:= 0
      ttotImp:= 0
      // calcular intereses desde el ultimo pago o ultimo resumen a hoy
      xFechaUP:= ctod('')
      Cta_tarj->(ordSetFocus(1))
      Cta_tarj->(dbSeek(Str(xdni,8),.t.))
      While cta_tarj->(!Eof() .and. titular==xdni)
          if cta_tarj->(eval(btarj))
             if Cta_Tarj->Codint!=11
                mSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
             endif
             if Cta_Tarj->Codint==2
                xFechaUP:= Cta_Tarj->FecMov
             EndIf
          endif
          Cta_Tarj->(dbSkip())
      EndDo
      xImpo:= mSaldo
      //calcular sellado de compras futuras
      totcomp:= 0
      cupones->(dbSetOrder(2))
      cup_item->(dbSetOrder(3))
      cup_item->(dbSeek(str(xdni),.f.))
      while cup_item->(!Eof() .and. titular==xdni)
         if cup_item->(eval(btarj))
            if cup_item->(empty(nroliq))
               cupones->(dbSeek(cup_item->nrocupon,.f.))
               totcomp+= cupones->impCuota
            endif
         endif
         cup_item->(dbskip())
      endDo
      hSellados:= 0 //Round((totcomp)*param->sellado,2) 21/11/97
   endif
   if !xejt
      @ 12,11 Say "PERSONA NO ESTA EN EXTRA JUDICIAL" color ngetcolor(6)
      @ 15,11 Say "SALDO CTA.CTE.: "+Str(mSaldo,10,2) color ngetcolor(6)
   else
      xAbog:= 0
      @ 12,11 Say "PERSONA NO ESTA EN ABOGADO        " color ngetcolor(6)
      @ 15,11 Say "SALDO CTA.CTE.: "+Str(mSaldo,10,2) color ngetcolor(6)
      @ 16,11 Say "ABOGADO:" Get xAbog Picture "99999"
      Read
   endif
   if Confirm("CONFIRMA CARGA?",{"Si","No"})==1
      if !Autorizado("ACJUD")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Loop
      endif
      if xejt
         //este movimiento es para cerrar la cta cte
         Start_TTS()
         cta_tarj->(ndbappend())
         replace cta_tarj->USERID   with n_UserId()
         Replace cta_tarj->TITULAR  with xdni
         Replace cta_tarj->DNI      with xdni
         Replace cta_tarj->NTARJ    with tarjetas->nTarj
         Replace cta_tarj->FECMOV   with date()
         Replace cta_tarj->FECALT   with date()
         Replace cta_tarj->CODINT   with 11
         Replace cta_tarj->HABER    with mSaldo
         caj_Tarj->(nrlock())
         replace caj_Tarj->DEUDA    with mSaldo
         Replace caj_Tarj->FecAbog  with date()
         replace caj_tarj->ABOGADO  with xabog
         replace caj_tarj->USERID   with n_UserId()
         xNroInt := caj_tarj->nroint
         aj_tarj->(ndbAppend())
         replace aj_tarj->TITULAR  with xDNI
         replace aj_tarj->FECMOV   with date()
         replace aj_tarj->DEBE     with mSaldo
         replace aj_tarj->HABER    with 0
         replace aj_tarj->CODINT   with 1
         replace aj_tarj->SUCURSAL with Val(GetEnv("SUC"))
         replace aj_tarj->NROINT   with xNroInt
         ndbunlockall()
         dbCommitAll()
         End_TTS()
         boleAutom(9,xdni) //abogado
      else
         //este movimiento es para cerrar la cta cte
         Start_TTS()
         caj_Tarj->(ordSetFocus(0))
         caj_Tarj->(dbGoBottom())
         xNroInt:= caj_Tarj->NroInt+1
         caj_Tarj->(ndbappend())
         replace caj_Tarj->TITULAR  with xDNI
         replace caj_Tarj->FECHA    with date()
         replace caj_Tarj->FECUPAG  with xFechaUP
         replace caj_Tarj->TIPO     with 1 // revisar tipos
         replace caj_Tarj->DEUDA    with mSaldo
         replace caj_Tarj->NTARJ    with Tarjetas->NTarj
         replace caj_Tarj->NROINT   with xNroInt
         replace caj_tarj->ABOGADO  with 4
         replace caj_tarj->USERID   with n_UserId()
         ndbunlockall()
         dbCommitAll()
         End_TTS()
         boleAutom(8,xdni) //extrajudicial
      endif
      //ver creditos
      //pasar todos los cr‚ditos que tenga con saldo previo preguntar
      aCre:= {}
      crta1:= mae_Cred->(cmpReturn(xDni,,1,.f.))
      if crta1
         //existen credito personales
         mae_Cred->(cmpReturn(xDni,,1,.f.,,btarj))
         mae_cred->(ordSetFocus(1))
         While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
            if mae_cred->(eval(btarj))
               if !en_ajc(mae_cred->codop,mae_cred->nrocred)
                  if mae_cred->cuotAdeu>0
                     aAdd(aCre,{mae_cred->codop,mae_cred->nrocred})
                  endif
               endif
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
      For i:= 1 to len(aCre)
         if !en_ajc(aCre[i,1],aCre[i,2])
            caj_Cred->(ordSetFocus(0))
            caj_Cred->(dbGoBottom())
            xNroInt:= caj_Cred->NroInt+1
            caj_Cred->(ndbappend())
            replace caj_Cred->CODOP    with aCre[i,1]
            replace caj_Cred->NROCRED  with aCre[i,2]
            replace caj_Cred->FECHA with date()
            replace caj_Cred->TIPO with 1 // revisar tipos
            replace caj_Cred->DEUDA with mSaldo
            replace caj_Cred->NROINT with xNroInt
            replace caj_Cred->ABOGADO with 4 //extrajudicial
            caj_Cred->(ndbunlock())
            caj_cred->(dbCommitAll())
         endif
      endfor
      //
      Error("OPERACION FINALIZADA")
   endif
   exit
EndDo
Restore Screen From Scr
Return
