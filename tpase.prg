#INCLUDE "print.ch"
#INCLUDE "inkey.ch"

**************************
Procedure TPases(pDni)
* cargas en accion judicial de tarjetas
local scr:= saveScreen(),xDNI:= 0,lpt,msaldo:= 0,Tarj:= Space(19),xCodigo:= 0,numRec:= 0,lCancela:= " ",lImprime:= " ",xMarti:= " "
local dmes:= 0,dano:= 0,saux,xDescuAcu:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
local adbfs
if !n_login()
   return
endif
While .t.
   nRecu(10,10,22,78)
   if pDni==nil
      @ 11,11 Say "DNI:" color ngetcolor(6) Get xDNI Picture "99999999" Valid {|| xx:= ayuTarj(@xDNI,@Tarj,.t.), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx}
      Read
      if LastKey()==27
         exit
      endif
   else
      xdni:= pDni
      adbfs:= savedbfs()
      if !mae_cli->(cmpreturn(xdni,,1,.f.))
         Error("Cliente no encontrado")
         exit
      endif
      if !tarjetas->(cmpreturn(xdni,,1,.f.))
         Error("Tarjeta no encontrada")
         exit
      endif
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
      // ver si quiere cambiar de abogado
      xinijuicio:= " "
      xAbog:= caj_tarj->abogado
      @ 12,11 Say "PERSONA ESTA EN ABOGADO           " color ngetcolor(6)
      @ 13,11 Say "PASAR A OTRO ABOGADO              " color ngetcolor(6)
      @ 16,11 Say "ABOGADO:" Get xAbog Picture "99999" color ngetcolor(6) Valid {|| x:= AyuAbogado(@xAbog) .and. !str(xAbog,1)$"05",say(abogado->nombre,16,40),x}
      if empty(caj_tarj->fec2)
         @ 17,11 Say "INICIAR JUICIO:" Get xIniJuicio Picture "!" valid xIniJuicio$"SN"
      endif
      Read
      if lastkey()<>27
         if xabog==4
	    //para sacar de abogado...
	    //solo se puede sacar si no hubo liquidacion
            Start_TTS()
	    cta_tarj->(dbsetorder(1))
	    cta_tarj->(dbseek(str(xdni,8),.f.,.t.))
	    if cta_tarj->codint<>11
	       error("Esta persona no tiene el pase a legales en la cuenta corriente")
	       Loop
	    endif
	    xfecpase:= cta_tarj->fecmov
	    //ver si ya se volvio a liquidar
	    cierres->(dbsetorder(2))
	    cierres->(dbseek(xfecpase,.t.))
	    if cierres->feccierre<mydate()
	       //quiere decir que el cierre donde debio liquidar esta tarjeta
	       //ya ocurrio
	       Error("Liquidacion Ya Efectuada","el dia "+dtoc(cierres->feccierre))
	       Loop
	    endif
            if !aj_tarj->(dbseek(str(xdni,8)+dtos(xfecpase),.f.))
	       Error("Error en archivo de movimientos de accion judicial")
	       Loop
	    endif

	    if confirm("confirma el retorno a extrajudicial?",{"Si","No"})==1
	       cta_tarj->(nrlock())
	       cta_tarj->(dbdelete())
               caj_Tarj->(nrlock())
               if caj_tarj->FecAbog==xfecpase
                  Replace caj_Tarj->FecAbog  with ctod("")
               endif
               PaseAbog(Caj_Tarj->titular,,,Caj_Tarj->Abogado,xAbog,mydate())
               caj_Tarj->(nrlock())
               replace caj_tarj->ABOGADO  with xabog
               replace caj_tarj->USERID   with n_UserId()
               Replace caj_Tarj->Fec2 with ctod("")
	           Replace caj_tarj->fec3 with ctod("")
               caj_tarj->deudajudi := 0
               caj_tarj->fecjudi:= ctod("")
	           aj_tarj->(nrlock())
	           aj_tarj->(dbdelete())
               if Cup_Item->(cmpReturn(Str(xdni,8),,3,.f.))
                  Cup_Item->(ordSetFocus(3))
                  while Cup_Item->(!Eof() .and. titular==xdni)
                     if left(cup_item->nroliq,2)=="TJ"
                        cup_Item->(nRLock())
                        Replace cup_Item->nroliq with ""
                     endif
                     cup_Item->(dbSkip())
                  endDo
                  Cup_Item->(ordSetFocus(1))
               endif
               ndbunlockall()
               dbCommitAll()
               End_TTS()
               boleAutom(8,xdni) //abogado
            endif
            ////
	    Loop
	 endif
         if xabog<>caj_tarj->abogado
            if confirm("confirma pase de abogado",{"Si","No"})==1
               caj_tarj->(nrlock())
               if empty(caj_tarj->FecAbog)
                  Replace caj_Tarj->FecAbog with mydate()
               endif
               if xinijuicio=="S"
                  Replace caj_Tarj->Fec2 with mydate()
               endif
               PaseAbog(Caj_Tarj->titular,,,Caj_Tarj->Abogado,xAbog,mydate())
               caj_tarj->(nrlock())
               Replace caj_Tarj->Abogado with xAbog
    	       if xabog==6
  	             Replace caj_tarj->fec3 with mydate()
	          endif	  
               caj_Tarj->(ndbunlock())
               caj_Tarj->(dbCommit())
            endif
         endif
      endif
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
   xIniJuicio:= " "
   if !xejt
      @ 12,11 Say "PERSONA NO ESTA EN EXTRA JUDICIAL" color ngetcolor(6)
      @ 15,11 Say "SALDO CTA.CTE.: "+Str(mSaldo,10,2)+" U.PAGO:"+Dtoc(xFechaUP) color ngetcolor(6)
      auxren:= 16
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
                     aAdd(aCre,{mae_cred->codop,mae_cred->nrocred,mae_cred->codgara})
                     upago:= ctod('')
                     cta_Cte->(dbSetOrder(1))
                     cta_cte->(dbSeek(mae_cred->(CODOP+STR(NROCRED)),.f.))
                     while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
                        if cta_cte->codint==2 .and. cta_cte->fecalt>upago
                           upago:= cta_cte->fecalt
                        endif
                        cta_cte->(dbSkip())
                     enddo
                     @ auxren,11 Say "Credito: "+mae_cred->codop+str(mae_cred->nrocred)+" MORA:"+str(GetMora(),3)+" U.P."+DTOC(upago)
                  endif
               endif
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
   else
      xAbog:= 0
      xIniJuicio:= " "
      @ 12,11 Say "PERSONA NO ESTA EN ABOGADO        " color ngetcolor(6)
      @ 15,11 Say "SALDO CTA.CTE.: "+Str(mSaldo,10,2) color ngetcolor(6)
      @ 16,11 Say "ABOGADO:" Get xAbog Picture "99999" color ngetcolor(6) Valid {|| x:= AyuAbogado(@xAbog) .and. !str(xAbog,1)$"045",say(abogado->nombre,16,40),x}
      if empty(caj_tarj->fec2)
         @ 17,11 Say "INICIAR JUICIO:" Get xIniJuicio Picture "!" valid xIniJuicio$"SN"
      endif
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
         Replace cta_tarj->FECMOV   with mydate()
         Replace cta_tarj->FECALT   with mydate()
         Replace cta_tarj->CODINT   with 11
         Replace cta_tarj->HABER    with mSaldo
         caj_Tarj->(nrlock())
         //replace caj_Tarj->DEUDA    with mSaldo
         if empty(caj_tarj->FecAbog)
            Replace caj_Tarj->FecAbog  with mydate()
         endif
         PaseAbog(Caj_Tarj->titular,,,Caj_Tarj->Abogado,xAbog,mydate())
         caj_tarj->(nrlock())
         replace caj_tarj->ABOGADO  with xabog
         replace caj_tarj->USERID   with n_UserId()
         if caj_tarj->ABOGADO==6
            caj_tarj->deudajudi := mSaldo
            caj_tarj->fecjudi:= mydate()
	    caj_tarj->fec3:= mydate()
         endif
         xNroInt := caj_tarj->nroint
         aj_tarj->(ndbAppend())
         replace aj_tarj->TITULAR  with xDNI
         replace aj_tarj->FECMOV   with mydate()
         replace aj_tarj->DEBE     with mSaldo
         replace aj_tarj->HABER    with 0
         replace aj_tarj->CODINT   with 1
         replace aj_tarj->SUCURSAL with Val(GetEnv("SUC"))
         replace aj_tarj->NROINT   with xNroInt
         if Cup_Item->(cmpReturn(Str(xdni,8),,3,.f.))
            Cup_Item->(ordSetFocus(3))
            while Cup_Item->(!Eof() .and. titular==xdni)
               if empty(cup_item->nroliq)
                  cup_Item->(nRLock())
                  Replace cup_Item->nroliq with "TJ"+DTOC(mydate())
               endif
               cup_Item->(dbSkip())
            endDo
            Cup_Item->(ordSetFocus(1))
         endif
         if xinijuicio=="S"
            Replace caj_Tarj->Fec2 with mydate()
            JPrnResu(caj_tarj->titular)
         endif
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
         replace caj_Tarj->FECHA    with mydate()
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
         //pasar creditos
         xcred:= .f.
         if confirm("Pasar Credito",{"Si","No"})==1
            For i:= 1 to len(aCre)
               if !en_ajc(aCre[i,1],aCre[i,2])
                  caj_Cred->(ordSetFocus(0))
                  caj_Cred->(dbGoBottom())
                  xNroInt:= caj_Cred->NroInt+1
                  caj_Cred->(ndbappend())
                  replace caj_Cred->CODOP    with aCre[i,1]
                  replace caj_Cred->NROCRED  with aCre[i,2]
                  replace caj_Cred->FECHA with mydate()
                  replace caj_Cred->TIPO with 1 // revisar tipos
                  replace caj_Cred->DEUDA with mSaldo
                  replace caj_Cred->NROINT with xNroInt
                  replace caj_Cred->ABOGADO with 4 //extrajudicial
                  caj_Cred->(ndbunlock())
                  caj_cred->(dbCommitAll())
                  mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
                  if aCre[i,3]>0
                     //pCartaExJud("C",aCre[i,3])
                  endif
                  xcred:= .t.
               endif
            endfor
         endif
         auxmodo:= "T"
         if xcred
            auxmodo:= "CT"
         endif
		 /*
         pCartaExJud(auxmodo,0)
         tgar:= tarjetas->garante
         if tgar>0
            pCartaExJud("T",tgar)
         endif
		 */
      endif
      dbunlockall()
      dbcommitall()
      Error("OPERACION FINALIZADA")
   endif
   if pDni<>nil
      exit
   endif
EndDo
if pDni<>nil
   restdbfs(adbfs)
endif
Restore Screen From Scr
Return


**************************
Procedure TReactiva()
* reactiva tarjetas que han cancelado en extrajudicial
local scr:= saveScreen(),xDNI:= 0,lpt,msaldo:= 0,Tarj:= Space(19),xCodigo:= 0,numRec:= 0,lCancela:= " ",lImprime:= " ",xMarti:= " "
local dmes:= 0,dano:= 0,saux,xDescuAcu:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
local xsaldo
if !n_login()
   return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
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
   xSaldo:= 0
   xAJ:= en_ajt(xdni,,tarjetas->ntarj)
   if xAj
      xejt:= !t_en_abo()
   else
      xejt:= .f.
   endif
   if xAj
      if xejt
         //esta en extrajudicial
         if Autorizado("EXTRASUP")
         //if //!empty(caj_tarj->cancela)
            //y esta cancelada
            if confirm("Quiere Sacar tarjeta de Ex.Judicial",{"No","Si"})==2
               xsaldo:= 0
               Cta_tarj->(ordSetFocus(1))
               Cta_tarj->(dbSeek(Str(caj_tarj->titular,8),.t.))
               While cta_tarj->(!Eof() .and. titular==caj_tarj->titular)
                   if cta_tarj->(eval(btarj))
                      if Cta_Tarj->Codint!=11
                         xSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
                      endif
                   endif
                   Cta_Tarj->(dbSkip())
               EndDo
               caj_tarj->(nrlock())
               PaseAbog(Caj_Tarj->titular,,,Caj_Tarj->Abogado,0,mydate())
               caj_tarj->(nrlock())
               haj_tarj->(ndbappend())
               haj_tarj->FECPASE         := mydate()
               haj_tarj->USERPASE        := n_userid()
               haj_tarj->PROPIO          := caj_tarj->PROPIO
               haj_tarj->TITULAR         := caj_tarj->TITULAR
               haj_tarj->FECHA           := caj_tarj->FECHA
               haj_tarj->FEC1            := caj_tarj->FEC1
               haj_tarj->FEC2            := caj_tarj->FEC2
               haj_tarj->FEC3            := caj_tarj->FEC3
               haj_tarj->CANCELA         := caj_tarj->CANCELA
               haj_tarj->TIPO            := caj_tarj->TIPO
               haj_tarj->DEUDA           := caj_tarj->DEUDA
               haj_tarj->NTARJ           := caj_tarj->NTARJ
               haj_tarj->NROINT          := caj_tarj->NROINT
               haj_tarj->NROLIQ          := caj_tarj->NROLIQ
               haj_tarj->FECVEN          := caj_tarj->FECVEN
               haj_tarj->ABOGADO         := caj_tarj->ABOGADO
               haj_tarj->FECCIERRE       := caj_tarj->FECCIERRE
               haj_tarj->GASTOSAJ        := caj_tarj->GASTOSAJ
               haj_tarj->FECUPAG         := caj_tarj->FECUPAG
               haj_tarj->FECABOG         := caj_tarj->FECABOG
               haj_tarj->DEUDANUE        := caj_tarj->DEUDANUE
               haj_tarj->FECDEUDA        := caj_tarj->FECDEUDA
               haj_tarj->DEUDAJUDI       := caj_tarj->DEUDAJUDI
               haj_tarj->GASTOSJUDI      := caj_tarj->GASTOSJUDI
               haj_tarj->FECJUDI         := caj_tarj->FECJUDI
               haj_tarj->USERID          := caj_tarj->USERID
               haj_tarj->CTABAN          := caj_tarj->CTABAN
               haj_tarj->FECBAN          := caj_tarj->FECBAN
               haj_tarj->INTNODEV        := caj_tarj->INTNODEV
               haj_tarj->SALDO           := xsaldo
               caj_tarj->(dbdelete())
               dbunlockAll()
               dbCommitAll()
            endif
         endif
      endif
   endif
EndDo
Restore Screen From Scr
Return
