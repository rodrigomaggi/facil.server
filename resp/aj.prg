#INCLUDE "PRINT.CH"
#INCLUDE "INKEY.CH"

*********************************
Procedure DepJud()
if !n_Login()
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(4,5,24,78)
   xdni:= 0
   xcodop:= "   "
   xnumero:= 0
   xtarjeta:= space(19)
   xcta:= space(15)
   @ 5,6 Say "CUENTA:" get xcta Picture "@!" valid !empty(xcta) .and. ctajud->(cmpreturn(xcta,,1,.f.))
   read
   if lastkey()==K_ESC
      exit
   endif
   depjud->(dbSetOrder(4))
   depjud->(dbSeek(xcta+dtos(fstday(date())),.t.))
   xvolver:= .f.
   while depjud->(!eof()  .and. ctabanc==xcta)
      if depjud->importe > 10
         if !Autorizado("EXTRASUP")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO","SALDO CARGADO "+str(depjud->importe)+" "+dtoc(depjud->fecha))
            xvolver:= .t.
            exit
         endif
      endif
      depjud->(dbSkip())
   enddo
   if xvolver
      loop
   endif
   aCli:= {}
   sCli:= {}
   select ctajud
   dbSetOrder(1)
   dbSeek(xcta,.f.)
   while !Eof() .and. ctabanc==xcta
      if empty(titular)
         mae_cred->(cmpreturn(ctajud->(codop+str(nrocred)),,3,.f.))
         mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
         aAdd(sCli,alltrim(mae_cli->nombre))
         aAdd(aCli,{mae_cred->codsolic,0,"C"})
         xpos:= len(scli)

         axjuzgado:= 0
         xAjC:= en_ajc(mae_cred->codop,mae_cred->nrocred) .and. !empty(caj_cred->fec2) .and. empty(caj_cred->cancela)
         if xAJC
            //buscar juzgado
            xbuscar:= space(19)+mae_cred->codop+str(mae_cred->nrocred)
            infabog->(dbSetOrder(1))
            if infabog->(dbSeek(xbuscar,.f.))
               while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
                  if !empty(infabog->nrosecreta)
                     axjuzgado:= infabog->nrosecreta
                     fxjuzgado:= infabog->fecha
                  endif
                  infabog->(dbSkip())
               enddo
            endif
         endif
         if axjuzgado<>0
            SECRETAR->(cmpReturn(axjuzgado,,1,.f.))
            sCli[xpos] += "CRE."+MAE_CRED->(alltrim(CODOP)+"/"+ALLTRIM(STR(NROCRED)))+" EN JUZ:"+secretar->(STR(JUZGADO)+'-'+alltrim(SECRETARIA))+" "+abogado->(cmpReturn(caj_cred->abogado,{|| alltrim(nombre) },1,.f.))
            aCli[xpos,2]:= caj_cred->(recno())
         endif
      else
         mae_cli->(cmpreturn(ctajud->titular,,1,.f.))
         aAdd(sCli,alltrim(mae_cli->nombre)+"/")
         aAdd(aCli,{ctajud->titular,0,"T"})
         xpos:= len(sCli)

         ////////
         xdni:= ctajud->titular

         if tarjetas->(cmpreturn(xdni,,1,.f.))
            axjuzgado:= 0
            xtarjeta:= tarjetas->ntarj
            xAJT:= en_ajt(xdni) .and. !empty(caj_tarj->fec2) .and. empty(caj_tarj->cancela)
            if xAJT
               //buscar juzgado
               xbuscar:= tarjetas->ntarj+space(3)+str(0,10)
               infabog->(dbSetOrder(1))
               if infabog->(dbSeek(xbuscar,.f.))
                  while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
                     if !empty(infabog->nrosecreta)
                        axjuzgado:= infabog->nrosecreta
                        fxjuzgado:= infabog->fecha
                     endif
                     infabog->(dbSkip())
                  enddo
               endif
            endif
            if axjuzgado<>0
               SECRETAR->(cmpReturn(axjuzgado,,1,.f.))
               sCli[xpos] += "TARJ JUZ.:"+secretar->(STR(JUZGADO)+'-'+alltrim(SECRETARIA))+" "+abogado->(cmpReturn(caj_tarj->abogado,{|| alltrim(nombre) },1,.f.))
               aCli[xpos,2]:= caj_tarj->(recno())
            endif
         endif
         ////////

      endif
      dbSkip()
   enddo
   if len(sCli)==0
      Error("Cuenta no registrada")
      Loop
   endif
   xxop:= confirm("Seleccione:",sCli,6,6,"M")
   if xxop==0
      Loop
   endif
   xdni := aCli[xxop,1]
   if aCli[xxop,3]=="T"
      if !empty(aCli[xxop,2])
         caj_tarj->(dbGoto(aCli[xxop,2]))
         ximporte:= 0
         @ 6,6 Say "Importe:" color ngetcolor(6) Get xImporte Picture "9999999.99"
         Read
         if lastKey()!=27
            depjud->(ndbAppend())
            depjud->CTABANC    := xcta
            depjud->TITULAR    := xdni
            depjud->FECHA      := date()
            depjud->IMPORTE    := ximporte
            depjud->USERID     := n_userid()
         EndIf
      Else
         Error("Tarjeta Cancelada o Sin Juzgado")
      endif
   Else
      if !empty(aCli[xxop,2])
         caj_cred->(dbGoto(aCli[xxop,2]))
         xImporte:= 0
         @ 6,6 Say "Importe:" color ngetcolor(6) Get xImporte Picture "9999999.99"
         Read
         if lastKey()!=27
            depjud->(ndbAppend())
            depjud->CTABANC    := xcta
            depjud->CODOP      := caj_cred->codop
            depjud->NROCRED    := caj_cred->nrocred
            depjud->FECHA      := date()
            depjud->IMPORTE    := ximporte
            depjud->USERID     := n_userid()
         Endif
      Else
         Error("Credito Cancelado o Sin Juzgado")
      endif
   endif
enddo
Return

Procedure ProyCob()
local scr:= saveScreen()
Local xdni:= 0
local Cod:= "   "
local Cre:= 0
Local aDatos:= {}, aIndices:= {}
Local aStru:= {}
Local Tarj:= Space(19)
aAdd(aStru, {"vto","C",5,0})
aAdd(aStru, {"importe" ,"N",10,2})

if !n_Login()
   Return
endif

auxdbf:= getnomdbfaux("pro",".dbf")
dbCreate(auxdbf,aStru)
nuse(auxdbf,,.f.,.t.,,"TEMPO")

aAdd(aDatos,{"VTO","M","VTO" ,"99/99",".T.","!empty(ctod('01/'+vto))",Nil   })
aAdd(aDatos,{"IMPORTE","M","IMPORTE","9999999.99" ,".T.","importe>=0",Nil   })

while .t.
   nRecu(5,5,10,70)
   @ 06,06 Say "Tarjeta:" Get xDNI Picture "99999999" Valid {|| xx:= xdni==0 .or. ayuTarj(@xDNI,@Tarj,.t.), If(xx .and. xdni>0,Say(mae_cli->nombre,06,45),Say(space(50),06,45)),xx}
   @ 07,06 Say "Codigo:      Cr‚dito: "
   @ 07,14 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1) when xdni==0
   @ 07,28 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2) when xdni==0
   Read
   if LastKey()==27
      exit
   endif
   if xdni==0
      @ 08,06 Say mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
      if mae_cred->propio$NOPROPIO
         Error("Credito no es propio")
         Loop
      endif
      xAJ:= en_ajc(cod,Cre)
      if !xAj
         Error("Credito no esta en legales")
         Loop
      Endif
   else
      if !en_ajt(xdni)
         Error("Tarjeta no esta en legales")
         Loop
      endif
   endif
   //grilla
   tempo->(ndbzap())
   aRec:= {}
   if xdni==0
      proycob->(dbSetOrder(1))
      proycob->(dbSeek(cod+str(cre,10),.f.))
      while proycob->(!Eof() .and. codop==cod .and. nrocred==cre)
         tempo->(ndbAppend())
         tempo->vto:= substr(dtoc(proycob->vto),4)
         tempo->importe:= proycob->importe
         aAdd(aRec,proycob->(recno()))
         proycob->(dbSkip())
      enddo
   else
      proycob->(dbSetOrder(2))
      proycob->(dbSeek(str(xdni,8),.f.))
      while proycob->(!Eof() .and. titular==xdni)
         tempo->(ndbAppend())
         tempo->vto:= substr(dtoc(proycob->vto),4)
         tempo->importe:= proycob->importe
         aAdd(aRec,proycob->(recno()))
         proycob->(dbSkip())
      enddo
   endif
   if len(aRec)>0
      if !Autorizado("ACJUD")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Loop
      endif
   endif
   for i:= 1 to 20
      tempo->(ndbAppend())
   endfor
   tempo->(dbGoTop())
   tempo->(abmTabla(10,5,20,70,aDatos))
   if confirm("Confirma datos",{"Si","No"})==1
      i:= 1
      tempo->(dbGoTop())
      while tempo->(!Eof())
         if !empty(ctod('01/'+tempo->vto)) .and. tempo->importe>=0
            if i<=len(aRec)
               proycob->(dbGoTo(aRec[i]))
               proycob->(nrlock())
               i++
            else
               proycob->(ndbAppend())
            endif
            proycob->fecha:= date()
            proycob->userid:= n_userid()
            if xdni==0
               proycob->codop:= cod
               proycob->nrocred:= cre
            else
               proycob->titular:= xdni
            endif
            proycob->vto:= ctod('01/'+tempo->vto)
            proycob->importe:= tempo->importe
         endif
         tempo->(dbSkip())
      enddo
      for p:= i to len(aRec)
         proycob->(dbGoTo(aRec[p]))
         proycob->(nrlock())
         proycob->(dbDelete())
      endfor
      dbunlockall()
      dbcommitall()
   endif
enddo
tempo->(nuse())
ferase(auxdbf)
restore Screen From Scr
Return

Procedure InfoProy()
//compara lo proyectado de cobranzas y lo realmente cobrado.
Local Scr:= SaveScreen()
Local xPer1:= xPer2:= space(7)
xabog:= 0
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Periodo desde:" Get xPer1 Picture "99/9999" valid !empty(ctod("01/"+xPer1))
   @ 7,6 Say "        hasta:" Get xPer2 Picture "99/9999" valid !empty(ctod("01/"+xPer2))
   @ 8,6 Say "Abogado:" color ngetcolor(6) Get xAbog  Picture "999" Valid {|| x:= AyuAbogado(@xAbog),say(abogado->nombre,8,40),x}
   read
   if lastkey()==27
      exit
   endif
   xop:= confirm("Seleccione:",{"Todos","Los que no registran pagos"})
   if xop==0
      loop
   endif
   h:= 1
   StartPrn(,1)
   gtotproy:= 0
   gtotcobr:= 0
   proycob->(dbSetOrder(3))
   proycob->(dbSeek(dtos(ctod("01/"+xPer1)),.f.))
   while proycob->(!Eof() .and. vto<=ctod("01/"+xPer2))
      auxvto:= proycob->vto
      xtotcobr:= 0
      xtotproy:= 0
      titProy(@h,xop)
      ? "Periodo:",substr(dtoc(auxvto),4)
      While proycob->(!eof() .and. vto==auxvto)
         //calcular cobraza en ese periodo
         xokabog:= .f.
         totadesc:= 0
         if !empty(proycob->codop)
            if en_ajc(proycob->codop,proycob->nrocred) .and. caj_cred->abogado==xabog
               xokabog:= .t.
               impupago->(dbSetOrder(1))
               impupago->(dbSeek(proycob->(codop+str(nrocred)),.f.))
               while impupago->(!Eof() .and. codop==proycob->codop .and. nrocred==proycob->nrocred)
                  if !empty(impupago->Recibo) .and. impupago->fecha>=auxvto .and. impupago->fecha<=lstday(auxvto)
                     totadesc+= impupago->(capital+interes+gastosrec+punitorios-descuentos)
                  endif
                  impupago->(dbSkip())
               enddo
            endif
         endif
         if !empty(proycob->titular)
            if en_ajt(proycob->titular) .and. caj_tarj->abogado==xabog
               xokabog:= .t.
               cta_tarj->(dbSetOrder(1))
               cta_Tarj->(dbSeek(str(proycob->titular,8)+dtos(auxvto),.t.))
               while cta_Tarj->(!Eof() .and. titular==proycob->titular .and. fecmov<=lstday(auxvto))
                  if !Empty(cta_tarj->nroRec)
                     do case
                     case cta_tarj->codint==2
                          totadesc+= cta_tarj->haber
                     case cta_tarj->codint==10
                          totadesc+= cta_tarj->haber
                     endcase
                  endif
                  cta_tarj->(dbSkip())
               enddo
               aj_tarj->(dbSetOrder(1))
               aj_Tarj->(dbSeek(str(proycob->titular,8)+dtos(auxvto),.t.))
               while aj_Tarj->(!Eof() .and. titular==proycob->titular .and. fecmov<=lstday(auxvto))
                  if !Empty(aj_tarj->Recibo)
                     if aj_Tarj->codint==2
                        totadesc+= aj_tarj->haber
                     endif
                  endif
                  aj_tarj->(dbSkip())
               enddo
            endif
         endif
         if xokabog
            if xop==1
               titProy(@h,xop)
               ? proycob->codop,proycob->nrocred,proycob->titular,proycob->importe
               ?? "",Str(totaDesc,10,2),"     %"+str(100/proycob->importe*totaDesc,7,2)
               xtotcobr+= totaDesc
               xtotproy+= proycob->importe
            else
               if Round(totaDesc,2)==0
                  titProy(@h,xop)
                  ? proycob->codop,proycob->nrocred,proycob->titular
                  if !empty(proycob->codop)
                     mae_cred->(cmpreturn(proycob->(codop+str(nrocred)),,3,.f.))
                     mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
                  else
                     mae_cli->(cmpreturn(proycob->titular,,1,.f.))
                  endif
                  ?? "",mae_cli->nombre
                  ?? "",proycob->importe
                  xtotproy+= proycob->importe
               endif
            endif
         endif
         proycob->(dbskip())
      enddo
      if xop==1
         ? "     Total del periodo:",str(xtotproy,10,2)
         ?? "",str(xtotcobr,10,2),"     %"+str(100/xtotproy*xtotcobr,7,2)
      else
         ? "                                              Total del periodo:",str(xtotproy,10,2)
      endif
      gtotproy+= xtotproy
      gtotcobr+= xtotcobr
   enddo
   if xop==1
      ? "     Total del general:",str(gtotproy,10,2)
      ?? "",str(gtotcobr,10,2),"     %"+str(100/gtotproy*gtotcobr,7,2)
   else
      ? "                                              Total del general:",str(gtotproy,10,2)
   endif
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

Function titProy(h,xop)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   if xop==1
      ? "Informe de Proyecciones de Cobranzas de Abogado",date(),"Hoja:",Str(h++,3)
      ? "Dr.:",abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
      ?
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? "   Credito     Tarjeta  Proyectado    Cobrado        Porc. "
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
       //123 1234567890 12345678 1234567890 1234567890      %1234567
   else
      ? Space(50),"Fecha:",date(),"Hoja:",Str(h++,3)
      ? "Dr.:",abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
      ?
      ? "                      Solicitamos informacion de los siguientes creditos"
      ? "pasados que estaba proyectado cobrar y no registran pagos."
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? "   Credito     Tarjeta  Cliente                                  Proyectado"
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
       //123 1234567890 12345678 1234567890123456789012345678901234567890 1234567890
   endif
endif
return


Procedure PrepJud()
Local Scr:= SaveScreen()
Local xdni:= 0
xmodo:= " "
xsuper:= .f.
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   if !(Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      return
   else
      xsuper:= .t.
   endif
endif
While .t.
   xdni:= _ultdni
   nRecu(1,1,23,78)
   @ 2,2 Say "DNI:" get xdni picture "99999999" Valid AyuCli(@xdni)
   read
   If lastkey()==27
      exit
   endif
   @ 2,35 say mae_cli->nombre
   if xsuper
      @ 3,2 Say "F7 - Baja Boletin F4 - Alta Boletin F10 - Accion a seguir"
   else
      @ 3,2 Say "F9 - Moratoria F10 - Accion a seguir F7 - Baja Boletin F4 - Alta Boletin"
      ok9:= SetKey(K_F9,{|| moratoria(xmodo,.f.)})
   endif
   ok10:= SetKey(K_F10,{|| cargaAcc(xdni)})
   ok7:= SetKey(K_F7,{|| borrabole(xdni)})
   ok4:= SetKey(K_F4,{|| WboAlta(xdni)})
   StartPrn(.t.,1)
   ? str(xdni,8),mae_cli->nombre
   prepjud->(dbSetOrder(1))
   prepjud->(dbSeek(str(xdni,8),.f.))
   while prepjud->(!Eof() .and. dni==xdni)
      ? prepjud->fecha,rm(alltrim(accion->(cmpreturn(prepjud->codint,{|| descrip},1,.f.)))+"/"+alltrim(prepjud->mensaje),12,1),alltrim(n_whoami(prepjud->userid))
      prepjud->(dbSkip())
   enddo
   //ver cheques de terceros
   aRta:= verCheques(xdni,.f.)
   if len(aRta)>0
      ? rm("informe de cheques de terceros",12,1)
      for i:= 1 to len(aRta)
         ? rm(aRta[i],12,1)
      endfor
   endif
   //informe de cobrador
   aMSG:= {}
   if infocob->(cmpReturn(xdni,,1,.f.))
      pv:= .t.
      While infoCob->(!Eof() .and. titular==xdni)
          if !empty(infocob->fecinfo)
             aAdd(aMsg,{Mae_Cli->(cmpreturn(xdni,{|| alltrim(nombre)},1,.f.,.t.))+" en Cobrador. Fecha de Informe: "+dtoc(infoCob->fecinfo)})
          else
             aAdd(aMsg,{Mae_Cli->(cmpreturn(xdni,{|| alltrim(nombre)},1,.f.,.t.))+" en Cobrador. Sin Informe: "+dtoc(infoCob->feccob)})
          endif
          if !empty(AllTrim(infoCob->informe1))
             aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1))
          endif
          if !empty(AllTrim(infoCob->informe2))
             aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2))
          endif
          if !empty(AllTrim(infoCob->informe3))
             aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3))
          endif
          pv:= .f.
          infoCob->(dbSkip())
      EndDo
      ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
      For i:= 1 to len(amsg)
         For j:= 1 to len(amsg[i])
            ? amsg[i,j]
         endfor
         ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
      endfor
   endif
   //ver seven
   aadh:= {}
   xcs:= 0
   if moroso->(cmpReturn(rdni(xdni),,1,.f.))
      ? "SEVEN: "
      While moroso->(!Eof()) .and. moroso->Doc==rdni(xdni)
         if aScan(aadh,moroso->adh)==0
            aAdd(aadh,moroso->adh)
            if pcol()+len(adherent->(cmpreturn(moroso->adh,{|| alltrim(RAZON)},1,.f.)))>75
               ?
            endif
            ?? adherent->(cmpreturn(moroso->adh,{|| alltrim(RAZON)+"-"},1,.f.))
         endif
         xcs++
         moroso->(dbSkip())
      EndDo
      ?? " CANT:",rm(alltrim(str(xcs,10,0)),12,1)
   endif
   //ver boletin
   boletin->(dbSetOrder(2))
   if boletin->(dbSeek(xdni,.f.))
      while boletin->(!Eof() .and. titular==xdni)
         ? "BOLETIN:",boletin->fecha,boletin->ntarj,RM(boletin->motivo+" "+mot_bole->(cmpreturn(boletin->codigo,{|| descrip},1,.f.)),12,1)
         boletin->(dbSkip())
      enddo
   endif
   //ver promesas sin cumplir
   promesas->(dbSetOrder(1))
   promesas->(dbSeek(str(xdni+1,8),.t.))
   promesas->(dbSkip(-1))
   if promesas->codigo==xdni
      if empty(promesas->fecrecibo)
         ? rm("EL "+dtoc(promesas->fecha)+" PROMETIO VENIR EL: "+dtoc(promesas->fecpago),12,1)
      endif
   endif
   //ver mensajes
   mensajes->(dbSetOrder(1))
   mensajes->(dbSeek(str(xdni,8),.f.))
   while mensajes->(!Eof() .and. codigo==xdni)
      ? mensajes->fecha,rm(mensajes->mensaje,10,1)
      mensajes->(dbSkip())
   enddo
   //ver si tiene tarjeta
   if tarjetas->(cmpReturn(xdni,,1,.f.)) .and. tarjetas->titular==xdni
      xversaldo:= 0
      ? "TARJETA:",tarjetas->ntarj
      if en_ajt(xdni)
         if str(caj_tarj->abogado,1)$"045"
            ?? "",RM("EN EXTRAJUD.",12,1),caj_tarj->fecha
            xversaldo:= 1
         else
            ?? "",RM("EN ABOGADO",12,1),abogado->(cmpReturn(caj_tarj->abogado,{|| alltrim(nombre) },1,.f.)),"FEC.AC.JUD.",caj_tarj->fec2
         endif
         if !empty(caj_tarj->cancela)
            ? RM("CANCELADA",10,1),caj_tarj->cancela
            xversaldo:= 0
         endif
      else
         xversaldo:= 1
         ?? "",RM("EN CARTERA ACTIVA",12,1)
      endif
      //ver saldos
      if xversaldo == 1
         ?? " LIM.CR.",str(tarjetas->limcre,7,2),"COMP.",str(tarjetas->limcom,7,2)
         liquida->(dbSetOrder(2))
         liquida->(dbSeek(str(xdni+1,8),.t.))
         liquida->(dbSkip(-1))
         if liquida->titular==xdni
            dCierreAnt:= liquida->feccierre
            ? "SALDO RES:",RM(str(liquida->(sald_Act+dsald_act),8,2),10,1)
            ddano:= liquida->ano
            ddmes:= liquida->mes+1
            if ddmes==13
               ddmes:= 1
               ddano:= liquida->ano+1
            endif
            ?? " COMP.FUT.:",RM(str(fcomprastar(xdni,ddmes,ddano),8,2),10,1)
            xfup:= ctod('')
            xpagos:= 0
            xsaldo:= 0
            Cta_Tarj->(ordSetFocus(1))
            Cta_Tarj->(cmpReturn(Str(xdni,8),,1,.t.))
            While Cta_Tarj->(!Eof() .and. Titular==xdni)
               if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 // pagos y Cartas
                  if cta_tarj->FecMov>=dCierreAnt+1
                     xPagos+= Cta_tarj->(Haber-Debe)
                  endif
                  xfup:= cta_Tarj->fecmov
               endif
               xsaldo+= cta_tarj->(debe-haber)
               Cta_Tarj->(dbSkip())
            EndDo
            ?? " ULT.PAG:",RM(DTOC(xfup),10,1),"SALDO:",RM(str(xsaldo,8,2),10,1)
            //ver ultimos 5 meses como pago.
            xrec:= liquida->(recno())
            ? "VENC.:",left(tmes(lstday(liquida->feccierre)+1),3)+"-"+str(year(lstday(liquida->feccierre)+1),4),"SALDO:",rm(str(liquida->(sald_act+dsald_act),10,2),10,1)
            if xpagos>0
               ?? " PAGO:",rm(str(xpagos,10,2),10,1)
            endif
            for xaux:= 1 to 5
               if liquida->titular==xdni
                  ? "VENC.:",left(tmes(liquida->feccierre),3)+"-"+str(year(liquida->feccierre),4),"SALDO:",rm(str(liquida->(sald_ant+dsald_ant),10,2),10,1)
                  if liquida->(pagos+dpagos)>0
                     ?? " PAGO:",rm(str(liquida->(pagos+dpagos),10,2),10,1)
                  endif
                  liquida->(dbSkip(-1))
               else
                  exit
               endif
            endfor
            liquida->(dbgoto(xrec))
         else
            ? "SALDO RES:",RM(str(0,8,2),10,1)
            ?? " COMP.FUT.:",RM(str(fcomprastar(xdni,month(date()),year(date())),8,2),10,1)
            xfup:= ctod('')
            xpagos:= 0
            xsaldo:= 0
            Cta_Tarj->(ordSetFocus(1))
            Cta_Tarj->(cmpReturn(Str(xdni,8),,1,.t.))
            While Cta_Tarj->(!Eof() .and. Titular==xdni)
               if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 // pagos y Cartas
                  xPagos+= Cta_tarj->(Haber-Debe)
                  xfup:= cta_Tarj->fecmov
               endif
               xsaldo+= cta_tarj->(debe-haber)
               Cta_Tarj->(dbSkip())
            EndDo
            ?? " ULT.PAG:",RM(DTOC(xfup),10,1),"SALDO:",RM(str(xsaldo,8,2),10,1)
            ? " PAGO:",rm(str(xpagos,10,2),10,1)
         endif
         if moratarj->(cmpReturn(str(xdni,8),,1,.f.))
            ? "MORATORIA DE TARJETA"
            rtaMorato:= enMoratoria(,,tarjetas->titular,.f.)
            moratarj->(dbSetOrder(1))
            moratarj->(cmpReturn(str(xdni+1,8),,1,.t.))
            moratarj->(dbSkip(-1))
            ? "EMISION:",moratarj->fecha,"PLAN A:",moratarj->plan_a
            ? "Plan Actual:",moratarj->planact
            if moratarj->planact=="C"
               ?? " Anticipo:",moratarj->anti,str(moratarj->(plan_c/cuotas),10,2),"x",moratarj->cuotas,moratarj->plan_c
               ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
               ? "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios"
               ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
               For i:= 1 to len(rtaMorato[14])
                  ? str(i,2),str(rtaMorato[14,i,1],10,2),rtaMorato[14,i,2],str(rtaMorato[14,i,3],10,2),rtaMorato[14,i,4],Str(rtaMorato[14,i,5],10,2)
               EndFor
            Else
               ?? "VTO:",moratarj->FecVen
            Endif
         endif
      endif
   endif
   //ver creditos
   xrncred:= 0
   mae_cred->(dbSetOrder(1))
   mae_cred->(dbSeek(xdni,.f.))
   while mae_cred->(!Eof() .and. codsolic==xdni)
      if mae_Cred->propio$"S "
         xversaldo:= 0
         tDias := 0
         tPunit:= 0
         tSaldo:= 0
         aDatos:= {}
         aStr:= {}
         aColor:= {}
         aMSG:= {}
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            if empty(caj_Cred->cancela)
               xversaldo:= 1
               if str(caj_cred->abogado,1)$"045"
                  ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
                  ? mae_Cred->codop,mae_Cred->nrocred,"EXT.JUDICIAL:",caj_cred->fecha
                  xrncred:= mae_cred->(recno())
               else
                  ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
                  ? mae_Cred->codop,mae_Cred->nrocred,"ABOGADO:",abogado->(cmpReturn(caj_cred->abogado,{|| alltrim(nombre) },1,.f.)),"FEC.AC.JUD.",caj_cred->fec2
               endif
            else
               if str(caj_cred->abogado,1)$"045"
                  ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
                  ? mae_Cred->codop,mae_Cred->nrocred,"EXT.JUDICIAL:",caj_cred->fecha
               else
                  ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
                  ? mae_Cred->codop,mae_Cred->nrocred,"ABOGADO:",abogado->(cmpReturn(caj_cred->abogado,{|| alltrim(nombre) },1,.f.)),"FEC.AC.JUD.",caj_cred->fec2
               endif
               ? "CANCELADO EL",caj_cred->cancela
            endif
         else
            if mae_cred->cuotadeu>0
               ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
               ? mae_Cred->codop,mae_Cred->nrocred,"CART.ACTIVA"
               xversaldo:= 1
            endif
         endif
         if xversaldo==1
            cod:= mae_Cred->codop
            cre:= mae_Cred->nrocred
            cimp:= 0
            //mostrar cuadro de credito
            cuotasAdeuCtrl:= 0
            For I:= 1 To Mae_Cred->Cuotas
                if Empty(mae_Cred->cancelado)
                   if !en_AJC(cod,cre)
                      punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,round(0.09/30,10)))
                   else
                      if !empty(caj_Cred->fec2) .and. empty(caj_cred->fec3)
                         punitAux:= 0
                      else
                         punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,round(0.09/30,10)))
                      endif
                   endif
                   saldoCuot:= SaldoCuota(I)
                   dp:= DiasPunit(I)
                   up:= UltPago(I)
                else
                   punitAux:= 0
                   saldoCuot:= 0
                   dp:= 0
                   up:= CUltPago(I)
                endif
                aAdd(aDatos,{I,VencimCuot(I),up,dp,Round(SaldoCuot*PunitAux,2),0})
                aDatos[i,6]:= Round(SaldoCuot+Round(aDatos[i,5],2),2)

                xAgrega:= .f.
                if empty(aDatos[i,3]) .and. fstday(aDatos[i,2]) >= lstday(lstday(date())+1)+1
                   cimp++
                else
                   if i > mae_cred->(cuotas-cuotadeu)-3
                      xAgrega:= .t.
                   endif
                endif

                if xAgrega
                   aAdd(aStr,Str(aDatos[i,1],2)+'³'+DtoC(aDatos[i,2])+'³'+DtoC(aDatos[i,3])+'³'+Str(aDatos[i,4],4)+'³'+Str(aDatos[i,5],7,2)+'³'+Str(aDatos[i,6],7,2))
                   do case
                   case !empty(aDatos[i,6]) .and. aDatos[i,2]<date()
                        //cuota vencida
                        if i==PrimCuotAdeu()
                           // primer cuota impaga
                           aAdd(aColor,{12,1})
                        else
                           aAdd(aColor,{4,1})
                        endif
                   case !empty(aDatos[i,6])
                        //cuota impaga no vencida
                        if i==PrimCuotAdeu()
                           // primer cuota impaga
                           aAdd(aColor,{15,1})
                        else
                           aAdd(aColor,{7,1})
                        endif
                   otherwise
                        //cuota paga
                        aAdd(aColor,{7,1})
                   endcase
                endif
                if abs(round(aDatos[i,6],2))>=0.01
                   cuotasAdeuCtrl++
                endif
                tDias += aDatos[i,4]
                tPunit+= aDatos[i,5]
                tSaldo+= aDatos[i,6]
            EndFor
            if cImp>0
               aAdd(aStr,"Restan "+Str(cimp,3)+" cuotas por            ³"+Str(cimp*mae_cred->impcuota,7,2))
               aAdd(aColor,{12,1})
            endif
            ? "Fecha:",Mae_Cred->FecAlta
            ?? space(34-pcol()),"CT³ VENCIM.³ULT.PAGO³DIAS³PUNITO.³ SALDO "
            For i:= 1 to max(len(aStr)+1,5)
                do case
                case i==1
                   ? "Capital:",Mae_cred->capital
                case i==2
                   ? "Cuota:",Mae_Cred->ImpCuota
                case i==3
                   ? "Cuotas:",Mae_Cred->Cuotas,"Adeudadas:",Mae_Cred->CuotAdeu
                case i==4
                   ? "Mora:",str(GetMora(),3)
                case i==5
                   ? "Gastos:",Mae_Cred->Gastos
                otherwise
                   ?
                endcase
                if i<=len(aStr)
                   ?? space(34-pcol())
                   ?? "",rm(aStr[i],aColor[i,1],aColor[i,2])
                else
                   if i==len(aStr)+1
                      ?? space(34-pcol()),""
                      ?? space(20),str(tDias,4),Str(tPunit,7,2),Str(tSaldo,7,2)
                   endif
                endif
            endfor
            if moracred->(cmpReturn(cod+Str(cre,10),,1,.f.))
               ? "MORATORIA DE CREDITO"
               rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred,,.f.)
               moracred->(dbSetOrder(1))
               moracred->(cmpReturn(cod+Str(cre+1,10),,1,.t.))
               moracred->(dbSkip(-1))
               ? "EMISION:",moracred->fecha,"PLAN A:",moracred->plan_a
               ? "Plan Actual:",moracred->planact
               if moracred->planact=="C"
                  ?? " Anticipo:",moracred->anti,str(moracred->(plan_c/cuotas),10,2),"x",moracred->cuotas,moracred->plan_c
                  ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
                  ? "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios"
                  ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
                  For i:= 1 to len(rtaMorato[12])
                     ? str(i,2),str(rtaMorato[12,i,1],10,2),rtaMorato[12,i,2],str(rtaMorato[12,i,3],10,2),rtaMorato[12,i,4],Str(rtaMorato[12,i,5],10,2)
                  EndFor
               Else
                  ?? "VTO:",moracred->FecVen
               endif
            endif
            if mae_Cred->codgara<>0 .and. infocob->(cmpReturn(mae_Cred->codgara,,1,.f.))
               pv:= .t.
               While infoCob->(!Eof() .and. titular==mae_cred->codgara)
                   if !empty(infocob->fecinfo)
                      aAdd(aMsg,{Mae_Cli->(cmpreturn(mae_cred->codgara,{|| alltrim(nombre)},1,.f.,.t.))+" en Cobrador. Fecha de Informe: "+dtoc(infoCob->fecinfo)})
                   else
                      aAdd(aMsg,{Mae_Cli->(cmpreturn(mae_cred->codgara,{|| alltrim(nombre)},1,.f.,.t.))+" en Cobrador. Sin Informe: "+dtoc(infoCob->feccob)})
                   endif
                   if !empty(AllTrim(infoCob->informe1))
                      aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1))
                   endif
                   if !empty(AllTrim(infoCob->informe2))
                      aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2))
                   endif
                   if !empty(AllTrim(infoCob->informe3))
                      aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3))
                   endif
                   pv:= .f.
                   infoCob->(dbSkip())
               EndDo
               ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
               For i:= 1 to len(amsg)
                  For j:= 1 to len(amsg[i])
                     ? amsg[i,j]
                  endfor
                  ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
               endfor
            endif
         endif
      endif
      mae_cred->(dbSkip())
   enddo
   //ver garantes
   mae_cred->(dbSetOrder(2))
   mae_cred->(dbSeek(xdni,.f.))
   while mae_cred->(!Eof() .and. codgara==xdni)
      if mae_Cred->propio$"S "
         xversaldo:= 0
         tDias := 0
         tPunit:= 0
         tSaldo:= 0
         aDatos:= {}
         aStr:= {}
         aColor:= {}
         aMSG:= {}
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            if empty(caj_Cred->cancela)
               xversaldo:= 1
               if str(caj_cred->abogado,1)$"045"
                  ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
                  ? rm("GAR.:",10,1),mae_Cred->codop,mae_Cred->nrocred,"EXT.JUDICIAL:",caj_cred->fecha
               else
                  ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
                  ? rm("GAR.:",10,1),mae_Cred->codop,mae_Cred->nrocred,"ABOGADO:",abogado->(cmpReturn(caj_cred->abogado,{|| alltrim(nombre) },1,.f.)),"FEC.AC.JUD.",caj_cred->fec2
               endif
            else
               if str(caj_cred->abogado,1)$"045"
                  ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
                  ? rm("GAR.:",10,1),mae_Cred->codop,mae_Cred->nrocred,"EXT.JUDICIAL:",caj_cred->fecha
               else
                  ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
                  ? rm("GAR.:",10,1),mae_Cred->codop,mae_Cred->nrocred,"ABOGADO:",abogado->(cmpReturn(caj_cred->abogado,{|| alltrim(nombre) },1,.f.)),"FEC.AC.JUD.",caj_cred->fec2
               endif
               ? "CANCELADO EL",caj_cred->cancela
            endif
         else
            if mae_cred->cuotadeu>0
               ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
               ? rm("GAR.:",10,1),mae_Cred->codop,mae_Cred->nrocred,"CART.ACTIVA"
               xversaldo:= 1
            endif
         endif
         if xversaldo==1
            cod:= mae_Cred->codop
            cre:= mae_Cred->nrocred
            cimp:= 0
            //mostrar cuadro de credito
            cuotasAdeuCtrl:= 0
            For I:= 1 To Mae_Cred->Cuotas
                if Empty(mae_Cred->cancelado)
                   if !en_AJC(cod,cre)
                      punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,round(0.09/30,10)))
                   else
                      if !empty(caj_Cred->fec2) .and. empty(caj_cred->fec3)
                         punitAux:= 0
                      else
                         punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,round(0.09/30,10)))
                      endif
                   endif
                   saldoCuot:= SaldoCuota(I)
                   dp:= DiasPunit(I)
                   up:= UltPago(I)
                else
                   punitAux:= 0
                   saldoCuot:= 0
                   dp:= 0
                   up:= CUltPago(I)
                endif
                aAdd(aDatos,{I,VencimCuot(I),up,dp,Round(SaldoCuot*PunitAux,2),0})
                aDatos[i,6]:= Round(SaldoCuot+Round(aDatos[i,5],2),2)

                xAgrega:= .f.
                if empty(aDatos[i,3]) .and. fstday(aDatos[i,2]) >= lstday(lstday(date())+1)+1
                   cimp++
                else
                   if i > mae_cred->(cuotas-cuotadeu)-3
                      xAgrega:= .t.
                   endif
                endif

                if xAgrega
                   aAdd(aStr,Str(aDatos[i,1],2)+'³'+DtoC(aDatos[i,2])+'³'+DtoC(aDatos[i,3])+'³'+Str(aDatos[i,4],4)+'³'+Str(aDatos[i,5],7,2)+'³'+Str(aDatos[i,6],7,2))
                   do case
                   case !empty(aDatos[i,6]) .and. aDatos[i,2]<date()
                        //cuota vencida
                        if i==PrimCuotAdeu()
                           // primer cuota impaga
                           aAdd(aColor,{12,1})
                        else
                           aAdd(aColor,{4,1})
                        endif
                   case !empty(aDatos[i,6])
                        //cuota impaga no vencida
                        if i==PrimCuotAdeu()
                           // primer cuota impaga
                           aAdd(aColor,{15,1})
                        else
                           aAdd(aColor,{7,1})
                        endif
                   otherwise
                        //cuota paga
                        aAdd(aColor,{7,1})
                   endcase
                endif
                if abs(round(aDatos[i,6],2))>=0.01
                   cuotasAdeuCtrl++
                endif
                tDias += aDatos[i,4]
                tPunit+= aDatos[i,5]
                tSaldo+= aDatos[i,6]
            EndFor
            if cImp>0
               aAdd(aStr,"Restan "+Str(cimp,3)+" cuotas por            ³"+Str(cimp*mae_cred->impcuota,7,2))
               aAdd(aColor,{12,1})
            endif
            ? "Fecha:",Mae_Cred->FecAlta
            ?? space(34-pcol()),"CT³ VENCIM.³ULT.PAGO³DIAS³PUNITO.³ SALDO "
            For i:= 1 to max(len(aStr)+1,5)
                do case
                case i==1
                   ? "Capital:",Mae_cred->capital
                case i==2
                   ? "Cuota:",Mae_Cred->ImpCuota
                case i==3
                   ? "Cuotas:",Mae_Cred->Cuotas,"Adeudadas:",Mae_Cred->CuotAdeu
                case i==4
                   ? "Mora:",str(GetMora(),3)
                case i==5
                   ? "Gastos:",Mae_Cred->Gastos
                otherwise
                   ?
                endcase
                if i<=len(aStr)
                   ?? space(34-pcol())
                   ?? "",rm(aStr[i],aColor[i,1],aColor[i,2])
                else
                   if i==len(aStr)+1
                      ?? space(34-pcol()),""
                      ?? space(20),str(tDias,4),Str(tPunit,7,2),Str(tSaldo,7,2)
                   endif
                endif
            endfor
            if moracred->(cmpReturn(cod+Str(cre,10),,1,.f.))
               ? "MORATORIA DE CREDITO"
               rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred,,.f.)
               ? "EMISION:",moracred->fecha,"PLAN A:",moracred->plan_a
               ? "Plan Actual:",rtaMorato[7]
               if rtaMorato[7]=="C"
                  ?? " Anticipo:",moracred->anti,str(moracred->(plan_c/cuotas),10,2),"x",moracred->cuotas,moracred->plan_c
                  ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
                  ? "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios"
                  ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
                  For i:= 1 to len(rtaMorato[12])
                     ? str(i,2),str(rtaMorato[12,i,1],10,2),rtaMorato[12,i,2],str(rtaMorato[12,i,3],10,2),rtaMorato[12,i,4],Str(rtaMorato[12,i,5],10,2)
                  EndFor
               Else
                  ?? "VTO:",moracred->FecVen
               endif
            endif
            if mae_Cred->codgara<>0 .and. infocob->(cmpReturn(mae_Cred->codgara,,1,.f.))
               pv:= .t.
               While infoCob->(!Eof() .and. titular==mae_cred->codgara)
                   if !empty(infocob->fecinfo)
                      aAdd(aMsg,{Mae_Cli->(cmpreturn(mae_cred->codgara,{|| alltrim(nombre)},1,.f.,.t.))+" en Cobrador. Fecha de Informe: "+dtoc(infoCob->fecinfo)})
                   else
                      aAdd(aMsg,{Mae_Cli->(cmpreturn(mae_cred->codgara,{|| alltrim(nombre)},1,.f.,.t.))+" en Cobrador. Sin Informe: "+dtoc(infoCob->feccob)})
                   endif
                   if !empty(AllTrim(infoCob->informe1))
                      aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1))
                   endif
                   if !empty(AllTrim(infoCob->informe2))
                      aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2))
                   endif
                   if !empty(AllTrim(infoCob->informe3))
                      aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3))
                   endif
                   pv:= .f.
                   infoCob->(dbSkip())
               EndDo
               ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
               For i:= 1 to len(amsg)
                  For j:= 1 to len(amsg[i])
                     ? amsg[i,j]
                  endfor
                  ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
               endfor
            endif
         endif
      endif
      mae_cred->(dbSkip())
   enddo
   mae_cred->(dbSetOrder(1))
   if xrncred==0
      mae_Cred->(dbGoto(lastrec()+1))
      xmodo:= "T"
   else
      mae_Cred->(dbGoto(xrncred))
      xmodo:= "A"
   endif
   ? "************************ FIN DE INFORME ********************"
   EndPrn()
   if !xsuper
      setkey(K_F9,ok9)
   endif
   setkey(K_F10,ok10)
   setkey(K_F7,ok7)
   setkey(K_F4,ok4)
Enddo
Restore Screen From Scr
Return


Procedure CargaAcc(xdni)
Local scr:= saveScreen()
Local GetList:= {}
Local xmens:= space(50)
Local xcod:= 0
if xdni<>0
   nRecu(1,1,5,78)
   @ 2,2 Say "Accion.:" get xcod Picture "99999" valid {|| rta:= ayuaccion(@xcod),say(accion->descrip,2,30),rta}
   @ 3,2 Say "Mensaje:" get xmens Picture "@!"
   read
   if lastkey()==13
      prepjud->(ndbAppend())
      prepjud->dni := xdni
      prepjud->codint := xcod
      prepjud->mensaje := xmens
      prepjud->fecha:= date()
      prepjud->userid:= n_userid()
   endif
endif
KEYBOARD CHR(27)
restore Screen From Scr
Return

function ayuaccion(xcod)
local rta
if empty(xcod)
   if Ayuda2("CODIGO ACCION","STR(CODINT)+'³'+DESCRIP",,"ACCION",{{"CODIGO:",1}})
      rta:= .t.
      xcod:= accion->codint
   else
      rta:= .f.
   endif
else
   rta:= accion->(cmpreturn(xcod,,1,.f.))
endif
return rta

*********************************
Procedure DepJudCtaBan()
Local xx
Local xxop
Local sCtas
Local xCont
Local xCtaBan
if !n_Login()
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(4,5,24,78)
   xdni:= 0
   xcodop:= "   "
   xnumero:= 0
   xtarjeta:= space(19)
   @ 5,6 Say "DNI....:" get xdni Picture "99999999" valid AyuCli(@xdni)
   read
   if lastkey()==K_ESC
      exit
   endif
   aStr:= {}
   aCtrl:= {}
   xAJ:= .f.
   xAJT:= .f.
   if tarjetas->(cmpreturn(xdni,,1,.f.))
      axjuzgado:= 0
      xtarjeta:= tarjetas->ntarj
      xAJT:= en_ajt(xdni) .and. !empty(caj_tarj->fec2) .and. empty(caj_tarj->cancela)
      if xAJT
         //buscar juzgado
         xbuscar:= tarjetas->ntarj+space(3)+str(0,10)
         infabog->(dbSetOrder(1))
         if infabog->(dbSeek(xbuscar,.f.))
            while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
               if !empty(infabog->nrosecreta)
                  axjuzgado:= infabog->nrosecreta
                  fxjuzgado:= infabog->fecha
               endif
               infabog->(dbSkip())
            enddo
         endif
      endif
      if axjuzgado<>0
         SECRETAR->(cmpReturn(axjuzgado,,1,.f.))
         aAdd(aStr,"TARJ JUZ.:"+secretar->(STR(JUZGADO)+'-'+SECRETARIA)+" "+abogado->(cmpReturn(caj_tarj->abogado,{|| nombre },1,.f.)))
         aAdd(aCtrl,{"T",caj_tarj->(recno())})
      endif
   endif
   xAJC:= .f.
   mae_cred->(dbSetOrder(1))
   mae_cred->(dbSeek(xdni,.f.))
   While mae_cred->(!Eof() .and. codsolic==xdni)
      if !mae_cred->propio$NOPROPIO
         axjuzgado:= 0
         xAjC:= en_ajc(mae_cred->codop,mae_cred->nrocred) .and. !empty(caj_cred->fec2) .and. empty(caj_cred->cancela)
         if xAJC
            //buscar juzgado
            xbuscar:= space(19)+mae_cred->codop+str(mae_cred->nrocred)
            infabog->(dbSetOrder(1))
            if infabog->(dbSeek(xbuscar,.f.))
               while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
                  if !empty(infabog->nrosecreta)
                     axjuzgado:= infabog->nrosecreta
                     fxjuzgado:= infabog->fecha
                  endif
                  infabog->(dbSkip())
               enddo
            endif
         endif
         if axjuzgado<>0
            SECRETAR->(cmpReturn(axjuzgado,,1,.f.))
            aAdd(aStr,"CRE."+MAE_CRED->(CODOP+"/"+ALLTRIM(STR(NROCRED)))+" EN JUZ:"+secretar->(STR(JUZGADO)+'-'+SECRETARIA)+" "+abogado->(cmpReturn(caj_cred->abogado,{|| nombre },1,.f.)))
            aAdd(aCtrl,{"C",caj_cred->(recno())})
         endif
      endif
      mae_cred->(dbSkip())
   enddo
   if len(aStr)==0
      Error("Credito o Tarjeta","No esta en accion judicial","o no tienen el juzgado cargado")
      Loop
   endif
   mae_cli->(cmpreturn(xdni,,1,.f.))
   @ 5,30 Say mae_cli->nombre
   xxop:= confirm("Seleccione:",aStr,6,6,"M")
   if xxop==0
      Loop
   endif
   if aCtrl[xxop,1]=="T"
      caj_tarj->(dbGoto(aCtrl[xxop,2]))
      aCtas:= {}
      sCtas:= GetCtaJud(nil,nil,caj_tarj->titular,@aCtas)
      xCont:= .t.
      if len(aCtas)>0
         mCtas:= {}
         For xxop:= 1 to len(aCtas)
            aAdd(mCtas,aCtas[xxop,1])
         EndFor
         xxop:= Confirm("Seleccione:",mCtas,5,5,"M")
         if xxop>0
            xCont:= .f.
            xx:= Confirm("Cta:"+mCtas[xxop],{"Modifica","Borra"})
            if xx>0
               if xx==2
                  ctajud->(dbGoto(aCtas[xxop,2]))
                  ctajud->(nrLock())
                  ctajud->(dbDelete())
                  ctajud->(dbunlock())
                  ctajud->(dbcommit())
               else
                  xCtaBan:= mCtas[xxop]
                  @ 6,6 Say "Cta.Banc.:" color ngetcolor(6) Get sCtas   Picture "@!" when .f.
                  @ 7,6 Say "Nueva Cta:" color ngetcolor(6) Get xCtaBan Picture "@!" valid !ctajud->(cmpreturn(xctaban,,1,.f.)) .and. !empty(xctaban)
                  Read
                  if lastKey()!=27
                     ctajud->(dbGoto(aCtas[xxop,2]))
                     ctajud->(nrLock())
                     ctajud->ctabanc:= xctaban
                     ctajud->userid := n_userid()
                     ctajud->(dbunlock())
                     ctajud->(dbcommit())
                  endif
               endif
            endif
         endif
      endif
      if xCont
         xCtaBan:= space(15)
         @ 6,6 Say "Cta.Banc.:" color ngetcolor(6) Get sCtas   Picture "@!" when .f.
         @ 7,6 Say "Nueva Cta:" color ngetcolor(6) Get xCtaBan Picture "@!" valid !ctajud->(cmpreturn(xctaban,,1,.f.)) .and. !empty(xctaban)
         Read
         if lastKey()!=27
            if !ctajud->(cmpreturn(xctaban,,1,.f.)) .and. !empty(xctaban)
               ctajud->(ndbAppend())
               ctajud->ctabanc:= xctaban
               ctajud->titular:= caj_tarj->titular
               ctajud->fecha  := date()
               ctajud->userid := n_userid()
               ctajud->(dbunlock())
               ctajud->(dbcommit())
            endif
         EndIf
      EndIf
   Else
      caj_cred->(dbGoto(aCtrl[xxop,2]))
      aCtas:= {}
      sCtas:= GetCtaJud(caj_cred->codop,caj_cred->nrocred,nil,@aCtas)
      xCont:= .t.
      if len(aCtas)>0
         mCtas:= {}
         For xxop:= 1 to len(aCtas)
            aAdd(mCtas,aCtas[xxop,1])
         EndFor
         xxop:= Confirm("Seleccione:",mCtas,5,5,"M")
         if xxop>0
            xCont:= .f.
            xx:= Confirm("Cta:"+mCtas[xxop],{"Modifica","Borra"})
            if xx>0
               if xx==2
                  ctajud->(dbGoto(aCtas[xxop,2]))
                  ctajud->(nrLock())
                  ctajud->(dbDelete())
                  ctajud->(dbunlock())
                  ctajud->(dbcommit())
               else
                  xCtaBan:= mCtas[xxop]
                  @ 6,6 Say "Cta.Banc.:" color ngetcolor(6) Get sCtas   Picture "@!" when .f.
                  @ 7,6 Say "Nueva Cta:" color ngetcolor(6) Get xCtaBan Picture "@!" valid !ctajud->(cmpreturn(xctaban,,1,.f.)) .and. !empty(xctaban)
                  Read
                  if lastKey()!=27
                     ctajud->(dbGoto(aCtas[xxop,2]))
                     ctajud->(nrLock())
                     ctajud->ctabanc:= xctaban
                     ctajud->userid := n_userid()
                     ctajud->(dbunlock())
                     ctajud->(dbcommit())
                  endif
               endif
            endif
         endif
      endif
      if xCont
         xCtaBan:= space(15)
         @ 6,6 Say "Cta.Banc.:" color ngetcolor(6) Get sCtas   Picture "@!" when .f.
         @ 7,6 Say "Nueva Cta:" color ngetcolor(6) Get xCtaBan Picture "@!" valid !ctajud->(cmpreturn(xctaban,,1,.f.)) .and. !empty(xctaban)
         Read
         if lastKey()!=27
            if !ctajud->(cmpreturn(xctaban,,1,.f.)) .and. !empty(xctaban)
               ctajud->(ndbAppend())
               ctajud->ctabanc:= xctaban
               ctajud->codop  := caj_cred->codop
               ctajud->nrocred:= caj_cred->nrocred
               ctajud->fecha  := date()
               ctajud->userid := n_userid()
               ctajud->(dbunlock())
               ctajud->(dbcommit())
            endif
         EndIf
      EndIf
   endif
enddo
Return

Function GetCtaJud(xcod,xcre,xtit,aCtas)
local rta:= ""
aCtas:= {}
if xtit==nil
   ctajud->(dbSetOrder(2))
   ctajud->(dbSeek(xcod+str(xcre,10),.f.))
   while ctajud->(!eof() .and. codop==xcod .and. nrocred==xcre)
      aAdd(aCtas,{ctajud->ctabanc,ctajud->(recno())})
      rta+= alltrim(ctajud->ctabanc)+"|"
      ctajud->(dbskip())
   enddo
else
   ctajud->(dbSetOrder(3))
   ctajud->(dbSeek(str(xtit,8),.f.))
   while ctajud->(!eof() .and. titular==xtit)
      aAdd(aCtas,{ctajud->ctabanc,ctajud->(recno())})
      rta+= alltrim(ctajud->ctabanc)+"|"
      ctajud->(dbskip())
   enddo
endif
return rta

**************************
Procedure TAccion_Jud(vDni,labona,lconsulta)
* cargas en accion judicial de tarjetas
local scr:= saveScreen(),xDNI:= 0,lpt,msaldo:= 0,Tarj:= Space(19),xCodigo:= 0,numRec:= 0,lCancela:= " ",lImprime:= " ",xMarti:= " "
local dmes:= 0,dano:= 0,saux,xDescuAcu:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@labona,.f.)
ifnil(@lconsulta,.f.)
if !labona
   if !n_login()
      return
   endif
endif
While .t.
   aFP:= {}
   nRecu(10,10,22,78)
   //
   if vDni==Nil
      @ 11,11 Say "DNI:" color ngetcolor(6) Get xDNI Picture "99999999" Valid {|| xx:= ayuTarj(@xDNI,@Tarj,.t.), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx}
      Read
      if LastKey()==27
         exit
      endif
   else
      xDni:= vDni
      @ 11,11 Say "DNI: "+Str(xDni,8) color nGetColor(6)
      if !Eval({|| xx:= ayuTarj(@xDNI,@Tarj,.t.), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx})
         exit
      EndIf
   endif
   //
   mSaldo:= 0
   xAJ:= en_ajt(xdni,,tarjetas->ntarj)
   lExJud:= !t_en_Abo()
   aDatos:= {}
   numRec:= 0
   lImprime:= " "
   xMarti:= " "
   lCancela:= " "
   mSaldo:= Saldo_AJT(xdni,tarjetas->ntarj,@aDatos)
   xMontoJuicio:= 0
   ximpo2:= 0
   xImpo:= 0
   xNroLiq:= ""
   xInteres:= 0
   xIntCob:= 0
   xPagos:= 0
   xGastos:= 0
   xDescuAcu:= 0
   xCartas:= 0
   if !xAJ
      // persona no esta en accion judicial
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
   if xAJ
      xmorato:= .f.
      rtamorato:= enMoratoria(nil,nil,caj_tarj->titular)
      if rtamorato[2]
         xmorato:= .t.
         if rtamorato[8]=="A" //.and. moratarj->plan_a>=300
            TPlanMora()
         endif
         ok4:= SetKey(K_F4,{|| pasePlanMora("T")})
         Error("TARJETA EN MORATORIA","F4 - Cambio Plan","PLAN ACT.:"+rtamorato[8]+if(rtamorato[8]=="A"," VENC:"+dtoc(rtamorato[10]),""))
         SetKey(K_F4,ok4)
         if rtamorato[8]=="C"
            TPlanMora()
         endif
      EndIf
      If Empty(aDatos[11])
          if lExJud
             @ 15,11 Say "DEUDA INI.: "+Str(aDatos[8],10,2)+" AL "+dtoc(aDatos[9]) color ngetcolor(6)
          else
             @ 15,11 Say "DEUDA INI.: "+Str(aDatos[8],10,2)+" AL "+dtoc(aDatos[9]) color ngetcolor(6)
             @ 16,11 Say "INT.COB...: "+Str(aDatos[2],10,2) color ngetcolor(6)
             @ 17,11 Say "INT.AL DIA: "+Str(aDatos[3],10,2) color ngetcolor(6)
             @ 18,11 Say "PAGOS.....:("+Str(aDatos[4],10,2)+")  Ultimo Pago el "+dtoc(aDatos[5]) color ngetcolor(6)
             @ 19,11 Say "DESCUENTOS:("+Str(aDatos[6],10,2)+")" color ngetcolor(6)
             @ 20,11 Say "RECARGOS..: "+Str(aDatos[7]+aDatos[13]+aDatos[10],10,2) color ngetcolor(6)
             @ 21,11 Say "SALDO ....: "+Str(aDatos[1],10,2) color ngetcolor(6)
          endif
      else
          //en juicio
          @ 15,11 Say "DEUDA INI.: "+Str(aDatos[8],10,2)+" AL "+dtoc(aDatos[9])+" JUICIO:"+Str(aDatos[12],10,2)+" AL "+dtoc(aDatos[11]) color ngetcolor(6)
          @ 16,11 Say "INT.COB...: "+Str(aDatos[2],10,2) color ngetcolor(6)
          @ 17,11 Say "INT.AL DIA: "+Str(aDatos[3],10,2) color ngetcolor(6)
          @ 18,11 Say "PAGOS.....:("+Str(aDatos[4],10,2)+")  Ultimo Pago el "+dtoc(aDatos[5]) color ngetcolor(6)
          @ 19,11 Say "DESCUENTOS:("+Str(aDatos[6],10,2)+")" color ngetcolor(6)
          @ 20,11 Say "RECARGOS..: "+Str(aDatos[10]+aDatos[13],10,2) color ngetcolor(6)
          @ 21,11 Say "SALDO ....: "+Str(aDatos[1],10,2) color ngetcolor(6)
      endif
      if lconsulta
         nInkey(0)
         exit
      endif
      //////////
      if !Empty(Caj_tarj->Cancela)
         if Confirm("Tarjeta cancelada el "+Dtoc(Caj_tarj->Cancela),{"Salir","Continuar"})!=2
            if vDni==Nil
               loop
            else
               exit
            endif
         else
            if !Autorizado("SUPER")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               if vDni==Nil
                  loop
               else
                  exit
               endif
            endif
         endif
      endif
      if !empty(Caj_tarj->fec2)
         //en juicio
         if labona
            xCodigo:= 101
         else
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Loop
            endif
            xCodigo:= Confirm("Seleccione...",{"PAGOS      ",;
                                               "GASTOS     ",;
                                               "DESCUENTOS ",;
                                               "INTERESES  ",;
                                               "CANCELACION"},04,50,"M")
            xCodigo+= 100
         endif
      else
         if labona
            xCodigo:= 1
         else
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Loop
            endif
            if lExjud
               xCodigo:= 4
            else
               xCodigo:= Confirm("Seleccione...",{"PAGOS                     ",;
                                                  "GASTOS INIC.JUICIO        ",;
                                                  "DESCUENTOS                ",;
                                                  "PASE DE ABOGADO           ",;
                                                  "OTROS GASTOS              ",;
                                                  "CANCELACION               "},04,50,"M")
            endif
         endif
      endif
      if LastKey()==27
         exit
      endif
      xNroInt:= caj_tarj->nroint
      /////////

      xDescu:= 0
      xFecAbo:=  Caj_tarj->FecAbog
      xAbogado:= Caj_Tarj->Abogado
      xInijui:= " "
      xImpoGast:= 0
      if xCodigo==3 .or. xCodigo==103
         if !Autorizado("SUPER")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Loop
         endif
      endif
      do case
      case aScan({1,3,101,103,104},xCodigo)>0
         xDescu:= 0
         if xMorato
            if rtamorato[2]
               xImpo:= rtamorato[13]  //4]
               xDescu:= mSaldo-rtamorato[4]
               xImpo2:= -rtamorato[4]
            endif
         endif
         @ 12,11 Say "IMPORTE...:" color ngetcolor(6) Get xImpo   Picture "9999999.99" Valid Rangos(xImpo,0.01)
         If xCodigo==1 .or. xCodigo==101
            @ 13,11 Say "IMPRIME...:" color ngetcolor(6) Get lImprime Picture "!" valid lImprime$"SN"
            if xCodigo==101
               if !xMorato
                  @ 14,11 Say "CANCELA...:" color ngetcolor(6) Get lCancela Picture "!" valid lCancela$"SN"
               else
                  lCancela:= "N"
               endif
            else
               @ 14,11 Say "CANCELA...:" color ngetcolor(6) Get lCancela Picture "!" valid lCancela$"SN"
            endif
            @ 14,30 Say "MARTILLERO:" Get xMarti Picture "!" valid xMarti$"SN"
         EndIf
      case xCodigo==4
         xFecAbo:= Date()
         xImpoGast:= 0 //fijo por programa
         @ 24,10 Say " Pase al Abogado "
         @ 12,11 Say "ABOGADO...:" color ngetcolor(6) Get xAbogado  Picture "999" Valid AyuAbogado(@xAbogado) .and. xAbogado<>4
         @ 13,11 Say "GASTOS....:" color ngetcolor(6) Get xImpoGast Picture "999999.99" when {|| rta:= xAbogado==2,xImpoGast:= if(rta,3,0),rta } Valid {|| rta:= if(xImpoGast==3,.t.,.f.),rta:= if(!rta,autorizado("SUPER"),rta),rta}
         @ 14,11 Say "INICIA JUICIO:" color ngetcolor(6) Get xinijui Picture "!" valid xinijui$"SN" when xAbogado!=4
      case xCodigo==105 .or. xCodigo==6                                                 //solo nudelman^
         if !Autorizado("SUPER")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Loop
         endif
         fcanc:= caj_tarj->cancela
         @ 12,11 Say "FECHA:" color ngetcolor(6) Get fcanc  valid !Empty(fCanc)
         Read
         if lastkey()==27
            Loop
         endif
         if Confirm("Confirma cancelaci¢n?",{"Si","No"})==1
            Start_TTS()
            // poner descuento o recargo segun corresponda para llegar a cero
            // y poner fecha de cancelacion
            xsaldo:= 0
            aj_tarj->(dbSetOrder(1))
            aj_tarj->(dbSeek(str(caj_tarj->titular),.f.))
            while aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
               if aj_tarj->(eval(btarj))
                  xSaldo+= aj_tarj->(debe-haber)
               endif
               aj_tarj->(dbSkip())
            endDo
            if xSaldo>0
               //poner un descuento
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with caj_tarj->titular
               replace aj_tarj->FECMOV   with fcanc
               replace aj_tarj->DEBE     with 0
               replace aj_tarj->HABER    with xSaldo
               replace aj_tarj->CODINT   with 10
               replace aj_tarj->SUCURSAL with 3
               replace aj_tarj->NROINT   with xNroInt
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            if xSaldo<0
               //poner un recargo (interes o gasto)
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with caj_tarj->titular
               replace aj_tarj->FECMOV   with fcanc
               replace aj_tarj->DEBE     with abs(xSaldo)
               replace aj_tarj->HABER    with 0
               replace aj_tarj->CODINT   with 10
               replace aj_tarj->SUCURSAL with 3
               replace aj_tarj->NROINT   with xNroInt
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            caj_tarj->(nrLock())
            replace caj_tarj->cancela with fcanc
            caj_tarj->(ndbunlock())
            caj_tarj->(dbCommit())
            End_TTS()
            Loop
         endif
      case xcodigo==2 .or. xcodigo==102 .or. xcodigo==5
         carga_gasbc(xdni)
         if empty(caj_tarj->fec2)
            xFeJ:= ctod('')
            Save Screen To Scr2
            nRecu(10,10,12,50)
            @ 11,11 Say "Fecha Iniciaci¢n de Juicio:" Get xFeJ
            Read
            Restore Screen From Scr2
            if LastKey()==27
               Loop
            Endif
            Start_TTS()
            caj_tarj->(nrLock())
            replace caj_tarj->fec2 with xFeJ
            caj_tarj->(ndbunlock())
            caj_tarj->(dbCommit())
            End_TTS()
         endif
         Loop
      endcase
      Say("F9 -> Moratoria  F5 -> Cta.Cte Judicial  F3 -> Fechas   F8-> Cobrador",maxrow(),00)
      oldkey5:= setkey(K_F5,{|cproc,nlinea,cvar| if(cproc=="TACCION_JU",Show_AJ_Tarj(caj_tarj->titular),nil)})
      oldkey9:= setkey(K_F9,{|cproc,nlinea,cvar| if(cproc=="TACCION_JU",Moratoria("T"),nil)})
      oldkey3:= setkey(K_F3,{|cproc,nlinea,cvar| if(cproc=="TACCION_JU",InfLegTarj(caj_Tarj->titular),nil)})
      oldkey8:= SetKey(K_F8,{|cproc,nlinea,cvar| if(cproc=="TACCION_JU",Cobrador(caj_Tarj->titular),nil)})
      read
      setkey(K_F5,oldkey5)
      setkey(K_F9,oldkey9)
      setkey(K_F3,oldkey3)
      setkey(K_F8,oldkey8)
      Say("                                                                     ",maxrow(),00)
      if lCancela=="N"
         aDatos[3]:= 0
      endif
      if lCancela=="S"
         xxDescu:= 0
         if xImpo<aDatos[1]
            Error("Importe no alcanza para cancelar")
            if !n_Login()
               exit
            endif
            if !Autorizado("EXTRASUP")
               exit
            endif
            xxDescu:= aDatos[1]-xImpo
         endif
      endif
      if xMorato .and. (xCodigo==1 .or. xCodigo==101)
         if xImpo == xImpo2
            lCancela:= "S"
         else
            xDescu:= 0
         endif
      endif
      If xCodigo==1 .or. xCodigo==101 .and. lastkey()!=27
         abog:= caj_Tarj->abogado
         if abog==0
            abog:= 4
         endif
         auditar:= .f.
         //aFP:= FormaPago(0,0,xImpo,0,0,'',abog,xMorato,0,0,.T.,rtamorato,2)
         aFP:= FormaPago(xImpo,0,.t.,lCancela=="S",.f.,caj_tarj->abogado)
         if empty(aFP)
            if vDni==Nil
               loop
            else
               exit
            endif
         endif
      endif
   else
      @ 12,11 Say "PERSONA NO ESTA EN ACCION JUDICIAL" color ngetcolor(6)
      @ 15,11 Say "SALDO CTA.CTE.: "+Str(mSaldo+hSellados,10,2) color ngetcolor(6)
   endif
   if !(LastKey()!=27 .and. Confirm("CONFIRMA CARGA?",{"Si","No"})==1)
      if vDni==Nil
         loop
      else
         exit
      endif
   endif
   if !xAJ
      if !Autorizado("ACJUD")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Loop
      endif
      tipocar:= ""
      cgar:= 0
      tgar:= 0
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
      replace caj_Tarj->DEUDA    with mSaldo+hSellados
      replace caj_Tarj->NTARJ    with Tarjetas->NTarj
      replace caj_Tarj->NROINT   with xNroInt
      replace caj_tarj->ABOGADO  with 4
      replace caj_tarj->USERID   with n_UserId()
      tipocar+= "T"
      tgar:= tarjetas->garante
      //calcular los intereses por financiacion no devengados hasta el momento

      //dividir el monto del pase en capital interes
      xFecIva:= fstday(caj_tarj->fecha)
      if day(caj_tarj->FECHA)<=14
         xFecIva:= fstday(xFecIva-1)
      endif
      tInt:= 0
      tIva:= 0
      Cup_item->(dbSetOrder(3))
      Cup_Item->(dbSeek(str(xdni,8)+str(year(xFecIva),4)+str(month(xFecIva),2),.t.))
      While Cup_Item->(!Eof() .and. titular==xdni)
         if cupones->(dbSeek(cup_item->nrocupon,.f.))
            if (!empty(cupones->plan) .or. "^"+alltrim(str(cupones->comercio))+"^"$"^99^100^106^")
               if cupones->coddev==1
                  //ver aca
                  if !empty(cupones->plan)
                     xCapital:= round(cupones->(total/(1+comision)),2)
                     xInteres:= round(cupones->total-xCapital,2)
                     xaux:= xCapital
                     For xcta:= 1 to cup_item->cuota
                        if xaux>=cupones->impcuota
                           CapCuo:= cupones->impcuota
                        else
                           CapCuo:= xAux
                        endif
                        Interes:= (cupones->impcuota-CapCuo)
                        xAux-= CapCuo
                     EndFor
                  else
                     xCapital:= round(cupones->(total/(1+(comision/100))),2)
                     xInteres:= round(cupones->total-xCapital,2)
                     xaux:= xCapital
                     For xcta:= 1 to cup_item->cuota
                        if xaux>=cupones->impcuota
                           CapCuo:= cupones->impcuota
                        else
                           CapCuo:= xAux
                        endif
                        Interes:= (cupones->impcuota-CapCuo)
                        xAux-= CapCuo
                     EndFor
                  endif
               else
                  if !empty(cupones->plan)
                     CapCuo:=cupones->(impcuota/(1+comision))
                     Interes:=(cupones->ImpCuota-CapCuo)
                  else
                     //comercio 99/100/106
                     CapCuo:=cupones->(impcuota/(1+(comision/100)))
                     Interes:=(cupones->ImpCuota-CapCuo)
                  endif
               endif
               tInt+= Interes
            else
               if cupones->montobase>0 .and. cupones->montobase<cupones->total
                  if cupones->coddev==1
                     xCapital:= round(cupones->montobase,2)
                     xInteres:= round(cupones->total-xCapital,2)
                     xaux:= xCapital
                     For xcta:= 1 to cup_item->cuota
                        if xaux>=cupones->impcuota
                           CapCuo:= cupones->impcuota
                        else
                           CapCuo:= xAux
                        endif
                        Interes:= (cupones->impcuota-CapCuo)
                        xAux-= CapCuo
                     EndFor
                  else
                     CapCuo:=cupones->(montobase/cuotas)
                     Interes:=(cupones->ImpCuota-CapCuo)
                  endif
                  tInt+= Interes
               endif
            endif
         endif
         Cup_Item->(dbSkip())
      EndDo
      Caj_tarj->IntNoDev:= tInt

      //ANULAR LOS PUNTOS OBTENIDOS PREMIO
      anulapuntos(xdni,"PASE TARJETA")
      ndbunlockall()
      dbCommitAll()
      End_TTS()
      boleAutom(8,xdni) //extrajudicial
      //ver creditos
      //pasar todos los cr‚ditos que tenga con saldo previo preguntar
      aCre:= {}
      crta1:= mae_Cred->(cmpReturn(xDni,,1,.f.))
      // me fijo por garante
      crta2:= mae_Cred->(cmpReturn(xDni,,2,.f.))
      if crta1 .or. crta2
         //existen credito personales
         if crta1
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
         if crta2
            mae_Cred->(cmpReturn(xDni,,2,.f.,,btarj))
            mae_cred->(ordSetFocus(2))
            While mae_cred->(!Eof()) .and. mae_Cred->codGara==xDni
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
            tipocar+= "C"
            cgar:= mae_cred->codgara
         endif
      endfor
      //
      pCartaExJud(tipocar,0)
      if cgar>0
         pCartaExJud("C",cgar)
      endif
      if tgar>0
         pCartaExJud("T",tgar)
      endif
      Error("OPERACION FINALIZADA")
   else
      do case
         case xCodigo==1 .or. xCodigo==101          // PAGOS
            if monopat->bolso>0
               xllevaBolso:= Confirm("Lleva Bolso de $1.50",{"No","Si"})==2
            else
               xllevaBolso:= .f.
            endif
            if lImprime!='S'
               aj_tarj->(dbSetOrder(3))
               xcontador:= 0
               xkey:= aj_tarj->(Dtos(Date())+Str(nroRecibo(caj_tarj->abogado),10))
               aj_tarj->(dbSeek(Dtos(Date())+Str(nroRecibo(caj_tarj->abogado),10),.f.))
               while aj_tarj->(!Eof() .and. xkey==Dtos(Date())+Str(nroRecibo(caj_tarj->abogado),10))
                  if aj_tarj->(eval(btarj))
                     if aj_tarj->nroint==2
                        xcontador++
                     endif
                  endif
                  aj_tarj->(dbSkip())
               endDo
               aj_tarj->(dbSetOrder(1))
               if xcontador>40
                  limprime:='S'
               endif
            endif
            if lImprime=='S'
               Start_TTS()
               numrec:= actRecurso(34)
               aj_tarj->(dbSetOrder(3))
               while aj_tarj->(dbSeek(Dtos(Date())+Str(nroRecibo(caj_tarj->abogado),10),.f.))
                  aj_tarj->(nrLock())
                  replace aj_tarj->recibo with numrec
                  aj_tarj->(ndbunlock())
                  aj_tarj->(dbCommit())
               endDo
               aj_tarj->(dbSetOrder(1))
               morapag->(dbSetOrder(3))
               while morapag->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(caj_tarj->abogado),10)),.f.))
                  morapag->(nrLock())
                  replace morapag->recibo with 'B3-'+AllTrim(Str(numrec,10))
                  morapag->(ndbunlock())
                  morapag->(dbCommit())
               endDo
               morapag->(dbSetOrder(1))
               moratpag->(dbSetOrder(3))
               while moratpag->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(caj_tarj->abogado),10)),.f.))
                  moratpag->(nrLock())
                  replace moratpag->recibo with 'B3-'+AllTrim(Str(numrec,10))
                  moratpag->(ndbunlock())
                  moratpag->(dbCommit())
               endDo
               moratpag->(dbSetOrder(1))
               rec_fac->(dbSetOrder(1))
               while rec_fac->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(caj_tarj->abogado),10)),.f.))
                  rec_fac->(nrLock())
                  replace rec_fac->recibo with 'B3-'+AllTrim(Str(numrec,10))
                  rec_fac->(ndbunlock())
                  rec_fac->(dbCommit())
               endDo
               rec_fac->(dbSetOrder(1))
               promesas->(dbSetOrder(2))
               while promesas->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(caj_tarj->abogado),10)),.f.))
                  promesas->(nrLock())
                  replace promesas->recibo with 'B3-'+AllTrim(Str(numrec,10))
                  promesas->(ndbunlock())
                  promesas->(dbCommit())
               endDo
               promesas->(dbSetOrder(1))
               ventas->(dbSetOrder(1))
               while ventas->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(caj_tarj->abogado),10)),.f.))
                  ventas->(nrLock())
                  replace ventas->factura with 'B3-'+AllTrim(Str(numrec,10))
                  ventas->(ndbunlock())
                  ventas->(dbCommit())
               endDo
               ventas->(dbSetOrder(1))
               impuinte->(dbSetOrder(2))
               while impuinte->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(caj_tarj->abogado),10)),.f.))
                  impuinte->(nrLock())
                  replace impuinte->recibo with 'B3-'+AllTrim(Str(numrec,10))
                  impuinte->(ndbunlock())
                  impuinte->(dbCommit())
               endDo
               impuinte->(dbSetOrder(1))
            else
               if confirm("Recibo anterior:",{"no","si"})==1
                  numRec:= nroRecibo(caj_tarj->abogado)
               else
                  Save Screen to xScr
                  @ 24,00 Say "   RECIBO:" GET numRec Picture "99999999" valid numRec>0
                  Read
                  Restore Screen From xScr
                  if lastkey()==27
                     exit
                  endif
               endif
               Start_TTS()
            endif
            lpt:= "LPT1"
            auxcap:= 0
            //actualizar intereses
            if Round(aDatos[3],2)!=0
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with xDNI
               replace aj_tarj->FECMOV   with date()
               replace aj_tarj->DEBE     with aDatos[3]
               replace aj_tarj->HABER    with 0
               replace aj_tarj->CODINT   with 7
               replace aj_tarj->RECIBO   with numrec
               replace aj_tarj->SUCURSAL with 3
               replace aj_tarj->NROINT   with xNroInt
               auxcap-= aDatos[3]
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xDNI
            replace aj_tarj->FECMOV   with date()
            replace aj_tarj->DEBE     with 0
            replace aj_tarj->HABER    with xImpo
            replace aj_tarj->CODINT   with 2
            replace aj_tarj->RECIBO   with numrec
            replace aj_tarj->SUCURSAL with 3
            replace aj_tarj->NROINT   with xNroInt
            auxcap+= xImpo
            aj_tarj->(ndbunlock())
            aj_tarj->(dbCommit())
            if xDescu>0
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with xDNI
               replace aj_tarj->FECMOV   with date()
               replace aj_tarj->DEBE     with 0
               replace aj_tarj->HABER    with xDescu
               replace aj_tarj->CODINT   with 4
               replace aj_tarj->RECIBO   with numrec
               replace aj_tarj->SUCURSAL with 3
               replace aj_tarj->NROINT   with xNroInt
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            if Caj_tarj->IntNoDev>0 .and. auxcap>0
               tAImpu:= Caj_tarj->IntNoDev
               impuinte->(dbSetOrder(1))
               impuinte->(dbSeek(str(caj_tarj->Titular),.f.))
               while impuinte->(!eof() .and. titular==caj_tarj->Titular)
                  tAImpu-= impuinte->monto
                  impuinte->(dbSkip())
               Enddo
               if tAImpu>0
                  if auxcap>tAImpu
                     //imputo solo lo que queda
                     impuinte->(ndbAppend())
                     impuinte->fecha:= date()
                     impuinte->recibo:= "B3-"+AllTrim(Str(numrec))
                     impuinte->titular:= Caj_tarj->titular
                     impuinte->monto:= tAImpu
                     tAImpu:= 0
                  else
                     //imputo el total del recibo
                     impuinte->(ndbAppend())
                     impuinte->fecha:= date()
                     impuinte->recibo:= "B3-"+AllTrim(Str(numrec))
                     impuinte->titular:= caj_tarj->titular
                     impuinte->monto:= auxcap
                     tAImpu-= auxcap
                  endif
               endif
            endif

            if xMorato
               if rtamorato[2]
                  moraTPag->(ndbAppend())
                  replace moraTPag->Titular with caj_tarj->titular
                  replace moraTPag->FECPAGO with date()
                  replace moraTPag->RECIBO with "B3-"+AllTrim(Str(numRec))
                  replace moraTPag->MONTO With xImpo
                  replace moraTPag->DESCU With xDescu
                  moraTPag->(ndbunlock())
                  moraTPag->(dbCommit())
               else
                  moraPag->(ndbAppend())
                  replace moraPag->Titular with caj_tarj->titular
                  replace moraPag->FECPAGO with date()
                  replace moraPag->RECIBO with "B3-"+AllTrim(Str(numRec))
                  replace moraPag->MONTO With xImpo
                  replace moraPag->DESCU With xDescu
                  moraPag->(ndbunlock())
                  moraPag->(dbCommit())
               endif
            endif
            rec_fac->(ndbAppend())
            replace rec_fac->titular with tarjetas->titular
            replace rec_fac->recibo  with "B3-"+AllTrim(Str(numRec))
            replace rec_fac->fecha   with date()
            replace rec_fac->total   with ximpo
            replace rec_fac->totp    with aFP[1]
            replace rec_fac->totd    with aFP[2]
            replace rec_fac->pesos   with aFP[3]
            replace rec_fac->dolar   with aFP[4]
            replace rec_fac->bonos   with aFP[5]
            replace rec_fac->difdxp  with aFP[10]
            replace rec_fac->difbxp  with aFP[11]
            replace rec_fac->userid  with n_UserId()
            replace rec_fac->numtira with prntira(aFP,rec_fac->recibo,rec_fac->fecha)
            num_de_tira:= rec_fac->numtira
            if xllevabolso
               replace rec_fac->bolso with 1.5
               monopat->(nrlock())
               monopat->bolso:= monopat->bolso - 1
               monopat->(ndbunlock())
               monopat->(dbcommit())
               ventas->(ndbappend())
               ventas->factura:= rec_fac->recibo
               ventas->fecha:= date()
               ventas->neto:= 1.24
               ventas->iva:= .26
               ventas->total:= 1.5
               ventas->bolso:= 1
            endif
            rec_Fac->(ndbunlock())
            rec_Fac->(dbcommit())
            promesas->(dbSetOrder(1))
            promesas->(dbSeek(str(tarjetas->titular),.f.))
            while promesas->(!Eof() .and. codigo==tarjetas->titular)
               if promesas->fecha <= date() .and. empty(promesas->recibo)
                  promesas->(nrlock())
                  promesas->recibo:= rec_fac->recibo
                  promesas->fecrecibo:= date()
               endif
               promesas->(dbSkip())
            enddo
            if xdescu<>0
               auditor(n_UserID(),"DESC.TARJ. (LEG) "+alltrim(str(xdescu,10,2)),"B3-"+AllTrim(Str(numRec)),nil,nil,Tarjetas->titular)
            endif
            End_TTS()
         case xCodigo== 3 .or. xCodigo==103         // DESCUENTOS
            //actualizar intereses
            Start_TTS()
            if Round(aDatos[3],2)!=0
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with xDNI
               replace aj_tarj->FECMOV   with date()
               replace aj_tarj->DEBE     with aDatos[3]
               replace aj_tarj->HABER    with 0
               replace aj_tarj->CODINT   with 7
               replace aj_tarj->RECIBO   with numrec
               replace aj_tarj->SUCURSAL with 3
               replace aj_tarj->NROINT   with xNroInt
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xDNI
            replace aj_tarj->FECMOV   with date()
            replace aj_tarj->DEBE     with 0
            replace aj_tarj->HABER    with xImpo
            replace aj_tarj->CODINT   with 4
            replace aj_tarj->SUCURSAL with 3
            replace aj_tarj->NROINT   with xNroInt
            aj_tarj->(ndbunlock())
            aj_tarj->(dbCommit())
            if ximpo<>0
               auditor(n_UserID(),"DESC.TARJ. (LEG 2) "+alltrim(str(ximpo,10,2)),nil,nil,nil,Tarjetas->titular)
            endif
            End_TTS()
         case xCodigo==104
            Start_TTS()
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xDNI
            replace aj_tarj->FECMOV   with date()
            replace aj_tarj->DEBE     with xImpo
            replace aj_tarj->HABER    with 0
            replace aj_tarj->CODINT   with 7
            replace aj_tarj->SUCURSAL with 3
            replace aj_tarj->NROINT   with xNroInt
            aj_tarj->(ndbunlock())
            aj_tarj->(dbCommit())
            End_TTS()
         case xCodigo==4
            // pase de abogados
            Start_TTS()
            caj_Tarj->(nRLock())
            if Caj_tarj->Abogado!=xAbogado
               if empty(caj_Tarj->FecAbog)
                  Replace caj_Tarj->FecAbog with date()
               endif
               PaseAbog(Caj_Tarj->titular,,,Caj_Tarj->Abogado,xAbogado,date())
            else
               xImpoGast:= 0
            endif
            if xinijui=="S"
               Replace caj_Tarj->Fec2 with date()
            endif
            Replace caj_Tarj->Abogado with xAbogado
            caj_Tarj->(ndbunlock())
            caj_Tarj->(dbCommit())
            boleAutom(9,xdni) //abogado
            ok:= .t.
            if xImpoGast>0 .and. xAbogado==2 //solo nudelman
               GastosTr->(dbSetOrder(2))
               GastosTr->(dbSeek(Str(xDni,8),.f.))
               While GastosTr->(!Eof() .and. titular==xDni)
                  if GastosTr->codigo==5
                     Error("Existen $"+Str(GastosTr->monto),"Cargados el "+dtoc(GastosTr->fecha))
                     if !n_Login()
                        ok:= .f.
                        exit
                     endif
                     if !Autorizado("SUPER")
                        ok:= .f.
                        Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                        exit
                     endif
                     exit
                  endif
                  GastosTr->(dbSkip())
               EndDo
            else
               ok:= .f.
            endif
            if ok
               GastosTr->(ndbAppend())
               Replace GastosTr->userid with n_UserId()
               Replace GastosTr->titular with xDni
               Replace GastosTr->tarjeta with tarjetas->ntarj
               Replace GastosTr->monto with xImpoGast
               Replace GastosTr->fecha with date()
               Replace GastosTr->codigo with 5
               GastosTr->(ndbunlock())
               GastosTr->(dbCommit())
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with xDNI
               replace aj_tarj->FECMOV   with date()
               replace aj_tarj->DEBE     with xImpoGast
               replace aj_tarj->HABER    with 0
               replace aj_tarj->CODINT   with 9
               replace aj_tarj->SUCURSAL with 3
               replace aj_tarj->NROINT   with xNroInt
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            End_TTS()
         case xcodigo==2 .or. xcodigo==102 .or. xcodigo==5
            carga_gasbc(xdni)
      endcase
      mSaldo:= Saldo_AJT(xdni,tarjetas->ntarj,@aDatos,.t.)
      if mSaldo<=0.01 .and. !lCancela$"SN"
         if Confirm("Saldo menor o igual que cero. Pasa Cancelaci¢n?",{"Si","No"})==1
            lCancela:="S"
         endif
      endif
      if lCancela=='S'
         caj_tarj->(nrLock())
         replace caj_tarj->cancela with date()
         caj_tarj->(ndbunlock())
         caj_tarj->(dbCommit())
         if mSaldo<0
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xDNI
            replace aj_tarj->FECMOV   with date()
            replace aj_tarj->DEBE     with Abs(mSaldo)
            replace aj_tarj->HABER    with 0
            replace aj_tarj->CODINT   with 7
            replace aj_tarj->RECIBO   with numrec
            replace aj_tarj->SUCURSAL with 3
            replace aj_tarj->NROINT   with xNroInt
            aj_tarj->(ndbunlock())
            aj_tarj->(dbCommit())
         endif
         if mSaldo>0
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xDNI
            replace aj_tarj->FECMOV   with date()
            replace aj_tarj->DEBE     with 0
            replace aj_tarj->HABER    with Abs(mSaldo)
            replace aj_tarj->CODINT   with 4
            replace aj_tarj->RECIBO   with numrec
            replace aj_tarj->SUCURSAL with 3
            replace aj_tarj->NROINT   with xNroInt
            aj_tarj->(ndbunlock())
            aj_tarj->(dbCommit())
         endif
      endif
      if !Empty(xAbogado)
         aj_Tarj->(ordSetFocus(1))
         aj_Tarj->(dbSeek(str(xdni,8),.f.))
         while aj_tarj->(!Eof() .and. titular==xdni)
            if empty(aj_tarj->abogado)
               aj_tarj->(nRLock())
               Replace aj_Tarj->abogado with xAbogado
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            aj_tarj->(dbSkip())
         endDo
      endif
      if xCodigo==1 .or. xCodigo==101          // PAGOS
         //imprimir recibo
         if lImprime=="S"
            PrintRecTJud(numrec,xMarti)
         endif
      endif
   endif
   if vDni!=nil
      exit
   endif
EndDo
Restore Screen From Scr
Return

Procedure PaseAbog(xtitular,xcodop,xnrocred,xaboAnt,xaboNue,xFec)
cam_abo->(ndbAppend())
if xtitular<>nil
   cam_abo->titular:= xtitular
   if xabonue==6
      caj_tarj->(nrlock())
      caj_tarj->fec3:= xFec
   endif
else
   cam_Abo->codop:= xcodop
   cam_Abo->nrocred:= xnrocred
   if xabonue==6
      caj_cred->(nrlock())
      caj_cred->fec3:= xFec
   endif
endif
cam_abo->abogant:= xaboant
cam_abo->abognue:= xabonue
cam_abo->fecha:= xFec
cam_abo->userid:= n_userid()
if xaboant<>xabonue .and. !str(xaboant,1)$"045" .and. !str(xabonue,1)$"045"
   //es un cambio de abogado
   //imprimir texto
   cartacambioabog(xtitular,xcodop,xnrocred,xaboAnt,xaboNue,xFec)
endif
if rangos(xabonue,20,40)
   if xabonue==30
      //CartaAboInt(xtitular,xcodop,xnrocred,xabonue,xFec)
      if xtitular==Nil
         mae_Cred->(cmpreturn(xcodop+str(xnrocred,10),,3,.f.))
         mae_cli->(cmpreturn(mae_Cred->codsolic,,1,.f.))
         pCartaPreJud("C",0)
         if mae_cred->codgara>0
            pCartaPreJud("C",mae_cred->codgara)
         endif
      else
         mae_cli->(cmpreturn(xtitular,,1,.f.))
         pCartaPreJud("T",0)
         if tarjetas->(cmpreturn(xtitular,,1,.f.)) .and. tarjetas->garante>0
            pCartaPreJud("T",tarjetas->garante)
         endif
      endif
   else
      CartaAboInt(xtitular,xcodop,xnrocred,xabonue,xFec)
   endif
endif
Return

Procedure CartaCambioAbog(xtitular,xcodop,xnrocred,xaboAnt,xaboNue,xFec)
abogado->(cmpreturn(xaboant,,1,.f.))
if xtitular<>nil
   mae_cli->(cmpreturn(xtitular,,1,.f.))
else
   mae_Cred->(cmpreturn(xcodop+str(xnrocred,10),,3,.f.))
   mae_cli->(cmpreturn(mae_Cred->codsolic,,1,.f.))
endif
startprint(pLaser,1)
setlpi(4)
setcourier(.t.,8)
setnegrita(.t.)
?
?
?
?
?
? '            HACE PRESENTE, RENUNCIA,'
? '                 EXPRESA RAZONES'
setcourier(.t.,10)
setnegrita(.t.)
?
?
? '     Se¤or Juez en lo Civil:'
? '                 El Dr.'+PadR(alltrim(abogado->nombre),30,'-')+', por derecho propio, y'
? '     en virtud de la participaci¢n que tengo otorgada en estos autos caratu-'
? '     lados FACIL S.A C/'+PadR(alltrim(mae_cli->nombre),40,'-')+'.  EJECUTIVO,'
? '     con domicilio legal constitu¡do en calle '+PadR(alltrim(abogado->domicilio),29,'-')+';'
? '     ante V.S respetuosamente comparece y dice:'
? '                 Que por razones convenidas de antemano con mi  representada'
? '     en estos autos, vengo a renunciar a  la  intervenci¢n  en  esta  causa,'
? '     prestando conformidad para que la actora designe otra  defensa  letrada'
? '     en protecci¢n de sus derechos.'
? '                 Por todo ello a V.S. solicito:'
? '                 a.- Tenga presente lo manifestado'
? '                 b.- Tenga por renunciado la intervencion en esta causa  con'
? '     noticia a la actora.'
? '                 c.- PROVEA DE CONFORMIDAD'
? '                            ES DE LEY'
eject
endprint()
Return

Procedure CartaAboInt(xtitular,xcodop,xnrocred,xabo,xFec)
abogado->(cmpreturn(xabo,,1,.f.))
if xtitular<>nil
   mae_cli->(cmpreturn(xtitular,,1,.f.))
else
   mae_Cred->(cmpreturn(xcodop+str(xnrocred,10),,3,.f.))
   mae_cli->(cmpreturn(mae_Cred->codsolic,,1,.f.))
endif
startprint(pLaser,1)
setlpi(4)
setcourier(.t.,8)
setnegrita(.t.)
?
?
?
?
?
? '            HACE PRESENTE, RENUNCIA,'
? '                 EXPRESA RAZONES'
setcourier(.t.,10)
setnegrita(.t.)
?
?
? '     Se¤or Juez en lo Civil:'
? '                 El Dr.'+PadR(alltrim(abogado->nombre),30,'-')+', por derecho propio, y'
? '     en virtud de la participaci¢n que tengo otorgada en estos autos caratu-'
? '     lados FACIL S.A C/'+PadR(alltrim(mae_cli->nombre)+" - EJECUTIVO",52,'-')+','
? '     con domicilio legal constitu¡do en calle '+PadR(alltrim(abogado->domicilio),29,'-')+';'
? '     ante V.S respetuosamente comparece y dice:'
? '                 Que por razones convenidas de antemano con mi  representada'
? '     en estos autos, vengo a renunciar a  la  intervenci¢n  en  esta  causa,'
? '     prestando conformidad para que la actora designe otra  defensa  letrada'
? '     en protecci¢n de sus derechos.'
? '                 Por todo ello a V.S. solicito:'
? '                 a.- Tenga presente lo manifestado'
? '                 b.- Tenga por renunciado la intervencion en esta causa  con'
? '     noticia a la actora.'
? '                 c.- PROVEA DE CONFORMIDAD'
? '                            ES DE LEY'
eject
xabo1:= alltrim(abogado->nombre)
xdomi1:= alltrim(abogado->domicilio)
setlpi(4)
setcourier(.t.,8)
setnegrita(.t.)
? '          CONVIENEN RENUNCIA PATROCINIO LETRADO,'
? '            CESION DE HONORARIOS PROFESIONALES'
setcourier(.t.,12)
setnegrita(.t.)
?
? '           Entre FACIL S.A., con domicilio legal en calle Avenida Olmos  nro.  20  2do'
? '        subsuelo Locales A, B y C, representada en este acto por ISAAC MAWAS y por  la'
? '        otra parte el Dr. '+padr(xabo1,30,'-')+', con domicilio legal en calle'
? '        '+padr(xdomi1,25,'-')+', todos de esta ciudad de C¢rdoba han acordado por el'
? '        presente el siguiente convenio sujeto a las siguientes cl usulas  y  condicio-'
? '        nes: PRIMERO: El Dr. '+padr(xabo1,57,'-')
? '        renuncia el patrocinio letrado y poder de los autos caratulados  FACIL S.A. C/'
? '        '+PadR(alltrim(mae_cli->nombre)+" - EJECUTIVO",78,'-')
? '        SEGUNDO: La renuncia efectuada responde a  cuestiones  meramente  funcionales,'
? '        permaneciendo el letrado renunciante con la tramitaci¢n de otras causas  enco-'
? '        mendadas  oportunamente. TERCERO: FACIL S.A presta conformidad con lo estable-'
? '        cido anteriormente. CUARTO: A los efectos procedimentales, y teniendo en cuen-'
? '        ta el convenio que da origen a la relaci¢n entre Facil S.A y el letrado renun-'
? '        ciante, se ha convenido que el Dr. '+padr(xabo1,32,'-')+' presentar '
? '        renuncia a su intervenci¢n en los mismos. QUINTO: El Dr. '+padr(xabo1,21,'-')
? '        cede el derecho al  cobro  de  sus  honorarios  profesionales  por  todas  las'
? '        instancias procesales a favor del Dr. ________________________________________'
? '        conforme lo pautado en el  convenio con FACIL S.A. SEXTO: Las partes manifies-'
? '        tan que luego de la presentaci¢n procesal nada tendr n que reclamarse por  los'
? '        autos mencionados. CONFORMES: Las partes suscriben dos ejemplares de un  mismo'
? '        tenor y efecto en la ciudad de C¢rdoba,'
eject
endprint()
Return

****************

Function PrintRecTJud(num_rec,xMarti)
local x,rr,sc,aDatos:= {},xAbo:= 0,aDatos2:= {}
local dDni:= 0,xcred:= 0,xcod:= '   ',fecRec:= ctod(''),tPunit:= tGastos:= tDescu:= tInteres:= 0
local r1:= r2:= r3:= '',xTarj:= '',tAbona:= 0,gastosTarj:= 0,xmoneda:= 'Pesos '
ifNil(@xMarti,"N")
if aj_tarj->(cmpReturn(DtoS(Date())+Str(Num_Rec,10),,3,.f.))
   // recibo de credito
   fecRec:= Date()
   aj_tarj->(dbSetOrder(3))
   While aj_tarj->(!Eof() .and. FecMov==Date() .and. Str(Recibo,10)==Str(num_Rec,10))
      if str(aj_tarj->codint,2)$'^ 2^ 7'
         aj_tarj->(aAdd(aDatos,{Titular,Debe,Haber,CodInt}))
         tAbona+=   aj_Tarj->Haber
         tPunit+=   aj_tarj->Debe
      endif
      if str(aj_tarj->codint,2)$'^ 4'
         //aj_tarj->(aAdd(aDatos,{Titular,Debe,Haber,CodInt}))
         tDescu+=   aj_Tarj->Haber
      endif
      aj_tarj->(dbSkip())
   EndDo
   aj_tarj->(dbSetOrder(1))
   aDatos:= aSort(aDatos,,,{|x,y| x[1] < y[1]})
   aDatos2:= {}
   For I:= 1 To Len(aDatos)
      pos:= aScan(aDatos2,{|x| x[1] == aDatos[i,1]})
      if pos==0
         aAdd(aDatos2,{aDatos[i,1],aDatos[i,2],aDatos[i,3],aDatos[i,4]})
      else
         aDatos2[Pos,2]+= aDatos[i,2]
         aDatos2[Pos,3]+= aDatos[i,3]
         aDatos2[Pos,4]+= aDatos[i,4]
      endif
   EndFor
   CAJ_Tarj->(cmpReturn(aDatos2[1,1],,1,.f.))
   if Caj_Tarj->Abogado>0 .and. Caj_Tarj->Abogado!=4
      //recibo de varias tarjetas
      //abogado validar contra el primer credito
      xAbo:= Caj_Tarj->Abogado
   else
      Tarjetas->(cmpReturn(aDatos2[1,1],,2,.f.))
      dDni:= aDatos2[1,1]
   endif

   GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)

   StartPrint(pRecLeg,0)
   SetPageLength(51)
   ?
   ?
   ? Space(50),fecRec,'N§:B3-'+AllTrim(Str(num_rec,10))
   ?
   ?
   ?
   ?
   if xAbo==0
      CAJ_Tarj->(cmpReturn(aDatos2[1,1],,1,.f.))
      ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.))
   else
      ? Space(12),abogado->(cmpReturn(xAbo,{|| Str(codigo)+' - '+nombre },1,.f.))
   endif
   ? Space(9),r1
   ? Space(2),r2
   ?
   ? space(30),if(!empty(caj_tarj->cancela),"³CANCELACION. ","³PAGO A CUENTA. ")
   ?
   ?
   SetComp(.t.)
   ? '    ³'
   //
   For I:= 1 To Len(aDatos2)
      CAJ_Tarj->(cmpReturn(aDatos2[I,1],,1,.f.))
      ?? aDatos2[I,1],'->',Str(aDatos2[I,3],10,2)+'³'
      ?? mae_cli->(cmpReturn(aDatos2[I,1],{|| left(nombre,10) },1,.f.)),if(!empty(caj_tarj->cancela),"³CANC. ","³A.CTA ")
      if moratpag->(cmpreturn(dtos(fecRec)+"B3-"+alltrim(str(num_rec)),,3,.f.))
         ?? "*M*"
      endif
      if i%2==0
         ? '    ³'
      endif
   EndFor
   SetComp(.f.)
   //
   if xMarti=="S"
      ? "ESTE IMPORTE ABONADO NO INCLUYE GASTOS NI HONORARIOS"
      ? "DEL ABOGADO NI DEL MARTILLERO"
   endif
   While prow()<36
      ?
   EndDo
   //
   ?
   ? Space(32),space(10),Space(18),Str(tAbona,10,2)
   ?
   ?
   aMon:= GetMoneda('B3-'+AllTrim(Str(num_rec,10)),fecrec) //{benpun,tp,td,fpp,fpd,fpb}
   ? "       ",Str(num_de_tira,10)
   if aMon[7]>0
      ? Space(43),"           Bolso $",Str(aMon[7],10,2)
      ? Space(43),"                  ",Str(tAbona+aMon[7],10,2)
   else
      ?
      ?
   endif
   Eject
   EndPrint()
   //EndCap("2")
EndIf
Return nil

Function PrintRecEJ(num_rec)
local x,rr,sc,aDatos:= {},xAbo:= 0,aDatos2:= {}
local dDni:= 0,xcred:= 0,xcod:= '   ',fecRec:= ctod(''),tPunit:= tGastos:= tDescu:= tInteres:= 0
local r1:= r2:= r3:= '',xTarj:= '',tAbona:= 0,gastosTarj:= 0,xmoneda:= 'Pesos '
if cta_tarj->(cmpReturn(Num_Rec,,3,.f.))
   dDni:= cta_tarj->titular
   fecRec:= cta_tarj->FecMov
   xTarj:= cta_tarj->ntarj
   //recibo de tarjetas
   cta_tarj->(ordSetFocus(3))
   pagosTarj:= 0
   descuTarj:= 0
   While cta_tarj->(!Eof() .and. AllTrim(NroRec)==AllTrim(Num_Rec))
      do case
      case cta_tarj->codint==2
         pagosTarj+= cta_tarj->haber
      case cta_tarj->codint==10
         pagosTarj+= cta_tarj->haber
         gastosTarj+= cta_tarj->haber
      case cta_tarj->codint==12
         descuTarj+= cta_tarj->haber
      endcase
      cta_tarj->(dbSkip())
   EndDo
   cta_tarj->(ordSetFocus(1))

   GetNumLet(pagosTarj,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)

   StartPrint(pRecLeg,0)
   SetPageLength(51)
   ?
   ?
   ? Space(50),fecRec,'N§:'+AllTrim(num_rec)
   ?
   ?
   ?
   ?
   ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.))
   if moratpag->(cmpreturn(dtos(fecRec)+padr(alltrim(num_rec),14),,3,.f.))
      ?? " *M*"
   else
      ?? "    "
   endif
   ? Space(9),r1
   ? Space(2),r2
   ?
   ? space(30),if(!empty(caj_tarj->cancela),"³CANCELACION. ","³PAGO A CUENTA. ")
   ?
   ?
   ?
   ? Space(15),"Tarjeta:",xtarj,mae_cli->nombre," PAGO EN DEP.EXTRAJUDICIAL"
   //
   While prow()<36
      ?
   EndDo
   //
   ?
   ? Space(32),space(10),Space(18),Str(pagosTarj,10,2)
   aMon:= GetMoneda(num_rec,fecrec) //{benpun,tp,td,fpp,fpd,fpb}
   ? "       ",Str(num_de_tira,10)
   if aMon[7]>0
      ? Space(43),"           Bolso $",Str(aMon[7],10,2)
      ? Space(43),"                  ",Str(pagostarj+aMon[7],10,2)
   else
      ?
      ?
   endif
   Eject
   EndPrint()
   //EndCap("2")
EndIf
Return nil



****************
Function ValidaCodi(x,enJuicio)
local rta:= .f.
if enJuicio
   if Empty(x)
      x:= Confirm("Seleccione...",{"PAGOS      ",;
                                   "GASTOS     ",;
                                   "DESCUENTOS ",;
                                   "INTERESES  "},10,50,"M")
   endif
   rta := x>0 .and. x<5
else
   if Empty(x)
      x:= Confirm("Seleccione...",{"PAGOS                     ",;
                                   "GASTOS INIC.JUICIO        ",;
                                   "DESCUENTOS                "},10,50,"M")
   endif
   rta := x>0 .and. x<4
endif
Return rta


***********************
Function Ctrl_AJ_Tarj(x,msaldo,aDatos)
local rta:= .f.,op:= 0,xtitu,xtarj,xAj
aDatos:= {}
msaldo:= 0
xtitu:= val(tarjetas->(cmpreturn(x,{|| titular},1,.f.,.t.)))
xtarj:= tarjetas->(cmpreturn(xtitu,{||ntarj},1,.f.,.t.))
xAJ:= en_ajt(x,,xtarj)
if xAj
   if t_en_abo()
      if AJ_Tarj->(cmpReturn(Str(x,8),,1,.f.))
         rta:= .t.
         AJ_Tarj->(ordSetFocus(1))
         While AJ_Tarj->(!Eof() .and. titular==x)
            mSaldo+= AJ_Tarj->(Debe-Haber)
            op:=aScan(aDatos,{|x| x[1]==AJ_Tarj->CodInt})
            if op==0
               aAdd(aDatos,{AJ_Tarj->CodInt,aj_Tarj->Debe,aj_tarj->Haber})
            else
               aDatos[op,2]+=aj_Tarj->Debe
               aDatos[op,3]+=aj_Tarj->Haber
            Endif
            AJ_Tarj->(dbSkip())
         EndDo
      EndIf
   else
      rta:= .t.
   endif
else
   rta:= .f.
endif
Return Rta

***********************
Function Ctrl_AJ_Blue(x,msaldo,aDatos)
local rta:= .f.,op:= 0
aDatos:= {}
msaldo:= 0
if BAJ_Tarj->(cmpReturn(Str(x,8),,1,.f.))
   rta:= .t.
   BAJ_Tarj->(ordSetFocus(1))
   While BAJ_Tarj->(!Eof() .and. titular==x)
      mSaldo+= BAJ_Tarj->(Debe-Haber)
      op:=aScan(aDatos,{|x| x[1]==BAJ_Tarj->CodInt})
      if op==0
         aAdd(aDatos,{BAJ_Tarj->CodInt,Baj_Tarj->Debe,Baj_tarj->Haber})
      else
         aDatos[op,2]+=baj_Tarj->Debe
         aDatos[op,3]+=baj_Tarj->Haber
      Endif
      BAJ_Tarj->(dbSkip())
   EndDo
EndIf
Return Rta

***********************
Function Show_AJ_Tarj(x)
Local aDatos:= {},mSaldo:=0,rta:= .t.
Local Scr:= SaveScreen()
oldKey:= setKey(K_F5,Nil)
mSaldo:= Saldo_AJT(x,caj_tarj->ntarj,@aDatos)

/*        ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 1-Saldo
          ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 2-Intereses Cobrados
          ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 3-Interes Calculado al dia
          ³ ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 4-Pagos
          ³ ³ ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 5-Ultimo Pago
          ³ ³ ³ ³ ³        ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 6-Descuentos
          ³ ³ ³ ³ ³        ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 7-Recargos
          ³ ³ ³ ³ ³        ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 8-Deuda Inicial
          ³ ³ ³ ³ ³        ³ ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 9-Fecha Proceso
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ÚÄÄÄÄÄÄÄÄÄÄÄÄ 10-Gastos en judiciales
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ÚÄÄÄÄÄÄÄÄÄÄ 11-Fecha paso a judiciales
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ³        ÚÄ 12-Deuda Inicial en Judiciales
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ³        ³ Ú13-Gastos
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ³        ³ ³          */
StartPrn(,1)
? "Tarjeta en Legales:",caj_tarj->ntarj,mae_cli->(cmpreturn(x,{|| nombre},1,.f.))
? "Vencimiento...............:",tarjetas->(cmpreturn(x,{|| tarjetas->venc},2,.f.))
xbuscar:= caj_tarj->ntarj+space(3)+str(0,10)
lstInformeAbo(xbuscar,x,1)
? "Deuda Inicial.............:",Str(aDatos[ 8],10,2),"Fecha Pase:",aDatos[9]
? "Monto Iniciaci¢n de Juicio:",Str(aDatos[12],10,2),"Fecha Pase:",aDatos[11]
? "Gastos....................:",Str(aDatos[10]+aDatos[13],10,2)
? "Intereses Devengados .....:",Str(aDatos[ 2],10,2)
? "Intereses al Dia .........:",Str(aDatos[ 3],10,2)
? "Pagos realizados .........:",Str(aDatos[ 4],10,2),"Ultimo Pago:",aDatos[5]
? "Descuentos Otorgados .....:",Str(aDatos[ 6],10,2)
? "Recargos .................:",Str(aDatos[ 7],10,2)
? "Saldo Actual .............:",Str(aDatos[ 1],10,2)
?
? "Fecha de proceso.....:",caj_tarj->fecha
? "         ex.judicial.:",caj_tarj->fec1
? "         judicial....:",caj_tarj->fec2
? "         incobrable..:",caj_tarj->fec3
? "         cancelado...:",caj_tarj->cancela
?
? "DETALLE DE MOVIMIENTOS EN LEGALES (SIN ACTUALIZACION DE INT.AL DIA):"
IF aj_tarj->(cmpReturn(STR(x,8),,1,.F.))
   ? "FECHA    DESCRIPCION      IMPORTE     RECIBO"
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   aj_Tarj->(ordSetFocus(1))
   while aj_Tarj->(!Eof() .and. TITULAR==X)
      if aj_Tarj->nroint==caj_tarj->nroint
         do case
         case aj_tarj->codint==1
         case aj_tarj->codint==2 // pagos
              ? aj_tarj->fecmov,"PAGOS.......:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
         case aj_tarj->codint==3
              ? aj_tarj->fecmov,"GASTOS......:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
         case aj_tarj->codint==4
              ? aj_tarj->fecmov,"DESCUENTOS..:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
         case aj_tarj->codint==5
              ? aj_tarj->fecmov,"RECARGOS....:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
         case aj_tarj->codint==6
         case aj_tarj->codint==7
              ? aj_tarj->fecmov,"INTERESES...:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
         case aj_tarj->codint==8
              ? aj_tarj->fecmov,"COMPRAS.....:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
         case aj_tarj->codint==9
              ? aj_tarj->fecmov,"OTROS GASTOS:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
         case aj_tarj->codint==10
              ? aj_tarj->fecmov,"ARREGLO.....:",str(aj_tarj->(debe-haber),10,2),aj_tarj->recibo
         endcase
      endif
      aj_tarj->(dbSkip())
   enddo
endif
? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
? "Control de gastos cargados"
Gastostr->(dbSetOrder(2))
Gastostr->(dbSeek(str(caj_tarj->titular),.f.))
While Gastostr->(!Eof() .and. titular==caj_tarj->titular)
   ? Gastostr->fecha,gastostr->monto,mot_gast->(cmpreturn(gastostr->codigo,{|| descrip },1,.f.))
   Gastostr->(dbSkip())
EndDo
?
//veo cuentas bancarias
ctajud->(dbSetOrder(3))
if ctajud->(dbSeek(str(caj_tarj->titular),.f.))
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "CTA.BANC.DEP.JUDICIALES:"
   while ctajud->(!Eof() .and. titular==caj_tarj->titular)
      ? "CTA:"+alltrim(ctajud->ctabanc)+" Fec.Alta:"+dtoc(ctajud->fecha)
      ctajud->(dbSkip())
   enddo
   depjud->(dbSetOrder(2))
   if depjud->(dbSeek(str(caj_tarj->titular),.f.))
      while depjud->(!Eof() .and. titular==caj_tarj->titular)
         ? "SALDO AL:"+dtoc(depjud->fecha)+" "+alltrim(depjud->ctabanc)+" "+str(depjud->importe,10,2)
         xfecant:= depjud->fecha
         xfectop:= date()
         depjud->(dbSkip())
         xmostrar:= .f.
         if depjud->(!Eof() .and. titular==caj_tarj->titular)
            if depjud->fecha <> xfecant
               //mostrar pagos entre fechas
               xfectop:= depjud->fecha-1
               xmostrar:= .t.
            endif
         else
            xmostrar:= .t.
         endif
         if xmostrar
            xpagos:= 0
            aj_tarj->(dbSetOrder(1))
            aj_tarj->(dbSeek(str(caj_tarj->titular)+dtos(xfecant),.t.))
            while aj_tarj->(!Eof() .and. titular==caj_tarj->titular .and. fecmov<=xfectop)
               if aj_tarj->codint==2
                  //sumo los pagos
                  xpagos += aj_tarj->(haber-debe)
               endif
               aj_tarj->(dbSkip())
            enddo
            ? " *** PAGOS:"+str(xpagos,10,2)
         endif
      enddo
   endif
endif
?
Eject
EndPrn()
Restore Screen From Scr
SetKey(K_F5,oldkey)
Return rta

***********************
Function Sh_AJ_Blue(x)
Local aDatos:= {},mSaldo:=0,rta:= .t.
Local Scr:= SaveScreen()
oldKey:= setKey(K_F5,Nil)
mSaldo:= S_AJT_blue(x,bcaj_tar->ntarj,@aDatos)

/*        ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 1-Saldo
          ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 2-Intereses Cobrados
          ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 3-Interes Calculado al dia
          ³ ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 4-Pagos
          ³ ³ ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 5-Ultimo Pago
          ³ ³ ³ ³ ³        ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 6-Descuentos
          ³ ³ ³ ³ ³        ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 7-Recargos
          ³ ³ ³ ³ ³        ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 8-Deuda Inicial
          ³ ³ ³ ³ ³        ³ ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 9-Fecha Proceso
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ÚÄÄÄÄÄÄÄÄÄÄÄÄ 10-Gastos en judiciales
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ÚÄÄÄÄÄÄÄÄÄÄ 11-Fecha paso a judiciales
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ³        ÚÄ 12-Deuda Inicial en Judiciales
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ³        ³ Ú13-Gastos
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ³        ³ ³          */
StartPrn(,1)
? "Tarjeta en Legales:",bcaj_tar->ntarj,mae_cli->(cmpreturn(x,{|| nombre},1,.f.))
? "Vencimiento...............:",tarjetas->(cmpreturn(x,{|| tarjetas->venc},2,.f.))
xbuscar:= bcaj_tar->ntarj+space(3)+str(0,10)
lstInformeAbo(xbuscar,x,1)
? "Deuda Inicial.............:",Str(aDatos[ 8],10,2),"Fecha Pase:",aDatos[9]
? "Monto Iniciaci¢n de Juicio:",Str(aDatos[12],10,2),"Fecha Pase:",aDatos[11]
? "Gastos....................:",Str(aDatos[10]+aDatos[13],10,2)
? "Intereses Devengados .....:",Str(aDatos[ 2],10,2)
? "Intereses al Dia .........:",Str(aDatos[ 3],10,2)
? "Pagos realizados .........:",Str(aDatos[ 4],10,2),"Ultimo Pago:",aDatos[5]
? "Descuentos Otorgados .....:",Str(aDatos[ 6],10,2)
? "Recargos .................:",Str(aDatos[ 7],10,2)
? "Saldo Actual .............:",Str(aDatos[ 1],10,2)
?
? "Fecha de proceso.....:",bcaj_tar->fecha
? "         ex.judicial.:",bcaj_tar->fec1
? "         judicial....:",bcaj_tar->fec2
? "         incobrable..:",bcaj_tar->fec3
? "         cancelado...:",bcaj_tar->cancela
?
? "DETALLE DE MOVIMIENTOS EN LEGALES (SIN ACTUALIZACION DE INT.AL DIA):"
IF baj_tarj->(cmpReturn(STR(x,8),,1,.F.))
   ? "FECHA    DESCRIPCION      IMPORTE     RECIBO"
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   baj_Tarj->(ordSetFocus(1))
   while baj_Tarj->(!Eof() .and. TITULAR==X)
      if baj_Tarj->nroint==bcaj_tar->nroint
         do case
         case baj_tarj->codint==1
         case baj_tarj->codint==2 // pagos
              ? baj_tarj->fecmov,"PAGOS.......:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
         case baj_tarj->codint==3
              ? baj_tarj->fecmov,"GASTOS......:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
         case baj_tarj->codint==4
              ? baj_tarj->fecmov,"DESCUENTOS..:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
         case baj_tarj->codint==5
              ? baj_tarj->fecmov,"RECARGOS....:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
         case baj_tarj->codint==6
         case baj_tarj->codint==7
              ? baj_tarj->fecmov,"INTERESES...:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
         case baj_tarj->codint==8
              ? baj_tarj->fecmov,"COMPRAS.....:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
         case baj_tarj->codint==9
              ? baj_tarj->fecmov,"OTROS GASTOS:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
         case baj_tarj->codint==10
              ? baj_tarj->fecmov,"ARREGLO.....:",str(baj_tarj->(debe-haber),10,2),baj_tarj->recibo
         endcase
      endif
      baj_tarj->(dbSkip())
   enddo
endif
Eject
EndPrn()
Restore Screen From Scr
SetKey(K_F5,oldkey)
Return rta


Function Saldo_AJT(xdni,xtarj,aDatos)
local msaldo:= 0,ultpago:= ctod(''),xint:= 0,enJuicio:= .f.,xvenc:= ctod(''),xint2:= 0
local msaldoaux:= 0,msaldoj:= 0,nointer:= .f.,xsaldopuro:= 0,xxsen:= .f.
local btarj:= {|| !PROPIO$NOPROPIO}
/*        ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 1-Saldo
          ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 2-Intereses Cobrados
          ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 3-Interes Calculado al dia
          ³ ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 4-Pagos
          ³ ³ ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 5-Ultimo Pago
          ³ ³ ³ ³ ³        ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 6-Descuentos
          ³ ³ ³ ³ ³        ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 7-Recargos
          ³ ³ ³ ³ ³        ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 8-Deuda Inicial
          ³ ³ ³ ³ ³        ³ ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 9-Fecha Proceso
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ÚÄÄÄÄÄÄÄÄÄÄÄÄ 10-Gastos en judiciales
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ÚÄÄÄÄÄÄÄÄÄÄ 11-Fecha paso a judiciales
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ³        ÚÄ 12-Deuda Inicial en Judiciales
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ³        ³ Ú13-Gastos
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ³        ³ ³          */
aDatos:= {0,0,0,0,ctod(''),0,0,0,ctod(''),0,ctod(''),0,0}
IF en_ajt(xdni,,xtarj)
   xxsen:= .f.
   //veo si tiene deuda inicial cargada
   if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
      aDatos[12]:= caj_tarj->deudajudi
      aDatos[11]:= caj_tarj->fecjudi
      mSaldoj:= caj_tarj->deudajudi
      mSaldoJuicio:= caj_tarj->deudajudi
      mSaldoAux:= caj_tarj->deudajudi
      xxsen:= .t.
   else
      if cuentas->(cmpreturn(caj_tarj->ntarj,,2,.f.))//veo si fue a nudelman
         aDatos[12]:= cuentas->saldo
         mSaldoj:= cuentas->saldo
         mSaldoJuicio:= cuentas->saldo
         mSaldoAux:= cuentas->saldo
         xxsen:= .t.
      endif
   endif
   aDatos[8]:= caj_tarj->deuda
   aDatos[9]:= caj_tarj->fecha
   xSen:= .t.
   IF aj_tarj->(cmpReturn(STR(xdni,8),,1,.F.,,btarj))
      aj_Tarj->(ordSetFocus(1))
      while aj_Tarj->(!Eof() .and. TITULAR==XDNI)
         if aj_tarj->(eval(btarj))
            if aj_Tarj->nroint==caj_tarj->nroint
               if xSen .and. aj_tarj->fecmov>=caj_tarj->fec2
                  if xxsen
                     //veo si tiene deuda inicial cargada
                     if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
                        aDatos[12]:= caj_tarj->deudajudi
                        aDatos[11]:= caj_tarj->fecjudi
                        mSaldoj:= caj_tarj->deudajudi
                        mSaldoJuicio:= caj_tarj->deudajudi
                        mSaldoAux:= caj_tarj->deudajudi
                     else
                        if cuentas->(cmpreturn(caj_tarj->ntarj,,2,.f.))//veo si fue a nudelman
                           aDatos[12]:= cuentas->saldo
                           mSaldoj:= cuentas->saldo
                           mSaldoJuicio:= cuentas->saldo
                           mSaldoAux:= cuentas->saldo
                        endif
                     endif
                  else
                     mSaldoJuicio:= mSaldoAux
                     mSaldoj:= mSaldoAux
                  endif
                  xSen:= .f.
               endif
               do case
                  case aj_tarj->codint==1 // deuda inicial
                       mSaldo:= aj_tarj->debe
                       if xxsen
                          //veo si tiene deuda inicial cargada
                          if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
                             aDatos[12]:= caj_tarj->deudajudi
                             aDatos[11]:= caj_tarj->fecjudi
                             mSaldoj:= caj_tarj->deudajudi
                             mSaldoJuicio:= caj_tarj->deudajudi
                             mSaldoAux:= caj_tarj->deudajudi
                          else
                             if cuentas->(cmpreturn(caj_tarj->ntarj,,2,.f.))//veo si fue a nudelman
                                aDatos[12]:= cuentas->saldo
                                mSaldoj:= cuentas->saldo
                                mSaldoJuicio:= cuentas->saldo
                                mSaldoAux:= cuentas->saldo
                             endif
                          endif
                       else
                          mSaldoJuicio:= mSaldo
                          mSaldoj:= mSaldo
                          mSaldoAux:= mSaldo
                       endif
                       xSen:= .t.
                       ultPago:= aj_tarj->fecmov
                       cierres->(dbSetOrder(2))
                       cierres->(dbSeek(ultPago,.t.))
                       cierres->(dbSkip(-1))
                       if caj_Tarj->FECUPAG>cierres->fecCierre
                          ultPago:= caj_Tarj->FECUPAG
                       else
                          ultPago:= cierres->fecCierre
                       endif
                       cierres->(dbSetOrder(1))
                  case aj_tarj->codint==2 // pagos
                       aDatos[5]:= aj_tarj->fecmov
                       ultpago:= aj_tarj->fecmov
                       mSaldo-= aj_tarj->haber
                       mSaldoj-= aj_tarj->haber
                       mSaldoAux-= aj_tarj->haber
                       aDatos[4]+= aj_tarj->haber
                  case aj_tarj->codint==3 .or. aj_tarj->codint==5 .or. (aj_tarj->codint==10 .and. aj_tarj->debe>0)
                       mSaldo+= aj_tarj->debe
                       mSaldoj+= aj_tarj->debe
                       //   ultpago:= aj_tarj->fecmov
                       aDatos[10]+= aj_tarj->debe
                  case aj_tarj->codint==4 .or. (aj_tarj->codint==10 .and. aj_tarj->haber>0) // descuentos
                       mSaldo-= aj_tarj->haber
                       mSaldoj-= aj_tarj->haber
                       mSaldoAux-= aj_tarj->haber
                       //   ultpago:= aj_tarj->fecmov
                       aDatos[6]+= aj_tarj->haber
                  case aj_tarj->codint==7
                       if aj_tarj->fecmov>=caj_tarj->fec2
                          //no poner los intereses
                          nointer:= .t.
                       endif
                       aDatos[2]+= aj_tarj->debe
                       mSaldo+= aj_tarj->debe
                       mSaldoj+= aj_tarj->debe
                       mSaldoAux+= aj_tarj->debe
                       //ultpago:= aj_tarj->fecmov
                  case aj_tarj->codint==9 //gastos
                       aDatos[13]+= aj_tarj->debe
                       mSaldo+= aj_tarj->debe
                       mSaldoj+= aj_tarj->debe
               endcase
            endif
            xsaldopuro+= aj_tarj->(debe-haber)
         endif
         aj_Tarj->(dbSkip())
      enddo
      if !Empty(Caj_tarj->Fec2)
         enJuicio:= .t.
         aDatos[11]:= caj_tarj->fec2
      endif
      if Empty(caj_tarj->cancela)
         if !enJuicio
            cierres->(dbSetOrder(2))
            cierres->(dbSeek(ultPago+1,.t.))
            xCieUltPago:= cierres->fecCierre
            cierres->(dbSkip(-1))
            if ultpago<=cierres->fecVenc
               ultPago:= cierres->fecCierre
            endif
            cierres->(dbSeek(date(),.t.))
            cierres->(dbSkip(-1))
            xvenc:= cierres->fecVenc
            xCierrePago:= cierres->fecCierre
            xint2:= 0
            if date()>xCieUltPago
               //calcular intereses desde ultpago hasta el cierre
               xDias:= xCieUltPago-ultpago
               xint:= mSaldoAux*(xDias*GetTasaAjt(xCieUltPago)/30)
               mSaldoAux+=xInt
               mSaldo+=xint
               xInt2+=xInt
               ultPago:= xCieUltPago
            endif
            fin:= .f.
            While !fin
               cierres->(dbSeek(ultpago+1,.t.))
               if cierres->feccierre<=date()
                  xDias:= cierres->fecCierre-ultpago
                  ultPago:= cierres->fecCierre
               else
                  if date()>xvenc
                     xDias:= date()-ultpago
                  else
                     xDias:= 0
                  endif
                  fin:= .t.
               endif
               xint:= mSaldoAux*(xDias*GetTasaAjt(cierres->feccierre)/30)
               mSaldoAux+=xInt
               mSaldo+=xint
               xInt2+=xInt
            EndDo
            cierres->(dbSetOrder(1))
            ultpago:= date()
         else
            //intereses judiciales
            if nointer
               xint:= 0
               mSaldo:= xSaldoPuro
               xMeses:= 0
            else
                xUltPago:= fstDay(caj_tarj->fec2)
                xMeses:= 0
                While xUltPago<fstDay(date())
                   xMeses++
                   xUltPago:= IncMonth(xUltPago,1)
                endDo
               xint:= mSaldoJuicio*(xMeses*Param->tasaJUT)
               mSaldo:= mSaldoJ
            endif
            mSaldo+=xint
            xInt2+=xInt
            UltPago:= date()
            if !xxsen
               aDatos[12]:= mSaldoJuicio
            endif
         endif
      endif
   endif
endif
aDatos[1]:= mSaldo
aDatos[3]:= xInt2
return round(mSaldo,2)

Function getTasaAjt(fecha)
if fecha==nil
   rta:= param->tasaajt
else
   if fecha<ctod('21/05/97')
      rta:= 0.10
   else
      rta:= param->tasaajt
   endif
endif
Return rta

Function S_AJT_BLUE(xdni,xtarj,aDatos)
local msaldo:= 0,ultpago:= ctod(''),xint:= 0,enJuicio:= .f.,xvenc:= ctod(''),xint2:= 0
local msaldoaux:= 0,msaldoj:= 0,nointer:= .f.,xsaldopuro:= 0,xxsen:= .f.
/*        ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 1-Saldo
          ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 2-Intereses Cobrados
          ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 3-Interes Calculado al dia
          ³ ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 4-Pagos
          ³ ³ ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 5-Ultimo Pago
          ³ ³ ³ ³ ³        ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 6-Descuentos
          ³ ³ ³ ³ ³        ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 7-Recargos
          ³ ³ ³ ³ ³        ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 8-Deuda Inicial
          ³ ³ ³ ³ ³        ³ ³ ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ 9-Fecha Proceso
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ÚÄÄÄÄÄÄÄÄÄÄÄÄ 10-Gastos en judiciales
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ÚÄÄÄÄÄÄÄÄÄÄ 11-Fecha paso a judiciales
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ³        ÚÄ 12-Deuda Inicial en Judiciales
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ³        ³ Ú13-Gastos
          ³ ³ ³ ³ ³        ³ ³ ³ ³        ³ ³        ³ ³          */
aDatos:= {0,0,0,0,ctod(''),0,0,0,ctod(''),0,ctod(''),0,0}
IF en_ajt_blue(xdni,,xtarj)
   xxsen:= .f.
   //veo si tiene deuda inicial cargada
   if bcaj_tar->deudajudi<>0 .and. !empty(bcaj_tar->fecjudi)
      aDatos[12]:= bcaj_tar->deudajudi
      mSaldoj:= bcaj_tar->deudajudi
      mSaldoJuicio:= bcaj_tar->deudajudi
      mSaldoAux:= bcaj_tar->deudajudi
      xxsen:= .t.
   else
      if cuentas->(cmpreturn(bcaj_tar->ntarj,,2,.f.))//veo si fue a nudelman
         aDatos[12]:= cuentas->saldo
         mSaldoj:= cuentas->saldo
         mSaldoJuicio:= cuentas->saldo
         mSaldoAux:= cuentas->saldo
         xxsen:= .t.
      endif
   endif
   aDatos[8]:= bcaj_tar->deuda
   aDatos[9]:= bcaj_tar->fecha
   xSen:= .t.
   IF baj_tarj->(cmpReturn(STR(xdni,8),,1,.F.))
      baj_tarj->(ordSetFocus(1))
      while baj_tarj->(!Eof() .and. TITULAR==XDNI)
            if baj_tarj->nroint==bcaj_tar->nroint
               if xSen .and. baj_tarj->fecmov>=bcaj_tar->fec2
                  if xxsen
                     //veo si tiene deuda inicial cargada
                     if bcaj_tar->deudajudi<>0 .and. !empty(bcaj_tar->fecjudi)
                        aDatos[12]:= bcaj_tar->deudajudi
                        mSaldoj:= bcaj_tar->deudajudi
                        mSaldoJuicio:= bcaj_tar->deudajudi
                        mSaldoAux:= bcaj_tar->deudajudi
                     else
                        if cuentas->(cmpreturn(bcaj_tar->ntarj,,2,.f.))//veo si fue a nudelman
                           aDatos[12]:= cuentas->saldo
                           mSaldoj:= cuentas->saldo
                           mSaldoJuicio:= cuentas->saldo
                           mSaldoAux:= cuentas->saldo
                        endif
                     endif
                  else
                     mSaldoJuicio:= mSaldoAux
                     mSaldoj:= mSaldoAux
                  endif
                  xSen:= .f.
               endif
               do case
                  case baj_tarj->codint==1 // deuda inicial
                       mSaldo:= baj_tarj->debe
                       if xxsen
                          //veo si tiene deuda inicial cargada
                          if bcaj_tar->deudajudi<>0 .and. !empty(bcaj_tar->fecjudi)
                             aDatos[12]:= bcaj_tar->deudajudi
                             mSaldoj:= bcaj_tar->deudajudi
                             mSaldoJuicio:= bcaj_tar->deudajudi
                             mSaldoAux:= bcaj_tar->deudajudi
                          else
                             if cuentas->(cmpreturn(bcaj_tar->ntarj,,2,.f.))//veo si fue a nudelman
                                aDatos[12]:= cuentas->saldo
                                mSaldoj:= cuentas->saldo
                                mSaldoJuicio:= cuentas->saldo
                                mSaldoAux:= cuentas->saldo
                             endif
                          endif
                       else
                          mSaldoJuicio:= mSaldo
                          mSaldoj:= mSaldo
                          mSaldoAux:= mSaldo
                       endif
                       xSen:= .t.
                       ultPago:= baj_tarj->fecmov
                       cierres->(dbSetOrder(2))
                       cierres->(dbSeek(ultPago,.t.))
                       cierres->(dbSkip(-1))
                       if bcaj_tar->FECUPAG>cierres->fecCierre
                          ultPago:= bcaj_tar->FECUPAG
                       else
                          ultPago:= cierres->fecCierre
                       endif
                       cierres->(dbSetOrder(1))
                  case baj_tarj->codint==2 // pagos
                       aDatos[5]:= baj_tarj->fecmov
                       ultpago:= baj_tarj->fecmov
                       mSaldo-= baj_tarj->haber
                       mSaldoj-= baj_tarj->haber
                       mSaldoAux-= baj_tarj->haber
                       aDatos[4]+= baj_tarj->haber
                  case baj_tarj->codint==3 .or. baj_tarj->codint==5 .or. (baj_tarj->codint==10 .and. baj_tarj->debe>0)
                       mSaldo+= baj_tarj->debe
                       mSaldoj+= baj_tarj->debe
                       //   ultpago:= baj_tarj->fecmov
                       aDatos[10]+= baj_tarj->debe
                  case baj_tarj->codint==4 .or. (baj_tarj->codint==10 .and. baj_tarj->haber>0) // descuentos
                       mSaldo-= baj_tarj->haber
                       mSaldoj-= baj_tarj->haber
                       mSaldoAux-= baj_tarj->haber
                       //   ultpago:= baj_tarj->fecmov
                       aDatos[6]+= baj_tarj->haber
                  case baj_tarj->codint==7
                       if baj_tarj->fecmov>=bcaj_tar->fec2
                          //no poner los intereses
                          nointer:= .t.
                       endif
                       aDatos[2]+= baj_tarj->debe
                       mSaldo+= baj_tarj->debe
                       mSaldoj+= baj_tarj->debe
                       mSaldoAux+= baj_tarj->debe
                       //ultpago:= baj_tarj->fecmov
                  case baj_tarj->codint==9 //gastos
                       aDatos[13]+= baj_tarj->debe
                       mSaldo+= baj_tarj->debe
                       mSaldoj+= baj_tarj->debe
               endcase
            endif
            xsaldopuro+= baj_tarj->(debe-haber)
         baj_tarj->(dbSkip())
      enddo
      if !Empty(bcaj_tar->Fec2)
         enJuicio:= .t.
         aDatos[11]:= bcaj_tar->fec2
      endif
      if Empty(bcaj_tar->cancela)
         if !enJuicio
            cierres->(dbSetOrder(2))
            cierres->(dbSeek(ultPago+1,.t.))
            xCieUltPago:= cierres->fecCierre
            cierres->(dbSkip(-1))
            if ultpago<=cierres->fecVenc
               ultPago:= cierres->fecCierre
            endif
            cierres->(dbSeek(date(),.t.))
            cierres->(dbSkip(-1))
            xvenc:= cierres->fecVenc
            xCierrePago:= cierres->fecCierre
            xint2:= 0
            if date()>xCieUltPago
               //calcular intereses desde ultpago hasta el cierre
               xDias:= xCieUltPago-ultpago
               xint:= mSaldoAux*(xDias*GetTasaAjt(xCieUltPago)/30)
               mSaldoAux+=xInt
               mSaldo+=xint
               xInt2+=xInt
               ultPago:= xCieUltPago
            endif
            fin:= .f.
            While !fin
               cierres->(dbSeek(ultpago+1,.t.))
               if cierres->feccierre<=date()
                  xDias:= cierres->fecCierre-ultpago
                  ultPago:= cierres->fecCierre
               else
                  if date()>xvenc
                     xDias:= date()-ultpago
                  else
                     xDias:= 0
                  endif
                  fin:= .t.
               endif
               xint:= mSaldoAux*(xDias*GetTasaAjt(cierres->feccierre)/30)
               mSaldoAux+=xInt
               mSaldo+=xint
               xInt2+=xInt
            EndDo
            cierres->(dbSetOrder(1))
            ultpago:= date()
         else
            //intereses judiciales
            if nointer
               xint:= 0
               mSaldo:= xSaldoPuro
               xMeses:= 0
            else
                xUltPago:= fstDay(bcaj_tar->fec2)
                xMeses:= 0
                While xUltPago<fstDay(date())
                   xMeses++
                   xUltPago:= IncMonth(xUltPago,1)
                endDo
               xint:= mSaldoJuicio*(xMeses*Param->tasaJUT)
               mSaldo:= mSaldoJ
            endif
            mSaldo+=xint
            xInt2+=xInt
            UltPago:= date()
            if !xxsen
               aDatos[12]:= mSaldoJuicio
            endif
         endif
      endif
   endif
endif
aDatos[1]:= mSaldo
aDatos[3]:= xInt2
return round(mSaldo,2)

Function AyuAbogado(x)
if Empty(x)
   if Ayuda2("CODIGO    NOMBRE","STR(CODIGO)+'³'+NOMBRE",,"ABOGADO",{{"NOMBRE:",2},{"CODIGO:",1}})
      x:= ABOGADO->CODIGO
      return .t.
   else
      return .f.
   endif
endif
Return ABOGADO->(cmpReturn(x,,1,.f.))

*******************************************
* acc.jud de creditos

**************************
Procedure CAccion_Jud()
* cargas en accion judicial de creditos
local scr:= saveScreen(),cod:= "   ",cre:= 0,xAj,xCodigo:= 0,aDatos:= {}
if !n_Login()
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   aDatos:= {}
   xCodigo:= 0
   nRecu(09,01,11,70)
   @ 10,02 Say "Codigo:      Cr‚dito: "
   @ 10,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 10,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   if mae_cred->propio$NOPROPIO
      Error("Credito no es propio")
      Loop
   endif
   xdni:= mae_cred->codSolic
   mSaldo:= 0
   xAJ:= en_ajc(cod,Cre)
   if xAj
      if Confirm("Credito ya esta en legales",{"Ok","Pase a Abogado"})==2
         // abogado
         xAbo:= caj_cred->abogado
         xJuicio:= " "
         @ 18,11 Say "Codigo de Abogado:" color ngetcolor(6) Get xAbo  Picture "999" Valid AyuAbogado(@xAbo)
         if empty(caj_cred->fec2)
            @ 19,11 Say "Pasa a Juicio:" color ngetcolor(6) Get xJuicio Picture "!" valid xJuicio$"SN" when !str(xAbo,1)$"045"
         endif
         Read
         if lastKey()!=27
            if xAbo==2 .and. xAbo!=caj_cred->abogado
               tmonto:= 3
               //cambio abogado a nudelman
               //agregar gasto de 3 $
               //control
               ok:= .t.
               Gastoscr->(dbSetOrder(2))
               Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
               While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
                  if Gastoscr->codigo==5 //GASTO INFORME NUDELMAN
                     Error("Existen $"+Str(gastoscr->monto),"Cargados el "+dtoc(gastoscr->fecha))
                     if !n_Login()
                        ok:= .f.
                        exit
                     endif
                     if !Autorizado("SUPER")
                        Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                        ok:= .f.
                        exit
                     endif
                     exit
                  endif
                  Gastoscr->(dbSkip())
               EndDo
               if ok
                  Start_TTS()
                  gastoscr->(ndbAppend())
                  Replace gastoscr->userid with n_UserId()
                  Replace gastoscr->codop with cod
                  Replace gastoscr->nrocred with cre
                  Replace gastoscr->monto with tmonto
                  Replace gastoscr->fecha with date()
                  Replace gastoscr->codigo with 5
                  gastoscr->(ndbunlock())
                  gastoscr->(dbCommit())
                  mae_cred->(nRLock())
                  Replace mae_cred->Gastos with mae_cred->Gastos+tMonto
                  mae_cred->(ndbunlock())
                  mae_cred->(dbCommit())
                  End_TTS()
               endif
            endif
            caj_cred->(nrLock())
            PaseAbog(,caj_cred->codop,caj_Cred->nrocred,Caj_cred->Abogado,xAbo,date())
            replace caj_cred->abogado with xabo
            if empty(caj_cred->FecAbog)
               replace caj_cred->fecabog with date()
            endif
            if xjuicio=="S" .and. empty(caj_cred->fec2)
               replace caj_cred->fec2 with date()
            endif
            caj_cred->(ndbunlock())
            caj_cred->(dbCommit())
         EndIf
      endif
   Else
      verif:= 0
      if !Empty(mae_Cred->cancelado) .or. mae_cred->cuotadeu <= 0
         Error("Credito ya cancelado")
         verif:= 1
      else
         // control contra la cta_cte
         xpagos:= 0
         xsaldo:= 0
         cta_Cte->(dbSetOrder(1))
         cta_cte->(dbSeek(mae_cred->(CODOP+STR(NROCRED)),.f.))
         while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
            if cta_cte->codint==2 .and. cta_cte->fecalt==date()
               //pagos
               xpagos+= cta_cte->(haber-debe)
            endif
            xsaldo+= cta_cte->(debe-haber)
            cta_cte->(dbSkip())
         enddo
         if xsaldo==0
            Error("Atencion Cr‚dito con saldo 0","Verifique")
            verif:= 1
         else
            if xpagos>0
               Error("Cr‚dito con pagos hoy","Verifique")
               verif:= 2
            endif
         endif
      endif
      if verif==2
         if Confirm("Cargo Igualmente?",{"No","Si"})!=2
            verif:= 1
         endif
      endif
      if verif<>1 .and. Confirm("Confirma Carga?",{"Si","No"})==1
         tipocar:= ""
         cgar:= 0
         tgar:= 0
         caj_Cred->(ordSetFocus(0))
         caj_Cred->(dbGoBottom())
         xNroInt:= caj_Cred->NroInt+1
         caj_Cred->(ndbappend())
         replace caj_Cred->CODOP    with cod
         replace caj_Cred->NROCRED  with cre
         replace caj_Cred->FECHA with date()
         replace caj_Cred->TIPO with 1 // revisar tipos
         replace caj_Cred->DEUDA with mSaldo
         replace caj_Cred->NROINT with xNroInt
         replace caj_Cred->ABOGADO with 4 //extrajudicial
         replace caj_Cred->USERID with n_UserId()
         caj_Cred->(ndbunlock())
         caj_cred->(dbCommitAll())
         tipocar+= "C"
         cgar:= mae_cred->codgara
         //ANULAR LOS PUNTOS OBTENIDOS PREMIO
         anulapuntos(xdni,"PASE CREDITO")
         if tarjetas->(cmpreturn(xdni,,1,.f.))
            if !en_ajt(xdni,,tarjetas->ntarj)
               //ver el saldo
               // persona no esta en accion judicial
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
                   if Cta_Tarj->Codint!=11
                      mSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
                   endif
                   if Cta_Tarj->Codint==2
                      xFechaUP:= Cta_Tarj->FecMov
                   EndIf
                   Cta_Tarj->(dbSkip())
               EndDo
               xImpo:= mSaldo
               if xImpo>0 .and. Confirm("Tarjeta:"+tarjetas->ntarj+" con saldo "+Str(xImpo,10,2),{"Pasa a legales","No pasa a legales"})==1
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
                  tipocar+= "T"
                  tgar:= tarjetas->garante
                  //calcular los intereses por financiacion no devengados hasta el momento

                  //dividir el monto del pase en capital interes
                  xFecIva:= fstday(caj_tarj->fecha)
                  if day(caj_tarj->FECHA)<=14
                     xFecIva:= fstday(xFecIva-1)
                  endif
                  tInt:= 0
                  tIva:= 0
                  Cup_item->(dbSetOrder(3))
                  Cup_Item->(dbSeek(str(xdni,8)+str(year(xFecIva),4)+str(month(xFecIva),2),.t.))
                  While Cup_Item->(!Eof() .and. titular==xdni)
                     if cupones->(dbSeek(cup_item->nrocupon,.f.))
                        if (!empty(cupones->plan) .or. "^"+alltrim(str(cupones->comercio))+"^"$"^99^100^106^")
                           if cupones->coddev==1
                              //ver aca
                              if !empty(cupones->plan)
                                 xCapital:= round(cupones->(total/(1+comision)),2)
                                 xInteres:= round(cupones->total-xCapital,2)
                                 xaux:= xCapital
                                 For xcta:= 1 to cup_item->cuota
                                    if xaux>=cupones->impcuota
                                       CapCuo:= cupones->impcuota
                                    else
                                       CapCuo:= xAux
                                    endif
                                    Interes:= (cupones->impcuota-CapCuo)
                                    xAux-= CapCuo
                                 EndFor
                              else
                                 xCapital:= round(cupones->(total/(1+(comision/100))),2)
                                 xInteres:= round(cupones->total-xCapital,2)
                                 xaux:= xCapital
                                 For xcta:= 1 to cup_item->cuota
                                    if xaux>=cupones->impcuota
                                       CapCuo:= cupones->impcuota
                                    else
                                       CapCuo:= xAux
                                    endif
                                    Interes:= (cupones->impcuota-CapCuo)
                                    xAux-= CapCuo
                                 EndFor
                              endif
                           else
                              if !empty(cupones->plan)
                                 CapCuo:=cupones->(impcuota/(1+comision))
                                 Interes:=(cupones->ImpCuota-CapCuo)
                              else
                                 //comercio 99/100/106
                                 CapCuo:=cupones->(impcuota/(1+(comision/100)))
                                 Interes:=(cupones->ImpCuota-CapCuo)
                              endif
                           endif
                           tInt+= Interes
                        else
                           if cupones->montobase>0 .and. cupones->montobase<cupones->total
                              if cupones->coddev==1
                                 xCapital:= round(cupones->montobase,2)
                                 xInteres:= round(cupones->total-xCapital,2)
                                 xaux:= xCapital
                                 For xcta:= 1 to cup_item->cuota
                                    if xaux>=cupones->impcuota
                                       CapCuo:= cupones->impcuota
                                    else
                                       CapCuo:= xAux
                                    endif
                                    Interes:= (cupones->impcuota-CapCuo)
                                    xAux-= CapCuo
                                 EndFor
                              else
                                 CapCuo:=cupones->(montobase/cuotas)
                                 Interes:=(cupones->ImpCuota-CapCuo)
                              endif
                              tInt+= Interes
                           endif
                        endif
                     endif
                     Cup_Item->(dbSkip())
                  EndDo
                  Caj_tarj->IntNoDev:= tInt

                  totcomp:= 0
                  cupones->(dbSetOrder(2))
                  cup_item->(dbSetOrder(3))
                  cup_item->(dbSeek(str(xdni),.f.))
                  while cup_item->(!Eof() .and. titular==xdni)
                     if cup_item->(empty(nroliq))
                        cupones->(dbSeek(cup_item->nrocupon,.f.))
                        totcomp+= cupones->impCuota
                     endif
                     cup_item->(dbskip())
                  endDo
                  hSellados:= 0 //Round((totcomp)*param->sellado,2)
                  ndbunlockall()
                  dbCommitAll()
                  End_TTS()
                  //imprimir resumen de liquidacion del pase a extrajudicial
                  //Print_Liq(xdni,dCierreAnt,dCierreAct,dFecVenc,.t.,.f.) ANULADO EL 5/2/2001
                  boleAutom(8,xdni) //extrajudicial
                  if mae_cred->codgara<>0
                     boleAutom(11,mae_cred->codgara) //por  garantia
                  endif
               else
                  boleAutom(8,xdni) //extrajudicial
                  if mae_cred->codgara<>0
                     boleAutom(11,mae_cred->codgara) //por  garantia
                  endif
               endif
               //
            endif
         endif
         //mando cartas
         pCartaExJud(tipocar,0)
         if cgar>0
            pCartaExJud("C",cgar)
         endif
         if tgar>0
            pCartaExJud("T",tgar)
         endif
         Error("OPERACION FINALIZADA")
      endif
   endif
EndDo
Restore Screen From Scr
Return


**************************
Procedure Cancela_Cred()
* cancelaciones por juicios
local scr:= saveScreen(),cod:= "   ",cre:= 0,xAj,xCodigo:= 0,aDatos:= {}
While .t.
   aDatos:= {}
   xCodigo:= 0
   nRecu(10,10,22,70)
   @ 10,02 Say "Codigo:      Cr‚dito: "
   @ 10,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 10,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   xdni:= mae_cred->codSolic
   mSaldo:= 0
   xAJ:= en_ajc(cod,Cre)
   if !xAj
      //en ac_jud
      Error("Credito no esta en legales")
   Else
      If Confirm("Confirma cancelaci¢n por juicio:",{"Si","No"})==1
        if !n_Login()
           Loop
        endif
        if !Autorizado("SUPER")
           Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
           Loop
        endif
        Mae_oper->(cmpReturn(Cod,,1,.f.))
        cuotasAdeuCtrl:= 0
        tDias:= tPunit:= tSaldo:= 0
        aDatos:= {}
        For I:= 1 To Mae_Cred->Cuotas
            punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,round(0.09/30,10)))
            saldoCuot:= SaldoCuota(I)
            aAdd(aDatos,{I,VencimCuot(I),UltPago(I),DiasPunit(I),Round(SaldoCuot*PunitAux,2),0}) // Round(SaldoCuot*(1+punitAux),2)})
            aDatos[i,6]:= Round(SaldoCuot+Round(aDatos[i,5],2),2)
            if abs(round(aDatos[i,6],2))>=0.01
               cuotasAdeuCtrl++
            endif
            tDias += aDatos[i,4]
            tPunit+= aDatos[i,5]
            tSaldo+= aDatos[i,6]
        EndFor
      endIf
   Endif
EndDo
Restore Screen From Scr
Return

Function en_AJC(cod,cre)
Return CAJ_Cred->(cmpReturn(COD+STR(CRE,10),,1,.f.))

Procedure Cobrador(xdni,xfo)
local scr:= saveScreen(),xCobrador:= 0,;
      xPorQue:= xInforme1:= xInforme2:= xInforme3:= Space(70),;
      xmodo:= 0,xFec:= date(),xFecInfo:= ctod(''),;
      GetList:= {} //no borrar esta linea

if xdni==0
   return
endif
if !n_Login()
   Return
endif
if !Autorizado("COBRA")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if infoCob->(cmpReturn(xdni,,1,.f.))
   infocob->(dbSetOrder(1))
   infoCob->(cmpReturn(xdni+1,,1,.t.))
   infocob->(dbSkip(-1))
   Error("persona ya esta en cobrador",str(infoCob->titular),cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.)))
   if xfo==nil
      xModo:= Confirm("",{"Modifica","Borra","manda a otro cobrador","ver informes de ...","carga informe"},,,,,4)
      //                      1         2                 3                   4                    5
   else
      xmodo:= xfo
   endif
   if xModo>=1 .and. xModo<=2 //3
      if !Autorizado("EXTRASUP")
         Return
      endif
   endif
   if xModo!=3
      xCobrador:= infoCob->codCob
      xPorQue  := infocob->porque
      xInforme1:= infoCob->informe1
      xInforme2:= infoCob->informe2
      xInforme3:= infoCob->informe3
      xFec     := infoCob->FecCob
      xFecInfo := infoCob->FecInfo
   endif
   if xModo==0
      Restore Screen From Scr
      Return
   endif
endif
nRecu(06,10,14,70)
@ 07,11 Say "Cobrador.:" color nGetColor(6) Get xCobrador Picture "999" valid {|| xxx:= AyuCobrador(@xCobrador),Say(Cobrador->Nombre),xxx} when xModo==0 .or. xModo==3
@ 08,11 Say "Porque?..:" color nGetColor(6) Get xPorQue   Picture "@!S45" when xmodo==0 .or. xmodo==3
@ 09,11 Say "Observa..:" color nGetColor(6) Get xInforme1 Picture "@!S45" when xmodo==1 .or. xmodo==5
@ 10,11 Say "          " color nGetColor(6) Get xInforme2 Picture "@!S45" when xmodo==1 .or. xmodo==5
@ 11,11 Say "          " color nGetColor(6) Get xInforme3 Picture "@!S45" when xmodo==1 .or. xmodo==5
@ 12,11 Say "Fecha....:" color nGetColor(6) Get xFec When .f.
@ 13,11 Say "Fecha Inf:" color nGetColor(6) Get xFecInfo Valid xFecInfo>=xFec .and. xFecInfo<=date() when xmodo==1 .or. xmodo==5 .and. !empty(xinforme1+xinforme2+xinforme3)
if xModo==4
   clear gets
   nInkey(15)
   Restore Screen From Scr
   Return nil
endif
if xModo==2
   clear gets
else
   Read
   if lastkey()==27
      Restore Screen From Scr
      Return nil
   endif
endif
if confirm("Confirma datos",{"Si","No"})<>1
   Restore Screen From Scr
   Return nil
endif
if xModo==0 .or. xModo==3
   infoCob->(ndbAppend())
   replace infocob->userid with n_UserId()
else
   infoCob->(nrLock())
endif
if xModo==2
   infoCob->(dbDelete())
else
   replace infoCob->titular with xdni
   replace infoCob->codCob with xCobrador
   replace infoCob->fecCob with xFec
   replace infoCob->porque   with xporque
   replace infoCob->informe1 with xInforme1
   replace infoCob->informe2 with xInforme2
   replace infoCob->informe3 with xInforme3
   replace infoCob->fecinfo with xFecInfo
   if !empty(xInforme1+xInforme2+xInforme3) .and. empty(infocob->feccar)
      replace infoCob->feccar With Date()
      replace infocob->caruser with n_UserId()
   endif
endif
infoCob->(ndbunlock())
infoCob->(dbCommit())
Restore Screen From Scr
Return nil

Function ayuCobrador(x)
if Empty(x)
   if Ayuda2("CODIGO NOMBRE","STR(CODIGO)+'³'+NOMBRE",,"COBRADOR",{{"NOMBRE:",2},{"CODIGO:",1}})
      x:= COBRADOR->CODIGO
      return .t.
   else
      return .f.
   endif
endif
Return cobrador->(cmpReturn(x,,1,.f.))

Function EnMoratoria(cod,cre,titu,lvenc)
local cred:= .f.,tarj:= .f.,cpagosmor:= tpagosmor:= 0
local saldocred:= saldotarj:= 0,cplan:= " ",tplan:= " "
local vsaldocred:= vsaldotarj:= 0
local btarj:= {|| !PROPIO$NOPROPIO }
local aCuotas:= {}
local tCuotas:= {}
local xok
local csaldohono:= tsaldohono:= 0
local cvsaldohono:= tvsaldohono:= 0
local cpagoshono:= tpagoshono:= 0
ifnil(@lvenc,.t.)
if cod!=nil
   if en_ajc(cod,cre) .and. !caj_cred->(str(abogado,1))$"045"
      if rangos(caj_cred->abogado,20,40)
         cok:= .t.
      else
         cok:= .f.
      endif
   else
      cok:= .t.
   endif
   if cok
      if lvenc
         moracred->(cmpReturn(cod+Str(cre,10)+dtos(date()),,1,.t.))
         xok:= moracred->(codop+str(nrocred))==cod+Str(cre,10) .and. moracred->fecven>=date()
      else
         moracred->(dbSetOrder(1))
         moracred->(cmpReturn(cod+Str(cre+1,10),,1,.t.))
         moracred->(dbSkip(-1))
         xok:= moracred->(codop+str(nrocred))==cod+Str(cre,10)
      endif
      if xok
         cred:= .t.
         cplan:= moracred->planact
         aCuotas:= {}
         if cplan=="C"
            //armar el plan de cuotas
            xven:= moracred->primvto
            xmcuo:=round(moracred->(plan_c/cuotas),2)
            For ncuo:= 1 to moracred->cuotas
                mhono:= 0
                if ncuo <= moracred->nctahono
                   mhono:= moracred->mctahono
                endif
                aAdd(aCuotas,{xmcuo,xven,xmcuo,ctod(''),0,mhono,ctod(''),0,mhono})
                xven:= incmonth(xven,1)
            endfor
         endif
         ncuo:= 1
         moracpag->(cmpReturn(cod+Str(cre,10),,1,.t.))
         while moracpag->(!Eof() .and. codop==cod .and. nrocred==cre)
            if Rangos(moracpag->FecPago,moracred->fecha,moracred->fecven)
               cpagosmor+= moracpag->monto
               if cplan=="C" .and. cpagosmor>moracred->anti+.001
                  xpago:= moracpag->monto
                  while round(xpago,2)>0 .and. ncuo<=len(acuotas)
                     if moracpag->fecPago>(aCuotas[ncuo,2]+7)
                        xdias:= moracpag->fecPago-max(aCuotas[ncuo,2],aCuotas[ncuo,4])
                        xpuni:= round(0.09/30*xdias*aCuotas[ncuo,3],2)
                     else
                        xpuni:= 0
                     endif
                     aCuotas[ncuo,5]+= xpuni
                     aCuotas[ncuo,4]:= moracpag->fecPago
                     aCuotas[ncuo,3]+= xpuni
                     if xpago<aCuotas[ncuo,3]
                        aCuotas[ncuo,3]-= xpago
                        xpago:= 0
                     else
                        xdif:= aCuotas[ncuo,3]
                        aCuotas[ncuo,3]:= 0
                        xpago-= xdif
                     endif
                     if round(aCuotas[ncuo,3],2)<=0 .and. ncuo<moracred->cuotas
                        ncuo++
                     endif
                     if nCuo==moracred->cuotas
                        if round(aCuotas[ncuo,3],2)<=0
                           exit
                        endif
                     endif
                  enddo
               endif
            endif
            moracpag->(dbSkip())
         enddo
         ///
         cpagoshono:= 0
         ncuo:= 1
         honocred->(cmpReturn(cod+Str(cre,10),,1,.t.))
         while honocred->(!Eof() .and. codop==cod .and. nrocred==cre)
            if Rangos(honocred->FecPago,moracred->fecha,moracred->fecven)
               cpagoshono+= honocred->monto
               if cplan=="C" .and. cpagoshono>moracred->antihono+.001
                  xpago:= honocred->monto
                  while round(xpago,2)>0 .and. ncuo<=len(acuotas)
                     aCuotas[ncuo,7]:= honocred->fecPago
                     if xpago<aCuotas[ncuo,6]
                        aCuotas[ncuo,6]-= xpago
                        xpago:= 0
                     else
                        xdif:= aCuotas[ncuo,6]
                        aCuotas[ncuo,6]:= 0
                        xpago-= xdif
                     endif
                     if round(aCuotas[ncuo,6],2)<=0 .and. ncuo<moracred->nctahono
                        ncuo++
                     endif
                     if nCuo==moracred->nctahono
                        if round(aCuotas[ncuo,6],2)<=0
                           exit
                        endif
                     endif
                  enddo
               endif
            endif
            honocred->(dbSkip())
         enddo
         ///
         do case
         case moracred->planact=="A"
            saldocred:= moracred->plan_a
            vsaldocred:= moracred->plan_a
            csaldohono:= moracred->hono
            cvsaldohono:= moracred->hono
         case moracred->planact=="C"
            saldocred:= 0
            vsaldocred:= 0
            csaldohono:= 0
            cvsaldohono:= 0
            for ncuo:= 1 to moracred->cuotas
              //sumar los punitorios al dia de cada cuota
              //con saldo y vencida
              if date()>aCuotas[ncuo,2]+7 .and. aCuotas[ncuo,3] > 0
                  xdias:= date()-max(aCuotas[ncuo,2],aCuotas[ncuo,4])
                  xpuni:= 0.09/30*xdias*aCuotas[ncuo,3]
               else
                  xpuni:= 0
               endif
               if xpuni>0
                  aCuotas[ncuo,5]+= xpuni
                  aCuotas[ncuo,3]+= xpuni
               endif
               if aCuotas[ncuo,2]<=lstday(date())
                  vsaldocred+= aCuotas[ncuo,3]
                  cvsaldohono+= aCuotas[ncuo,6]
               else
                  if vsaldocred==0
                     vsaldocred+= aCuotas[ncuo,3]
                  endif
                  if cvsaldohono==0
                     cvsaldohono+= aCuotas[ncuo,6]
                  endif
               endif
               saldocred+= aCuotas[ncuo,3]
               csaldohono+= aCuotas[ncuo,6]
            endfor
         otherwise
            saldocred:= moracred->plan_a
            vsaldocred:= moracred->plan_a
            csaldohono:= moracred->hono
            cvsaldohono:= moracred->hono
         endcase
         if moracred->planact<>"C"
            saldocred-= cpagosmor
            vsaldocred-= cpagosmor
            csaldohono-= cpagoshono
            cvsaldohono-= cpagoshono
         endif
         if saldocred+csaldohono<=0
            cred:= .f.
         endif
      endif
   endif
endif
if titu!=nil
   if en_ajt(titu) .and. !caj_tarj->(str(abogado,1))$"045"
      if rangos(caj_tarj->abogado,20,40)
         tok:= .t.
      else
         tok:= .f.
      endif
   else
      tok:= .t.
   endif
   if tok
      if lvenc
         moratarj->(cmpReturn(str(titu,8)+dtos(date()),,1,.t.))
         xok:= moratarj->titular==titu .and. moratarj->fecven>=date()
      else
         moratarj->(dbSetOrder(1))
         moratarj->(cmpReturn(str(titu+1,8),,1,.t.))
         moratarj->(dbSkip(-1))
         xok:= moratarj->titular==titu
      endif
      if xok
         tarj:= .t.
         tplan:= moratarj->planact
         tCuotas:= {}
         if tplan=="C"
            //armar el plan de cuotas
            xven:= moratarj->primvto
            xmcuo:=moratarj->(plan_c/cuotas)
            For ncuo:= 1 to moratarj->cuotas
                mhono:= 0
                if ncuo <= moratarj->nctahono
                   mhono:= moratarj->mctahono
                endif
                aAdd(tCuotas,{xmcuo,xven,xmcuo,ctod(''),0,mhono,ctod(''),0,mhono})
                xven:= incmonth(xven,1)
            endfor
         endif
         ncuo:= 1
         moratpag->(cmpReturn(Str(titu,8),,1,.t.))
         while moratpag->(!Eof() .and. titular==titu)
            if Rangos(moratpag->FecPago,moratarj->fecha,moratarj->fecven)
               tpagosmor+= moratpag->monto
               if tplan=="C" .and. tpagosmor>moratarj->anti+.001
                  xpago:= moratpag->monto
                  while round(xpago,2)>0 .and. ncuo<=len(tcuotas)
                    if moratpag->fecPago>tCuotas[ncuo,2]+7
                        xdias:= moratpag->fecPago-max(tCuotas[ncuo,2],tCuotas[ncuo,4])
                        xpuni:= 0.09/30*xdias*tCuotas[ncuo,3]
                     else
                        xpuni:= 0
                     endif
                     tCuotas[ncuo,5]+= xpuni
                     tCuotas[ncuo,4]:= moratpag->fecPago
                     tCuotas[ncuo,3]+= xpuni
                     if xpago<tCuotas[ncuo,3]
                        tCuotas[ncuo,3]-= xpago
                        xpago:= 0
                     else
                        xdif:= tCuotas[ncuo,3]
                        tCuotas[ncuo,3]:= 0
                        xpago-= xdif
                     endif
                     if round(tCuotas[ncuo,3],2)<=0 .and. ncuo<moratarj->cuotas
                        ncuo++
                     endif
                     if nCuo==moratarj->cuotas
                        if round(tCuotas[ncuo,3],2)<=0
                           exit
                        endif
                     endif
                  enddo
               endif
            endif
            moratpag->(dbSkip())
         enddo
         ///
         tpagoshono:= 0
         ncuo:= 1
         honotarj->(cmpReturn(Str(titu,8),,1,.t.))
         while honotarj->(!Eof() .and. titular==titu)
            if Rangos(honotarj->FecPago,moratarj->fecha,moratarj->fecven)
               tpagoshono+= honotarj->monto
               if cplan=="C" .and. tpagoshono>moratarj->antihono+.001
                  xpago:= honotarj->monto
                  while round(xpago,2)>0 .and. ncuo<=len(tcuotas)
                     tCuotas[ncuo,7]:= honotarj->fecPago
                     if xpago<tCuotas[ncuo,6]
                        tCuotas[ncuo,6]-= xpago
                        xpago:= 0
                     else
                        xdif:= tCuotas[ncuo,6]
                        tCuotas[ncuo,6]:= 0
                        xpago-= xdif
                     endif
                     if round(tCuotas[ncuo,6],2)<=0 .and. ncuo<moratarj->nctahono
                        ncuo++
                     endif
                     if nCuo==moratarj->nctahono
                        if round(tCuotas[ncuo,6],2)<=0
                           exit
                        endif
                     endif
                  enddo
               endif
            endif
            honotarj->(dbSkip())
         enddo
         ///
         do case
         case moratarj->planact=="A"
            saldotarj:= moratarj->plan_a
            vsaldotarj:= moratarj->plan_a
            tsaldohono:= moratarj->hono
            tvsaldohono:= moratarj->hono
         case moratarj->planact=="C"
            saldotarj:= 0
            vsaldotarj:= 0
            tsaldohono:= 0
            tvsaldohono:= 0
            for ncuo:= 1 to moratarj->cuotas
              //sumar los punitorios al dia de cada cuota
              //con saldo y vencida
              if date()>tCuotas[ncuo,2]+7 .and. tCuotas[ncuo,3] > 0
                  xdias:= date()-max(tCuotas[ncuo,2],tCuotas[ncuo,4])
                  xpuni:= 0.09/30*xdias*tCuotas[ncuo,3]
               else
                  xpuni:= 0
               endif
               if xpuni>0
                  tCuotas[ncuo,5]+= xpuni
                  tCuotas[ncuo,3]+= xpuni
               endif
               if tCuotas[ncuo,2]<=lstday(date())
                  vsaldotarj+= tCuotas[ncuo,3]
                  tvsaldohono+= tCuotas[ncuo,6]
               else
                  if vsaldotarj==0
                     vsaldotarj+= tCuotas[ncuo,3]
                  endif
                  if tvsaldohono==0
                     tvsaldohono+= tCuotas[ncuo,6]
                  endif
               endif
               saldotarj+= tCuotas[ncuo,3]
               tsaldohono+= tCuotas[ncuo,6]
            endfor
         otherwise
            saldotarj:= moratarj->plan_a
            vsaldotarj:= moratarj->plan_a
            tsaldohono:= moracred->hono
            tvsaldohono:= moracred->hono
         endcase
         if moratarj->planact<>"C"
            saldotarj-= tpagosmor
            vsaldotarj-= tpagosmor
            tsaldohono-= tpagoshono
            tvsaldohono-= tpagoshono
         endif
         if saldotarj+tsaldohono<=0
            tarj:= .f.
         endif
      endif
   endif
endif
Return {cred,tarj,saldocred,saldotarj,cpagosmor,tpagosmor,cplan,tplan,moracred->fecven,moratarj->fecven,vsaldocred,acuotas,vsaldotarj,tcuotas,csaldohono,tsaldohono,cvsaldohono,tvsaldohono,cpagoshono,tpagoshono}
//       1    2      3           4        5         6       7     8       9                   10          11         12       13         14 hono. 15          16          17          18        19         20


Function ACPlanMora()
Local i
local xMontoCR:= 0
local xHonoCR:= 0
local xPrimCuota:= 0
local xMeses:= 0
local xVto
local auxvto
local xplan:= {}
local tAporte:= 0
local tColegio:= 0
local tTasa:= 0
local nAntiCred:= 0
local nAntiHono:= 0
local auxscr:= saveScreen()
   xMontoCR:= 0
   xHonoCR:= 0
   xPrimCuota:= 0
   xMeses:= 0
   xMontoCR:= DeudaIni(@xPrimCuota)
   xVto:= VencimCuot(xPrimCuota)
   auxvto:= fstDay(xVto)
   While auxvto<fstDay(date())
      xMeses++
      auxvto:= IncMonth(auxvto,1)
   endDo

   tAporte:= 0
   tColegio:= 0
   tTasa:= 0
   Do Case
   Case xMontoCR<=515
      tAporte:= 36
      tColegio:= 30
   Case xMontoCR<=1500
      tTasa:= xMontoCR*0.02
      tAporte:= 36
      tColegio:= 30
   OtherWise
      tTasa:= xMontoCR*0.02
      tAporte:= xMontoCR*0.02
      tColegio:= 30
   EndCase
   if tTasa>0 .and. tTasa<10
      tTasa:= 10
   endif

   xMontoCR+= xMontoCR*(xMeses*0.03)
   if caj_cred->abogado==30
      xMontoCR+=  10 //sumar gastos
      xHonoCR:= 50
   else
      xMontoCR+=  tAporte+tColegio+tTasa+10 //sumar gastos
      xHonoCR:= Round(xMontoCr*.20,2)
   endif
   nAntiCred:= xMontoCR/(if(xMontoCr>=300,10,5)+1)
   if caj_cred->abogado==30
      nAntiHono:= xhonocr
   else
      nAntiHono:= xhonocr/2
   endif
   nRecu(4,4,9,70)
   @ 5,5 Say "   Total de Credito: "+Str(xMontoCr,10,2)+"  Pago minimo: "+Str(xMontoCR/(if(xMontoCr>=300,10,5)+1),10,2)
   @ 6,5 Say "           Anticipo:" Get nAntiCred Picture "9999999.99" valid nAntiCred >= xMontoCR/(if(xMontoCr>=300,10,5)+1) .and. nAntiCred<=xMontoCr
   if caj_cred->abogado<>30
      @ 7,5 Say "Total de Honorarios: "+Str(xHonoCr ,10,2)+"  Pago minimo: "+Str(xhonocr/2 ,10,2)
      @ 8,5 Say "           Ant.Hono:" Get nAntiHono Picture "9999999.99" valid nAntiHono >= xhonocr/2 .and. nAntiHono<=xHonoCr
   endif
   read
   StartPrn(.T.,1)
   ? Empresa
   ? "Fecha de emision:",date(),time()
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "Cliente:",mae_cred->codsolic,mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   ? "Credito:",mae_cred->codop,mae_cred->nrocred
   ?
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "Presione <ALT P> para cargar plan de pago y honorarios"
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "Plan A:",Str(xMontoCR,10,2)
   ?? "   Honorarios",Str(xHonoCR,10,2)
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄ Honorarios ÄÄÄÄÄÄÄÄÄÄ"
   ? "Ct. Anticipo       Cuota      Total³Anticipo       Cuota      Total"
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   For i:= 1 to if(xMontoCr>=300,10,5)
      xanti:= max(xMontoCR/(i+1),nAntiCred)
      xplanc:= morafinan(xMontoCR,xanti,i)
      ? str(i,2),str(xanti,10,2),str(xplanc/i,10,2),str(xplanc,10,2)
      if caj_cred->abogado<>30
         if i<=3
            hanti:= max(xhonocr/2,nAntiHono)
            ?? "",str(hanti,10,2),str((xhonocr-hanti)/i,10,2),str(xhonocr,10,2)
         else
            hanti:= 0
         endif
      else
         if i==1
            hanti:= xHonoCR
         else
            hanti:= 0
         endif
      endif
      aAdd(xplan,{xanti,xplanc,hanti})
   endFor
   planok:= .f.
   Eject
   okap:= SetKey(K_ALT_P,{|| RegPlan(xMontoCR,xHonoCR,xplan)})
   EndPrn()
   setkey(K_ALT_P,okap)
   if planok
      if moracred->planact=="C"
         PrnPlanAbo()
      endif
   endif
restore Screen From AuxScr
Return

Procedure RegPlan(xMontoCR,xHonoCR,xplan)
local scr:= SaveScreen()
local xcuotas:= 0
local xctahono:= 0
local getlist:= {}
planok:= .f.
nRecu(02,02,05,22)
@ 3,3 Say "        Cuotas:" Get xcuotas valid xcuotas>=0 .and. xcuotas<=if(xMontoCr>=300,10,5) Picture "99"
if caj_cred->abogado<>30
   @ 4,3 Say "Cta Honorarios:" Get xctahono valid xctahono>=0 .and. xctahono<=min(xcuotas,3) Picture "99"
else
   xctahono:= 0
endif
Read
if lastkey()<>27
   nRecu(02,24,05,78)
   if xcuotas==0
      @ 03,25 Say "   Credito: "+AllTrim(Str(xmontoCr,10,2))
   else
      @ 03,25 Say "   Credito: Antic.:"+AllTrim(Str(xplan[xcuotas,1],10,2))+"+ "+AllTrim(Str(xcuotas,3))+" x "+AllTrim(Str((xplan[xcuotas,2])/xcuotas,10,2))+" = "+AllTrim(Str(xplan[xcuotas,2]+xplan[xcuotas,1],10,2))
   endif
   if xctahono==0
      @ 04,25 Say "Honorarios: "+AllTrim(Str(xHonoCR,10,2))
   else
      @ 04,25 Say "Honorarios: Antic.:"+AllTrim(Str(xplan[xctahono,3],10,2))+"+ "+AllTrim(Str(xctahono,3))+" x "+AllTrim(Str((xhonocr-xplan[xctahono,3])/xctahono,10,2))+" = "+AllTrim(Str(xHonoCr,10,2))
   endif
   if confirm("Confirma datos",{"Si","No"})==1
      moracred->(ndbAppend())
      moracred->userid_A := n_userid()
      replace moracred->codop    with mae_cred->codop
      replace moracred->nrocred  with mae_cred->nrocred
      replace moracred->fecha    with date()

      saldocr:= Cal_Cred(mae_cred->codop,mae_cred->nrocred)
      saldocr:= saldocr[1]

      replace moracred->montoCR  with xMontoCR
      replace moracred->PLAN_A   with xMontoCR
      replace moracred->DEUDA    with saldocr
      if xcuotas==0
         replace moracred->PLANACT  with "A"
      else
         replace moracred->PLANACT  with "C"
      endif
      replace moracred->HONO     with xhonocr

      if xcuotas==0
         moracred->fecven:= date()
      else
         if day(date())<=15
            xPVenc:= lstday(date())+10
         else
            xPVenc:= lstday(date())+25
         endif
         xvenpc:= incmonth(xpvenc,xcuotas-1)+20

         moracred->fecvencec:=xvenPC
         moracred->fecven:=xvenPC
         moracred->PrimVto:=xPVenc
      endif

      moracred->plan_a:= xMontoCR
      if xcuotas==0
         moracred->plan_c:= 0
         moracred->cuotas:= 0
         moracred->anti  := 0
         moracred->antihono:= 0
         moracred->nctahono:= 0
         moracred->mctahono:= 0
      else
         moracred->plan_c:= xplan[xcuotas,2]
         moracred->cuotas:= xcuotas
         moracred->anti  := xplan[xcuotas,1]
         if xctahono==0
            moracred->antihono:= moracred->hono
            moracred->nctahono:= 0
            moracred->mctahono:= 0
         else
            moracred->antihono:= xplan[xctahono,3]
            moracred->nctahono:= xctahono
            moracred->mctahono:= moracred->((hono-antihono)/nctahono)
         endif
         moracred->userid_C := n_userid()
      endif
      regmora:= moracred->(recno())
      emiteanti:= .t.
      moracred->(ndbunlock())
      moracred->(dbcommit())
      planok:= .t.
      keyboard (chr(27))
   endif
endif
Restore Screen From Scr
Return



Function CPlanMora()
Local rtaMorato,i
rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred)
if rtaMorato[1]
   //esta en moratoria
   StartPrn(,1)
   ? Empresa
   ? "Fecha de emision:",date(),time()
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "Cliente:",mae_cred->codsolic,mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   ? "Credito:",mae_cred->codop,mae_cred->nrocred
   ?
   ? "Plan A:",moracred->plan_a
   if moracred->hono>0
      ?? "   Honorarios",moracred->hono
   endif
   ?
   ? "Plan Actual:",rtaMorato[7]
   if rtaMorato[7]=="C"
      ?? " Anticipo:",moracred->anti,str(moracred->(plan_c/cuotas),10,2),"x",moracred->cuotas,moracred->plan_c
      if moracred->hono>0
         ? "Ant.Honorarios:",moracred->antihono,str(moracred->mctahono,10,2),"x",moracred->nctahono
      endif
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios  Honor.   Saldo Ult.Pago"
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      For i:= 1 to len(rtaMorato[12])
         ? str(i,2),str(rtaMorato[12,i,1],10,2),rtaMorato[12,i,2],str(rtaMorato[12,i,3],10,2),rtaMorato[12,i,4],Str(rtaMorato[12,i,5],10,2)
         if rtaMorato[12,i,9]>0
            ?? "",str(rtaMorato[12,i,9],7,2),str(rtaMorato[12,i,6],7,2),rtaMorato[12,i,7]
         endif
      EndFor
   else
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄ Honorarios ÄÄÄÄÄÄÄÄÄÄ"
      ? "Ct. Anticipo       Cuota      Total³Anticipo       Cuota      Total"
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      if moracred->plan_a>=300
         For i:= 1 to 10
            xanti:= rtaMorato[5]
            if xanti<moracred->plan_a/(i+1)
               //falta para el anticipo
               xanti:= moracred->plan_a/(i+1)
            endif
            xplanc:= morafinan(moracred->plan_a,xanti,i)
            ? str(i,2),str(xanti,10,2),str(xplanc/i,10,2),str(xplanc,10,2)
            if moracred->hono>0
               if i<=3
                  hanti:= rtaMorato[19]
                  if hanti<moracred->hono/2
                     hanti:= moracred->hono/2
                  endif
                  ?? "",str(hanti,10,2),str(moracred->(hono-hanti)/i,10,2),str(moracred->hono,10,2)
               endif
            endif
         endFor
      else
         i:= 2
         xanti:= rtaMorato[5]
         if xanti<moracred->plan_a/(i+1)
            //falta para el anticipo
            xanti:= moracred->plan_a/(i+1)
         endif
         xplanc:= morafinan(moracred->plan_a,xanti,i)
         ? str(i,2),str(xanti,10,2),str(xplanc/i,10,2),str(xplanc,10,2)
         if moracred->hono>0
            hanti:= rtaMorato[19]
            if hanti<moracred->hono/2
               hanti:= moracred->hono/2
            endif
            ?? "",str(hanti,10,2),str(moracred->(hono-hanti)/i,10,2),str(moracred->hono,10,2)
         endif
      endif
   endif
   Eject
   EndPrn()
endif
Return

Function TPlanMora()
Local rtaMorato,i
rtaMorato:= enMoratoria(,,tarjetas->titular)
if rtaMorato[2]
   //esta en moratoria
   StartPrn(,1)
   ? Empresa
   ? "Fecha de emision:",date(),time()
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "Cliente:",tarjetas->titular,mae_cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.))
   ? "Tarjeta:",tarjetas->ntarj
   ?
   ? "Plan A:",moratarj->plan_a
   if moratarj->hono>0
      ?? "   Honorarios",moratarj->hono
   endif
   ?
   ? "Plan Actual:",rtaMorato[8]
   if rtaMorato[8]=="C"
      ?? " Anticipo:",moratarj->anti,str(moratarj->(plan_c/cuotas),10,2),"x",moratarj->cuotas,moratarj->plan_c
      if moratarj->hono>0
         ? "Ant.Honorarios:",moratarj->antihono,str(moratarj->mctahono,10,2),"x",moratarj->nctahono
      endif
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios  Honor.   Saldo Ult.Pago"
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      For i:= 1 to len(rtaMorato[14])
         ? str(i,2),str(rtaMorato[14,i,1],10,2),rtaMorato[14,i,2],str(rtaMorato[14,i,3],10,2),rtaMorato[14,i,4],Str(rtaMorato[14,i,5],10,2)
         if rtaMorato[14,i,9]>0
            ?? "",str(rtaMorato[14,i,9],7,2),str(rtaMorato[14,i,6],7,2),rtaMorato[14,i,7]
         endif
      EndFor
   else
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄ Honorarios ÄÄÄÄÄÄÄÄÄÄ"
      ? "Ct. Anticipo       Cuota      Total³Anticipo       Cuota      Total"
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      if moratarj->plan_a>=300
         For i:= 1 to 10
            xanti:= rtaMorato[6]
            if xanti<moratarj->plan_a/(i+1)
               //falta para el anticipo
               xanti:= moratarj->plan_a/(i+1)
            endif
            xplanc:= morafinan(moratarj->plan_a,xanti,i)
            ? str(i,2),str(xanti,10,2),str(xplanc/i,10,2),str(xplanc,10,2)
            if moratarj->hono>0
               if i<=3
                  hanti:= rtaMorato[20]
                  if hanti<moratarj->hono/2
                     hanti:= moratarj->hono/2
                  endif
                  ?? "",str(hanti,10,2),str(moratarj->(hono-hanti)/i,10,2),str(moratarj->hono,10,2)
               endif
            endif
         endFor
      else
         i:= 2
         xanti:= rtaMorato[6]
         if xanti<moratarj->plan_a/(i+1)
            //falta para el anticipo
            xanti:= moratarj->plan_a/(i+1)
         endif
         xplanc:= morafinan(moratarj->plan_a,xanti,i)
         ? str(i,2),str(xanti,10,2),str(xplanc/i,10,2),str(xplanc,10,2)
         if moratarj->hono>0
            hanti:= rtaMorato[20]
            if hanti<moratarj->hono/2
               hanti:= moratarj->hono/2
            endif
            ?? "",str(hanti,10,2),str(moratarj->(hono-hanti)/i,10,2),str(moratarj->hono,10,2)
         endif
      endif
   endif
   Eject
   EndPrn()
   KeyBoard(Chr(0))
   nInkey()
endif
Return

Function PasePlanMora(modo,xdeuda)
local scr:= saveScreen(),rtamorato:= {.f.,.f.},getlist:= {}
ok4:= setkey(K_F4,{|| nil})
if !n_Login()
   restore Screen From Scr
   setkey(K_F4,ok4)
   Return
endif
if !Autorizado("FACTURACION")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   restore Screen From Scr
   setkey(K_F4,ok4)
   Return
endif
ocurs:= SetCursor(1)
while .t.
   xvenpc:= ctod('')
   xPVenc:= ctod('')
   xcuotas:= 0
   xctahono:= 0
   xplan:= " "
   nRecu(5,5,10,70)
   if modo=="C"
      rtamorato:= enMoratoria(mae_cred->codop,mae_Cred->nrocred,nil)
      if rtamorato[1]
         xplan:= rtamorato[7]
         @ 6,6 Say "Plan Credito:" Get xplan valid xplan$"AC" Picture "!"
         @ 9,6 Say "Cuotas.....:" Get xcuotas ;
                     when {|| xcuotas:= if(xplan=="C" .and. moracred->plan_a<300,2,xcuotas), xplan=="C" .and. moracred->plan_a>=300} ;
                     valid xcuotas>=1 .and. xcuotas<=10 Picture "99"
         @ 9,40 Say "Cta Hono:" Get xctahono ;
                     when {|| xctahono:= if(xplan=="C" .and. moracred->plan_a<300,2,xctahono), xplan=="C" .and. moracred->plan_a>=300} ;
                     valid xctahono>=1 .and. xctahono<=3 Picture "99"
      else
         exit
      endif
   else
      rtamorato:= enMoratoria(nil,nil,tarjetas->titular)
      if rtamorato[2]
         xplan:= rtamorato[8]
         @ 6,6 Say "Plan Tarjeta:" Get xplan valid xplan$"AC" Picture "!"
         @ 9,6 Say "Cuotas.....:" Get xcuotas ;
                     when {|| xcuotas:= if(xplan=="C" .and. moratarj->plan_a<300,2,xcuotas), xplan=="C" .and. moratarj->plan_a>=300} ;
                     valid xcuotas>=1 .and. xcuotas<=10 Picture "99"
         @ 9,40 Say "Cta Hono:" Get xctahono ;
                     when {|| xctahono:= if(xplan=="C" .and. moratarj->plan_a<300,2,xctahono), xplan=="C" .and. moratarj->plan_a>=300} ;
                     valid xctahono>=1 .and. xctahono<=3 Picture "99"
      else
         exit
      endif
   endif
   xplanAnt:= xplan
   read
   if lastkey()!=K_ENTER
      exit
   endif
   if xplanant==xplan
      Loop
   endif
   if modo=="C"
      if xplan=="C"
         if day(date())<=15
            xPVenc:= lstday(date())+10
         else
            xPVenc:= lstday(date())+25
         endif
         xvenpc:= incmonth(xpvenc,xcuotas-1)+20
         if (moracred->plan_a/(xcuotas+1))-rtamorato[5]>0.01
            Error("NO ESTA CUBIERTA LA PRIMER CUOTA","VERIFIQUE!")
            Loop
         endIf
         if (moracred->hono/2)-rtamorato[19]>0.01
            Error("NO ESTA CUBIERTO EL ANTICIPO DE HONORARIOS","VERIFIQUE!")
            Loop
         endif
      endif
   else
      if xplan=="C"
         if day(date())<=15
            xPVenc:= lstday(date())+10
         else
            xPVenc:= lstday(date())+25
         endif
         xvenpc:= incmonth(xpvenc,xcuotas-1)+20
         if (moratarj->plan_a/(xcuotas+1))-rtamorato[6]>0.01
            Error("NO ESTA CUBIERTA LA PRIMER CUOTA","VERIFIQUE!")
            Loop
         endIf
         if (moratarj->hono/2)-rtamorato[20]>0.01
            Error("NO ESTA CUBIERTO EL ANTICIPO DE HONORARIOS","VERIFIQUE!")
            Loop
         endif
      endif
   endif
   if xplanAnt=="A" .and. xplan=="B"
      //estaba en plan a y paso a plan b
      //permitido a cualquiera el cambio
      //verificar que exista el plan en cecor
      if modo=="C"
         planb:= .t.
         Mae_oper->(cmpReturn(mae_cred->CodOp,,1,.f.))
      endif
   else
      if !n_Login()
         Loop
      endif
      if !(Autorizado("EXTRASUP") .or. alltrim(n_WhoAmi())=="DIEGO")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Loop
      endif
      if MODO=="C"
         auditor(n_UserID(),"(C) PASE PLAN "+xplanant+" .. "+xplan,nil,Mae_Cred->CodOp,Mae_Cred->NroCred,NIL)
      else
         auditor(n_UserID(),"(T) PASE PLAN "+xplanant+" .. "+xplan,nil,nil,nil,Tarjetas->titular)
      endif
   endif
   if modo=="C"
      moracred->(nRLock())
      moracred->planact:=xplan
      if xplanant=="C"
         moracred->fecven:= moracred->fecvencec
      endif
      if xplan=="B"
         //indicar el saldo de plan b
         moracred->plan_b:= (moracred->plan_a-rtamorato[3])+redo(rtamorato[3]*1.20)
         moracred->userid_B := n_userid()
      endif
      if xplan=="C"
         moracred->fecvencec:=moracred->fecven
         moracred->fecven:=xvenPC
         moracred->PrimVto:=xPVenc
         moracred->plan_c:= morafinan(moracred->plan_a,rtamorato[5],xcuotas)
         moracred->cuotas:= xcuotas
         moracred->anti:= rtamorato[5]
         moracred->antihono:= rtamorato[19]
         moracred->nctahono:= xctahono
         moracred->mctahono:= moracred->((hono-antihono)/xctahono)

         moracred->userid_C := n_userid()
         //pasar a abogado matilde
         if en_ajc(mae_cred->codop,mae_Cred->nrocred)
            if !rangos(caj_cred->abogado,20,40)
               PaseAbog(,caj_cred->codop,caj_Cred->nrocred,Caj_cred->Abogado,5,date())
               caj_cred->(nrlock())
               caj_cred->abogado:= 5
               caj_Cred->(ndbunlock())
               caj_Cred->(dbCommit())
            endif
         endif
         PrnPlanC()
      endif
      moracred->(ndbunlock())
      moracred->(dbcommit())
   else
      moratarj->(nRLock())
      moratarj->planact:=xplan
      if xplanant=="C"
         moratarj->fecven:= moratarj->fecvencec
      endif
      if xplan=="B"
         //indicar el saldo de plan b
         moratarj->plan_b:= (moratarj->plan_a-rtamorato[4])+redo(rtamorato[4]*1.20)
         moratarj->userid_B := n_userid()
      endif
      if xplan=="C"
         moratarj->fecvencec:=moratarj->fecven
         moratarj->fecven:=xvenPC
         moratarj->PrimVto:=xPVenc
         moratarj->plan_c:= morafinan(moratarj->plan_a,rtamorato[6],xcuotas)
         moratarj->cuotas:= xcuotas
         moratarj->anti:= rtamorato[6]
         moratarj->antihono:= rtamorato[20]
         moratarj->nctahono:= xctahono
         moratarj->mctahono:= moratarj->((hono-antihono)/xctahono)
         moratarj->userid_C := n_userid()
         PrnPlanT()
      endif
      moratarj->(ndbunlock())
      moratarj->(dbcommit())
   endif
   exit
enddo
SetCursor(ocurs)
restore Screen From Scr
setkey(K_F4,ok4)
Return

Procedure PrnPlanC()
Startprint(,1)
?
?
?
?
?
? nNegrita("     Solicitud Moratoria con quita de interes")
?
? "     1) Deudor:",mae_cli->(cmpreturn(mae_Cred->codsolic,{|| nombre},1,.f.))
?
? "     2) Codeudor:",mae_cli->(cmpreturn(mae_Cred->codgara,{|| nombre},1,.f.))
?
? "     3) Moratoria solicitada por Credito",mae_cred->codop,mae_Cred->nrocred
?
? "     A) Monto de deuda original $",str(moracred->deuda,10,2)
?
? "     B) Fecha de acogimiento moratoria",moracred->fecha
?
? "     C) Monto moratoria:",str(moracred->plan_a,10,2)
? "                Entrega:",str(moracred->anti,10,2)
? "                  Saldo:",moracred->(str(plan_a-anti,10,2))
?
? "        Plan elegido Cuotas N§",moracred->cuotas,"Monto: $ ",alltrim(moracred->(str(plan_c/cuotas,10,2)))," 1§ Vto.:",moracred->primvto
?
? '     Por la presente presto conformidad el plan de refinanciaci¢n de'
? '     deuda con quita de intereses, mediante pago en cuotas mensuales'
? '     detallado precedentemente. Dejo constancia que la falta de pago'
? '     de una cuota, dar  por caducado el presente plan y autorizo  al'
? '     acreedor a efectuar la deuda total detallada en el apartado "A"'
? '     con mas sus intereses y actualizaci¢n desde la fecha de  acogi-'
? '     miento al plan (tasa punitorio mensual 9%).'
?
?
?
?
? '          ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ'
? '             Firma deudor   Firma codeudor   Firma acreedor '
eject
Endprint()
Return

Procedure PrnPlanAbo()
Startprint(,1)
?
?
? "Abogado N§",caj_cred->abogado
?
?
? nNegrita("     Acuerdo entre las partes.    C¢rdoba, "+dtoc(moracred->fecha))
?
? "     1) Deudor:",mae_cli->(cmpreturn(mae_Cred->codsolic,{|| nombre},1,.f.))
?
? "     2) Codeudor:",mae_cli->(cmpreturn(mae_Cred->codgara,{|| nombre},1,.f.))
?
? "     3) Credito",mae_cred->codop,mae_Cred->nrocred
?
? "     Monto..:",str(moracred->plan_a,10,2)        ,"          Honorarios:",str(moracred->hono,10,2)
? "     Entrega:",str(moracred->anti,10,2)          ,"             Entrega:",str(moracred->antihono,10,2)
? "     Saldo..:",moracred->(str(plan_a-anti,10,2)) ,"               Saldo:",str(moracred->hono-moracred->antihono,10,2)
?
? "     Plan elegido Cuotas N§",moracred->cuotas,"Monto: $ ",alltrim(moracred->(str(plan_c/cuotas,10,2)))," 1§ Vto.:",moracred->primvto
if moracred->nctahono>0
   ? "       Honorarios Cuotas N§",moracred->nctahono,"Monto: $ ",alltrim(moracred->(str((hono-antihono)/nctahono,10,2)))," 1§ Vto.:",moracred->primvto
endif
?
? '     Por la presente presto conformidad el plan de refinanciaci¢n de'
? '     deuda mediante pago en cuotas mensuales iguales y  consecutivas'
? '     detallado precedentemente. Dejo constancia que la falta de pago'
? '     de una cuota, dar  por caducado el presente plan y autorizo  al'
? '     acreedor a ejectuar la deuda total mas los intereses y actuali-'
? '     zaciones correspondientes. Tasa punitorio mensual 9%.'
? '     Presto conformidad a los honorarios pactados con el letrado in-'
? '     terviniente, dejando constancia que la falta de pago del  saldo'
? '     de honorarios autorizo a su ejecucion mediante via de apremio.'
?
?
?
?
? '                            ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ'
? '                               Firma deudor   Firma codeudor '
eject
Endprint()
Return

Procedure PrnPlanT()
Startprint(,1)
?
?
?
?
?
? nNegrita("     Solicitud Moratoria con quita de interes")
?
? "     1) Deudor:",mae_cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.))
?
? "     2) Codeudor:",mae_cli->(cmpreturn(tarjetas->garante,{|| nombre},1,.f.))
?
? "     3) Moratoria solicitada por Credito",tarjetas->ntarj
?
? "     A) Monto de deuda original $",str(moratarj->deuda,10,2)
?
? "     B) Fecha de acogimiento moratoria",moratarj->fecha
?
? "     C) Monto moratoria:",str(moratarj->plan_a,10,2)
? "                Entrega:",str(moratarj->anti,10,2)
? "                  Saldo:",moratarj->(str(plan_a-anti,10,2))
?
? "        Plan elegido Cuotas N§",moratarj->cuotas,"Monto: $ ",moratarj->(alltrim(str(plan_c/cuotas,10,2)))," 1§ Vto.:",moratarj->primvto
?
? '     Por la presente presto conformidad el plan de refinanciaci¢n de'
? '     deuda con quita de intereses, mediante pago en cuotas mensuales'
? '     detallado precedentemente. Dejo constancia que la falta de pago'
? '     de una cuota, dar  por caducado el presente plan y autorizo  al'
? '     acreedor a efectuar la deuda total detallada en el apartado "A"'
? '     con mas sus intereses y actualizaci¢n desde la fecha de  acogi-'
? '     miento al plan (tasa punitorio mensual 9%).'
?
?
?
?
? '          ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ'
? '             Firma deudor   Firma codeudor   Firma acreedor '
eject
Endprint()
Return

Function morafinan(plana,anti,cuo)
/* cambio el 3/1/01 11:00
local acoef:= {0.06,;
               0.058,;
               0.058,;
               0.058,;
               0.058,;
               0.059,;
               0.059,;
               0.06,;
               0.06,;
               0.06}
               */
local acoef:= {0.06,;
               0.055,;
               0.055,;
               0.055,;
               0.055,;
               0.052,;
               0.052,;
               0.05,;
               0.05,;
               0.05}
if plana>=300
   return round(((plana-anti)*(1+(acoef[cuo]*cuo))),2)
else
   return round((plana*(1+(0.055*cuo)))-anti,2) //antes 1.07 total.
endif
return 0

************************************************
Function MoraNueva(tarjCred,pideclave)
local scr:= saveScreen(),;
      xmodoc:= xModot:= 0,xFect:= xFecc:= date(),;
      xmontoCR:= xmontoTAR:= 0,;
      xHonoCR:= xHonoTAR:= 0,;
      cod,cre,titu,;
      xxop,;
      GetList:= {} //no borrar esta linea
local tarj:= .f.,cred:= .f.,borrat:= borrac:= .f.,cmv:= .f., tmv:= .f.
Local xPagosCta
Local xcta
Local xrn
Local xor
Local ddmes
Local ddano
Local dCierreAnt
Local xfup
Local xStr1:= xStr2:= ""
Local ca:= select()
ttDatos:= {}
if pideclave
   if !n_Login()
      Return
   endif
   if !Autorizado("ACJUD")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
endif
cred2:= tarj2:= .f.
ifnil(@tarjCred,"A")
cod:= "   "
cre:= 0
titu:= 0
garcred:= 0
gartarj:= 0
do Case
   Case tarjcred="A"
      cod:= mae_Cred->codop
      cre:= mae_Cred->nrocred
      titu:= mae_cred->codSolic
      garcred:= mae_cred->codGara
      cred2:= En_AJC(cod,cre) .and. empty(caj_cred->cancela) .and. (str(caj_cred->abogado,1)$"045")
      tarj2:= tarjetas->(cmpReturn(titu,,2,.f.)) .and. en_ajt(titu) .and. empty(caj_tarj->cancela) .and. (str(caj_tarj->abogado,1)$"045")
      gartarj:= tarjetas->garante
      if cred2
         moracred->(cmpReturn(cod+Str(cre,10)+dtos(date()-5),,1,.t.))
         if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven<date()
            cmv:= .t.
         endif
         moracred->(cmpReturn(cod+Str(cre,10)+dtos(date()),,1,.t.))
         if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=date()
            cmv:= .f.
            cred:= .t.
         endif
      endif
      if tarj2
         moratarj->(cmpReturn(str(titu,8)+dtos(date()-5),,1,.t.))
         if moratarj->titular==titu .and. moratarj->fecven<date()
            tmv:= .t.
         endif
         moratarj->(cmpReturn(str(titu,8)+dtos(date()),,1,.t.))
         if moratarj->titular==titu .and. moratarj->fecven>=date()
            tmv:= .f.
            tarj:= .t.
         endif
      endif
   Case TarjCred$"T"
      titu:= tarjetas->titular
      tarj2:= tarjetas->(cmpReturn(titu,,2,.f.)) .and. en_ajt(titu) .and. empty(caj_tarj->cancela) .and. str(caj_tarj->abogado,1)$"045"
      gartarj:= tarjetas->garante
      if tarj2
         moratarj->(cmpReturn(str(titu,8)+dtos(date()-5),,1,.t.))
         if moratarj->titular==titu .and. moratarj->fecven<date()
            tmv:= .t.
         endif
         moratarj->(cmpReturn(str(titu,8)+dtos(date()),,1,.t.))
         if moratarj->titular==titu .and. moratarj->fecven>=date()
            tmv:= .f.
            tarj:= .t.
         endif
      endif
      cred:= .f.
      cred2:= .f.
   Case TarjCred$"C"
      tarj2:= .f.
      cod:= mae_Cred->codop
      cre:= mae_Cred->nrocred
      titu:= mae_cred->codSolic
      garcred:= mae_cred->codGara
      tarjetas->(cmpReturn(titu,,2,.f.))
      gartarj:= tarjetas->garante
      cred2:= En_AJC(cod,cre) .and. empty(caj_cred->cancela) .and. str(caj_cred->abogado,1)$"045"
      if cred2
         moracred->(cmpReturn(cod+Str(cre,10)+dtos(date()-5),,1,.t.))
         if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven<date()
            cmv:= .t.
         endif
         moracred->(cmpReturn(cod+Str(cre,10)+dtos(date()),,1,.t.))
         if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=date()
            cred:= .t.
            cmv:= .f.
         endif
      endif
endCase
if pideclave
   //control
   if !empty(cod)
      //verificar si el credito esta en extrajudicial o en que esta
      xstr1:= ""
      if En_AJC(cod,cre)
         if str(caj_cred->abogado,1)$"045"
            xstr1:= "CRED. EN EXTRAJUD. "
         else
            xstr1:= "CRED. EN ABOGADO "
         endif
         if !empty(caj_cred->cancela)
            xstr1+= "CANCELADO "
         endif
      else
         xstr1:= "CRED. EN CART.ACT. "
      endif
      //buscar ultimo pago
      cta_cte->(dbSetOrder(1))
      cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred+1,10)),.t.))
      cta_cte->(dbSkip(-1))
      while cta_cte->(!Bof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
         if cta_cte->codint==2
            xstr1+= "ULT.PAGO: "+dtoc(cta_cte->fecalt)
            exit
         endif
         cta_cte->(dbSkip(-1))
      enddo
   endif
   xstr2:= ""
   if tarjetas->(cmpReturn(titu,,2,.f.))
      if en_ajt(titu)
         if str(caj_tarj->abogado,1)$"045"
            xstr2:= "TARJ. EN EXTRAJUD. "
         else
            xstr2:= "TARJ. EN ABOGADO. "
         endif
         if !empty(caj_tarj->cancela)
            xstr2+= "CANCELADA "
         endif
      else
         xstr2:= "TARJ. EN CART.ACT. "
      endif
      //buscar ultimo pago
      xfup:= ctod('')
      cta_tarj->(dbSetOrder(1))
      cta_tarj->(dbSeek(str(titu+1,8),.t.))
      cta_tarj->(dbSkip(-1))
      while cta_tarj->(!Bof() .and. titular==titu)
         if cta_tarj->codint==2 .or. cta_Tarj->codint==10
            xfup:= cta_Tarj->fecmov
            exit
         endif
         cta_tarj->(dbSkip(-1))
      enddo
      aj_tarj->(dbSetOrder(1))
      aj_tarj->(dbSeek(str(titu+1,8),.t.))
      aj_tarj->(dbSkip(-1))
      while aj_tarj->(!Bof() .and. titular==titu)
         if aj_tarj->codint==2
            if aj_tarj->fecmov>xfup
               xfup:= aj_Tarj->fecmov
            endif
            exit
         endif
         aj_tarj->(dbSkip(-1))
      enddo
      if !empty(xfup)
         xstr2+= "ULT.PAGO: "+dtoc(xfup)
      endif
   else
      xstr2:= "CLIENTE SIN TARJETA"
   endif
   //fin de control
endif
if pideclave
   mens:= ""
   if moracred->(cmpReturn(cod+Str(cre,10),,1,.f.,.t.))
      mens:= " CREDITO "
   endif
   if moratarj->(cmpReturn(str(titu,8),,1,.f.,.t.))
      mens+= " TARJETA "
   endif
   if !empty(mens)
      Error(mens,"con moratoria anterior")
      if Confirm("Ver Datos de Moratoria Anterior",{"Si","No"})==1
         if moracred->(cmpReturn(cod+Str(cre,10),,1,.f.))
            StartPrn(,1)
            ? cod,cre
            ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
            ? " Emision Vencim.     Deuda     Plan A     Plan B     Plan C   Venc C   Plan"
            ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
            While moracred->(!Eof() .and. (codop+str(nrocred)==cod+Str(cre,10)))
               ? moracred->fecha,moracred->FecVen,moracred->montocr,moracred->plan_a
               if moracred->planact<>"A"
                  ??  "",moracred->plan_b,moracred->plan_c,moracred->fecvencec,moracred->planact
               else
                  ??  "",space(10),space(10),space(8),moracred->planact
               endif
               moracred->(dbSkip())
            EndDo
            Eject()
            EndPrn()
         endif
         if moratarj->(cmpReturn(str(titu,8),,1,.f.))
            StartPrn(,1)
            ? titu
            ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
            ? " Emision Vencim.     Deuda     Plan A     Plan B     Plan C   Venc C   Plan"
            ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
            While moratarj->(!Eof() .and. titular==titu)
               ? moratarj->fecha,moratarj->FecVen,moratarj->montotar,moratarj->plan_a
               if moratarj->planact<>"A"
                  ?? "",moratarj->plan_b,moratarj->plan_c,moratarj->fecvencec,moratarj->planact
               else
                  ??  "",space(10),space(10),space(8),moratarj->planact
               endif
               moratarj->(dbSkip())
            EndDo
            Eject()
            EndPrn()
         endif
      EndIf
   endif
endif
if cred2
   if cmv
      moracred->(cmpReturn(cod+Str(cre,10)+dtos(date()-5),,1,.t.))
      if moracred->(codop+str(nroCred)==cod+Str(cre,10))
         Error("Credito esta con moratoria","vencida el "+dtoc(moracred->fecven))
         xxop:= Confirm("",{"Actualiza","Dejar vencida"})
         if xxop==1
            moracred->(nrlock())
            moracred->fecven := moracred->fecven + 5
            moracred->MontoCR:= moracred->MontoCR*1.01
            moracred->PLAN_A := moracred->MontoCR
            moracred->(dbunlock())
            moracred->(dbCommit())
         endif
         Restore Screen From Scr
         Select (ca)
         Return
      endif
   else
      moracred->(cmpReturn(cod+Str(cre,10)+dtos(date()),,1,.t.))
      if moracred->(codop+str(nroCred)==cod+Str(cre,10))
         Error("Credito ya esta con moratoria")
         if Autorizado("EXTRASUP")
            xModoc:= Confirm("",{"Modifica","Borra"})
            if xModoc==0
               Restore Screen From Scr
               Select (ca)
               Return
            endif
         else
            Restore Screen From Scr
            Select (ca)
            Return
         endif
      endif
   endif
endif
if tarj2
   if tmv
      moratarj->(cmpReturn(str(titu,8)+dtos(date()-5),,1,.t.))
      if moratarj->(titular==titu)
         Error("Tarjeta esta con moratoria","vencida el "+dtoc(moratarj->fecven))
         xxop:= Confirm("",{"Actualiza","Dejar vencida"})
         if xxop==1
            moratarj->(nrlock())
            moratarj->fecven := moratarj->fecven + 5
            moratarj->MontoTR:= moratarj->MontoTR*1.01
            moratarj->PLAN_A := moratarj->MontoTR
            moratarj->(dbunlock())
            moratarj->(dbCommit())
         endif
         Restore Screen From Scr
         Select (ca)
         Return
      endif
   else
      moratarj->(cmpReturn(str(titu,8)+dtos(date()),,1,.t.))
      if moratarj->(titular==titu)
         Error("Tarjeta ya esta con moratoria")
         if Autorizado("EXTRASUP")
            xModot:= Confirm("",{"Modifica","Borra"})
            if xModot==0
               Restore Screen From Scr
               Select (ca)
               Return
            endif
         else
            Restore Screen From Scr
            Select (ca)
            Return
         endif
      endif
   endif
endif
if !Autorizado("EXTRASUP")
   Restore Screen From Scr
   Select (ca)
   Return
endif
if xModoc==1 .or. xModoc==2
   xFecc:= moracred->fecven
   xMontoCR:= moracred->MontoCR
else
   mae_cred->(cmpReturn(cod+Str(cre,10),,3,.f.))
   xMontoCR:= 0
   For xcta:= mae_Cred->(cuotas-cuotadeu+1) to mae_Cred->cuotas
      xPagosCta:= 0
      cta_cte->(dbSetOrder(1))
      cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+str(xcta,2),.f.))
      while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. cuota==xcta)
         if cta_cte->codint==2
            xPagosCta+= cta_cte->(haber-debe)
         endif
         cta_cte->(dbSkip())
      enddo
      if mae_Cred->impcuota>xPagosCta
         xMontoCR+= mae_cred->impcuota-xPagosCta
         if VencimCuot(xcta) < date()
            //es una cuota vencida
            //sumarle el 5%
            xMontoCr+= (mae_cred->impcuota-xPagosCta)*0.05
         endif
      endif
   endfor
   xFecc:= ctod(moracred->(cmpreturn(dtos(date()),{|| dtoc(fecven)},3,.f.,.t.)))
   if empty(xFecc)
      xFecc:= ctod(moratarj->(cmpreturn(dtos(date()),{|| dtoc(fecven)},3,.f.,.t.)))
   endif
endif
if xModot==1 .or. xModot==2
   xFect:= moratarj->fecven
   xMontoTAR:= moratarj->MontoTAR
else
   //saldo de resumen mas cuotas a vencer - pagos
   xrn:= liquida->(recno())
   xor:= liquida->(indexord())
   liquida->(dbSetOrder(2))
   liquida->(dbSeek(str(titu+1,8),.t.))
   liquida->(dbSkip(-1))
   if liquida->titular==titu
      dCierreAnt:= liquida->feccierre
      xMontoTar:= liquida->(sald_Act+dsald_act)
      ddano:= liquida->ano
      ddmes:= liquida->mes+1
      if ddmes==13
         ddmes:= 1
         ddano:= liquida->ano+1
      endif
      xMontoTar+= fcomprastar(titu,ddmes,ddano)
      liquida->(dbSetOrder(xor))
      liquida->(dbGoTo(xrn))
      xrn:= cta_tarj->(recno())
      xor:= cta_tarj->(indexord())
      Cta_Tarj->(ordSetFocus(1))
      Cta_Tarj->(cmpReturn(Str(Titu,8)+DToS(dCierreAnt+1),,1,.t.))
      While Cta_Tarj->(!Eof() .and. Titular==Titu)
         if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 // pagos y Cartas
            xMontoTar-= Cta_tarj->(Haber-Debe)
         endif
         Cta_Tarj->(dbSkip())
      EndDo
      cta_Tarj->(dbSetOrder(xor))
      cta_Tarj->(dbGoTo(xrn))
      if xMontoTar<0
         xMontoTar:= 0
      endif
   endif
   xFect:= ctod(moratarj->(cmpreturn(dtos(date()),{|| dtoc(fecven)},3,.f.,.t.)))
   if empty(xFect)
      xFect:= ctod(moracred->(cmpreturn(dtos(date()),{|| dtoc(fecven)},3,.f.,.t.)))
   endif
endif
nRecu(06,10,23,70)
if pideclave
   @ 20,11 Say xstr1
   @ 21,11 Say xstr2
endif
if cred2
   @ 07,11 Say "Venc. Cr‚dito:" color nGetColor(6) Get xFecc valid xFecc>=date()
   @ 08,11 Say "Monto Cr‚dito:" color nGetColor(6) Get xMontoCR  Picture "9999999.99" Valid xMontoCR>=0
   if xModoc<2
      Read
      if lastkey()!=K_ENTER
         cred:= .f.
         xMontoCr:= 0
      endif
   else
      Clear Gets
      if confirm("Borra",{"Si","No"})!=1
         Restore Screen From Scr
         Select (ca)
         Return
      endif
      borrac:= .t.
   endif
endif
if tarj2
   @ 09,11 Say "Venc. Tarjeta:" color nGetColor(6) Get xFect valid xFect>=date()
   @ 10,11 Say "Monto Tarjeta:" color nGetColor(6) Get xMontoTAR Picture "9999999.99" Valid xMontoTAR>=0
   if xModot<2
      Read
      if lastkey()!=K_ENTER
         tarj:= .f.
         xMontoTar:= 0
      endif
   else
      Clear Gets
      if confirm("Borra",{"Si","No"})!=1
         Restore Screen From Scr
         Select (ca)
         Return
      endif
      borrat:= .t.
   endif
endif
if cred2 .and. xmontocr>0
   if xModoc==0
      if xmontocr>0
         moracred->(ndbAppend())
         moracred->userid_A := n_userid()
      endif
   else
      moracred->(nrLock())
   endif
   if xModoc!=2
      replace moracred->codop    with cod
      replace moracred->nrocred  with cre
      if xmodoc==0
         replace moracred->fecha    with date()
      endif
      planb:= .t.
      mae_oper->(cmpreturn(cod,,1,.f.))
      if mae_oper->moneda==2
         planb:= .f.
      endif
      if mae_oper->moneda==3
         planb:= .f.
      endif
      if cod$"^J  ^L  ^L2 ^"
         planb:= .f.
      endif
      saldocr:= Cal_Cred(cod,cre)
      saldocr:= saldocr[1] //+saldocr[2]
      replace moracred->fecven   with xFecc
      replace moracred->montoCR  with xMontoCR
      replace moracred->PLAN_A   with xMontoCR
      replace moracred->DEUDA    with saldocr
      replace moracred->PLANACT  with "A"
   endif
   moracred->(ndbunlock())
   moracred->(dbCommit())
endif
if borrac
   moracred->(nrlock())
   moracred->(dbDelete())
   moracred->(ndbunlock())
   moracred->(dbcommit())
endif
if tarj2 .and. xmontotar>0
   if xModot==0
      if xmontotar>0
         moratarj->(ndbAppend())
         moratarj->userid_A := n_userid()
      endif
   else
      moratarj->(nrLock())
   endif
   if xModot!=2
      replace moratarj->titular  with titu
      if xmodot==0
         replace moratarj->fecha    with date()
      endif
      //saldotr:= Saldo_AJT(titu,tarjetas->ntarj,@ttDatos)
      xinteres:= 0
      xintcob:= 0
      dtarje:= 0
      xdinteres:= 0
      xdintcob:= 0
      xnroliq:= ""
      wtarje:= .f.
      xcartas:= 0
      xSalGast:= 0
      saldotr:= saldo_tarj(titu,@xInteres,@xIntCob,@xNroLiq,@wtarje,@xCartas,,,,,@xSalGast,.t.,@xDInteres,@xDIntCob,@DTarje)
      saldotr+= dTarje
      ttDatos:= {}
      replace moratarj->fecven   with xFect
      replace moratarj->montoTAR with xMontoTAR
      replace moratarj->PLAN_A   with xMontoTAR
      replace moratarj->DEUDA    with saldotr
      replace moratarj->PLANACT  with "A"
   endif
   moratarj->(ndbunlock())
   moratarj->(dbCommit())
   en_ajt(titu)
   ndbunlockall()
   dbCommitAll()
endif
if borrat
   moratarj->(nrlock())
   moratarj->(dbDelete())
   moratarj->(ndbunlock())
   moratarj->(dbcommit())
endif
saldocr:= 0
saldotr:= 0
if cred2
   saldocr:= moracred->deuda
endif
if tarj2
   saldotr:= moratarj->deuda
endif
do case
   case (xModot<2 .and. tarj2 .and. xmontotar>0) .and. (xModoc<2 .and. cred2 .and. xmontocr>0)
      cCartaMoraNue(cod,cre,titu,0,0,"A",saldocr,saldotr,xfecc,xfect)
      do case
         case garcred==gartarj .and. garcred>0
            cCartaMoraNue(cod,cre,titu,garcred,gartarj,"A",saldocr,saldotr,xfecc,xfect)
         case garcred>0
            cCartaMoraNue(cod,cre,titu,garcred,0,"A",saldocr,saldotr,xfecc,xfect)
         case gartarj>0
            cCartaMoraNue(cod,cre,titu,0,gartarj,"A",saldocr,saldotr,xfecc,xfect)
      endcase
   case (xModot<2 .and. tarj2 .and. xmontotar>0)
      cCartaMoraNue("",0,titu,0,0,"T",saldocr,saldotr,ctod(''),xfect)
      if gartarj>0
         cCartaMoraNue("",0,titu,0,gartarj,"T",saldocr,saldotr,ctod(''),xfect)
      endif
   case (xModoc<2 .and. cred2 .and. xmontocr>0)
      cCartaMoraNue(cod,cre,titu,0,0,"C",saldocr,saldotr,xfecc,ctod(''))
      if garcred>0
         cCartaMoraNue(cod,cre,titu,garcred,0,"C",saldocr,saldotr,xfecc,ctod(''))
      endif
   otherwise
      Error("Error en moratoria.","Moratoria no registrada.","Ver situacion del cliente")
endcase
Restore Screen From Scr
Select (ca)
Return nil

Function Redo(x)
local t:= val(right(str(x*100,10),3))
local r:= val(left(str(x*100,10),7))
do case
   case rangos(t,0,250)
      t:= r*10
   case rangos(t,251,750)
      t:= (r*10)+5
   case rangos(t,751,999)
      t:= (r*10)+10
endcase
Return Int(t)

************************************************
Function MoraAboCr()
local scr:= saveScreen(),;
      xmodoc:= 0,xFecc:= date()+5,;
      xmontoCR:= 0,;
      xHonoCR:= 0,;
      cod,cre,titu,;
      xxop,;
      GetList:= {} //no borrar esta linea
local cred:= .f.,borrac:= .f.
Local xPagosCta
Local xcta
Local xrn
Local xor
Local xPrimCuota
Local xMeses
Local xVto
Local auxvto
Local ca:= select()
ttDatos:= {}
if !n_Login()
   Return
endif
if !(Autorizado("ACJUD") .or. Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
emiteanti:= .f.
cod:= mae_Cred->codop
cre:= mae_Cred->nrocred
titu:= mae_cred->codSolic
garcred:= mae_cred->codGara
if !(En_AJC(cod,cre) .and. empty(caj_cred->cancela) .and. rangos(caj_cred->abogado,20,40))
   Restore Screen From Scr
   Select (ca)
   Return
endif
moracred->(cmpReturn(cod+Str(cre,10)+dtos(date()),,1,.t.))
if moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=date()
   Error("Credito ya esta con moratoria")
   xModoc:= Confirm("",{"Modifica","Borra"})
   if xModoc==0
      Restore Screen From Scr
      Select (ca)
      Return
   endif
else
   ACPlanMora()
   Restore Screen From Scr
   Select (ca)
   Return nil
endif
if xModoc==1 .or. xModoc==2
   xFecc:= moracred->fecven
   xMontoCR:= moracred->MontoCR
   xHonoCR:= moracred->HONO
endif
nRecu(06,10,23,70)
@ 07,11 Say "Venc. Cr‚dito:" color nGetColor(6) Get xFecc valid xFecc>=date()
@ 08,11 Say "Monto Cr‚dito:" color nGetColor(6) Get xMontoCR  Picture "9999999.99" Valid xMontoCR>0
@ 08,40 Say "Honorarios:" Get xHonoCR Picture "9999999.99" Valid xHonoCR >= 0
if xModoc<2
   Read
   if lastkey()!=K_ENTER
      xMontoCr:= 0
      xHonoCR:= 0
   endif
else
   Clear Gets
   if confirm("Borra",{"Si","No"})!=1
      Restore Screen From Scr
      Select (ca)
      Return
   endif
   borrac:= .t.
endif
if xmontocr>0
   if xModoc==0
      moracred->(ndbAppend())
      moracred->userid_A := n_userid()
   else
      moracred->(nrLock())
   endif
   if xModoc!=2
      replace moracred->codop    with cod
      replace moracred->nrocred  with cre
      if xmodoc==0
         replace moracred->fecha    with date()
      endif
      saldocr:= Cal_Cred(cod,cre)
      saldocr:= saldocr[1]
      replace moracred->fecven   with xFecc
      replace moracred->montoCR  with xMontoCR
      replace moracred->PLAN_A   with xMontoCR
      replace moracred->DEUDA    with saldocr
      replace moracred->PLANACT  with "A"
      replace moracred->HONO     with xhonocr
   endif
   moracred->(ndbunlock())
   moracred->(dbCommit())
endif
if borrac
   moracred->(nrlock())
   moracred->(dbDelete())
   moracred->(ndbunlock())
   moracred->(dbcommit())
endif
Restore Screen From Scr
Select (ca)
Return nil

Function DeudaIni(xCuotas)
local xCuotaImp:= 0,xSaldo:= 0
xCuotas:= 0
cta_cte->(dbSetOrder(1))
cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<=if(empty(caj_cred->fec2),date(),caj_cred->fec2))
   if cta_Cte->Cuota>xCuotas
      xCuotas:= cta_Cte->Cuota
   endif
   cta_cte->(dbSkip())
enddo
if xCuotas>0
   cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+Str(xCuotas,2),.f.))
   xSaldo:= mae_cred->impcuota
   while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<=if(empty(caj_cred->fec2),date(),caj_cred->fec2))
      xSaldo+= cta_cte->(Debe-Haber)
      cta_cte->(dbSkip())
   enddo
   if Round(xSaldo,2)<=0
      xCuotas++
   endif
else
   xCuotas:= 1
endif
xCuotaImp:= mae_Cred->Cuotas-xCuotas+1
if xCuotaImp<=0
   xDeudaIni:= 0
   xCuotas:= 0
else
   xDeudaIni:= (mae_Cred->ImpCuota*xCuotaImp)
endif
Return Round(xDeudaIni,2)

*******************************
Function cCartaMoraNue(cod,Cre,titu,garcred,gartarj,modo,saldocr,saldotr,xfecc,xfect)
local xNomb,xmoneda:= "$"
mae_cli->(cmpReturn(titu,,1,.f.))
tituNombre:= mae_cli->nombre
do case
   case garcred==gartarj .and. garcred>0
      mae_cli->(cmpReturn(garcred,,1,.f.))
   case garcred>0
      mae_cli->(cmpReturn(garcred,,1,.f.))
   case gartarj>0
      mae_cli->(cmpReturn(gartarj,,1,.f.))
endcase
xfecven:= ctod('')
if xfecc==xfect
   xfecven:= dtoc(xfecc)
else
   if (!empty(xfecc) .and. !empty(xfect))
      xfecven:= dtoc(xfect)+"-"+dtoc(xfecc)
   else
      if empty(xfecc)
         xfecven:= dtoc(xfect)
      else
         xfecven:= dtoc(xfecc)
      endif
   endif
endif
Startprint(,1)
?
?
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
? nComprime(direcc+" - "+telef)
?
?
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
?
? "                               Ref.: PLAN DE REFINANCIACION DE DEUDA"
? "                                          CON QUITA DE INTERESES    "
? "Se¤or/a:",mae_cli->nombre,if(garcred+gartarj>0,"  GARANTIA DE "+titunombre,"")
? "        ",mae_cli->domicilio
? "        ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
? "        ",mae_cli->localidad
? "        ",mae_cli->codpost
?
?
? "DE NUESTRA CONSIDERACION:"
? "                         Ponemos a  su  dispocici¢n, la  posibilidad"
? "de cancelar su deuda, benefici ndose de lo siguiente:"
?
? "                          A* Condonaci¢n de Inter‚s, Recargos y Puni-"
? "                             torios a la fecha."
?
? "                          B* Evitar gastos judiciales, Embargos de"
? "                             sueldos y liberaci¢n en el seven"
?
? "Como ver  es una oportunidad, que si la acepta en los distintos planes"
? "detallados al pie, podr  beneficiarse con un importante descuento. Para"
? "ello deber  abonar antes del d¡a "+xfecven+" el o los importes detallados."
?
? "DETALLE DE LA DEUDA ORIGINAL"
?
xplana:= .t.
xplanb:= .f.
xMoneda:= "$"
mae_oper->(cmpreturn(cod,,1,.f.))
if mae_oper->moneda==2
   //dolar
   xmoneda:= "U$S"
   xplanb:= .f.
else
   xmoneda:= "$"
endif
if mae_oper->moneda==3
   xmoneda:= "›"
   xplanb:= .f.
endif
IF cod$"^J  ^L  ^L2 ^"
   xplanb:= .f.
endif
if modo$"AC"
   ? "            CREDITO N§ "+cod+"-"+str(cre,10)+"      DEUDA A LA FECHA",xmoneda,Str(saldocr,10,2)
   ?
endif
if modo$"AT"
   ? "            TARJETA FACIL CARD             DEUDA A LA FECHA $",Str(saldotr,10,2)
   ? "       ",tarjetas->ntarj
endif
? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
? "PLANES OFRECIDOS EN MORATORIA"
?
do case
   case modo=="A"
       ? '                                CREDITO        TARJETA'
       ? 'PLAN "A" CONTADO EFECTIVO    '+xmoneda+' '+str(moracred->montoCR)+'   $ '+str(moratarj->montoTAR)
       if moracred->montocr>=300 .or. moratarj->montotar>=300
          ? 'PLAN "C" HASTA EN 10 CUOTAS IGUALES CON MINIMO INTERES'
       else
          ? 'PLAN "C" ANTICIPO Y 2 CUOTAS IGUALES CON MINIMO INTERES'
       endif
   case modo=="T"
       ? '                                TARJETA'
       ? 'PLAN "A" CONTADO EFECTIVO    $ '+str(moratarj->montoTAR)
       if moratarj->montotar>=300
          ? 'PLAN "C" HASTA EN 10 CUOTAS IGUALES CON MINIMO INTERES'
       else
          ? 'PLAN "C" ANTICIPO Y 2 CUOTAS IGUALES CON MINIMO INTERES'
       endif
   case modo=="C"
       ? '                                CREDITO'
       ? 'PLAN "A" CONTADO EFECTIVO    '+xmoneda+' '+str(moracred->montoCR)
       if moracred->montocr>=300
          ? 'PLAN "C" HASTA EN 10 CUOTAS IGUALES CON MINIMO INTERES'
       else
          ? 'PLAN "C" ANTICIPO Y 2 CUOTAS IGUALES CON MINIMO INTERES'
       endif
endcase
?
? "Solicite informaci¢n en nuestro local de "+direcc+".-"
? "o al "+telef
?
? "Es nuestro deber informarle que ante su negativa nos veremos obligados a"
? "iniciar sin m s tr mites el juicio detallado en su deuda ORIGINAL, sin"
? "descuentos."
?
? "               A la espera de su visita saludamosle con la mayor estima."
?
?
?
?
? "                                                ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
? "                                                  "+empresa
Eject
EndPrint()
Return nil

*******************************
Function Moratoria(tarjCred,pideclave)
local scr:= saveScreen(),;
      xmodo:= 0,xFec:= date(),rta,;
      xmontoCR:= xmontoTAR:= 0,;
      cod,cre,titu,;
      GetList:= {} //no borrar esta linea

ifnil(@pideclave,.t.)
rta:= MoraNueva(tarjCred,pideclave)
if !pideclave
   KEYBOARD CHR(27)
endif
return rta

Function pCartaMorator(cod,Cre,titu,garcred,gartarj)
local xNomb,xmoneda:= "$"
mae_cli->(cmpReturn(titu,,1,.f.))
tituNombre:= mae_cli->nombre
do case
   case garcred==gartarj .and. garcred>0
      mae_cli->(cmpReturn(garcred,,1,.f.))
   case garcred>0
      mae_cli->(cmpReturn(garcred,,1,.f.))
   case gartarj>0
      mae_cli->(cmpReturn(gartarj,,1,.f.))
endcase
Startprint(,1)
?
?
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
? nComprime(direcc+" - "+telef)
?
?
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
?
? "                               Ref.: PLAN DE CANCELACION DE DEUDA"
? "                                       Y CONDONACION DE INTERES  "
? "Se¤or/a:",mae_cli->nombre,if(garcred+gartarj>0,"  GARANTIA DE "+titunombre,"")
? "        ",mae_cli->domicilio
? "        ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
? "        ",mae_cli->localidad
? "        ",mae_cli->codpost
?
?
? "DE NUESTRA CONSIDERACION:"
? "                         Ponemos a  su  dispocici¢n, la  posibilidad"
? "de cancelar la totalidad de su deuda, benefici ndose de lo siguiente:"
?
? "                          A* Condonaci¢n de Inter‚s, recargos y puni-"
? "                             torios hasta la fecha."
?
? "                          B* La liberaci¢n de su nombre en el SEVEN."
?
? "                          C* Evitar gastos por honorarios que se oca-"
? "                             sionar¡an en la etapa judicial con embar-"
? "                             go de sus bienes y salario."
?
? "Como ver  es una oportunidad, que si la puede abonar se ahorrar¡a casi"
? "el 100% de la deuda detallada al pie, para ello deber  apersonarse an-"
? "tes del dia "+dtoc(morator->fecven)+", en el horario de 9 horas a 13 horas, donde ser "
? "atendido por el Area de Gestion de Moratorias."
?
? "DETALLE DE LA DEUDA"
?
xMoneda:= "$"
if garcred>0 .or. garcred+gartarj==0
   mae_oper->(cmpreturn(cod,,1,.f.))
   if mae_oper->moneda==2
      //dolar
      xmoneda:= "U$S"
   else
      xmoneda:= "$"
   endif
   ? "            CREDITO N§ "+cod+"-"+str(cre,10)+"      PAGO DE CONTADO "+xMoneda,allTrim(str(morator->montoCR))
endif
?
if gartarj>0 .or. garcred+gartarj==0
   ? "            TARJETA FACIL CARD             PAGO DE CONTADO $",allTrim(str(morator->montoTAR))
   ? "       ",tarjetas->ntarj
endif
?
? "Le recordamos que por los montos detallados precedentemente deber n ser"
? "abonados de contado efectivo ("+xMoneda+"), no pudiendo acceder a un nuevo plan de"
? "refinanciamiento. Por otra parte en caso de no ser abonada la deuda, nos"
? "veremos obligados a entrar sin m s tr mites a juicio."
?
?
? "                       A la espera de su visita, lo saludamos muy atte."
?
?
?
?
? "                                                ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
? "                                                  "+empresa
Eject
EndPrint()
Return nil

Function ListaMoratoria()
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
   startprn(,1)
   nind1=GetNomDbfAux("MORA",OrdBagExt())
   select moracred
   do Case
      case xModo=="C"
         moracred->(dbSetOrder(3))
         moracred->(dbSeek(dtos(xFec1),.t.))
         index on codop+str(nrocred)+dtos(fecha) to (nind1) while fecha<=xfec2 eval work()
         xst:= "(Carga)"
      case xModo=="V"
         moracred->(dbSetOrder(2))
         moracred->(dbSeek(dtos(xFec1),.t.))
         index on codop+str(nrocred)+dtos(fecven) to (nind1) while fecven<=xfec2 eval work()
         xst:= "(Vencimientos)"
   endCase
   go top
   while !Eof()
      titMorator(@h,xFec1,xFec2,xst)
      SetComp(.t.)
      ? moracred->codop,;
        moracred->nrocred,;
        moracred->fecha,;
        moracred->fecven,;
        moracred->plan_a,;
        moracred->plan_b,;
        moracred->plan_c
      if en_ajc(moracred->codop,moracred->nrocred)
         ?? " cancelacion:",caj_cred->cancela
      endif
      xpagos2:= 0
      moracpag->(dbSetOrder(1))
      moracpag->(dbSeek(moracred->(CODOP+STR(NROCRED)+DTOS(FECHA)),.T.))
      while moracpag->(!Eof() .and. codop==moracred->codop .and. ;
                       nrocred==moracred->nrocred .and. fecpago<=moracred->fecven)
         ? "  Recibo:",moracpag->recibo,moracpag->fecpago,"pago:",moracpag->monto,"descuento:",moracpag->descu
         xpagos2+= moracpag->monto
         moracpag->(dbSkip())
      EndDo
      // control contra la cta_cte
      xpagos:= 0
      xsaldo:= 0
      cta_Cte->(dbSetOrder(1))
      cta_cte->(dbSeek(moracred->(CODOP+STR(NROCRED)),.f.))
      while cta_cte->(!Eof() .and. codop==moracred->codop .and. nrocred==moracred->nrocred)
         if cta_cte->codint==2 .and. rangos(cta_cte->fecalt,moracred->fecha,moracred->fecven)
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
      SetComp(.f.)
      moracred->(dbSkip())
   enddo
   nind2=GetNomDbfAux("MORA",OrdBagExt())
   select moratarj
   do Case
      case xModo=="C"
         moratarj->(dbSetOrder(3))
         moratarj->(dbSeek(dtos(xFec1),.t.))
         index on str(titular)+dtos(fecha) to (nind2) while fecha<=xfec2 eval work()
         xst:= "(Carga)"
      case xModo=="V"
         moratarj->(dbSetOrder(2))
         moratarj->(dbSeek(dtos(xFec1),.t.))
         index on str(titular)+dtos(fecven) to (nind2) while fecven<=xfec2 eval work()
         xst:= "(Vencimientos)"
   endCase
   go top
   while !Eof()
      titMorator(@h,xFec1,xFec2,xst)
      SetComp(.t.)
      ? moratarj->titular,;
        space(5),;
        moratarj->fecha,;
        moratarj->fecven,;
        moratarj->plan_a,;
        moratarj->plan_b,;
        moratarj->plan_c
      if en_ajt(moratarj->titular)
         ?? " cancelacion:",caj_tarj->cancela
      endif
      moratpag->(dbSetOrder(2))
      moratpag->(dbSeek(morator->(STR(TITULAR)+DTOS(FECHA)),.T.))
      while moratpag->(!Eof() .and. titular==moratarj->titular .and. fecpago<= moratarj->fecven)
         ? "  Recibo:",moratpag->recibo,moratpag->fecpago,"pago:",moratpag->monto,"descuento:",moratpag->descu
         moratpag->(dbSkip())
      EndDo
      SetComp(.f.)
      moratarj->(dbSkip())
   enddo
   moracred->(nuse())
   ferase(nind1)
   moratarj->(nuse())
   ferase(nind2)
   eject
   endprn()
enddo
restore Screen From Scr
Return

Function titMorator(h,xFec1,xFec2,xst)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande("LISTADO DE MORATORIAS "+xst)
   ?
   ? nNegrita("Periodo:"+dtoc(xFec1)+"-"+dtoc(xFec2)+"          Hoja:"+Str(h,3))
   ? nNegrita("Emisi¢n:"+dtoc(date()))
   SetComp(.t.)
   ? "Cr‚dito/Tarjeta Fecha   Vencim.   Plan A     Plan B     Plan C"
   SetComp(.f.)
   h++
endif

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

Function PagosMoratoria()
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
   startprn(,1)
   moracpag->(dbSetOrder(2))
   moracpag->(dbSeek(dtos(xFec1),.t.))
   while moracPag->(!Eof() .and. fecpago<=xFec2)
      titPMorator(@h,xFec1,xFec2)
      ? moracPag->codop,;
        moracPag->nrocred,;
        moracPag->fecpago,;
        moracPag->recibo,;
        moracPag->monto,;
        moracPag->Descu
      moracPag->(dbSkip())
   enddo
   moracpag->(dbSetOrder(1))

   moratpag->(dbSetOrder(2))
   moratpag->(dbSeek(dtos(xFec1),.t.))
   while moratPag->(!Eof() .and. fecpago<=xFec2)
      titPMorator(@h,xFec1,xFec2)
      ? PadR(Str(moratPag->Titular),14),;
        moratPag->fecpago,;
        moratPag->recibo,;
        moratPag->monto,;
        moratPag->Descu
      moratPag->(dbSkip())
   enddo
   moratpag->(dbSetOrder(1))

   eject
   endprn()
enddo
restore Screen From Scr
Return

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

Function titPMorator(h,xFec1,xFec2)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande("PAGOS DE MORATORIAS")
   ?
   ? nNegrita("Periodo:"+dtoc(xFec1)+"-"+dtoc(xFec2)+"          Hoja:"+Str(h,3))
   ? nNegrita("Emisi¢n:"+dtoc(date()))
   ? "Credito/Tarjeta Fecha       Recibo      Importe    Descuento"
   h++
endif

*************************
Function infLegTarj(xdni)
local scr:= saveScreen(),op,getList:= {},xAbo,xFec
if !n_Login()
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if xdni==nil
   xdni:= 0
   nRecu(5,5,8,50)
   @ 6,6 Say "DNI:" Get xDni Picture "99999999" Valid AyuCli(@xdni)
   Read
   if lastkey()==27
      Restore Screen From Scr
      Return
   endif
endif
if !tarjetas->(cmpReturn(xdni,,2,.f.))
   Error("No es titular de tarjeta de credito")
   Return
endif
if en_ajt(xdni) //,,tarjetas->ntarj)
   while .t.
      nRecu(10,10,20,70)
      @ 11,11 Say "Proceso     "+dtoc(caj_tarj->fecha  ) color nGetColor(6)
      @ 12,11 Say "Ex.Judicial "+dtoc(caj_tarj->fec1   ) color nGetColor(6)
      @ 13,11 Say "Judicial    "+dtoc(caj_tarj->fec2   ) color nGetColor(6)
      @ 14,11 Say "Incobrable  "+dtoc(caj_tarj->fec3   ) color nGetColor(6)
      @ 16,11 Say "Cancelado   "+dtoc(caj_tarj->cancela) color nGetColor(6)
      @ 17,11 Say "Abogado     "+abogado->(cmpReturn(caj_tarj->abogado,{|| nombre},1,.f.)) color nGetColor(6)
      op:= Confirm("Seleccione:",{"Juicio","Incob","Cancel","Extra.Jud"})
      if op==0
         exit
      endif
      do case
         case op==1
            // juicio
            xFec:= caj_tarj->fec2
            @ 18,11 Say "Acci¢n Judicial:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_tarj->(nrLock())
               replace caj_tarj->fec2 with xFec
               caj_tarj->(ndbunlock())
               caj_tarj->(dbCommit())
            EndIf
         case op==2
            // incobrable
            xFec:= caj_tarj->fec3
            @ 18,11 Say "Incobrable:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_tarj->(nrLock())
               replace caj_tarj->fec3 with xFec
               caj_tarj->(ndbunlock())
               caj_tarj->(dbCommit())
            EndIf
         case op==3
            // cancela
            if !Autorizado("SUPER")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            xFec:= caj_tarj->cancela
            @ 18,11 Say "Cancelaci¢n:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_tarj->(nrLock())
               replace caj_tarj->cancela with xFec
               caj_tarj->(ndbunlock())
               caj_tarj->(dbCommit())
            EndIf
         case op==4
            // extra.judicial
            xFec:= caj_tarj->fec1
            @ 18,11 Say "Extra Judicial:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_tarj->(nrLock())
               replace caj_tarj->fec1 with xFec
               caj_tarj->(ndbunlock())
               caj_tarj->(dbCommit())
            EndIf
      endCase
   endDo
else
   Error("no esta en legales")
endif
Restore Screen From Scr
Return

Function GastosJBlue()
local scr:= saveScreen(),xFec1:= xFec2:= date(),h:= 1,xAbogado:= 0,xtot1:= xtot2:= 0
while .t.
   h:= 1
   nRecu(10,10,20,70)
   @ 11,11 Say "Fecha desde:" color nGetColor(6) Get xFec1 valid !Empty(xFec1)
   @ 12,11 Say "Fecha hasta:" color nGetColor(6) Get xFec2 valid xFec2>=xFec1
   @ 13,11 Say "Abogado:" color nGetColor(6) Get xAbogado  Picture "999" Valid AyuAbogado(@xAbogado)
   read
   if lastkey()==27
      exit
   endif
   aj_tarj->(dbSetOrder(2))
   aj_tarj->(dbSeek(dtos(xFec1),.t.))
   xFecAux:= ctod('')
   startprn(,1)
   while aj_tarj->(!Eof() .and. fecmov<=xFec2)
      if aj_tarj->codint==3 .or. aj_tarj->codint==9
         caj_tarj->(dbSeek(aj_tarj->titular,.f.))
         if !Empty(aj_tarj->abogado)
            ok:= aj_tarj->abogado==xAbogado
         else
            ok:= caj_tarj->abogado==xAbogado
         endif
         if ok
            if xFecAux!= aj_tarj->fecmov
               if !Empty(xFecAux)
                  ?
                  ? "Total dia",xFecAux,xTot1
                  ?
               endif
               xFecAux:= aj_tarj->fecmov
               xtot1:= 0
            endif
            titGJBlue(@h,xFec1,xFec2)
            ? aj_tarj->fecmov,;
              aj_tarj->titular,;
              aj_tarj->(debe-haber)
            if aj_tarj->codint==9
               ?? " **** "
            endif
            xtot1+= aj_tarj->(debe-haber)
            xtot2+= aj_tarj->(debe-haber)
         endif
      endif
      aj_tarj->(dbSkip())
   enddo
   aj_tarj->(dbSetOrder(1))
   if !Empty(xFecAux)
      ?
      ? "Total dia",xFecAux,xTot1
      ?
      ? "Total gral         ",xTot2
   endif
   eject
   endprn()
enddo
restore Screen From Scr
Return

Function titGJBlue(h,xFec1,xFec2)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande("GASTOS FACIL CARD (LEGALES)")
   ?
   ? nNegrita("Periodo:"+dtoc(xFec1)+"-"+dtoc(xFec2)+"  Abogado:"+Abogado->nombre+"          Hoja:"+Str(h,3))
   ? nNegrita("Emisi¢n:"+dtoc(date()))
   ? "  Fecha   Titular        Importe"
   h++
endif
return

Function pasesTarj()
local scr:= saveScreen()
if !n_Login()
   Restore Screen From Scr
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Restore Screen From Scr
   Return
endif
xfec:= date()
nRecu(10,10,20,50)
@ 11,11 Say "Fecha pase:" Get xFec Valid !Empty(xFec)
Read
if lastkey()==27
   Restore Screen From Scr
   Return
endif
startprn(,1)
xjtotdia:= 0
cta_tarj->(dbSetOrder(4))
cta_tarj->(dbSeek(dtos(xfec),.f.))
while cta_Tarj->(!Eof() .and. fecalt==xfec)
   if cta_Tarj->codint==11
      //pase a extrajudicial
      xjtotdia+= cta_Tarj->(haber-debe)
   endif
   cta_Tarj->(dbSkip())
enddo
cta_tarj->(dbSetOrder(1))
xjjtotdia:= 0
aj_tarj->(dbSetOrder(2))
aj_tarj->(dbSeek(dtos(xfec)+str(1,2),.f.))
h:= 1
titpases(@h,xfec)
while aj_tarj->(!Eof() .and. fecmov==xfec .and. codint==1)
   titpases(@h,xfec)
   ? aj_tarj->titular,mae_cli->(cmpReturn(aj_tarj->titular,{|| nombre},1,.f.)),;
     str(aj_tarj->(debe-haber),12,2)
   caj_tarj->(dbSetOrder(1))
   if caj_Tarj->(dbSeek(aj_tarj->titular,.f.))
      if abs(aj_Tarj->(debe-haber)-caj_Tarj->deuda)>=0.01
         ?? " **** Error 1 ****"
      endif
   else
      ?? " **** Error 2 ****"
   endif
   xjjtotdia+=aj_tarj->(debe-haber)
   aj_tarj->(dbSkip())
enddo
aj_tarj->(dbSetOrder(1))
? "TOTAL DEL PASE A LEGALES:                        ",str(xjjtotdia,12,2)
if abs(xjtotdia-xjjtotdia)>=0.01
   ?? " ***** Error en total contra ctas corrientes *****"
endif
Eject
EndPrn()
Return

Function titpases(h,xfec)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nNegrita("Emisi¢n:"+dtoc(date())+"                 Hoja "+Str(h,3))
   ? "PASES A LEGALES DEL DIA: ",xFec
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "   DNI   NOMBRE                                     DEUDA INICIAL    "
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   h++
endif
return

Function LstCobrador()
local Scr:= SaveScreen(),xCobrador:= 0,xFec1:= xFec2:= date()
while .t.
   h:= 1
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" color nGetColor(6) get xfec1
   @ 7,6 Say "Fecha hasta:" color nGetColor(6) get xfec2
   @ 8,6 Say "Cobrador:" color nGetColor(6) Get xCobrador Picture "999" valid {|| xxx:= AyuCobrador(@xCobrador),Say(Cobrador->Nombre),xxx}
   Read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   infoCob->(dbSetOrder(2))
   infoCob->(dbSeek(dtos(xfec1),.t.))
   while infoCob->(!Eof() .and. fecCob<=xfec2)
      if infoCob->CodCob==xCobrador
         if h==1 .or. prow()>55
            if h>1
               eject
            endif
            ? "CLIENTES EN COBRADOR",COBRADOR->(CMPRETURN(XCOBRADOR,{|| NOMBRE},1,.F.))
            ?
            ? "FECHA",DATE(),"       PERIODO:",XFEC1,XFEC2,"     HOJA N§",Str(h,3)
            ?
            h++
         endif
         ? infoCob->fecCob,infoCob->titular
         mae_cli->(cmpReturn(infocob->titular,,1,.f.))
         ?? '',mae_cli->codigo,mae_cli->nombre
         if !empty(infoCob->porque)
            ? "      motivo:",infoCob->porque
         endif
         senInfo:= .f.
         if !empty(infoCob->Informe1)
            ? "      *",infoCob->Informe1
            seninfo:= .t.
         endif
         if !empty(infoCob->Informe2)
            ? "      *",infoCob->Informe2
            senInfo:= .t.
         endif
         if !empty(infoCob->Informe3)
            ? "      *",infoCob->Informe3
            senInfo:= .t.
         endif
         if senInfo
            ? "      *",infoCob->fecInfo
         endif
      endif
      infoCob->(dbSkip())
   endDo
   Eject
   EndPrn()
EndDo
Restore Screen From Scr
Return

**********************************
Function JPrnResu()
local xdni:= 0
While .t.
   xfechacierre:= ctod("")
   resdesde:= "  /  "
   reshasta:= "  /  "
   nRecu(5,5,10,70)
   @ 6,6 Say "DNI:" get xdni picture "99999999" valid AyuCli(@xdni)
   @ 7,6 Say "Resumen Desde:" get resdesde picture "99/99" valid !empty(ctod("01/"+resdesde))
   @ 8,6 Say "        Hasta:" get reshasta picture "99/99" valid !empty(ctod("01/"+reshasta))
   @ 9,6 Say " Fecha Cierre:" get xfechacierre
   Read
   if lastkey()==27
      exit
   endif
   if tarjetas->(cmpreturn(xdni,,2,.f.))
      if en_ajt(xdni,,tarjetas->ntarj)
         xDeuda:= 0
         xdDeuda:= 0
         fCierre:= ctod('')
         if !empty(caj_Tarj->fec2)
            fecjuicio:= caj_tarj->fec2
         else
            fecjuicio:= date()
         endif
         if !empty(xfechacierre)
            fecjuicio:= xfechacierre
         endif
         CalcuTarj(@fCierre,@xDeuda,fecjuicio,ctod("01/"+resdesde),ctod("01/"+reshasta),@xddeuda)
      else
         xDeuda:= 0
         xdDeuda:= 0
         fCierre:= ctod('')
         fecjuicio:= date()
         CalcuTarj(@fCierre,@xDeuda,fecjuicio,ctod("01/"+resdesde),ctod("01/"+reshasta),@xdDeuda)
      endif
   else
      Error("Cliente no tiene tarjetas","Verifique!!!")
   endif
EndDo
Return

Function CalcuTarj(fCierre,xDeuda,fecjuicio,resdesde,reshasta,xdDeuda)
// para calcular los pagos a cuenta
// y para calcular la fecha de cierre del ultimo mov. cupon o pago
local fultpagoe:=fultpago:= fultcupon:= xFec:= ctod(''),xDSaldo:= xSaldo:= 0,fv,fc,ccav:= .f.,aStru:= {},tmp,nArea,ca:= select()
   claus:= .f.
   sencl:= .f.
   aStru:={}
   aAdd(aStru,{"fecha","D",8,0})
   aAdd(aStru,{"codint","N",2,0})
   aAdd(aStru,{"debe","N",12,2})
   aAdd(aStru,{"haber","N",12,2})
   aAdd(aStru,{"saldo","N",12,2})
   aAdd(aStru,{"nrocupon","N",7,0})
   aAdd(aStru,{"cuota","N",2,0})
   aAdd(aStru,{"ncuota","N",2,0})
   aAdd(aStru,{"moneda","C",1,0})
   tmp:= GetNomDbfAux("cta")
   dbCreate(tmp,aStru)
   nUse(tmp,{},.f.,.t.)
   nArea:= select()
   index on dtos(fecha)+str(codint(codint),3)+str(nrocupon)+str(cuota) to (left(tmp,8))
   aj_tarj->(dbSeek(Str(tarjetas->titular),.f.))
   While aj_tarj->(!Eof() .and. titular==tarjetas->titular)
      if aj_tarj->codint==2
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with aj_tarj->fecmov
         replace (narea)->codint with 50
         replace (narea)->haber  with aj_tarj->haber
      endif
      aj_tarj->(dbSkip())
   EndDo
   cupones->(dbSetOrder(2))
   cup_item->(dbSetOrder(2))
   cta_tarj->(dbSeek(Str(tarjetas->titular),.f.))
   While cta_tarj->(!Eof() .and. titular==tarjetas->titular)
      do case
         case cta_tarj->codint==1
         case cta_tarj->codint==2
            (nArea)->(ndbAppend())
            replace (narea)->fecha  with cta_Tarj->fecalt
            replace (narea)->codint with 2
            replace (narea)->haber  with cta_tarj->haber
            replace (narea)->moneda with cta_tarj->moneda
         case cta_tarj->codint==11
            exit
         case cta_tarj->codint!=11
            (nArea)->(ndbAppend())
            replace (narea)->fecha  with cta_Tarj->fecalt
            replace (narea)->codint with cta_Tarj->codint
            replace (narea)->haber  with cta_tarj->haber
            replace (narea)->debe  with cta_tarj->debe
            replace (narea)->moneda with cta_tarj->moneda
      endcase
      cta_tarj->(dbSkip())
   EndDo
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(FecJuicio,.t.))
   ful:= cierres->feccierre
   cierres->(dbSetOrder(1))
   cupones->(dbSetOrder(2))
   cup_item->(dbSetOrder(3))
   cup_item->(dbSeek(str(tarjetas->titular),.f.))
   while cup_item->(!Eof() .and. titular==tarjetas->titular)
      cupones->(dbSeek(cup_item->nrocupon,.f.))
      if cierres->(dbSeek(cup_item->(str(ano)+str(mes)),.f.))
         cierres->(dbSkip(-1))
         fc:= cierres->feccierre
         if fc>min(ful,FecJuicio)
            fc:= min(ful,FecJuicio)
         endif
      else
         fc:= min(ful,FecJuicio)
      endif
      (nArea)->(ndbAppend())
      replace (narea)->fecha    with fc
      replace (narea)->codint   with 99
      replace (narea)->debe     with cupones->impCuota
      replace (narea)->nrocupon with cupones->nrocupon
      replace (narea)->cuota    with cup_item->cuota
      replace (narea)->ncuota   with cupones->cuotas
      replace (narea)->moneda   with cupones->moneda
      if cierres->feccierre < fecjuicio
         sencl:= .t.
      endif
      cup_item->(dbskip())
   endDo
   xsaldo:= 0
   xdsaldo:= 0
   fultliq:= ctod('')
   //busco ultima liquidacion
   select (narea)
   go top
   while !eof()
      if str(codint)$"^ 3^ 4^ 5^ 7^"
         if fecha>fultliq
            fultliq:= fecha
         endif
      endif
      skip
   endDo
   go top
   while !eof() .and. fecha<=fultliq
      if moneda=="D"
         xdsaldo+= debe-haber
      else
         xsaldo+= debe-haber
      endif
      skip
   endDo
   ///// en este punto xsaldo tiene el saldo del ultimo resumen que sale por sistema de Cart.Activa
   ///// ahora tengo que incorporar los resumenes hasta el pase a judiciales
   fliq:= fultliq
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(fliq,.f.))
   cierres->(dbSkip())
   While cierres->(!Eof() .and. feccierre<ful)
      // sumar intereses, sellados
      dfeccierre:= min(cierres->feccierre,FecJuicio)
      cierres->(dbSkip(-1))
      if cierres->(!bof())
         xCierreAnt:= cierres->FECCIERRE
         xVencAnt:=   cierres->FECVENC
         cierres->(dbSkip())
         if cierres->FECCIERRE > fecjuicio
            xvenctope:=  xVencAnt
         else
            xvenctope:=  xVencAnt+1
         endif
      else
         xCierreAnt:= ctod('')
         xVencAnt:=   ctod('')
         xvenctope:=  ctod('')
      endif
      xPagosAnt:= 0
      xSald_ant:= xSaldo
      xIntCob:= 0
      xOtrosGastos:= 0
      xDescuTarj:= 0
      xAjuste:= 0
      xCompras:= 0
      xInter:= 0
      xdPagosAnt:= 0
      xdSald_ant:= xdSaldo
      xdIntCob:= 0
      xdCompras:= 0
      xdInter:= 0
      Select (nArea)
      dbSeek(dtos(xCierreAnt+1),.t.)
      fultpago:= xCierreAnt
      aDat:= {}
      While (nArea)->(!Eof() .and. fecha<=dFecCierre)
         do case
            case codint==2 .or. codint==10 .or. codint==50 //pagos
               Inter:= 0
               dInter:= 0
               if (fecha>xVencAnt .and. (Round(xSaldo,2)>0 .or. Round(xdSaldo,2)>0)) .and. (xVencAnt<xvenctope)
                  xdias:= fecha-fUltPago
                  if xSaldo>0
                     Inter:=Round(xSaldo*(getTasaTar(fecha)/30*xDias),2)
                     xSaldo+=Inter
                  endif
                  if xdSaldo>0
                     dInter:=Round(xdSaldo*(getTasaTar(fecha)/30*xDias),2)
                     xdSaldo+=dInter
                  endif
                  fUltPago:= Fecha
                  xInter+= Inter
                  xDInter+= dInter
               endif
               if Moneda=="D"
                  xDSaldo-= Round(Haber-Debe,2)
               else
                  xSaldo-= Round(Haber-Debe,2)
               endif
               if Inter<>0
                  aAdd(aDat,{fecha,Inter,6,"P"})
               EndIf
               if dInter<>0
                  aAdd(aDat,{fecha,dInter,6,"D"})
               EndIf
            case CodInt==8 //gastos
               xOtrosGastos+=Round(Debe-Haber,2)
               xSaldo+= Round(Debe-Haber,2)
            case codint==99
               if moneda=="D"
                  xDCompras+= Round(Debe-Haber,2)
                  xDSaldo+= Round(Debe-Haber,2)
               else
                  xCompras+= Round(Debe-Haber,2)
                  xSaldo+= Round(Debe-Haber,2)
               endif
            OtherWise
               if moneda=="D"
                  xSaldo+= Round(Debe-Haber,2)
               else
                  xDSaldo+= Round(Debe-Haber,2)
               endif
         endcase
         Skip
      EndDo
      Inter:= 0
      dInter:= 0
      if ((Round(xSaldo,2)>0 .or. Round(xdSaldo,2)>0)  .and. xVencAnt<=date()) .and. (xVencAnt<xvenctope)
         xdias:= min(dFecCierre,date())-fUltPago
         if xSaldo>0
            Inter:= Round(xSaldo*(getTasaTar(min(dFecCierre,date()))/30*xdias),2)
            xInter+= Inter
            xSaldo+= Inter
         endif
         if xdSaldo>0
            dInter:= Round(xdSaldo*(getTasaTar(min(dFecCierre,date()))/30*xdias),2)
            xdInter+= dInter
            xdSaldo+= dInter
         endif
      endif
      if dFecCierre < fecjuicio
         hSellados:= Round((xCompras+xInter+xOtrosGastos)*param->sellado,2)
         hdSellados:= Round((xdCompras+xdInter)*param->sellado,2)
      else
         hSellados:= 0
         hdSellados:= 0
      endif
      xSaldo+= hSellados
      xdSaldo+= hdSellados
      //agregar los datos en la cuenta corriente
      For I:= 1 to len(aDat)
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with aDat[i,1]
         replace (narea)->codint with aDat[i,3]
         replace (narea)->debe   with aDat[i,2]
         replace (narea)->moneda with aDat[i,4]
      EndFor
      if hSellados<>0
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with dFecCierre
         replace (narea)->codint with 3
         replace (narea)->debe   with hSellados
         replace (narea)->moneda with "P"
      endif
      if Inter<>0
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with dFecCierre
         replace (narea)->codint with 7
         replace (narea)->debe   with Inter
         replace (narea)->moneda with "P"
      endif
      if hdSellados<>0
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with dFecCierre
         replace (narea)->codint with 3
         replace (narea)->debe   with hdSellados
         replace (narea)->moneda with "D"
      endif
      if dInter<>0
         (nArea)->(ndbAppend())
         replace (narea)->fecha  with dFecCierre
         replace (narea)->codint with 7
         replace (narea)->debe   with dInter
         replace (narea)->moneda with "D"
      endif
      cierres->(dbSkip())
   EndDo
   //busco ultimo pago
   //ultimo cupon
   fultpago:= ctod('')
   fultcupon:= ctod('')
   fultliq:= ctod('')
   Select (nArea)
   dbgoTop()
   While !Eof()
      if codint==99
         //compras
         fultcupon:= fecha
      endif
      if codint==2 .or. codint==50 .or. codint==10
         fultpago:= fecha
      endif
      if str(codint)$"^ 3^ 4^ 5^ 7^"
         fultliq:= fecha
      endif
      dbskip()
   EndDo
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(FecJuicio,.t.))
   cierres->(dbSkip(-1))
   ultres:= cierres->fecCierre
   if fultcupon==ctod('31/12/99')
      //significa que hay cupones que no entraron aun
      //incorporar estos cupones en la ultima liquidacion
      fultop:= ctod('31/12/99')
   else
      cierres->(dbSetOrder(2))
      cierres->(dbSeek(fultcupon+1,.t.))
      fultcupon:= cierres->feccierre
      fultop:= max(fultcupon,fultpago)
      cierres->(dbSeek(fultop,.t.))
      cierres->(dbSkip(2))
      if ultres>cierres->fecCierre
         ultres:= cierres->fecCierre
      else
         ultres:= FecJuicio
      endif
      fultop:= ultRes
   endif
   xSaldo:= 0
   xDSaldo:= 0
   Select (nArea)
   dbgoTop()
   While !Eof() .and. fecha<=fultop
      if moneda=="D"
         xdSaldo+= debe-haber
      else
         xSaldo+= debe-haber
      endif
      dbskip()
   EndDo
   fCierre:= ultres
   xDeuda:= xSaldo
   xdDeuda:= xDSaldo
   //startPrint(,1)
   startprn(,1)
   (nArea)->(dbGoTop())
   h:= 1
   xultsaldo:= 0
   xdultsaldo:= 0
   xxxsaldo:= 0
   xxxdSaldo:= 0
   ppp:= .t.
   qqq:= .t.
   pvez:= .t.
   while (nArea)->(!Eof())
      if filtro(fecha,resdesde,reshasta)
         if pvez
            cierres->(dbSetOrder(2))
            ffff:= (nArea)->fecha
            cierres->(dbSeek(ffff,.t.))
            ffff:= cierres->fecCierre
            pvez:= .f.
         endif
         if (narea)->fecha>ffff
            ppp2:= .f.
            ffff:= (nArea)->fecha
            cierres->(dbSeek(ffff,.t.))
            ffff:= cierres->fecCierre
            if cierres->fecCierre < fecjuicio
               qqq:= .f.
               ?? "",str(xxxsaldo,10,2),str(xxxdsaldo,10,2)
               ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
            endif
            xTituRes(@h,.t.,xxxsaldo,cierres->fecvenc,fecjuicio,cierres->feccierre,xxxdsaldo)
         endif
         if (narea)->fecha>fultop .and. ppp
            qqq:= .f.
            ?? "",str(xxxsaldo,10,2),str(xxxdsaldo,10,2)
            ? "ÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ"
            ppp:= .f.
            exit
         endif
         qqq:= .t.
         xTituRes(@h,.f.,xxxsaldo,cierres->fecvenc,fecjuicio,cierres->feccierre,xxxdsaldo)
         if (narea)->moneda=="D"
            xxxdsaldo+= (narea)->(debe-haber)
         else
            xxxsaldo+= (narea)->(debe-haber)
         endif
         xultsaldo:= xxxsaldo
         xdultsaldo:= xxxdsaldo
         if claus
            if (narea)->codint==99 .or. (narea)->codint==3
               //cupones o sellados
               if (narea)->debe-(narea)->haber <> 0
                  if sencl
                     sencl:= .f.
                     ? nNegrita("     CUOTAS VENCIDAS POR APLICAR CLAUSULA NUMERO DECIMOTERCERA")
                  endif
                  if (narea)->moneda=="D"
                     ? Space(8),DescCodint((narea)->codint,narea),"        U$S",str((narea)->debe-(narea)->haber,12,2)
                  else
                     ? Space(8),DescCodint((narea)->codint,narea),str((narea)->debe-(narea)->haber,12,2)
                  endif
               endif
            else
               if (narea)->debe-(narea)->haber <> 0
                  if (narea)->moneda=="D"
                     ? (narea)->fecha,DescCodint((narea)->codint,narea),"        U$S",str((narea)->debe-(narea)->haber,12,2)
                  else
                     ? (narea)->fecha,DescCodint((narea)->codint,narea),str((narea)->debe-(narea)->haber,12,2)
                  endif
               endif
            endif
         else
            if (narea)->debe-(narea)->haber <> 0
               if (narea)->moneda=="D"
                  ? (narea)->fecha,DescCodint((narea)->codint,narea),"        U$S",str((narea)->debe-(narea)->haber,12,2)
               else
                  ? (narea)->fecha,DescCodint((narea)->codint,narea),str((narea)->debe-(narea)->haber,12,2)
               endif
            endif
         endif
      else
         if (narea)->moneda=="D"
            xxxdsaldo+= (narea)->(debe-haber)
         else
            xxxsaldo+= (narea)->(debe-haber)
         endif
      endif
      (nArea)->(dbSkip())
   endDo
   if qqq
      ?? "",str(xultsaldo,10,2),str(xdultsaldo,10,2)
   endif
   eject
   //endprint()
   endprn()
   (nArea)->(nUse())
   fErase(tmp)
   fErase(left(tmp,8)+'.ntx')
   select (ca)
Return

Function getTasaTar(fecha)
if fecha==nil
   rta:= param->tasa_tar
else
   if fecha<ctod('21/05/97')
      rta:= 0.10
   else
      rta:= param->tasa_tar
   endif
endif
Return rta

Function xTituRes(h,forzado,xsaldo,xvenc,xfecjuicio,xfeccierre,xdsaldo)
if h==1 .or. prow()>50 .or. forzado
   if xfeccierre < xfecjuicio
      if h>1 .or. forzado
         eject
      endif
      ?
      ?
      ? nExpande("Facil S.A."),nComprime("                                       Av. Olmos 20 2§ Subsuelo Local A,B y C - Cordoba - Argentina")
      ? Space(30),                                                nComprime("          Tel.: (0351)4218991 - Email: facil@powernet.net.ar")
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? nNegrita("Pr‚stamos personales")
      ?
      ?
      mae_cli->(cmpReturn(tarjetas->titular,,1,.f.))
      ? "CLIENTE:",mae_cli->nombre
      ?? "  VENCIMIENTO:",xvenc
      ? "DNI....:",tarjetas->titular
      ? "TARJETA:",tarjetas->ntarj
      ? "DOMICILIO:",mae_cli->domicilio
      ? "BARRIO   :",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
      ? "LOCALIDAD:",mae_cli->localidad
      ? "C.POSTAL :",mae_cli->codpost
      ?
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? "  FECHA    DESCRIPCION              IMPORTE        SALDO              "
      ? "                                                       $       U$S    "
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? "          SALDO ANTERIOR                     ",str(xsaldo,10,2),str(xdsaldo,10,2)
      h++
   else
      claus:= .t.
   endif
endif
Return

Function Filtro(fec,desde,hasta)
   Local ok:= .f.
   cierres->(dbSetOrder(2))
   cierres->(dbSeek(fec,.t.))
   ok:= rangos(cierres->(atod({01,mes,ano})),desde,hasta)
   Return ok

Function codint(x)
local rta
do case
   case x==3
      rta:= 200
   case x==4
      rta:= 100
   otherwise
      rta:= x
endCase
Return rta

Function DescCodint(x,narea)
rta:= space(20)
do case
   case x==50
      rta:= "Pago en Legales"
   case x==99
      rta:= "Cupon "+Str((nArea)->nrocupon)+"("+AllTrim(Str((nArea)->cuota))+"/"+AllTrim(Str((nArea)->ncuota))+")"
   case x==10
      rta:= "Rec.Gastos"
   case x==2
      rta:= "Pago en C.A."
   case x==9
      rta:= "Saldo Inicial"
   case x==3
      rta:= "Sellados"
   case x==4
      rta:= "Exceso"
   case x==5
      rta:= "Int. Punitorios"
   case x==7
      rta:= "Int. Punitorios"
   case x==6
      rta:= "Int. Punitorios"
   case x==8
      rta:= "Gastos"
endCase
Return PadR(rta,20,'.')

