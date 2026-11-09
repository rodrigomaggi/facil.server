#include "print.ch"
#include "inkey.ch"

Procedure AgendaCht()
   local xFecha:= mydate()
   local aCheques:= {}
   aStatus:= {"CART","TRAN","EGRE","DEV.","REC.","ABO.","RE.A"}
   while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha:" Get xFecha
   read
   if lastkey()==27
      exit
   endif
   aCheques:= {}
   startprn(,1)
   //setorientation(1)
   //tengo q ver todos los cheques q vencen en esta fecha
   //y q paso con ellos
   //si los pase de fecha
   //tengo q verlos tambien en la otra fecha
   //y tengo q ver el estado actual
   //
   h:= 1
   titagenda(@h,xfecha)
   audich->(dbsetorder(4))       
   cheq_ter->(dbsetorder(3))
   cheq_ter->(dbseek(dtos(xfecha),.f.))
   while cheq_ter->(!eof() .and. vtocheque==xfecha)
      //ver el estado del cheque
      //y mostrarlo
      //el cheque
      //y mostrarlo
      //if !audich->(dbseek(dtos(xfecha)+cheq_ter->nrocheque,.f.))
      //? cheq_ter->nrocheque
      //titagenda(@h,xfecha)
      //estadocht(cheq_ter->nrocheque)
      //endif
      audich->(dbseek(dtos(xfecha)+cheq_ter->nrocheque,.f.))
      aAdd(aCheques,{cheq_ter->nrocheque,audich->vto,ctod(""),cheq_ter->importe_ch})
      cheq_ter->(dbskip())
   enddo
   audich->(dbsetorder(4))
   if audich->(dbseek(dtos(xfecha),.f.))
      while audich->(!eof() .and. vtonue==xfecha)
         xpos:= ascan(aCheques,{|x| x[1]==audich->nrocheque})
         if xpos==0
            cheq_ter->(dbSetOrder(2))
            if cheq_ter->(dbSeek(audich->nrocheque,.f.))
               aAdd(aCheques,{cheq_ter->nrocheque,audich->vto,ctod(""),cheq_ter->importe_ch})
            endif
         endif
         audich->(dbskip())
      enddo
   endif
   audich->(dbsetorder(3))
   if audich->(dbseek(dtos(xfecha),.f.))
      while audich->(!eof() .and. vto==xfecha)
         //? audich->nrocheque,audich->vtonue
         //titagenda(@h,xfecha)
         //estadocht(audich->nrocheque)
         xpos:= ascan(aCheques,{|x| x[1]==audich->nrocheque})
         if xpos==0
            cheq_ter->(dbSetOrder(2))
            if cheq_ter->(dbSeek(audich->nrocheque,.f.))
               aAdd(aCheques,{cheq_ter->nrocheque,ctod(""),audich->vtonue,cheq_ter->importe_ch})
            endif
         else
            aCheques[xpos,3]:= audich->vtonue
         endif
         audich->(dbskip())
      enddo
   endif
   acheques:= aSort(aCheques,,,{|x,y| x[4]<y[4]})
   for ch:= 1 to len(aCheques)
   titagenda(@h,xfecha)
   estadocht(aCheques[ch,1],aCheques[ch,2],aCheques[ch,3])
   endfor
   eject
   endprn()
   enddo
Return

Procedure titagenda(h,xfecha)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "AGENDA DE CHEQUES DEL DIA:",xfecha,"           HOJA:",str(h++,5)
      ? "-----------------------------------------------------------------------------------"
      setcomp(.t.)
      ? "Cheque     Banco      Factura         Vto       Importe Est. Cta.  Egreso    Op.  Librador      Viene de Pasado a  Recup.    Op."
      setcomp(.f.)
      ? "-----------------------------------------------------------------------------------"
   endif   


Function estadocht(xch,f1,f2)
   Local cCh:= Space(10)
   local xop
   local rn:= 0
   local or:= 0
   FACIL:= "/datos/sistema/facil/"
   nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
   cCh:= xCh
   rn:= cheq_ter->(recno())
   or:= cheq_ter->(indexord())
   cheq_ter->(dbSetOrder(2))
   cheq_ter->(dbSeek(cCh,.f.))
   xop:= 0
   setcomp(.t.)
   ? cCh
   cheq_ter->(dbSetOrder(2))
   if cheq_ter->(dbSeek(cCh,.f.))
      xop:= cheq_ter->nro_op
      ?? "",left(bancos->(cmpreturn(cheq_ter->CodBanco,{|| denombanco},1,.f.)),10)
      ?? "",cheq_ter->nrofactura
      ?? "",cheq_ter->VTOCHEQUE
      ?? " $",cheq_ter->importe_ch
      chts:= chtstatus()
      ?? "",aStatus[chts]
      ?? "",cheq_ter->depos_cta
      ?? "",cheq_ter->egreso_che
      //      if left(cheq_ter->depos_cta,1)<>"8" .and. cheq_ter->nro_op<>0
      if cheq_ter->nro_op<>0
         ?? "",cheq_ter->nro_op
      else
         ?? "",space(5)
      endif
      chCli()
      ?? "",left(fcli->nombre,13)
      if !empty(f1)
         ?? "",F1
      else
         ?? "",space(8)
      endif
      if !empty(f2)
         ?? "",F2
      else
         ?? "",space(8)
      endif         
      if chts==5
         ?? "",cheq_ter->dev_fecout,cheq_ter->dev_nroop
      else
         ?? "",space(8),space(5)
      endif
   endif
   setcomp(.f.)
   cheq_ter->(dbgoto(rn))
   cheq_ter->(dbsetorder(or))
   fcli->(nuse())
Return


Procedure ControlPPC()
   startprn()
   mae_oper->(dbseek("PPC",.f.))
   select mae_cred
   dbsetorder(3)
   dbseek("PPC",.f.)
   while !eof() .and. codop=="PPC"
      if cuotadeu>0
         //auxidescu:= round((mae_cred->impcuota*(mae_oper->descpunt/100)),2)
         auxidescu:= round((mae_cred->impcuota*(mae_cred->descpunt/100)),0)
         xSaldo:= mae_cred->impcuota
         xcta:= cuotas-cuotadeu+1
         cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+str(xcta,2),.f.))
         xupago:= ctod('')
         while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
            xSaldo+= cta_cte->(debe-haber)
            xupago:= cta_cte->fecalt
            cta_Cte->(dbSkip())
         endDo
         if rangos(xSaldo,auxidescu-5,auxidescu+5) .and. fstday(xupago)==fstday(vencimcuot(xcta))
            ? mae_cred->nrocred,xsaldo,auxidescu,xupago,vencimcuot(xcta)
         endif
      endif
      dbskip()
   enddo
   endprn()
return

//**********************************
Procedure LstVtoContr()
   Local scr:= saveScreen()
   while .t.
   xfec1:= fstday(mydate())
   xfec2:= lstday(mydate())
   nRecu(5,5,10,70)
   @ 6,6 Say "Vencimiento desde:" get xfec1 valid !empty(xfec1)
   @ 7,6 Say "            hasta:" get xfec2 valid xfec2 >= xfec1
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   h:= 1
   aRec:= {}
   perscont->(dbSetOrder(2))
   perscont->(dbseek(dtos(xfec1),.t.))
   while perscont->(!eof() .and. venc<=xfec2)
      xpos:= ascan(aRec,perscont->dni)
      if xpos==0
         aAdd(aRec,perscont->dni)
      endif
      perscont->(dbSkip())
   enddo
   perscont->(dbSetOrder(1))
   for r:= 1 to len(aRec)
   xvto:= getVencCont(aRec[r])
   if xvto >= xfec1 .and. xvto <= xfec2
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? "Vtos. de contratos de trabajo",xfec1,xfec2," Fecha:",mydate()," N§",Str(h++,3)
         ? replicate("-",80)
      endif
      ? str(aRec[r],8),getnomcli(aRec[r]),xvto
   endif
   endfor
   eject
   endprn()
   enddo
   restore Screen From scr
Return

//**********************************
// Estadisticas de como nos conocio
//
Procedure EstConocio()
   Local scr:= saveScreen()
   Local aKnow:= {{"TV      ",1},;
      {"DIARIO  ",2},;
      {"DIA.BOL.",11},;
      {"RADIO   ",3},;
      {"CARTA   ",4},;
      {"AMIGO   ",5},;
      {"PROMOTOR",6},;
      {"INTERNET",7},;
      {"VIDRIERA",8},;
      {"COMERCIO",10},;
      {"OTROS   ",9}}
   xfec1:= xfec2:= mydate()
   while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha Desde" Get xfec1
   @ 7,6 Say "      Hasta" Get xfec2
   read
   if lastkey()==27
      exit
   endif
   aDatos:= {}
   Select mae_cli
   dbsetOrder(0)
   set filter to alta>=xfec1 .and. alta<=xfec2 .and. conocio<>0
   dbgotop()
   while !eof()
      xpos:= aScan(aDatos,{|x| x[1]==fstday(alta) .and. x[2]==conocio})
      if xpos==0
         aAdd(aDatos,{fstday(alta),conocio,1})
      else
         aDatos[xpos,3]++
      endif
      dbSkip()
   enddo
   set filter to
   dbsetorder(1)
   aDatos:= aSort(aDatos,,,{|x,y| dtos(x[1])+str(x[2],3) < dtos(y[1])+str(y[2],3)})
   StartPrn(,1)
   ? "Informe sobre como nos contactaron por primera vez nuestros clientes"
   ? "Periodo Solicitado:",xfec1,xfec2,"              Fecha:",mydate()
   ?
   SetComp(.t.)
   ? "Periodo: "
   For xpos:= 1 to len(aKnow)
   npos:= aScan(aKnow,{|x| x[2]==xpos})
   ?? padl(alltrim(aKnow[npos,1]),8)+" "
   EndFor
   aTotal:= Afill(Array(len(aKnow)),0)
   xper:= fstday(xfec1)
   While xper<=fstday(xfec2)
   ? left(cmonth(xper),3)+"/"+str(year(xper),4),""
   For nConocio:= 1 to len(aKnow)
   dpos:= aScan(aDatos,{|x| x[1]==xper .and. x[2]==nConocio})
   if dpos==0
      ?? Str(0,8,0),""
   else
      ?? Str(aDatos[dpos,3],8,0),""
      aTotal[nconocio]+= aDatos[dpos,3]
   endif
   EndFor
   xper:= lstday(xper)+1
   EndDo
   ? "Total:   "
   For nConocio:= 1 to len(aKnow)
   ?? Str(aTotal[nConocio],8,0),""
   EndFor
   SetComp(.f.)
   Eject
   EndPrn()
   enddo
   Restore Screen From Scr
Return


//*********************************
// listado de morosos de creditos
//
Function LisMoraCred()
   local scr:= saveScreen(),h
   local btarj:= {|| !PROPIO$NOPROPIO}
   if !n_Login()
      Return
   endif
   While .t.
   xabog:= nil
   h:= 1
   xIncob:= "T"
   xCod:= "   "
   xModo:= " "
   xMora:= 0
   xMora1:= 0
   xMora2:= 0
   xMonto1:= xMonto2:= 0
   xEmpre:= -1
   xmendesde:= mydate()
   xmensa:= "T"
   xCP:= "N"
   xTel:= "S"
   aEmpresa:= {}
   paraque:= space(50)
   nRecu(10,10,22,70)
   @ 11,11 Say "[F]acil,[E]xtra.Jud,[L]egales,[A]mbos:" get xModo Valid xModo$"FLAE" Picture "!"
   @ 12,11 Say "Mora desde:" Get xMora1 Picture "9999" valid xMora1>=0
   @ 12,40 Say "hasta:" Get xMora2 Picture "9999" valid xMora2>=xMora1
   @ 13,11 Say "Codigo:" Get xCod Picture "@!"
   @ 14,11 Say "Empresa (-1 continuar)" Get xEmpre Picture "99999" valid xempresa(@xEmpre,aEmpresa)
   @ 15,11 Say "Incobrables [SNT]:" Get xIncob Picture "!" valid xIncob$"SNT" when xModo$"ELA"
   @ 16,11 Say "Monto de Cuota Desde:" Get xMonto1 Picture "9999999.99" Valid xMonto1>=0
   @ 17,11 Say "               Hasta:" Get xMonto2 Picture "9999999.99" Valid xMonto2>=xMonto1 When xMonto1>0
   @ 18,11 Say "mensajes/promesas (SNT):" Get xmensa Picture "!" valid xmensa$"SNT"
   @ 19,11 Say "            desde:" Get xmendesde when xmensa<>"T"
   if Autorizado("EXTRASUP")
      @ 20,11 Say "Para Control de Pagares?" Get xCP valid xCP$"SN" Picture "!"
   endif
   @ 21,11 Say "Para que es el listado" Get paraque Picture "@!" valid !empty(paraque) when xCP<>"S"
   @ 22,11 Say "Imprime Telefonos?" Get xTel Picture "!" valid xTel$"SN"
   Read
   if lastKey()==27
      exit
   endif
   if xCP=="S"
      xIncob:= "N" //si es para sellar pagare no incluir los incobrables
   endif
   aRegistros:= {}
   StartPrn(,1)
   idp:= addproceso("LIST. CREDITOS MORA.",;
      mif(xModo,{{"F","ACTIVOS"},{"E","EXTRAJUDICIAL"},{"L","LEGALES"},{"A",""}})+;
      "-MORA:"+str(xMora1,4)+"-"+str(xMora2,4)+;
      "-"+alltrim(xCod)+;
      "-EMP:"+str(xEmpre,5)+;
      "-"+mif(xIncob,{{"S","INCOBRALBES"},{"N","NO INCOB."},{"T",""}})+;
      "-M.CUOTA:"+str(xMonto1,10,2)+"-"+str(xMonto2,10,2)+;
      "-"+mif(xmensa,{{"S","CON MENSAJES DESDE "+dtoc(xmendesde)},{"N","SIN MENSAJES DESDE "+dtoc(xmendesde)},{"T",""}})+;
      "-"+if(xCP=="S","PARA CONTROL DE PAGARES","")+;
      "-"+if(prdev(),"POR PANTALLA","POR IMPRESORA"),paraque)
   xp:= procesos->(recno())
   cta_cte->(dbSetOrder(1))
   aStru:= {}
   aAdd(aStru,{"codop"  ,"C", 3,0})
   aAdd(aStru,{"nrocred","N",10,0})
   aAdd(aStru,{"dni"    ,"N", 8,0})
   aAdd(aStru,{"abogado","N", 3,0})
   aAdd(aStru,{"mora"   ,"N", 5,0})
   aAdd(aStru,{"saldo"  ,"N",10,2})
   aAdd(aStru,{"fec2"   ,"D", 8,0})
   aAdd(aStru,{"fec3"   ,"D", 8,0})
   aAdd(aStru,{"cancela","D", 8,0})
   aAdd(aStru,{"fultpag","D", 8,0})
   aAdd(aStru,{"monto"  ,"N",10,2})
   tmp:= getnomdbfaux("crm")
   dbCreate(tmp,aStru)
   nUse(tmp,{},.f.)
   nArea:= Select()
   index on str(abogado)+Str(mora)+codop+str(nrocred) to (left(tmp,8))
   mae_Cred->(dbSetOrder(3))
   if !Empty(xCod)
      mae_Cred->(dbSeek(xCod,.f.))
      xblo:= {|| mae_cred->(!Eof() .and. codop==xCod)}
   else
      mae_Cred->(dbGoTop())
      xblo:= {|| mae_cred->(!Eof())}
   endif
   if len(aEmpresa)>0
      eBlo:= {|| aScan(aEmpresa,mae_cred->emprecod)>0 .or. aScan(aEmpresa,mae_cred->empregar)>0}
   else
      eBlo:= {|| .t.}
   endif
   if xMonto1>0
      mBlo:= {|| mae_cred->impcuota>=xmonto1 .and. mae_cred->impcuota<=xmonto2}
   else
      mBlo:= {|| .t.}
   endif
   While Eval(xblo)
      if mae_cred->(eval(btarj))
         if xCP=="S"
            xxxok:= ctrlpag->(!dbseek(mae_cred->(codop+str(nrocred)),.f.))
         else
            xxxok:= .t.
         endif
         if xxxok
            xmensaok:= .t.
            if xmensa$"SN"
               xtienemens:= .f.
               xtienepago:= .f.
               mensajes->(dbSetOrder(1))
               mensajes->(dbSeek(str(mae_cred->codsolic,8)+dtos(xmendesde),.t.))
               if mensajes->codigo==mae_cred->codsolic
                  //tiene mensaje
                  xtienemens:= .t.
               else
                  //ver promesa
                  promesas->(dbSetOrder(1))
                  if promesas->(dbSeek(Str(mae_cred->codsolic,8),.f.))
                     while promesas->(!eof() .and. codigo==mae_cred->codsolic)
                        if promesas->fecha >= xmendesde
                           xtienemens:= .t.
                           exit
                        endif
                        promesas->(dbSkip())
                     enddo
                  endif
               endif
               if xmensa=="N" .and. !xtienemens
                  //veo si tiene pagos registrados en el mes
                  cta_cte->(dbSeek(mae_cred->(codop+str(nrocred+1,10)),.t.))
                  cta_cte->(dbSkip(-1))
                  while cta_cte->(!Bof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                     if cta_cte->codint==2
                        if cta_cte->fecalt >= xmendesde
                           xtienepago:= .t.
                        endif
                        exit
                     endif
                     cta_Cte->(dbSkip(-1))
                  endDo
                  if !xtienepago
                     //ver tambien la tarjeta
                     cta_tarj->(dbSetOrder(1))
                     cta_tarj->(dbSeek(str(mae_cred->codsolic,8)+dtos(xmendesde),.t.))
                     while cta_tarj->(!Eof() .and. titular==mae_Cred->codsolic)
                        if cta_tarj->codint==2
                           xtienepago:= .t.
                           exit
                        endif
                        cta_tarj->(dbSkip())
                     endDo
                     //
                     if !xtienepago
                        aj_tarj->(dbSetOrder(1))
                        aj_tarj->(dbSeek(str(mae_cred->codsolic,8)+dtos(xmendesde),.t.))
                        while aj_tarj->(!Eof() .and. titular==mae_Cred->codsolic)
                           if aj_tarj->codint==2
                              xtienepago:= .t.
                              exit
                           endif
                           aj_tarj->(dbSkip())
                        enddo
                     endif
                  endif
               endif
               if xmensa=="S"
                  xmensaok:= xtienemens
               else
                  xmensaok:= !xtienemens .and. !xtienepago
               endif
            endif
            if xmensaok .and. Eval(mBlo) .and. Eval(eblo)
               nMora:= GetMora()
               judi:= En_ajc(mae_cred->codop,mae_cred->nrocred)
               ok:= .t.
               if judi .and. xIncob$"SN"
                  if empty(caj_cred->fec3)
                     ok:= xIncob=="N"
                  else
                     ok:= xIncob=="S"
                  endif
               endif
               if ok
                  ok:= .f.
                  do case
                     case xModo=="A"
                        ok:= .t.
                     case xModo=="F"
                        ok:= !judi
                        otherwise
                        if judi
                           if xModo=="L"
                              ok:= !(str(caj_Cred->abogado,1)$"045")
                           else
                              ok:= str(caj_Cred->abogado,1)$"045"
                           endif
                        endif
                  endCase
               endif
               if ok .and. nMora>=xMora1 .and. nMora<=xMora2
                  cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                  xSaldo:= 0
                  xpago:= 0
                  xfultpag:= ctod('')
                  while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                     if cta_cte->codint==2
                        if cta_cte->fecalt>xfultpag
                           xpago:= cta_cte->(haber-debe)
                           xfultpag:= cta_cte->fecalt
                        else
                           if cta_cte->fecalt==xfultpag
                              xpago+= cta_cte->(haber-debe)
                           endif
                        endif
                     endif
                     xSaldo+= cta_cte->(debe-haber)
                     cta_Cte->(dbSkip())
                  endDo
                  if abs(xSaldo)>=0.01
                     aAdd(aRegistros,mae_cred->(recno()))
                     (nArea)->(dbAppend())
                     replace (nArea)->codop with mae_cred->codop
                     replace (nArea)->nrocred with mae_cred->nrocred
                     replace (nArea)->dni with mae_cred->codsolic
                     replace (nArea)->mora with nMora
                     replace (nArea)->monto with xPago
                     replace (nArea)->fultpag with xfultpag
                     if xModo$"ALE" .and. judi
                        if caj_cred->abogado==0
                           replace (nArea)->abogado with 4
                        else
                           replace (nArea)->abogado with caj_cred->abogado
                        endif
                        replace (nArea)->fec2    with caj_cred->fec2
                        replace (nArea)->fec3    with caj_cred->fec3
                        replace (nArea)->cancela with caj_cred->cancela
                     endif
                     replace (nArea)->saldo with xSaldo
                     if xCP=="S"
                        if nMora>=3 .and. empty((nArea)->fec3) //los incobrables no los marco
                           ctrlpag->(ndbappend())
                           ctrlpag->codop:= mae_cred->codop
                           ctrlpag->nrocred:= mae_cred->nrocred
                           ctrlpag->fecha:= mydate()
                           ctrlpag->mora:= nMora
                           ctrlpag->userid:= n_userid()
                        endif
                     endif
                  endif
               endif
            endif
         endif 
      endif
      mae_Cred->(dbSkip())
      work()
   endDo
   tmpdni:= getnomdbfaux("crd",".ntx")
   select (nArea)
   index on str(dni)+Str(mora)+codop+str(nrocred) to (tmpdni)
   (nArea)->(dbGoTop())
   while (nArea)->(!eof())
      xdni:= (narea)->dni
      xrecmora:= (nArea)->(recno())
      xmaxmora:= (nArea)->mora
      xrecini:= (nArea)->(recno())
      while (nArea)->(!eof() .and. dni==xdni)
         if (nArea)->mora>xmaxmora
            xmaxmora:= (nArea)->mora
            xrecmora:= (nArea)->(recno())
         endif
         (nArea)->(dbskip())
      enddo
      (nArea)->(dbgoto(xrecini))
      while (nArea)->(!eof() .and. dni==xdni)
         if (nArea)->(recno())<>xrecmora
            (nArea)->mora:= xmaxmora
         endif
         (nArea)->(dbskip())
      enddo
   enddo
   close index
   index on str(abogado)+Str(mora)+str(dni)+codop+str(nrocred) to (left(tmp,8))
   (nArea)->(dbGoTop())
   pv:= .t.
   xMora:= -1
   xAbogado:= -1
   mTotal:= aTotal:= gTotal:= 0
   miTotal:= aiTotal:= giTotal:= 0
   While (nArea)->(!Eof())
      if xAbogado!=(nArea)->abogado .and. xModo$"ALE"
         if !pv
            ? "TOTAL MORA...:",Str(mTotal,15,2) ,"INCOBRABLE:",Str(miTotal,15,2)
         endif
         if !pv
            ? "TOTAL ABOGADO:",Str(aTotal,15,2) ,"INCOBRABLE:",Str(aiTotal,15,2)
         endif
         aTotal:= 0
         mTotal:= 0
         aiTotal:= 0
         miTotal:= 0
         xAbogado:= (nArea)->abogado
         xMora:= (nArea)->mora
         titu_moraC(@h,.t.)
         ?
         ? nNegrita("ABOGADO:"+str(xAbogado,5)+" "+ABOGADO->(cmpReturn(xAbogado,{|| nombre },1,.f.)))
         ?
         ? nNegrita("MORA:"+str(xMora,5))
         ?
      endif
      if xMora!=(nArea)->mora
         if !pv
            ? "TOTAL MORA...:",Str(mTotal,15,2) ,"INCOBRABLE:",Str(miTotal,15,2)
         endif
         mTotal:= 0
         miTotal:= 0
         xMora:= (nArea)->mora
         ?
         ? nNegrita("MORA:"+str(xMora,5))
         ?
      endif
      titu_moraC(@h,.f.)
      mae_cred->(cmpreturn((nArea)->(codop+str(nrocred,10)),,3,.f.))
      SetComp(.t.)
      if str((nArea)->abogado,1)$"045"
         if xTel=="S"
            ? (nArea)->codop,(nArea)->nrocred,(nArea)->dni,mae_cli->(cmpReturn((nArea)->dni,{|| nombre+" te:"+telefono },1,.f.)),empresas->(cmpreturn(mae_cli->emprecod,{|| telefono},1,.f.)),(nArea)->saldo,(narea)->fultpag,(narea)->monto
         else
            ? (nArea)->codop,(nArea)->nrocred,(nArea)->dni,mae_cli->(cmpReturn((nArea)->dni,{|| nombre },1,.f.)),(nArea)->saldo,(narea)->fultpag,(narea)->monto
         endif
      else
         ? (nArea)->codop,(nArea)->nrocred,(nArea)->dni,mae_cli->(cmpReturn((nArea)->dni,{|| nombre },1,.f.)),(nArea)->fec2,(nArea)->saldo,(narea)->fultpag,(narea)->monto
      endif
      if str((nArea)->abogado,1)$"045"
         ?? "",strtran(str(mae_cred->(cuotas-cuotadeu))+"/"+str(mae_cred->cuotas)," ","")
      endif
      if len(aEmpresa)>0
         ?? '',empresas->nombre
      endif
      if !Empty((nArea)->Cancela)
         ?? '',(nArea)->Cancela
      else
         ?? '',space(8)
      endif
      /*
		if tarjetas->(cmpreturn((narea)->dni,,2,.f.,,btarj))
			?? '',"FC."
		else
			?? '',"   "
		endif
		*/

      aOC:= verotroscreditos((nArea)->dni,,,aRegistros)
      for oc:= 1 to len(aOC)
      ? "       ^___> ",aOC[oc]
      endfor

      SetComp(.f.)
      //ver mensajes y promesas
      if xmensa=="S"
         if mensajes->(cmpreturn(Str((narea)->dni,8),,1,.f.))
            mensajes->(dbSetOrder(1))
            mensajes->(dbSeek(str((narea)->dni,8)+dtos(xmendesde),.t.))
            while mensajes->(!eof() .and. codigo==(narea)->dni)
               smb:= ""
               fm:= mensajes->fecha
               while mensajes->(!eof() .and. codigo==(narea)->dni .and. fm==mensajes->fecha)
                  smb:= alltrim(mensajes->mensaje)+" "+smb
                  mensajes->(dbSkip())
               enddo
               titu_moraC(@h,.f.)
               SetComp(.t.)
               ? "  +---",fm,smb
               SetComp(.f.)
            enddo
         endif
         promesas->(dbSetOrder(1))
         if promesas->(dbSeek(Str((narea)->dni,8),.f.))
            while promesas->(!eof() .and. codigo==(narea)->dni)
               if promesas->fecha >= xmendesde
                  titu_moraC(@h,.f.)
                  SetComp(.t.)
                  if promesas->(empty(recibo))
                     ? "  +--- PROMETIO VENIR EL "+DTOC(promesas->FECPAGO)
                  else
                     ? "  +--- PROMESA CUMPLIDA EL "+DTOC(promesas->FECRECIBO)
                  endif
                  SetComp(.f.)
               endif
               promesas->(dbSkip())
            enddo
         endif
      endif
      pv:= .f.
      aTotal+= (nArea)->Saldo
      mTotal+= (nArea)->Saldo
      gTotal+= (nArea)->Saldo
      if !Empty((nArea)->fec3) .and. Empty((nArea)->cancela)
         aiTotal+= (nArea)->Saldo
         miTotal+= (nArea)->Saldo
         giTotal+= (nArea)->Saldo
      endif
      (nArea)->(dbSkip())
      EndDo
      ? "TOTAL MORA...:",Str(mTotal,15,2) ,"INCOBRABLE:",Str(miTotal,15,2)
      ? "TOTAL ABOGADO:",Str(aTotal,15,2) ,"INCOBRABLE:",Str(aiTotal,15,2)
      ?
      ? "TOTAL GENERAL:",Str(gTotal,15,2) ,"INCOBRABLE:",Str(giTotal,15,2)
      eject
      endproceso(,xp)
      EndPrn()
      (nArea)->(nUse())
      fErase(tmp)
      fErase(left(tmp,8)+'.ntx')
   EndDo
   Restore Screen From Scr
Return

function verotroscreditos(xdni,xcodop,xnrocred,aRegistros)
   local aStr:= {}
   local rn:= mae_cred->(recno())
   local or:= mae_cred->(indexord())
   local xok
   mae_cred->(dbsetorder(1))
   mae_cred->(dbseek(xdni,.f.))
   while mae_cred->(!eof() .and. codsolic==xdni)
      if aRegistros==nil
         xok:= !(mae_cred->codop==xcodop .and. mae_cred->nrocred==xnrocred)
      else
         xok:= aScan(aRegistros,mae_cred->(recno()))==0
      endif
      if xok
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            if empty(caj_cred->cancela)
               if !caj_cred->propio$nopropio
                  aAdd(aStr,PadR("Leg.S->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
               endif
            endif
         else
            if mae_cred->cuotAdeu>0 .or. str(statusacta(),1)$"12"
               if !mae_cred->propio$nopropio
                  aAdd(aStr,PadR("Sol. ->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))				    
               endif
            endif
         endif
      endif
      mae_cred->(dbskip())
   enddo
   mae_cred->(dbsetorder(or))
   mae_cred->(dbgoto(rn))
return aStr

Function xempresa(xempresa,aEmpresa)
   local xx , xpos
   local sempresa:= "                           "
   local getlist:= {}
   if xempresa==-1
      return .t.
   endif
   @ 18,11 Say "Filtro empresa:" Get sEmpresa Picture "@!"
   read
   if lastkey()==27
      return .f.
   endif
   sEmpresa:= Alltrim(sEmpresa)
   if !empty(sempresa)
      empresas->(dbGoTop())
      While empresas->(!eof())
         if sEmpresa$Empresas->nombre
            xpos:= aScan(aEmpresa,Empresas->codigo)
            if xpos == 0
               aAdd(aEmpresa,Empresas->codigo)
            endif
            Say(EMPRESAS->NOMBRE,19,40)
         endif
         empresas->(dbSkip())
         work()
      endDo
      return .f.
   endif
   xx:= ayuEmpre(@xEmpresa)
   if xx
      Say(EMPRESAS->NOMBRE,19,40)
      xpos:= aScan(aEmpresa,xEmpresa)
      if xpos > 0
         if confirm("Empresa ya registrada",{"Continuar","Borra"})==2
            aEmpresa:= aDel(aEmpresa,xPos)
            aEmpresa:= aSize(aEmpresa,len(aEmpresa)-1)
         endif
      else
         aAdd(aEmpresa,xEmpresa)
      endif
   else
      Say(Space(30),19,40)
   endif
return .f.

Function titu_moraC(h,forzado)
   if h==1 .or. prow()>60 .or. forzado
      if h>1
         eject
      endif
      ? nExpande("LISTADO DE CREDITOS EN MORA")
      DO CASE
         CASE xmodo=="F"
            ? "CARTERA ACTIVA"
         CASE xmodo=="E"
            ? "CARTERA EXTRAJUDICIAL"
         CASE xmodo=="L"
            ? "CARTERA JUDICIAL"
         CASE xmodo=="A"
            ? "TODOS LOS CREDITOS"
      ENDCASE
      if xmodo$"ELA"
         DO CASE
            CASE xIncob="S"
               ?? " INCOBRABLES: SI "
            CASE xIncob="N"
               ?? " INCOBRABLES: NO "
         ENDCASE
      endif
      if xCP=="S"
         ?? "(PARA CONTROL DE PAGARE)"
      else
         ?? "(NORMAL)"
      endif
      ? "MORA DESDE: "+STR(xMora1,5)+" HASTA:"+STR(xMora2,5)
      if xmonto1>0
         ?? "  CUOTAS DESDE: "+STR(XMONTO1,10,2)+" HASTA: "+STR(XMONTO2,10,2)
      endif
      do case
         case xmensa=="S"
            ? "Con Mensajes/Promesas desde:",xmendesde
         case xmensa=="N"
            ? "Sin Mensajes/Promesas desde:",xmendesde
         case xmensa=="T"
            ?
      endcase
      ? nNegrita("FECHA DE EMISION:"+DTOC(mydate())+"                Hoja:"+Str(h,3))
      h++
   endif
Return

Function planimut()
   While .t.
      nRecu(10,10,20,70)
      cod:= "   "
      xmes:= month(mydate())
      xano:= year(mydate())
      xcomi:= 0
      @ 11,11 Say "Codigo:" Color nGetColor(6) Get COD  Picture "@!" valid {|| xx:= ayuCodOper(COD), Say(MAE_OPER->DESCRIP,11,27) ,xx }
      Read
      if lastkey()==27
         exit
      endif
      StartPrn(,1)
      h:= 1
      xfec:=atod({01,xmes,xano})
      tcap:= 0
      select mae_Cred
      dbSetOrder(3)
      dbSeek(cod,.f.)
      While !Eof() .and. codop==cod
         IF cuotadeu>0
            titumut(@h,xFec,Cod)
            xcap:= (CAPITAL/CUOTAS)*CUOTADEU
            SetComp(.t.)
            ? nrocred,codsolic,mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre },1,.f.)),str(xcap,10,2)
            SetComp(.f.)
            tcap+= xCap
         endif
         skip
      EndDo
      ?
      SetComp(.t.)
      ? Space(58),Str(tcap,10,2)
      SetComp(.f.)
      Eject
      EndPrn()
   EndDo
Return

Function titumut(h,xfec,cod)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? nNegrita(empresa)
      ?
      ? nNegrita(mae_oper->(cmpReturn(cod,{|| descrip},1,.f.))+"          Hoja:"+Str(h,3))
      ? nNegrita("FECHA DE EMISION:"+DTOC(mydate()))
      setComp(.t.)
      ? "  CREDITO    DNI    NOMBRE                                 CAP.ADEUDADO"
      setComp(.f.)
      h++
   endif
Return

Function planillacred()
   While .t.
      nRecu(10,10,20,70)
      cod:= "   "
      xmes:= month(mydate())
      xano:= year(mydate())
      xcomi:= 0
      @ 11,11 Say "Codigo:" Color nGetColor(6) Get COD  Picture "@!" valid {|| xx:= ayuCodOper(COD), Say(MAE_OPER->DESCRIP,11,27) ,xx }
      @ 12,11 Say "Vencim. mes:" Get xmes Valid Rangos(xmes,1,12) Picture "99"
      @ 13,11 Say "        año:" Get xano valid xano>1900 .and. xano<2500 Picture "9999"
      @ 14,11 Say "Comision:" Get xComi Picture "99.99" valid xComi>=0 when {|| xComi:= mae_oper->descmut, .f.}
      Read
      if lastkey()==27
         exit
      endif
      StartPrn(,1)
      h:= 1
      xfec:=atod({01,xmes,xano})
      impcta:=0
      impcomi:=0
      select mae_Cred
      dbSetOrder(3)
      dbSeek(cod,.f.)
      While !Eof() .and. codop==cod
         if mutual!="N" .and. rangos(xfec,fstday(fecvto),incmonth(fstday(fecvto),cuotas-1))
            ncuota:= 0
            auxFec:= fstday(fecvto)
            while auxfec<=xFec
               ncuota++
               auxFec= incMonth(auxFec,1)
            endDo
            titu_plani(@h,xFec,Cod)
            SetComp(.t.)
            ? nrocred,codsolic,mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre },1,.f.)),impcuota
            if xComi>0
               ?? '',Str(impcuota*(xComi/100),10,2),Str(impcuota-(impcuota*(xComi/100)),10,2)
            endif
            ?? '',Str(ncuota,2)+'/'+Str(cuotas,2)
            SetComp(.f.)
            impcta+= impcuota
            impcomi+= Round(impcuota*(xComi/100),2)
         endif
         skip
      EndDo
      ?
      SetComp(.t.)
      ? Space(58),Str(impcta,10,2)
      if xcomi>0
         ?? '',Str(impComi,10,2),Str(impcta-impcomi,10,2)
      endif
      SetComp(.f.)
      Eject
      EndPrn()
   EndDo
Return

Function titu_plani(h,xfec,cod)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? nNegrita(empresa)
      ?
      ? nExpande("PLANILLA DE VENCIMIENTOS "+Str(month(xfec),2)+"/"+Str(year(xfec),4))
      ?
      ? nNegrita(mae_oper->(cmpReturn(cod,{|| descrip},1,.f.))+"          Hoja:"+Str(h,3))
      ? nNegrita("FECHA DE EMISION:"+DTOC(mydate()))
      setComp(.t.)
      if xcomi>0
         ? "  CREDITO    DNI    NOMBRE                                 MONTO CTA.  COMISION   A COBRAR  CUOTA"
      else
         ? "  CREDITO    DNI    NOMBRE                                 MONTO CTA.  CUOTA"
      endif
      setComp(.f.)
      h++
   endif
Return

Function Tar_Ajuste()
   Local Scr:= SaveScreen()
   xFec1:= xFec2:= mydate()
   While .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" Get xFec1 Valid !Empty(xFec1)
      @ 7,6 Say "      hasta:" Get xFec2 Valid xFec2>=xFec1
      Read
      if lastkey()==27
         exit
      endif
      StartPrn(,1)
      EndPrn()

   EndDo
   Restore Screen From Scr
Return


Function CtaDecImpaga()
   xfec1:= xfec2:= mydate()

   While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "mes pase a mora ..:" Get xfec1 valid {|| xfec1:= fstday(xfec1),.t.}
   @ 7,6 Say "emision iva ventas:" Get xfec2 valid rangos(xfec2,xfec1,lstday(xfec1))
   Read
   if lastkey()==K_ESC
      exit
   endif
   StartPrn(,1)
   h:= 1
   capi:= inte:= 0
   xfec3:= fstday(fstday(xfec2)-1)
   xper1:= fstday(xfec1)
   xper2:= lstday(xfec1)
   CAJ_Cred->(dbGoTop())
   While Caj_Cred->(!Eof())
   xfec:= Caj_Cred->Fecha
   if rangos(xfec,xper1,xper2)
   credi:= caj_cred->(CODOP+STR(NROCRED))
   mae_cred->(cmpreturn(credi,,3,.f.))
   ncuotas:= mae_Cred->cuotas
   nvto:= fstday(mae_cred->fecvto)
   ndecla:= 0
   for cta:= 1 to ncuotas
      if nvto<=xfec3
         if nvto<xfec3
            //declaradas
            ndecla++
         else
            //ver si paso a extrajudi antes de la emision del libro iva del mes
            if xfec>xfec2
               //paso despues del libro
               //declarada
               ndecla++
            else
               //no declarada
               exit
            endif
         endif
      else
         //no declaradas
      exit
   endif
   nvto+=35
   nvto:= fstday(nvto)
   endfor
   ntope:= ndecla
   for ncta:= 1 to ntope
   Cta_Cte->(dbSeek(credi+Str(ncta,2),.f.))
   xsal:= mae_cred->impcuota
   While Cta_Cte->(!Eof() .and. CODOP+STR(NROCRED,10)==credi .and. CUOTA==ncta)
      if Cta_Cte->FecAlt<=xfec
         xsal+= Cta_Cte->(debe-haber)
      endif
      Cta_Cte->(dbSkip())
   EndDo
   if xsal<=0.01
      //cuota paga
      ndecla--
   endif
   endFor
   if ndecla>0
      TITU_CtaDecImp(@H)
      ?
      ? mae_cred->codop,mae_Cred->nrocred,mae_cred->codsolic,mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre },1,.f.))
      pcapi:= 0
      pinte:= 0
      nvto:= fstday(mae_cred->fecvto)
      nvto:= incmonth(nvto,ntope-ndecla)
      for i:= ntope-ndecla+1 to ntope
      TITU_CtaDecImp(@H)
      ? "+-> "
      ?? PadL(AllTrim(Str(i,3))+"§ Vto.",10),left(cmonth(nvto),3),str(year(nvto)-1900,2),Str(mae_cred->(Capital/ncuotas),12,2),Str(mae_cred->(impcuota-(Capital/ncuotas)),12,2),Str(mae_cred->impcuota,12,2)
      capi+= mae_cred->(Capital/ncuotas)
      inte+= mae_cred->(impcuota-(Capital/ncuotas))
      pcapi+= mae_cred->(Capital/ncuotas)
      pinte+= mae_cred->(impcuota-(Capital/ncuotas))
      nvto+= 35
      nvto:= fstday(nvto)
      endfor
      ? "+-> "
      ?? " Subtotal:",space(6),Str(pcapi,12,2),Str(pinte,12,2),Str(pcapi+pinte,12,2)
   endif
   endif
   Caj_Cred->(dbSkip())
   EndDo
   TITU_CtaDecImp(@H)
   ? "Total Capital:",Str(capi,12,2)
   ? "Total Interes:",Str(inte,12,2)
   eject
   EndPrn(,,7,3)
   Enddo
Return

Function Titu_CtaDecImp(h)
   if h==1 .or. prow()>55
      if h>1
         eject
      endif
      ? empresa
      ? "LISTADO DE DEUDORES EN MORA CON CUOTAS DECLARADAS EN IVA"
      ? "Periodo:",xper1,xper2,"EMISION LIBRO:",xfec2,"     HOJA:",Str(h++,3)
      ? "--------------------------------------------------------"
      ? "   CREDITO        DNI   APELLIDO Y NOMBRE(S)            "
      ? "  CUOTA     VTO        CAPITAL      INTERES        TOTAL"
      ? "--------------------------------------------------------"
   endif
return

Function lstcreditos()
   local vto1:= vto2:= "  /  ",aStru:= {},tmp,narea
   local fvto1:= fvto2:= ctod('')
   local xPS:= "T"
   nRecu(5,5,10,70)
   @ 6,6 Say "Vencimiento desde:" Get vto1 Picture "99/99"
   @ 7,6 Say "Vencimiento hasta:" Get vto2 Picture "99/99" valid !empty(ctod("01/"+vto2)) .and. ctod("01/"+vto2)>=ctod("01/"+vto1) when !empty(ctod("01/"+vto1))
   @ 8,6 Say "Pagares Sellados? (S/N/T)" Get xPS Valid xPS$"SNT" Picture "!"
   read
   if lastkey()==K_ENTER .and. confirm("Confirma Listado",{"Si","No"})==1
   fvto1:= ctod("01/"+vto1)
   fvto2:= ctod("01/"+vto2)
   if !empty(fvto1)
      aStru:= {}
      aAdd(aStru,{"codop"  ,"C", 3,0})
      aAdd(aStru,{"nrocred","N",10,0})
      aAdd(aStru,{"dni"    ,"N", 8,0})
      aAdd(aStru,{"nombre" ,"C",35,0})
      aAdd(aStru,{"vto"    ,"D", 8,0})
      aAdd(aStru,{"cuota"  ,"N", 2,0})
      aAdd(aStru,{"cuotas" ,"N", 2,0})
      aAdd(aStru,{"monto"  ,"N",10,2})
      aAdd(aStru,{"pago"   ,"N",10,2})
      aAdd(aStru,{"saldo"  ,"N",10,2})
      tmp:= getnomdbfaux("crs")
      dbCreate(tmp,aStru)
      nUse(tmp,{},.f.)
      nArea:= Select()
      index on dtos(vto)+codop+str(nrocred) to (left(tmp,8))
   endif
   startprn(,1)
   h:= 1
   totpagares:= 0
   xcodaux:= "zzz"
   xcl:= 1
   mae_cred->(dbSetOrder(3))
   mae_cred->(dbGoTop())
   While mae_cred->(!Eof())
      if !(Mae_Cred->Propio$NOPROPIO)
      xxxok:= .t.
      do case
         case xPS=="S"
            xxxok:= ctrlpag->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
         case xPS=="N"
            xxxok:= ctrlpag->(!dbseek(mae_cred->(codop+str(nrocred)),.f.))
      endcase
      if xxxok
         lcancelado:= .f.
         if !Empty(mae_Cred->cancelado)
            lcancelado:= .t.
         else
            if en_ajc(mae_cred->codop,mae_Cred->nrocred)
               if !str(caj_cred->abogado,1)$"0456"
                  lcancelado:= .t. //no mostrar lo que esta en legales
               else
                  if mae_cred->CuotAdeu==0
                     lcancelado:= !empty(caj_cred->cancela)
                  endif
               endif
            else
               if mae_cred->CuotAdeu==0
                  lcancelado:= !str(statusacta(),1)$"12"
               endif
            endif
         endif
         if !lcancelado
            mae_cli->(dbSeek(mae_cred->codsolic,.f.))
            if !empty(fvto1)
               xvto1:= fstday(mae_cred->fecvto)
               cred:= mae_cred->(codop+str(nrocred))
               For i:= 1 to mae_cred->cuotas
               if i > mae_cred->(cuotas-cuotadeu)
                  if xvto1>=fvto1 .and. xvto1<=fvto2
                     xdebe:= xhaber:= 0
                     cta_cte->(dbSeek(cred+Str(i,2),.f.))
                     While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==cred .and. cta_cte->cuota==i
                        if Str(cta_cte->codint,1)$"256"
                           xdebe+=  cta_cte->debe
                           xhaber+= cta_cte->haber
                        endif
                        cta_cte->(dbSkip())
                     EndDo
                     (narea)->(ndbAppend())
                     (narea)->codop   := mae_cred->codop
                     (narea)->nrocred := mae_cred->nrocred
                     (narea)->dni     := mae_cred->codsolic
                     (narea)->nombre  := mae_cli->nombre
                     (narea)->vto     := xvto1
                     (narea)->cuota   := i
                     (narea)->cuotas  := mae_cred->cuotas
                     (narea)->monto   := mae_cred->impcuota
                     (narea)->pago    := xhaber-xdebe
                     (narea)->saldo   := mae_cred->impcuota-(xhaber-xdebe)
                  endif
               endif
               xvto1:= (xvto1+35)
               xvto1:= xvto1-day(xvto1)+1
               endFor
            else
               if xcl == 1 .or. xcl>18 .or. mae_cred->codop<>xcodaux
                  if h==1 .or. prow()>60
                     if h>1
                        eject
                     endif
                     setComp(.f.)
                     ? "LISTADO DE CREDITOS NO CANCELADOS ACTIVOS Y EX.JUD.",mydate(),"  HOJA N§",Str(h++,3)
                     do case
                        case xPS=="S"
                           ? "PAGARES SELLADOS"
                        case xPS=="N"
                           ? "PAGARES SIN SELLAR"
                        case xPS=="T"
                           ? "TODOS LOS PAGARES"
                     endcase			     
                     setComp(.t.)
                  endif
                  if mae_cred->codop<>xcodaux
                     xcodaux:= mae_cred->codop
                     setComp(.f.)
                     ?
                     ? "Codigo:",xcodaux
                     ? "-------------------------------------------------------------------------"
                     setComp(.t.)
                     xcl:= 1
                  endif
                  xcl:= 1
                  ?
               endif
               ?? str(mae_cred->nrocred,6)+"¦"
               xcl++
               totpagares++
            endif
            endif
         endif	 
      endif
      mae_cred->(dbSkip())
      work()
   EndDo
   if !empty(fvto1)
      tt1:= tt2:= tt3:= 0
      (narea)->(dbGoTop())
      While (narea)->(!Eof())
         sen1:= .t.
         t1:= t2:= t3:= 0
         xperi:= (narea)->vto
         while (narea)->(!Eof() .and. vto==xperi)
            if h==1 .or. prow()>60 .or. sen1
               sen1:= .f.
               if h>1
                  eject
               endif
               ? "LISTADO DE CREDITOS NO CANCELADOS ACTIVOS",mydate(),"  HOJA N§",Str(h++,3)
               ? "VENCIMIENTO:",xperi
               do case
                  case xPS=="S"
                     ?? " PAGARES SELLADOS"
                  case xPS=="N"
                     ?? " PAGARES SIN SELLAR"
                  case xPS=="T"
                     ?? " TODOS LOS PAGARES"
               endcase			     
               SetComp(.t.)
               ? "-----------------------------------------------------------------------------------------"
               ? "Cod.   Credito Nombre                              Cuota Monto.Cta.   Pagos      Saldo   "
               ? "-----------------------------------------------------------------------------------------"
               SetComp(.f.)
            endif
            SetComp(.t.)
            ? (narea)->codop,(narea)->nrocred,(narea)->nombre,(narea)->cuota,(narea)->cuotas,(narea)->monto,(narea)->pago,(narea)->saldo
            SetComp(.f.)
            t1+= (narea)->monto
            t2+= (narea)->pago
            t3+= (narea)->saldo
            (narea)->(dbSkip())
         enddo
         ? "Subtotal ->                                        ",Str(t1,10,2),Str(t2,10,2),Str(t3,10,2)
         tt1+= t1
         tt2+= t2
         tt3+= t3
      EndDo
      ? "Total General ->                                   ",Str(tt1,10,2),Str(tt2,10,2),Str(tt3,10,2)
   Else
      ? "Total de Creditos No Cancelados:",Str(totpagares,10,0)
   endif
   eject
   endprn()
   if !empty(fvto1)
      (narea)->(nuse())
      fErase(tmp)
      fErase(left(tmp,8)+".ntx")
   endif
   endif
Return

Function MarcarPagSellados()
   Local aDatos:= {}, aIndices:= {}
   local aStru:= {},tmp
   if confirm("Confirma Proceso",{"Si","No"})==1
      aStru:= {}
      aAdd(aStru,{"codop"  ,"C", 3,0})
      aAdd(aStru,{"nrocred","N",10,0})
      aAdd(aStru,{"dni"    ,"N", 8,0})
      aAdd(aStru,{"nombre" ,"C",35,0})
      aAdd(aStru,{"sellado","C", 1,0})
      tmp:= getnomdbfaux("crs")
      dbCreate(tmp,aStru)
      nUse(tmp,{},.f.)
      nArea:= Select()
      index on codop+str(nrocred) to (left(tmp,8))
      mae_cred->(dbSetOrder(3))
      mae_cred->(dbGoTop())
      While mae_cred->(!Eof())
         if !(Mae_Cred->Propio$NOPROPIO)
            lcancelado:= .f.
            if ctrlpag->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
               lcancelado:= .t. //no mostrar lo que ya esta sellado
            else
               if !Empty(mae_Cred->cancelado)
                  lcancelado:= .t.
               else
                  if en_ajc(mae_cred->codop,mae_Cred->nrocred)
                     if !empty(caj_cred->cancela) //18/09/2018
                        lcancelado:= .t.
                     else
                        lcancelado:= .f.
                     endif
                     /* 18/09/2018
                  		if !str(caj_cred->abogado,1)$"0456"
                     		lcancelado:= .t. //no mostrar lo que esta en legales
                  		else
                     		if mae_cred->CuotAdeu==0
				        		if !empty(caj_cred->cancela)
  		        					//no mostrar lo que esta en extrajud cancelado
									lcancelado:= .t.
								else
									//mostrar lo que esta en extjud sin cancelar
									lcancelado:= .f.
								endif 
                     		endif
                  		endif
						*/
                  else
                     if mae_cred->CuotAdeu==0
                        lcancelado:= !str(statusacta(),1)$"12"
                     endif
                  endif
               endif
            endif
            if !lcancelado
               mae_cli->(dbSeek(mae_cred->codsolic,.f.))
               (narea)->(ndbAppend())
               (narea)->codop   := mae_cred->codop
               (narea)->nrocred := mae_cred->nrocred
               (narea)->dni     := mae_cred->codsolic
               (narea)->nombre  := mae_cli->nombre
               (narea)->sellado := "N"
            endif
         endif
         mae_cred->(dbSkip())
         work()
      EndDo
      SN:= "SN"
      aAdd(aDatos,{"CODIGO","V","CODOP" ,"@!",".T.",".T.",Nil   })
      aAdd(aDatos,{"CREDITO","V","NROCRED" ,"9999999999",".T.",".T.",Nil   })
      aAdd(aDatos,{"SELLADO","M","SELLADO" ,"!"   ,".T.","SELLADO$SN",Nil   })
      aAdd(aDatos,{"DNI","V","DNI" ,"99999999"   ,".T.",".T.",Nil   })
      aAdd(aDatos,{"CLIENTE","V","NOMBRE" ,"@!"   ,".T.",".T.",Nil   })

      aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})
      (narea)->(abmTabla(,,,,aDatos,,,aIndices,{|| altasp()}))
   
      (narea)->(dbgotop())
      while (narea)->(!eof())
         if (narea)->sellado=="S"
            ctrlpag->(ndbappend())
            ctrlpag->codop:= (narea)->codop
            ctrlpag->nrocred:= (narea)->nrocred
            ctrlpag->fecha:= mydate()
            ctrlpag->mora:= 0
            ctrlpag->userid:= n_userid()
         endif
         (narea)->(dbskip())
      enddo
      dbunlockall()
      dbcommitall()
      (narea)->(nuse())
      fErase(tmp)
      fErase(left(tmp,8)+".ntx")
   endif
Return

Procedure altasp()
   local getlist:= {}
   local scr:= savescreen()
   local xcod:= "   "
   local xcred:= 0
   nRecu(1,1,5,70)
   @ 2,2 Say "Codigo:" Get xCod Picture "@!" valid !empty(xCod)
   @ 3,2 Say "Credito:" Get xCred Picture "9999999999" valid !empty(xCred)
   read
   if lastkey()==13
      if mae_cred->(cmpreturn(xcod+str(xCred,10),,3,.f.))
         mae_cli->(dbSeek(mae_cred->codsolic,.f.))
         if ctrlpag->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
            ctrlpag->(nrlock())
            ctrlpag->(dbdelete())
            (narea)->(ndbAppend())
            (narea)->codop   := mae_cred->codop
            (narea)->nrocred := mae_cred->nrocred
            (narea)->dni     := mae_cred->codsolic
            (narea)->nombre  := mae_cli->nombre
            (narea)->sellado := "N"
            Error("Credito ya sellado","Se quita la marca de sellado")
         else
            Error("Credito no esta sellado")
         endif
      endif
   endif
   restore screen from scr
Return .f.


Function ListaSL()
   h:= 1
   if confirm("CONFIRMA LISTADO",{"SI","NO"})!=1
      return
   endif
   startprn(,1)
   tarjetas->(dbSetOrder(2))
   tarjetas->(dbgoTop())
   While tarjetas->(!Eof())
      if tarjetas->titular==tarjetas->dni .and. (tarjetas->limcre <= 1000 .and. tarjetas->limcom <= 2000)
         if !en_ajt(tarjetas->titular) 
            cupones->(dbseek(str(tarjetas->titular),.f.,.t.))
            ultcup:= cupones->fecalt
            ultcred:= ctod("")
            if !creditoenleg(tarjetas->titular,@ultcred) .and. max(ultcred,ultcup)>=mydate()-(365*3)
               if h==1 .or. prow()>60
                  if h>1
                     eject
                  endif
                  ? "                               Emitido el:",date(),time()
                  setComp(.t.)
                  ? "LISTADO DE TARJETAS CON LIMITES DE CREDITO < 1000 Y COMPRAS < 2000   Hoja:",str(h++,3)
                  ? "DNI      TARJETA             CLIENTE                                   VENCIM. LIM.CREDI. LIM.COMPR.  FECHA       SUELDO   FECHA "
                  setComp(.f.)
               endif
               setComp(.t.)
               ? tarjetas->titular,tarjetas->ntarj,mae_cli->(cmpreturn(tarjetas->titular,{|| nombre },1,.f.)),;
                  tarjetas->venc,tarjetas->limcre,tarjetas->limcom
               limcre->(dbseek(str(tarjetas->titular),.f.,.t.))
               ?? "",limcre->fecha
               salario->(dbseek(str(tarjetas->titular),.f.,.t.))
               ?? "",salario->sueldo,salario->fecha
               setComp(.f.)
            endif
         endif
      endif
      tarjetas->(dbSkip())
      work()
   EndDo
   eject
   endprn()
return

Function Creditoenleg(xdni,ultcred)
   local leg:= .f.
   ultcred:= ctod("")
   mae_cred->(dbsetorder(1))
   if mae_Cred->(dbSeek(xdni,.f.))
      while mae_cred->(!eof() .and. codsolic==xdni)
         if mae_cred->fecalta>ultcred
            ultcred:= mae_cred->fecalta
         endif
         if caj_cred->(dbSeek(mae_cred->(CODOP+STR(NROCRED)),.f.))
            leg:= .t.
            exit
         endif
         mae_cred->(dbskip())
      enddo
   endif
   if !leg
      mae_cred->(dbsetorder(2))
      if mae_Cred->(dbSeek(xdni,.f.))
         while mae_cred->(!eof() .and. codgara==xdni)
            if mae_cred->fecalta>ultcred
               ultcred:= mae_cred->fecalta
            endif
            if caj_cred->(dbSeek(mae_cred->(CODOP+STR(NROCRED)),.f.))
               leg:= .t.
               exit
            endif
            mae_cred->(dbskip())
         enddo
      endif
      mae_cred->(dbsetorder(1))
   endif
return leg

//********************
Function BajaMens()
   Local Scr:= SaveScreen()
   //no se usa mas
   xFec1:= xFec2:= mydate()
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   xmodo:= " "
   While .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" Get xFec1 Valid !Empty(xFec1)
      @ 7,6 Say "      hasta:" Get xFec2 Valid xFec2>=xFec1
      Read
      if lastkey()==27
         exit
      endif
      StartPrn(,1)
      mensajes->(dbSetOrder(3))
      xbloq:= {|| mensajes->(!eof() .and. FecPago<=xFec2)}
      h:= 1
      mensajes->(dbSeek(dtos(xFec1),.t.))
      while Eval(xbloq)
         if h==1 .or. prow()>55
            if h>1
               eject
            endif
            ? nNegrita(empresa)
            ? "Fecha:",mydate()
            ? "Listado de bajas por fecha de promesa de pago"
            ? "Periodo:",xfec1,xfec2,"                      Hoja N§",Str(h++,3)
            ?
         endif
         SetComp(.t.)
         ? mensajes->codigo,mae_cli->(cmpreturn(mensajes->codigo,{|| nombre},1,.f.)),mensajes->MENSAJE,mensajes->FECPAGO,n_WhoAmi(mensajes->userid),mensajes->FECHA
         SetComp(.f.)
         arec:= mensajes->(getAField2())
         oldmsg->(PUTAFIELD2(arec,1))
         oldmsg->(nrlock())
         oldmsg->fechabaja:= mydate()
         oldmsg->horabaja:= time()
         oldmsg->useridbaja:= n_UserID()
         oldmsg->(dbunlock())
         oldmsg->(dbcommit())
         mensajes->(nrlock())
         mensajes->(dbDelete())
         mensajes->(dbunlock())
         mensajes->(dbSkip())
      EndDo
      eject
      EndPrn()
   EndDo
   Restore Screen From Scr
Return

Function Info(dmes,dano,xfec1,xfec2,dCierreAct,dCierreAnt,dVencAnt,dmes2,dano2)
   local rta:= {}
   xsaldant:= 0
   xcompmens:= 0
   xintereses:= 0
   xpagos:= 0
   xdescu:= 0
   xcomppry:= 0
   xotros:= 0
   liquida->(dbSeek(str(tarjetas->titular)+Str(dano,4)+Str(dmes,2),.f.))
   //esta es la base
   rta:= {liquida->SALD_ANT,;
      liquida->COMPRAS,;
      liquida->SELLADOS,;
      liquida->(INTERESES+INTERESCOB),;
      liquida->EXCESO,;
      liquida->GASTOS,;
      liquida->AJUSTE,;
      liquida->PAGOS,;
      liquida->DESCUENTOS,;
      liquida->SALD_ACT}
   //agrego lo que viene ocurriendo con las compras
   xcompentr:= 0
   xcompfut := 0
   xpcompentr:= 0
   xpcompfut := 0
   Cupones->(dbSetOrder(2))
   Cup_Item->(ordSetFocus(3))
   if Cup_Item->(dbSeek(Str(tarjetas->titular)+Str(dano2,4)+Str(dmes2,2),.t.))
      while Cup_Item->(!Eof() .and. titular==tarjetas->titular)
         xMes:= Cup_Item->mes
         xAno:= Cup_Item->Ano
         contCup:= totImp:= 0
         while Cup_Item->(!Eof() .and. titular==tarjetas->titular .and. mes==xMes .and. ano==xAno)
            cupones->(dbSeek(cup_Item->nrocupon,.f.))
            if cupones->fecalt <= xfec2
               if rangos(cupones->fecalt,xfec1,xfec2)
                  if xmes==dmes2 .and. xano==dano2
                     xpcompentr+= cupones->ImpCuota
                  else
                     xpcompfut+= cupones->ImpCuota
                  endif
               else
                  if xmes==dmes2 .and. xano==dano2
                     xcompentr+= cupones->ImpCuota
                  else
                     xcompfut+= cupones->ImpCuota
                  endif
               endif
            endif
            cup_Item->(dbSkip())
         endDo
      endDo
   endif
   Cup_Item->(ordSetFocus(1))
   aAdd(rta,xcompentr)
   aAdd(rta,xcompfut)
   aAdd(rta,xpcompentr)
   aAdd(rta,xpcompfut)
   //agrego lo que viene ocurriendo con la cuenta corriente
   apCta:= afill(Array(15),0)
   axCta:= afill(Array(15),0)
   cta_tarj->(dbSetOrder(1))
   cta_tarj->(dbseek(str(tarjetas->titular)+dtos(dcierreant),.t.))
   while cta_tarj->(!Eof() .and. titular==tarjetas->titular .and. fecmov<=xfec2)
      if cta_tarj->fecmov<xfec1
         apCta[cta_tarj->codint]+= cta_Tarj->(debe-haber)
      else
         axCta[cta_tarj->codint]+= cta_Tarj->(debe-haber)
      endif
      cta_tarj->(dbSkip())
   enddo
   aAdd(rta,apCta)
   aAdd(rta,axCta)
Return rta

//*******************************
// Listado de Saldos de Tarjetas
//*******************************
Procedure xlistsald()
   local pan1
   local xfec2
   local xfec1
   local pmodo
   save screen to pan1
   if dow(mydate())==2 //esto es para que el lunes aparezca el sabado y no el domingo
      xfec2:= mydate()-2
   else
      xfec2:= mydate()-1
   endif
   xfec1:= xfec2
   pmodo:= " "
   nrecu(4,10,11,70)
   @ 5,12 say " LISTADO DE SALDOS DE TARJETAS"
   @ 7,12 Say "Fecha desde.:" Get xfec1 Valid !Empty(xfec1)
   @ 8,12 Say "Fecha tope..:" Get xfec2  Valid xfec2>=xfec1
   @ 9,12 Say "[I]mpresora/[P]antalla:" Get pmodo Valid pmodo$"IP" Picture "!"
   Read
   if lastkey()<>27
      tSald_Ant:= 0
      tCOMPRAS:= 0
      tSELLADOS:= 0
      tINTERESES:= 0
      tEXCESO:= 0
      tGASTOS:= 0
      tAJUSTE:= 0
      tPAGOS:= 0
      tDESCUENTOS:= 0
      tSALD_ACT:= 0
      tCOMPENTR:= 0
      tCOMPFUTU:= 0
      pCOMPENTR:= 0
      pCOMPFUTU:= 0

      mPAGO:= 0
      mSELLADO:= 0
      mEXCESO:= 0
      mINTLIQ:= 0
      mINTCOB:= 0
      mDEBAUT:= 0
      mGASTOS:= 0
      mGASREC:= 0
      mPASEEF:= 0
      mRPASEEF:= 0
      mXPASEEF:= 0
      mDESCUE:= 0
      mAJUSTE:= 0

      pPAGO:= 0
      pSELLADO:= 0
      pEXCESO:= 0
      pINTLIQ:= 0
      pINTCOB:= 0
      pDEBAUT:= 0
      pGASTOS:= 0
      pGASREC:= 0
      pPASEEF:= 0
      pRPASEEF:= 0
      pXPASEEF:= 0
      pDESCUE:= 0
      pAJUSTE:= 0

      cierres->(dbSetOrder(2))
      cierres->(dbSeek(xfec1,.t.))

      dmes:= cierres->mes
      dano:= cierres->ano

      cierres->(dbSkip(1))

      dmes2:= cierres->mes
      dano2:= cierres->ano

      cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
      dCierreAct:= cierres->fecCierre+1
      cierres->(dbSkip(-1))
      if !cierres->(bof())
         dCierreAnt:= cierres->fecCierre+1
         dVencAnt:= cierres->fecVenc
         cierres->(dbSkip())
      else
         dCierreAnt:= ctod('')
         dVencAnt:= ctod('')
      endif

      liquida->(dbsetorder(2))

      select tarjetas
      set order to 1
      go top
      conhoj=0
      sss:= second()
      ss1:= sss
      xajt:= .f.
      totrec:= lastrec()
      conrec:= 0
      do while !eof()
         if second()-sss>30
            @ 22,30 Say "Restan "+Str((((second()-ss1)/conrec)*(totrec-conrec))/60,10,0)+" Minutos."
            sss:= second()
         endif
         conrec++
         @ 20,05 Say PadR(Replicate('¦',70/totrec*conrec),70,'¦') Color "W+"
         if titular==dni
            xxtit:= titular
            xpase:= .f.
            xajt:= En_ajt(titular,nil,ntarj)
            if xajt
               if caj_tarj->fecha >= dCierreAnt
                  //paso a legales despues del ultimo cierre
                  xpase:= .t.
               endif
            endif

            //activa

            ainfo:= Info(dmes,dano,xfec1,xfec2,dCierreAct,dCierreAnt,dVencAnt,dmes2,dano2)

            tSald_Ant+=  aInfo[1]
            tCOMPRAS+=   aInfo[2]
            tSELLADOS+=  aInfo[3]
            tINTERESES+= aInfo[4]
            tEXCESO+=    aInfo[5]
            tGASTOS+=    aInfo[6]
            tAJUSTE+=    aInfo[7]
            tPAGOS+=     aInfo[8]
            tDESCUENTOS+=aInfo[9]
            tSALD_ACT+=  aInfo[10]
            if !xajt .or. (xajt .and. xpase)
               tCOMPENTR+=  aInfo[11]
               tCOMPFUTU+=  aInfo[12]
               pCOMPENTR+=  aInfo[13]
               pCOMPFUTU+=  aInfo[14]
            endif

            mPAGO+=      aInfo[15,2]
            mSELLADO+=   aInfo[15,3]
            mEXCESO+=    aInfo[15,4]
            mINTLIQ+=    aInfo[15,5]
            mINTCOB+=    aInfo[15,6]
            mDEBAUT+=    aInfo[15,7]
            mGASTOS+=    aInfo[15,8]
            mGASREC+=    aInfo[15,10]
            mPASEEF+=    aInfo[15,11]
            mDESCUE+=    aInfo[15,12]
            mAJUSTE+=    aInfo[15,13]

            pPAGO+=      aInfo[16,2]
            pSELLADO+=   aInfo[16,3]
            pEXCESO+=    aInfo[16,4]
            pINTLIQ+=    aInfo[16,5]
            pINTCOB+=    aInfo[16,6]
            pDEBAUT+=    aInfo[16,7]
            pGASTOS+=    aInfo[16,8]
            pGASREC+=    aInfo[16,10]
            pPASEEF+=    aInfo[16,11]
            if xajt .and. xpase
               if rangos(caj_tarj->fecha,xfec1,xfec2)
                  pRPASEEF+=    aInfo[10]
                  pXPASEEF+=    aInfo[10]+aInfo[13]-(aInfo[16,2])+;
                     (aInfo[16,6])+(aInfo[16,8])+(aInfo[16,10])-;
                     (aInfo[16,12])+(aInfo[16,13])
               else
                  mRPASEEF+=    aInfo[10]
                  mXPASEEF+=    aInfo[10]+aInfo[11]-(aInfo[15,2])+;
                     (aInfo[15,6])+(aInfo[15,8])+(aInfo[15,10])-;
                     (aInfo[15,12])+(aInfo[15,13])
               endif
            endif
            pDESCUE+=    aInfo[16,12]
            pAJUSTE+=    aInfo[16,13]

         endif
         work()
         skip
      enddo


      startprn(pmodo=="P",1)

      tit_saltarj(xfec1,xfec2)

      ? "RESUMEN ANTERIOR"
      ?
      /*
   ? "SALDO ANTERIOR:",Str(tSald_Ant,12,2)
   ? "COMPRAS ......:",Str(tCOMPRAS,12,2)
   ? "SELLADOS .....:",Str(tSELLADOS,12,2)
   ? "INTERESES ....:",Str(tINTERESES,12,2)
   ? "EXCESO .......:",Str(tEXCESO,12,2)
   ? "GASTOS .......:",Str(tGASTOS,12,2)
   ? "AJUSTES ......:",Str(tAJUSTE,12,2)
   ? "PAGOS ........:",Str(-tPAGOS,12,2)
   ? "DESCUENTOS ...:",Str(-tDESCUENTOS,12,2)
   */
      ? "SALDO ........:",Str(tSALD_ACT,12,2)
      ?
      ? "RESUMEN ACTUAL"
      ?
      ? "                ","    DIA(S)  ","   TOTAL    "
      ? "COMPRAS DEL MES:",Str(pCOMPENTR,12,2),Str(tCOMPENTR+pCOMPENTR,12,2)
      ? "COMPRAS FUTURAS:",Str(pCOMPFUTU,12,2),Str(tCOMPFUTU+pCOMPFUTU,12,2)
      ? "TOTAL DE COMPR.:",Str(pCOMPFUTU+pCOMPENTR,12,2),Str(tCOMPFUTU+pCOMPFUTU+tCOMPENTR+pCOMPENTR,12,2)
      ? "PAGOS .........:",Str(pPAGO,12,2)     ,Str(mPAGO+pPAGO,12,2)
      if mSELLADO<>0 .or. pSELLADO<>0
         ? "SELLADOS ......:",Str(pSELLADO,12,2)  ,Str(mSELLADO+pSELLADO,12,2)
      endif
      if mEXCESO<>0 .or. mEXCESO<>0
         ? "EXCESOS .......:" ,Str(pEXCESO,12,2)   ,Str(mEXCESO+pEXCESO,12,2)
      endif
      if mINTLIQ<>0 .or. pINTLIQ<>0
         ? "INTERES.LIQUIDA:" ,Str(pINTLIQ,12,2)   ,Str(mINTLIQ+pINTLIQ,12,2)
      endif
      if mINTCOB<>0 .or. pINTCOB<>0
         ? "INTERES.COBRAD.:" ,Str(pINTCOB,12,2)   ,Str(mINTCOB+pINTCOB,12,2)
      endif
      if mDEBAUT<>0 .or. pDEBAUT<>0
         ? "DEBITOS AUTOMAT:" ,Str(pDEBAUT,12,2)   ,Str(mDEBAUT+pDEBAUT,12,2)
      endif
      if mGASTOS<>0 .or. pGASTOS<>0
         ? "GASTOS ........:" ,Str(pGASTOS,12,2)   ,Str(mGASTOS+pGASTOS,12,2)
      endif
      if mGASREC<>0 .or. pGASREC<>0
         ? "GASTOS RECUPERA:" ,Str(pGASREC,12,2)   ,Str(mGASREC+pGASREC,12,2)
      endif
      if mPASEEF<>0 .or. pPASEEF<>0 .or. mRPASEEF<>0 .or. pRPASEEF<>0 .or. mXPASEEF<>0 .or. pXPASEEF<>0
         ? "PASES A LEGALES:" ,Str(pPASEEF,12,2)   ,Str(mPASEEF+pPASEEF,12,2) ,Str(pXPASEEF,12,2)   ,Str(mXPASEEF+pXPASEEF,12,2)
      endif
      if mDESCUE<>0 .or. pDESCUE<>0
         ? "DESCUENTOS ....:" ,Str(pDESCUE,12,2)   ,Str(mDESCUE+pDESCUE,12,2)
      endif
      if mAJUSTE<>0 .or. pAJUSTE<>0
         ? "AJUSTES .......:" ,Str(pAJUSTE,12,2)   ,Str(mAJUSTE+pAJUSTE,12,2)
      endif
      ?
      ? "SALDO RES.ANTER.",Str(tSALD_ACT+(tCOMPENTR+pCOMPENTR)-(mPAGO+pPAGO);
         +(mINTCOB+pINTCOB)+(mGASTOS+pGASTOS);
         -(mGASREC+pGASREC)-(mXPASEEF+pXPASEEF)-(mDESCUE+pDESCUE)+(mAJUSTE+pAJUSTE),12,2)
      ?
      ? "SALDO RES.PROXM.",Str(tSALD_ACT+(tCOMPENTR+pCOMPENTR)+(tCOMPFUTU+pCOMPFUTU)-(mPAGO+pPAGO)+(mSELLADO+pSELLADO);
         +(mEXCESO+pEXCESO)+(mINTLIQ+pINTLIQ)+(mINTCOB+pINTCOB)+(mDEBAUT+pDEBAUT)+(mGASTOS+pGASTOS);
         -(mGASREC+pGASREC)-(mPASEEF+pPASEEF)-(mDESCUE+pDESCUE)+(mAJUSTE+pAJUSTE),12,2)
      ?
      ? "SALDO PROYECTADO",Str(tSALD_ACT+(tCOMPENTR+pCOMPENTR)+(tCOMPFUTU+pCOMPFUTU)-(mPAGO+pPAGO)+(mSELLADO+pSELLADO);
         +(mEXCESO+pEXCESO)+(mINTLIQ+pINTLIQ)+(mINTCOB+pINTCOB)+(mDEBAUT+pDEBAUT)+(mGASTOS+pGASTOS);
         -(mGASREC+pGASREC)-(mPASEEF+pPASEEF)-(mDESCUE+pDESCUE)+(mAJUSTE+pAJUSTE),12,2)
      Eject
      endprn()
   endif
   restore screen from pan1
Return

procedure tit_saltarj(xfec1,xfec2)
   conhoj=conhoj+1
   ? nexpande(" SALDOS DE TARJETAS "+DTOC(xfec1)+" "+DTOC(xfec2))
   ? nnegrita(empresa)+"                                                     HOJA: "+str(conhoj,3)
   ? nNegrita("Fecha de emisión: "+dtoc(mydate()))
   ? Replicate('-',80)
return

Function LiqCobrador()
   Local Scr:= SaveScreen(),xFec1:= xFec2:= mydate(),h:= 1
   Local xcob:= 0
   Local xValor:= 0
   Local xCant:= 0
   While .t.
      nRecu(10,10,20,70)
      @ 11,11 Say "Fecha desde:" Get xFec1 valid !Empty(xFec1)
      @ 12,11 Say "      hasta:" Get xFec2 valid xFec2>=xFec1
      @ 13,11 Say "Cobrador:" Get xCob Picture "9999"
      @ 14,11 Say "Valor del Informe:" Get xValor Picture "99999.99"
      Read
      if lastkey()==27
         exit
      endif
      h:= 1
      StartPrn(,1)
      xcant:= 0
      Select infocob
      dbSetOrder(4)
      dbSeek(str(xcob,3)+dtos(xFec1),.t.)
      While !Eof() .and. codcob==xcob .and. feccar<=xfec2
         if !empty(alltrim(infocob->(informe1+informe2+informe3)))
            if h==1 .or. prow()>60
               if h>1
                  eject
               endif
               ? "                               Emitido el:",date(),time()
               ? "Liquidacion al cobrador:",cobrador->(cmpReturn(xcob,{|| nombre},1,.f.))
               ? "Periodo:",xFec1,xFec2,"                                  Hoja N§",str(h++,3)
               setcomp(.t.)
               ? "   DNI   CLIENTE           PEDIDO RECIBIDO FEC.INF. INFORME"
               setcomp(.f.)
            endif
            setcomp(.t.)
            ? infocob->titular,getnomcli(infocob->titular),infocob->feccob,infocob->feccar,infocob->fecinfo,infocob->DTA,alltrim(infocob->porque)
            ? "+->",alltrim(infocob->informe1),alltrim(infocob->informe2),alltrim(infocob->informe3)
            if !empty(infocob->(informe1t+informe2t+informe3t))
               ? "+->",infocob->fecinfot,alltrim(infocob->informe1t),alltrim(infocob->informe2t),alltrim(infocob->informe3t)
            endif
            setcomp(.f.)
            xCant++
         endif
         skip
         work()
      endDo
      ? "Total de Informes:",str(xCant,5),"  Importe:",str(xCant*xValor,10,2)
      dbSetOrder(1)
      Eject
      EndPrn()
   EndDo
   Restore Screen From Scr
Return

Function enabogado(cod,cre,titu,xxfec)
   local rta:= .f.
   if titu<>nil
      if en_ajt(titu)
         if caj_tarj->abogado<>4 .and. caj_tarj->fec3<=xxfec
            rta:= .t.
         endif
      endif
   else
      if en_ajc(cod,cre)
         if caj_cred->abogado<>4 .and. caj_tarj->fec3<=xxfec
            rta:= .t.
         endif
      endif
   endif
return rta


Function pagoenmoratoria(cod,cre,titu,fec1,fec2)
   local rta:= .f.
   if titu<>nil
      moratpag->(cmpReturn(Str(titu,8),,1,.t.))
      while moratpag->(!Eof() .and. titular==titu)
         if Rangos(moratpag->FecPago,fec1,fec2)
            rta:= .t.
            exit
         endif
         moratpag->(dbSkip())
      enddo
   else
      moracpag->(cmpReturn(cod+Str(cre,10),,1,.t.))
      while moracpag->(!Eof() .and. codop==cod .and. nrocred==cre)
         if Rangos(moracpag->FecPago,fec1,fec2)
            rta:= .t.
            exit
         endif
         moracpag->(dbSkip())
      enddo
   endif
return rta

Function craldia(nrec,cod,cred,fecin)
   local rta:= .f.,xrec,xsaldo,xsen,xrn,xfec,xcuot,xrrr
   mae_cred->(cmpreturn(cod+str(cred,10),,3,.f.))
   cta_cte->(dbSetOrder(1))
   xrrr:= cta_cte->(recno())
   cta_cte->(dbSeek(cod+str(cred,10),.f.))
   cta_cte->(dbSkip()) //para saltear el credito
   xsaldo:= 0
   xcuot:= 0
   xfecha:= ctod('')
   while cta_cte->(!Eof() .and. codop==cod .and. nrocred==cred)
      xrec:= cta_cte->recibo
      if xrec==nrec
         //ningun recibo anterior del cobrador puso al dia el credito
         cta_cte->(dbgoto(xrrr))
         return .f.
      endif
      if !rangos(cta_cte->fecalt,fecin,fecin+30)
         //no es un recibo de cobrador
         cta_cte->(dbSkip())
         work()
         Loop
      endif
      //pago con informe del cobrador ver si quedo al dia con este pago
      xcuot:= 0
      xfec:= ctod('')
      while cta_cte->(!Eof() .and. codop==cod .and. nrocred==cred .and. recibo==xrec)
         if vencimcuot(cta_cte->cuota) < cta_cte->fecalt
            //el pago es sobre una cuota vencida
            xcuot:= cta_cte->cuota
            xfec:= cta_cte->fecalt
         endif
         cta_cte->(dbSkip())
         work()
      enddo
      if xcuot==0
         //el recibo es sobre cuotas al dia y es un recibo del cobrador
         cta_cte->(dbgoto(xrrr))
         return .t.
      endif
      //el recibo es hasta la cuota xcuot (pagada con vencimiento)
      //ver si cancela la cuota y si la cuota siguiente no estaba vencida si la hubiere
      xrn:= cta_cte->(recno())
      xsen:= .f.
      xsaldo:= mae_cred->impcuota
      cta_cte->(dbSeek(cod+str(cred,10)+Str(xcuot,2),.f.))
      while cta_cte->(!Eof() .and. codop==cod .and. nrocred==cred .and. cuota==xcuot)
         xsaldo+= cta_cte->(debe-haber)
         if cta_cte->recibo==xrec
            xsen:= .t.
         else
            if xsen
               exit
            endif
         endif
         cta_cte->(dbSkip())
      enddo
      cta_cte->(dbGoto(xrn))
      if xsaldo<=1
         //la cuota fue cancelada con un recibo del cobrador
         if mae_cred->cuotas > xcuot
            //hay mas cuotas
            if vencimcuot(xcuot+1) >= xfec
               //la siguiente cuota no estaba vencida
               //el credito se puso al dia con un recibo del cobrador
               cta_cte->(dbgoto(xrrr))
               return .t.
            endif
         else
            //el credito es cancelado con este recibo
            cta_cte->(dbgoto(xrrr))
            return .t.
         endif
      endif
   enddo
   cta_cte->(dbgoto(xrrr))
Return .f.

Function traldia(nrec,titu,fecin)
   local rta:= .f.,rec,sald,fec1,fec2,totpag,senrec
   liquida->(dbsetorder(2))
   cta_tarj->(dbsetorder(1))
   cta_tarj->(dbSeek(str(titu,8)+dtos(fecin),.t.))
   while cta_tarj->(!Eof() .and. titular==titu .and. fecmov<=fecin+30)
      //todos los recibos son de cobrador //ver si alguno pone al dia al cliente
      if cta_Tarj->nrorec==nrec
         //ningun recibo del cobrador puso al dia al cliente
         return .f.
      endif
      if !empty(cta_tarj->nrorec)
         xxrec:= cta_tarj->nrorec
         ncierre(cta_tarj->fecmov,-1)
         peri:= cierres->(str(ano)+str(mes))
         fec1:= cierres->feccierre+1
         cierres->(dbSkip())
         fec2:= cierres->feccierre
         liquida->(dbSeek(str(titu,8)+peri,.f.))
         sald:= liquida->sald_Act
         if sald>=5
            senrec:= .f.
            totpag:= 0
            cta_tarj->(dbSeek(str(titu,8)+dtos(fec1),.t.))
            While (!Eof() .and. titular==titu .and. fecmov<=min(fec2,fecin+30))
               if cta_tarj->codint==10 .or. cta_tarj->codint==2
                  if recibo==xxrec
                     senrec:=.t.
                  else
                     if senrec
                        exit
                     endif
                  endif
                  totpag+= cta_tarj->haber-cta_tarj->debe
               endif
               cta_tarj->(dbSkip())
            enddo
            if totpag>=sald/2
               //con este recibo
               //se pone al dia el cliente
               return .t.
            endif
         else
            //el cliente estuvo al dia con un resumen
            return .f.
         endif
      endif
      cta_tarj->(dbSkip())
   enddo

Return rta

Procedure EncaReci4(nFec1,nFec2,hoja,cambiosuc)
   if hoja==1 .or. prow()>60 .or. cambiosuc
      if hoja>1
         eject
      endif
      ? "                               Emitido el:",date(),time()
      ?nExpande("Listado de Recibos Emitidos Con Cobrador")
      setcomp(.t.)
      ?empresa,"",direcc,"",telef,'    Período:',nfec1,'-',nfec2,'       Hoja:'+str(hoja,2)
      ?replicate("-",116)
      ?"Num.Crédito         Recibo         Fecha     Total Cobrador            Informe"
      ?"  Tarjeta "
      ?replicate("-",116)
      setcomp(.f.)
      hoja++
   endif
return

Function LCumple()
   local scr:= saveScreen()
   local xxop
   local _a
   local _m
   local _day2
   local lmandar
   xfec1:= xfec2:= space(5)
   procesos->(dbgobottom())
   while procesos->(!bof())
      if left(procesos->proceso,13)=="CARTA CUMPLEA" .and. alltrim(substr(procesos->detalle,13))=="PROCESADOR DE TEXTOS"
         xfec1:= substr(procesos->detalle,7,5)
         xm:= val(substr(xfec1,1,2))
         xd:= val(substr(xfec1,4,2))
         xfec1:= ctod(strzero(xd,2)+"/"+strzero(xm,2)+"/"+strzero(year(mydate()),4))+1
         xfec1:= left(dtoc(xfec1),5)
         exit
      endif
      procesos->(dbskip(-1))
   enddo
   While .t.
   nrecu(5,5,8,50)
   @ 6,6 Say "Fecha desde:" get xfec1 Picture "99/99" valid !empty(ctod(xfec1+'/99'))
   @ 7,6 Say "      hasta:" get xfec2 Picture "99/99" valid !empty(ctod(xfec2+'/99')) .and. ctod(xfec2+'/99') >= ctod(xfec1+'/99')
   read
   if lastkey()==27
      exit
   endif
   xxop:= confirm("Seleccione:",{"LISTADO","HOROSCOPO","ETIQUETAS","PROCESADOR DE TEXTOS"})
   aCli:= {}
   if lastkey()==27
      exit
   endif
   suerte1:= right(str(val(substr(time(),7,2))*5,10,0),2)
   suerte2:= right(str(seconds(),10,2),2)
   suerte3:= substr(str(seconds(),10,2),6,2)
   suerte:= "                                      "+suerte1+"   "+suerte2+"   "+suerte3
   h:= 1
   xfec1:= strtran(xfec1," ","0")
   xfec2:= strtran(xfec2," ","0")
   tperi:= xfec1+" - "+xfec2
   xfec1:= substr(xfec1,4)+"/"+left(xfec1,2)
   xfec2:= substr(xfec2,4)+"/"+left(xfec2,2)
   do case
      case xxop==1    
         ssop:= "LISTADO"
      case xxop==2    
         ssop:= "HOROSCOPO"
      case xxop==3    
         ssop:= "ETIQUETAS"
      case xxop==4
         ssop:= "PROCESADOR DE TEXTOS"
   endcase
   idp:= addproceso("CARTA CUMPLEAÃ‘OS    ",xfec1+" "+xfec2+" "+ssop)
   xp:= procesos->(recno())
   if xxop==1
      startprn(,1)
   else
      if xxop==2
         startprn(.f.,1)
      endif
   endif
   cup_item->(dbsetorder(3))
   _day2:= day(lstday(mydate()))
   _a:= year(lstday(mydate())+1)
   _m:= month(lstday(mydate())+1)
   mae_cli->(dbgotop())
   While mae_cli->(!Eof())
      cumple:= substr(dtos(mae_cli->fecnac),5)
      cumple:= left(cumple,2)+"/"+substr(cumple,3)
      lmandar:= .f.
      if cumple >= xfec1 .and. cumple <= xfec2 .and. empty(mae_cli->fecdef) .and. !("@"$mae_cli->email .and. "."$mae_cli->email)
         lmandar:= .t.
         if day(mae_cli->fecnac)>=23 .and. day(mae_cli->fecnac)<=_day2
            if tarjetas->(cmpreturn(mae_cli->codigo,,1,.f.))
               if !en_ajt(tarjetas->titular)
                  //ver si tiene cupones por entrar en la proxima liquidacion
                  if cup_item->(dbseek(str(tarjetas->titular,8)+str(_a,4)+str(_m,2),.f.))
                     //con cupones
                     lmandar:= .f.
                  endif
               endif
            endif
         endif
      endif	 
      if lmandar
         if xxop==1
            if h==1 .or. prow()>60
               if h>1
                  eject
               endif
               ? "Listado de Fechas de Cumpleaños              Hoja:",Str(H++,3)
               ? "Periodo",tperi
               setcomp(.t.)
               ? "-------------------------------------------------------------------------------"
               ? "DNI      NOMBRE                                   CUMPLEAÑOS TELEFONO   LEGALES"
               ? "-------------------------------------------------------------------------------"
               setcomp(.f.)
            Endif
            setcomp(.t.)
            ? mae_cli->codigo,mae_cli->nombre,mae_cli->fecnac,mae_cli->telefono
            //otros datos
            leg:= .f.
            if caj_tarj->(dbseek(mae_cli->codigo,.f.))
               leg:= .t.
            endif
            if bcaj_tar->(dbseek(mae_cli->codigo,.f.))
               leg:= .t.
            endif
            credcrap:= 0
            credfacil:= 0
            credfama:= 0
            if !leg
               mae_cred->(dbsetorder(1))
               if mae_Cred->(dbSeek(mae_cli->codigo,.f.))
                  while mae_cred->(!eof() .and. codsolic==mae_cli->codigo)
                     if caj_cred->(dbSeek(mae_cred->(CODOP+STR(NROCRED)),.f.))
                        leg:= .t.
                        exit
                     endif
                     mae_cred->(dbskip())
                  enddo
               endif
               if !leg
                  mae_cred->(dbsetorder(2))
                  if mae_Cred->(dbSeek(mae_cli->codigo,.f.))
                     while mae_cred->(!eof() .and. codgara==mae_cli->codigo)
                        if caj_cred->(dbSeek(mae_cred->(CODOP+STR(NROCRED)),.f.))
                           leg:= .t.
                           exit
                        endif
                        mae_cred->(dbskip())
                     enddo
                  endif
               endif
            endif
            ?? "¦"+if(leg,"LEG.","    ")+"¦"
            if mae_cli->nomandardo
               ?? " ERROR EN DOMICILIO"
            endif
            setcomp(.f.)
         else
            if !mae_cli->nomandardo
               //
               //calcular otros datos
               leg:= .f.
               if caj_tarj->(dbseek(mae_cli->codigo,.f.))
                  leg:= .t.
               endif
               if bcaj_tar->(dbseek(mae_cli->codigo,.f.))
                  leg:= .t.
               endif
               credcrap:= 0
               credfacil:= 0
               credfama:= 0
               if !leg
                  mae_cred->(dbsetorder(1))
                  if mae_Cred->(dbSeek(mae_cli->codigo,.f.))
                     while mae_cred->(!eof() .and. codsolic==mae_cli->codigo)
                        if caj_cred->(dbSeek(mae_cred->(CODOP+STR(NROCRED)),.f.))
                           leg:= .t.
                           exit
                        endif
                        mae_cred->(dbskip())
                     enddo
                  endif
                  if !leg
                     mae_cred->(dbsetorder(2))
                     if mae_Cred->(dbSeek(mae_cli->codigo,.f.))
                        while mae_cred->(!eof() .and. codgara==mae_cli->codigo)
                           if caj_cred->(dbSeek(mae_cred->(CODOP+STR(NROCRED)),.f.))
                              leg:= .t.
                              exit
                           endif
                           mae_cred->(dbskip())
                        enddo
                     endif
                  endif
               endif
               if !(leg)
                  if xxop==2
                     //
                     do case
                        case (substr(dtos(mae_cli->fecnac),5)>="0101" .and. substr(dtos(mae_cli->fecnac),5)<="0120") ;
                              .or. (substr(dtos(mae_cli->fecnac),5)>="1222" .and. substr(dtos(mae_cli->fecnac),5)<="1231")
                           nsigno:= "CAPRICORNIO"
                           nobs:= "PERSEVERANCIA - LEALTAD - RESPONSABILIDAD"
                        case substr(dtos(mae_cli->fecnac),5)>="0121" .and. substr(dtos(mae_cli->fecnac),5)<="0219"
                           nsigno:= "ACUARIO"
                           nobs:= "HUMANIDAD - AMABILIDAD - OBJETIVIDAD"
                        case substr(dtos(mae_cli->fecnac),5)>="0220" .and. substr(dtos(mae_cli->fecnac),5)<="0320"
                           nsigno:= "PISCIS"
                           nobs:= "IDEALISMO - COMPAÑERISMO - PACIFISMO"
                        case substr(dtos(mae_cli->fecnac),5)>="0321" .and. substr(dtos(mae_cli->fecnac),5)<="0420"
                           nsigno:= "ARIES"
                           nobs:= "ENERGIA - INDEPENDENCIA - AUDACIA"
                        case substr(dtos(mae_cli->fecnac),5)>="0421" .and. substr(dtos(mae_cli->fecnac),5)<="0521"
                           nsigno:= "TAURO"
                           nobs:= "MODERADO - HONESTO - CORAJE"
                        case substr(dtos(mae_cli->fecnac),5)>="0522" .and. substr(dtos(mae_cli->fecnac),5)<="0621"
                           nsigno:= "GEMINIS"
                           nobs:= "APTITUD - ALEGRIA - INTELECTUALIDAD"
                        case substr(dtos(mae_cli->fecnac),5)>="0622" .and. substr(dtos(mae_cli->fecnac),5)<="0723"
                           nsigno:= "CANCER"
                           nobs:= "TOLERANCIA - SERENIDAD - CONSTANCIA"
                        case substr(dtos(mae_cli->fecnac),5)>="0724" .and. substr(dtos(mae_cli->fecnac),5)<="0823"
                           nsigno:= "LEO"
                           nobs:= "CORAJE - SEGURIDAD - CONQUISTA"
                        case substr(dtos(mae_cli->fecnac),5)>="0824" .and. substr(dtos(mae_cli->fecnac),5)<="0923"
                           nsigno:= "VIRGO"
                           nobs:= "INTELIGENCIA - INTUICION - CRITICO"
                        case substr(dtos(mae_cli->fecnac),5)>="0924" .and. substr(dtos(mae_cli->fecnac),5)<="1023"
                           nsigno:= "LIBRA"
                           nobs:= "VERACIDAD - ARMONIA - DIPLOMACIA"
                        case substr(dtos(mae_cli->fecnac),5)>="1024" .and. substr(dtos(mae_cli->fecnac),5)<="1122"
                           nsigno:= "ESCORPIO"
                           nobs:= "DOMINIO - DETERMINACION - MAGNETISMO"
                        case substr(dtos(mae_cli->fecnac),5)>="1123" .and. substr(dtos(mae_cli->fecnac),5)<="1221"
                           nsigno:= "SAGITARIO"
                           nobs:= "OPTIMISMO - VITALIDAD - HONESTIDAD"
                     endcase
                     ?
                     ?
                     ?
                     ?
                     ? space(47),nExpande(padc(nSigno,11))
                     ? space(42),nComprime(nNegrita(padc(nObs,41)))
                     ?
                     ? nNegrita('     Señores:  '+mae_Cli->nombre)
                     ? nNegrita('     Domicilio:'+mae_cli->domicilio)
                     ? nNegrita('               Barrio '+Barrios->(CmpReturn(mae_cli->Barrio,{||Descrip})))
                     ? nNegrita('               '+Str(mae_cli->CodPost,4)+"-"+mae_cli->Localidad)
                     ?
                     ?
                     ?
                     ?
                     ?
                     ? nExpande(suerte)
                     eject
                  else
                     do case
                        case xxop==3
                           aAdd(aCli,mae_cli->(recno()))
                        case xxop==4
                           param->(nrlock())
                           ncar:= param->numcarta+1
                           param->numcarta:= ncar
                           param->(dbunlock())
                           param->(dbcommit())
                           //agregar a las cartas
                           if tarjetas->(cmpreturn(mae_cli->codigo,,1,.f.)) .and. tarjetas->titular==tarjetas->dni
                              if tarjetas->endomi
                                 Barrios->(CmpReturn(mae_cli->Barrio,{||Descrip}))
                                 AddCarta(ncar,mae_cli->codigo,"CUMPLE","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"CUMPLE","CUMPLE")
                              else
                                 Barrios->(CmpReturn(tarjetas->Barrio,{||Descrip}))
                                 AddCarta(ncar,mae_cli->codigo,"CUMPLE","",0,tarjetas->titular,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"CUMPLE","CUMPLE")
                              endif
                           else   
                              Barrios->(CmpReturn(mae_cli->Barrio,{||Descrip}))
                              AddCarta(ncar,mae_cli->codigo,"CUMPLE","",0,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"CUMPLE","CUMPLE")
                           endif   
                     endcase
                  endif
               endif
            endif
         endif
      endif
      mae_cli->(dbSkip())
      work()
   enddo
   do case
   case xxop==1
   eject
   case xxop==3
   xcol:= 1
   xFila:= 1
   aHoja:= {}
   For i:= 1 to len(acli)
   mae_cli->(dbGoto(aCli[i]))
   sobres->(ndbAppend())
   sobres->dni:= mae_cli->codigo
   sobres->fecha:= mydate()
   sobres->hora:= time()
   sobres->tiposobre:= 1
   sobres->codsob:= 67
   if xcol>3
      xcol:= 1
      xFila++
   endif
   if xFila>8
   Error("INSERTE ETIQUETAS EN HP 640")
   startprint(pchorrotinta,1)
   xFila:= 1
   For j:= 1 to min(len(aHoja),63)
   if right(str((j+5)/8,10,2),2)=="00"
      setComp(.t.)
      SetNegrita(.t.)
   endif
   for co:= 1 to 3
   ?? aHoja[j,co]," "
   endfor
   ?
   if j==40
      ?
   endif
   if right(str((j+5)/8,10,2),2)=="00"
      SetNegrita(.f.)
      setComp(.f.)
   endif
   EndFor
   endPrint()
   aHoja:= {}
   endif
   if xCol==1
      aAdd(aHoja,{"","",""})
      xPos:= len(aHoja)
      aAdd(aHoja,{"","",""})
      aAdd(aHoja,{"","",""})
      aAdd(aHoja,{"","",""})
      aAdd(aHoja,{"","",""})
      aAdd(aHoja,{"","",""})
      aAdd(aHoja,{"","",""})
      aAdd(aHoja,{"","",""})
   endif
   xStr:= padr(mae_cli->nombre,25)
   aHoja[xpos,xCol]:= xstr
   xStr:= padr(mae_cli->domicilio,53)
   aHoja[xpos+2,xCol]:= xstr
   if barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
      xStr:= padr(barrios->descrip,25)
      aHoja[xpos+3,xCol]:= xstr
      xStr:= padr("("+alltrim(str(mae_cli->codpost))+") "+mae_cli->localidad,25)
      aHoja[xpos+4,xcol]:= xstr
   else
      xStr:= padr("("+alltrim(str(mae_cli->codpost))+") "+mae_cli->localidad,25)
      aHoja[xpos+3,xcol]:= xstr
   endif
   xCol++
   endFor
   if len(aHoja)>=1
      Error("INSERTE ETIQUETAS EN HP 640")
      startprint(pchorrotinta,1)
      For j:= 1 to min(len(aHoja),63)
      if right(str((j+5)/8,10,2),2)=="00"
         setComp(.t.)
         SetNegrita(.t.)
      endif
      for co:= 1 to 3
      ?? aHoja[j,co]," "
      endfor
      ?
      if j==40
         ?
      endif
      if right(str((j+5)/8,10,2),2)=="00"
         SetNegrita(.f.)
         setComp(.f.)
      endif
      EndFor
      EndPrint()
   Endif
   endcase
   if xxop<>4
      if xxop==1
         endprn()
      else
         if xxop==3
            endprint()
         else
            endprn(,,,,,pChorroTinta)
         endif
      endif
   endif
   endproceso(,xp)
   dbunlockall()
   dbcommitall()
   exit
   endDo
   restore Screen From Scr
Return

Procedure BorraReloj()
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   xfec1:= xfec2:= mydate()
   While .t.
      nrecu(5,5,10,50,"BORRAR DATOS DE MARCACION DE RELOJ")
      @ 8,6 Say "Fecha desde:" get xfec1
      @ 9,6 Say "      hasta:" get xfec2
      read
      if lastkey()==27
         exit
      endif
      if confirm("Confirma Borrado de Reloj?",{"Si","No"})==1
         auditor(n_UserID(),"BORRAR RELOJ: "+dtoc(xfec1)+" / "+dtoc(xfec2))
         reloj->(dbsetorder(3))
         reloj->(dbSeek(dtos(xfec1),.t.))
         While reloj->(!eof() .and. fecha<=xfec2)
            if reloj->userid<>"1D000001"
               reloj->(nrlock())
               reloj->(dbDelete())
               reloj->(dbunlock())
            endif
            reloj->(dbskip())
            work()
         enddo
         auditor(n_UserID(),"FIN DE BORRAR RELOJ: "+dtoc(xfec1)+" / "+dtoc(xfec2))
      endif
   enddo
Return

Function lstReloj()
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   xfec1:= xfec2:= mydate()
   While .t.
      nrecu(5,5,10,50)
      @ 6,6 Say "Fecha desde:" get xfec1
      @ 7,6 Say "      hasta:" get xfec2
      read
      if lastkey()==27
         exit
      endif
      startprn(,1)
      ? "                               Emitido el:",date(),time()
      ? "CONTROL DE INGRESOS/EGRESOS DEL PERSONAL "
      ? "-----------------------------------------"
      ? "EMPLEADO              FECHA     HORA  I/E"
      ? "-----------------------------------------"
      reloj->(dbsetorder(3))
      reloj->(dbSeek(dtos(xfec1),.t.))
      While reloj->(!eof() .and. fecha<=xfec2)
         if reloj->userid<>"1D000001"
            ? padc(n_WhoAmI(reloj->UserID),20),fecha,hora,ing_egr
         endif
         reloj->(dbskip())
      enddo
      eject()
      endprn()
   enddo
Return

Function lstHorasMens()
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   xfec1:= xfec2:= mydate()
   While .t.
      nrecu(5,5,10,50)
      @ 6,6 Say "Fecha desde:" get xfec1
      @ 7,6 Say "      hasta:" get xfec2
      read
      if lastkey()==27
         exit
      endif
      h:= 1
      startprn(,1)
      Select reloj
      reloj->(dbsetorder(2))
      reloj->(dbSeek(dtos(xfec1),.t.))
      tmpntx:= getnomdbfaux('reloj','.ntx')
      //set filter to fecha>=xfec1 .and. fecha<=xfec2
      auxi:= '"'+dtos(xfec2)+'"'
      index on userid+dtos(fecha)+hora to (tmpntx) while dtos(fecha)<=&auxi for userid<>"1D000001"
      While reloj->(!eof())
         TitCtrlHs(@h)
         ? padc(n_WhoAmI(reloj->UserID),20)
         xuid:= userid
         xtothu:= 0
         xtothe:= 0
         xtotrhe:= 0
         xfecctrl:= xfec1
         While reloj->(!Eof() .and. userid==xuid)
            xfec:= fecha
            xie:= .t.
            cantmarc:= 0
            xtothoras:= 0
            While xfecctrl<fecha
               if dow(xfecctrl)<>1
                  TitCtrlHs(@h)
                  setcomp(.t.)
                  ? space(10),left(cdow(xfecctrl),3),xfecctrl," INASISTENCIA "
                  setcomp(.f.)
               endif
               xfecctrl++
            EndDo
            xfecctrl:= fecha+1
            TitCtrlHs(@h)
            setcomp(.t.)
            xxfec:= fecha
            xferiado:= feriado->(cmpreturn(xxfec,,1,.f.))
            ? space(10),left(cdow(fecha),3),fecha
            hora1:= hora2:= hora3:= hora4:= space(8)
            While reloj->(!Eof() .and. userid==xuid .and. xfec==fecha)
               ?? "",left(hora,5)
               cantmarc++
               do case
                  case cantmarc==1
                     min1:= val(substr(hora,4,2))
                     hor1:= val(substr(hora,1,2))
                     hora1:= hora
                  case cantmarc==2
                     min2:= val(substr(hora,4,2))
                     hor2:= val(substr(hora,1,2))
                     hora2:= hora
                  case cantmarc==3
                     min3:= val(substr(hora,4,2))
                     hor3:= val(substr(hora,1,2))
                     hora3:= hora
                  case cantmarc==4
                     min4:= val(substr(hora,4,2))
                     hor4:= val(substr(hora,1,2))
                     hora4:= hora
               endcase
               reloj->(dbskip())
            enddo
            xhe:= .f.
            xrhe:= .f.
            if cantmarc>=4
               if min1>=45
                  min1:= 0
                  hor1++
               else
                  if min1>=15 .and. min1<=30
                     min1:= 30
                  endif
               endif
               hora1:= strtran(str(hor1,2)+":"+str(min1,2)," ","0")
               if min2>=0 .and. min2<=15
                  min2:= 0
               else
                  if min2>=30 .and. min2<=45
                     min2:= 30
                  endif
               endif
               hora2:= strtran(str(hor2,2)+":"+str(min2,2)," ","0")
               xtothoras:= difHoras(hora1,hora2)
               if min3>=45
                  min3:= 0
                  hor3++
               else
                  if min3>=15 .and. min3<=30
                     min3:= 30
                  endif
               endif
               hora3:= strtran(str(hor3,2)+":"+str(min3,2)," ","0")
               if min4>=0 .and. min4<=15
                  min4:= 0
               else
                  if min4>=30 .and. min4<=45
                     min4:= 30
                  endif
               endif
               hora4:= strtran(str(hor4,2)+":"+str(min4,2)," ","0")
               xtothoras+= difHoras(hora3,hora4)
               if xferiado
                  xtothe+= xtothoras
                  xhe:= .t.
               else
                  if xtothoras-(60*8)>0
                     xtothe+= xtothoras-(60*8)
                     xhe:= .t.
                  endif
                  if dow(xxfec)<>7
                     if xtothoras-(60*8)<0
                        xtotrhe+= (60*8)-xtothoras
                        xrhe:= .t.
                     endif
                  endif
               endif
            else
               if cantmarc==2
                  if min1>=45
                     min1:= 0
                     hor1++
                  else
                     if min1>=15 .and. min1<=30
                        min1:= 30
                     endif
                  endif
                  hora1:= strtran(str(hor1,2)+":"+str(min1,2)," ","0")
                  if min2>=0 .and. min2<=15
                     min2:= 0
                  else
                     if min2>=30 .and. min2<=45
                        min2:= 30
                     endif
                  endif
                  hora2:= strtran(str(hor2,2)+":"+str(min2,2)," ","0")
                  xtothoras:= difHoras(hora1,hora2)
                  if xferiado
                     xtothe+= xtothoras
                     xhe:= .t.
                  else
                     if dow(xxfec)<>7
                        if xtothoras-(60*8)<0
                           xtotrhe+= (60*8)-xtothoras
                           xrhe:= .t.
                        endif
                     endif
                  endif
               endif
            endif
            ?? space(80-pcol())
            ?? left(hora1,5),left(hora2,5),left(hora3,5),left(hora4,5)
            ?? mtohm(xtothoras),str(cantmarc,2)
            if xferiado
               ?? "  "+alltrim(mtohm(xtothoras))
            else
               if xhe
                  ?? "  "+alltrim(mtohm(xtothoras-(60*8)))
               endif
               if xrhe
                  ?? " -"+alltrim(mtohm((60*8)-xtothoras))
               endif
            endif
            setcomp(.f.)
            xtothu+= xtothoras
         EndDo
         While xfecctrl<=xfec2
            if dow(xfecctrl)<>1
               TitCtrlHs(@h)
               setcomp(.t.)
               ? space(10),left(cdow(xfecctrl),3),xfecctrl," INASISTENCIA "
               setcomp(.f.)
            endif
            xfecctrl++
         EndDo
         TitCtrlHs(@h)
         ? "Total de horas:",mtohm(xtothu)," Horas  Extras ",alltrim(mtohm(xtothe)),"-"+alltrim(mtohm(xtotrhe))
         if xtothe>xtotrhe
            ?? " =  "+alltrim(mtohm(xtothe-xtotrhe))
         else
            ?? " = -"+alltrim(mtohm(xtotrhe-xtothe))
         endif
         ?
      enddo
      eject
      endprn()
      //set filter to
      reloj->(nuse())
      ferase(tmpntx)
   enddo
Return

Function TitCtrlHs(h)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "                               Emitido el:",date(),time()
      ? "CONTROL DE INGRESOS/EGRESOS DEL PERSONAL                 Hoja",str(h++,3)
      ? "-----------------------------------------"
      ? "Periodo:",xfec1,xfec2
      ? "     EMPLEADO"
      SetComp(.t.)
      ? "------------------------------------------------------------------------------------------------"
      ? "             Fecha      Marcaciones del dia                                       Total de Horas"
      ? "------------------------------------------------------------------------------------------------"
      SetComp(.f.)
   endif
return

Function difHoras(xhd,xhh)
   local xmind
   local xminh
   xmind := (Val(SubStr(xhd,1,2))*60) + (Val(subStr(xhd,4,2)))
   xminh := (Val(SubStr(xhh,1,2))*60) + (Val(subStr(xhh,4,2)))
Return (xminh-xmind)

Function mtohm(x)
   local h:= int(x/60)
   local m:= x-(h*60)
return str(h,6)+"hs "+str(m,2)+"'"

Function lstBaseDatos()
   h:= 1
   if !n_Login()
      Return
   endif
   if !(Autorizado("SUPER"))
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   nRecu(5,5,10,70)
   xRec:= 0
   @ 6,6 Say "Registro desde:" get xRec
   read
   if lastkey()==27
      return
   endif
   if confirm("emite listado",{"Si","No"})==1
      startprn(,1)
      mae_cli->(dbSetorder(1))
      //mae_cli->(dbGotop())
      mae_cli->(dbSeek(10000,.t.))
      while mae_cli->(!eof())
         if mae_cli->(recno())>=xrec
            titBase(@h)
            SetComp(.t.)
            ? "¦"+Str(mae_cli->codigo)+"¦"+mae_cli->nombre
            If moroso->(dbSeek(rdni(mae_cli->codigo),.f.))
               xcansev:= 0
               while moroso->(!eof() .and. doc==rdni(mae_cli->codigo))
                  xcansev++
                  moroso->(dbSkip())
               enddo
            else
               xcansev:= 0
            Endif
            leg:= .f.
            if caj_tarj->(dbseek(mae_cli->codigo,.f.))
               leg:= .t.
            endif
            if bcaj_tar->(dbseek(mae_cli->codigo,.f.))
               leg:= .t.
            endif
            credcrap:= 0
            credfacil:= 0
            credfama:= 0
            mae_cred->(dbsetorder(1))
            if mae_Cred->(dbSeek(mae_cli->codigo,.f.))
               while mae_cred->(!eof() .and. codsolic==mae_cli->codigo)
                  if caj_cred->(dbSeek(mae_cred->(CODOP+STR(NROCRED)),.f.))
                     leg:= .t.
                     if empty(caj_cred->cancela)
                        if mae_cred->propio$"S "
                           credfacil++
                        endif
                        if mae_cred->propio$"N"
                           credcrap++
                        endif
                        if mae_cred->propio$"F"
                           credfama++
                        endif
                     endif
                  else
                     if mae_cred->cuotAdeu>0
                        if mae_cred->propio$"S "
                           credfacil++
                        endif
                        if mae_cred->propio$"N"
                           credcrap++
                        endif
                        if mae_cred->propio$"F"
                           credfama++
                        endif
                     endif
                  endif
                  mae_cred->(dbskip())
               enddo
            endif
            mae_cred->(dbsetorder(2))
            if mae_Cred->(dbSeek(mae_cli->codigo,.f.))
               while mae_cred->(!eof() .and. codgara==mae_cli->codigo)
                  if caj_cred->(dbSeek(mae_cred->(CODOP+STR(NROCRED)),.f.))
                     leg:= .t.
                  endif
                  mae_cred->(dbskip())
               enddo
            endif
            tblue:= .f.
            tfacil:= .f.
            //ver blue y facil card
            if btarjeta->(cmpreturn(mae_cli->codigo,,1,.f.))
               tblue:= .t.
            endif
            if tarjetas->(cmpreturn(mae_cli->codigo,,1,.f.))
               tfacil:= .t.
            endif
            ?? "¦"+Str(xcansev,5)+"¦"+if(tfacil,"FACIL CARD","          ")+"¦"+if(tblue,"BLUE","    ")+"¦"+if(leg,"LEG.","    ")+"¦"+str(credfacil,5)+"¦"+Str(credcrap,5)+"¦"+str(credfama,5)+"¦"
            ?? GetDomicilio()+"¦"
            SetComp(.f.)
         endif
         mae_cli->(dbSkip())
      enddo
      SetComp(.t.)
      ? "+-------------------------------------------------------------------------------------------------------------------------------------------------+"
      SetComp(.f.)
      SetLpi()
      eject
      endprn()
   endif
return

Function titbase(h)
   if h==1 .or. prow()>120
      if h>1
         SetComp(.t.)
         ? "+-------------------------------------------------------------------------------------------------------------------------------------------------+"
         SetComp(.f.)
         eject
      endif
      SetLpi()
      ? empresa
      ? "Fecha de emision",mydate(),"                Hoja",Str(h++,4)
      ?
      SetLpi(12)
      SetComp(.t.)
      ? "+-------------------------------------------------------------------------------------------------------------------------------------------------+"
      ? "¦        ¦                                        ¦     ¦               ¦    +----CREDITOS-----¦                                                  ¦"
      ? "¦DNI     ¦ NOMBRE                                 ¦SEVEN¦   TARJETAS    ¦LEG.¦FACIL  C.R.  FAMA¦ DOMICILIO                                        ¦"
      ? "+--------+----------------------------------------+-----+---------------+----+-----------------+--------------------------------------------------¦"
      //     12345678 1234567890123456789012345678901234567890 12345 FACIL CARD BLUE LEG. 12345 12345 12345 12345678901234567890123456789012345678901234567890
      SetComp(.f.)
   endif
return

Function GetDomicilio()
   Local rta:= ""
   rta+= AllTrim(mae_cli->domicilio)
   if barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
      rta+= " "+Alltrim(barrios->descrip)
   endif
   rta+= " ("+alltrim(str(mae_cli->codpost))+") "+alltrim(mae_cli->localidad)
return padr(rta,50)

Function lstSinCumple()
   h:= 1
   if !n_Login()
      Return
   endif
   if !(Autorizado("SUPER"))
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   if confirm("emite listado",{"Si","No"})==1
      startprn(,1)
      mae_cli->(dbSetorder(1))
      //mae_cli->(dbGotop())
      mae_cli->(dbSeek(10000,.t.))
      while mae_cli->(!eof())
         if empty(mae_cli->fecnac)
            ultcred:= ""
            mae_cred->(dbsetorder(1))
            mae_Cred->(dbSeek(mae_cli->codigo+1,.t.))
            mae_cred->(dbSkip(-1))
            pv:= .t.
            while mae_cred->(!Bof() .and. codsolic==mae_cli->codigo)
               if pv
                  ok:= .t.
                  if mae_Cred->propio=="N"
                     ok:= .f.
                  else
                     if caj_cred->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                        if !(caj_cred->abogado==0 .or. caj_cred->abogado==4)
                           ok:= .f.
                        endif
                     endif
                  endif
               else
                  ok:= .t.
               endif
               pv:= .f.
               if ok
                  ultcred:= mae_cred->(codop+" "+str(nrocred))
                  exit
               endif
               mae_cred->(dbSkip(-1))
            enddo
            if empty(ultcred)
               mae_cred->(dbsetorder(2))
               mae_Cred->(dbSeek(mae_cli->codigo+1,.t.))
               mae_cred->(dbSkip(-1))
               pv:= .t.
               while mae_cred->(!Bof() .and. codgara==mae_cli->codigo)
                  if pv
                     ok:= .t.
                     if mae_Cred->propio=="N"
                        ok:= .f.
                     else
                        if caj_cred->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                           if !(caj_cred->abogado==0 .or. caj_cred->abogado==4)
                              ok:= .f.
                           endif
                        endif
                     endif
                  else
                     ok:= .t.
                  endif
                  pv:= .f.
                  if ok
                     ultcred:= mae_cred->(codop+" "+str(nrocred))
                     exit
                  endif
                  mae_cred->(dbSkip(-1))
               enddo
            endif
            if !empty(ultcred)
               titSinCumpl(@h)
               ? Str(mae_cli->codigo)+"¦"+mae_cli->nombre+"¦"+ultcred
            endif
         endif
         mae_cli->(dbSkip())
         work()
      enddo
      eject
      endprn()
   endif
return

function titSinCumpl(h)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? empresa
      ? "Fecha de emision",mydate(),"                Hoja",Str(h++,4)
      ? "Listado de Clientes que no tienen registrado la fecha de nacim."
      ? "----------------------------------------------------------------"
      ? "DNI     ¦ NOMBRE                                 ¦ULT.CREDITO"
      ? "--------+----------------------------------------+--------------"
   endif
return

/*
//listado de creditos de comercios por vendedor
Procedure lstCredVend()
xfec1:= xfec2:= mydate()
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xfec1
   @ 7,6 Say "      hasta:" get xfec2 valid xfec2>=xfec1
   read
   if lastkey()==K_ESC
      exit
   endif
   h:= 1
   startprn(,1)
   select autoriza
   auxntx:= getnomdbfaux("AUTO",".NTX")
   auxi:= '"'+dtos(xfec1)+'"'
   auxi2:= '"'+dtos(xfec2)+'"'
   index on str(comercio)+vendedor to (auxntx) for dtos(fecha)>=&auxi. .and. dtos(fecha)<=&auxi2. .and. !empty(vendedor) .and. nrocred<>0
   gcapital:= 0
   gprestado:= 0
   gpremio:= 0
   while !Eof()
      ccapital:= 0
      cprestado:= 0
      cpremio:= 0
      xcom:= comercio
      xnomcom:= comercio->(cmpreturn(autoriza->comercio,{|| nombre},1,.f.))
      titcredcom(@h)
      ? comercio,xnomcom
      while !eof() .and. xcom==comercio
         xvendedor:= vendedor
         tcapital:= 0
         tprestado:= 0
         tpremio:= 0
         titcredcom(@h)
         ? "   ",nNegrita(xvendedor)
         while !eof() .and. xcom==comercio .and. vendedor==xvendedor
            if mae_cred->(cmpreturn(autoriza->(codopcre+str(nrocred)),,3,.f.))
               titcredcom(@h)
               ? nautor,padc(alltrim(codopcre)+"-"+alltrim(str(nrocred)),10),mae_cred->capital,mae_cred->cuotas,mae_Cred->impcuota,str(mae_cred->(cuotas*impcuota),10,2),str(PremioVend(mae_cred->capital,mae_cred->cuotas),8,2)
               tcapital+= mae_cred->capital
               tprestado+= mae_cred->(cuotas*impcuota)
               tpremio+= PremioVend(mae_cred->capital,mae_cred->cuotas)
               ccapital+= mae_cred->capital
               cprestado+= mae_cred->(cuotas*impcuota)
               cpremio+= PremioVend(mae_cred->capital,mae_Cred->cuotas)
               gcapital+= mae_cred->capital
               gprestado+= mae_cred->(cuotas*impcuota)
               gpremio+= PremioVend(mae_cred->capital,mae_cred->cuotas)
            endif
            dbskip()
         enddo
         ? "  TOTAL VENDEDOR:",nNegrita(xvendedor)
         ? "                     ",str(tcapital,10,2),"  ","        ",str(tprestado,10,2),str(tpremio,8,2)
      enddo
      ? "  TOTAL COMERCIO:",nNegrita(xnomcom)
      ? "                     ",str(ccapital,10,2),"  ","        ",str(cprestado,10,2),str(cpremio,8,2)
   enddo
   ? "  TOTAL GENERAL:     ",str(gcapital,10,2),"  ","        ",str(gprestado,10,2),str(gpremio,8,2)
   eject
   endprn()
   autoriza->(nuse())
   ferase(auxntx)
enddo
return
*/

//listado de creditos de comercios por vendedor
Procedure lstCredVend()
   xfec1:= xfec2:= mydate()
   While .t.
      xcomercio:= 0
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" get xfec1
      @ 7,6 Say "      hasta:" get xfec2 valid xfec2>=xfec1
      @ 8,6 Say "Comercio (-1 todos):" Get xcomercio Picture "99999" valid {|| xx:= xcomercio==-1 .or. ayuComercios(@xCOMERCIO),Say(COMERCIO->NOMBRE,8,35),xx}
      read
      if lastkey()==K_ESC
         exit
      endif
      h:= 1
      startprn(,1)
      gcapital:= 0
      gprestado:= 0
      gpremio:= 0
      aCreditos:={}
      select mae_Cred
      dbSetOrder(4)
      dbSeek(dtos(xfec1),.t.)
      while !Eof() .and. fecalta<=xfec2
         if !empty(mae_Cred->comercio) .and. !empty(mae_cred->vendedor)
            if xcomercio==-1 .or. mae_Cred->comercio==xcomercio
               xpremio:= PremioVend(mae_cred->capital,mae_Cred->cuotas,mae_Cred->fecalta)
               aAdd(aCreditos,{mae_cred->(recno()),mae_cred->vendedor,mae_cred->comercio,xpremio})
            endif
         endif
         dbskip()
      enddo
      aCreditos:= aSort(aCreditos,,,{|x,y| str(x[3],5)+x[2] < str(y[3],5)+y[2] })
      r:= 1
      while r <= len(aCreditos)
         ccapital:= 0
         cprestado:= 0
         cpremio:= 0
         xcom:= aCreditos[r,3]
         xnomcom:= comercio->(cmpreturn(xcom,{|| nombre},1,.f.))
         h:= 1
         titcredcom(@h)
         ? comercio,xnomcom
         while r <= len(aCreditos) .and. aCreditos[r,3]==xcom
            xvendedor:= aCreditos[r,2]
            tcapital:= 0
            tprestado:= 0
            tpremio:= 0
            titcredcom(@h)
            ? "   ",nNegrita(xvendedor)
            while r <= len(aCreditos) .and. aCreditos[r,3]==xcom .and. aCreditos[r,2]==xvendedor
               mae_cred->(dbgoto(aCreditos[r,1]))
               titcredcom(@h)
               ? nautor,padc(alltrim(codop)+"-"+alltrim(str(nrocred)),10),mae_cred->capital,mae_cred->cuotas,mae_Cred->impcuota,str(mae_cred->(cuotas*impcuota),10,2),str(PremioVend(mae_cred->capital,mae_Cred->cuotas,mae_Cred->fecalta),8,2)
               tcapital+= mae_cred->capital
               tprestado+= mae_cred->(cuotas*impcuota)
               tpremio+= PremioVend(mae_cred->capital,mae_cred->cuotas,mae_Cred->fecalta)
               ccapital+= mae_cred->capital
               cprestado+= mae_cred->(cuotas*impcuota)
               cpremio+= PremioVend(mae_cred->capital,mae_Cred->cuotas,mae_Cred->fecalta)
               r++
            enddo
            ? "  TOTAL VENDEDOR:",nNegrita(xvendedor)
            ? "                     ",str(tcapital,10,2),"  ","        ",str(tprestado,10,2),str(tpremio,8,2)
         enddo
         ? "  TOTAL COMERCIO:",nNegrita(xnomcom)
         ? "                     ",str(ccapital,10,2),"  ","        ",str(cprestado,10,2),str(cpremio,8,2)
         eject
      enddo
      endprn()
   enddo
return

procedure titcredcom(h)
   if h==1 .or.  prow()>60
      if h>1
         eject
      endif
      ? "                               Emitido el:",date(),time()
      ? nExpande(empresa)
      ? "Listado de Creditos por Comercio/Vendedor"
      ? "Periodo:",xfec1,xfec2,"               Hoja:",Str(h++,3)
      ? "--------------------------------------------------------------------"
      ? "COMERCIO"
      ? "    VENDEDOR"
      ? "AUTORIZAC.   CREDITO    CAPITAL CT IMP.CUOTA       TOTAL"
      ? "--------------------------------------------------------------------"
      //    1234567890 1234567890 1234567890 12 1234567890 1234567890
   endif
return

Function PremioVend(xcapital,xcuota,xfec)
   local rta:= 0
   do case
      case xcapital<=500
         rta:= 10
      case xcapital<=1000
         rta:= 20
         otherwise
         rta:= 25
   endcase
return rta

function titdj(h,xFecP1,xfecP2)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "                               Emitido el:",date(),time()
      ? nExpande(empresa),"                    Hoja N§",Str(h,3)
      ? "Control de Cargas de Ctas.Bancarias. Periodo:",xFecP1,xFecP2
      setComp(.t.)
      ? "-----------------------------------------------------------------------------------------------------------------------------------"
      ? "  N§ Cuenta    Nombre                                  Cta.Bancaria                    Abogado                                     "
      ? "-----------------------------------------------------------------------------------------------------------------------------------"
      setComp(.f.)
      h++
   endif
return

Procedure CtrlDepJud()
   local xfecP1
   local xfecP2
   local xabog
   xfecP1:= fstday(mydate())
   xfecP2:= mydate()
   xabog:= 0
   xtp:= ctod('')
   While .t.
   nRecu(5,5,9,70)
   @ 6,6 Say "Fecha desde:" color ngetcolor(6) Get xFecP1 valid !empty(xFecP1)
   @ 7,6 Say "      hasta:" color ngetcolor(6) Get xFecP2 valid xFecP1<=xFecP2
   @ 8,6 Say "    Abogado:" color ngetcolor(6) Get xabog Picture "99"
   read
   h:=1
   if lastkey()==27
      exit
   endif
   aReng:= {}
   mae_cred->(dbSetOrder(3))

   startprn(,1)
   select ctajud
   dbSetOrder(4)
   dbSeek(dtos(xFecP1),.t.)
   While !Eof() .and. Fecha<=xFecP2
      if empty(titular)
         mae_cred->(dBSeek(ctajud->(CODOP+STR(NROCRED,10)),.f.))
         caj_cred->(dBSeek(ctajud->(CODOP+STR(NROCRED,10)),.f.))
         if xabog==0 .or. caj_cred->abogado==xabog
            aAdd(aReng,{mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.)),"C",caj_cred->(recno()),ctabanc})
         endif
      else
         caj_tarj->(dBSeek(ctajud->(titular),.f.))
         if xabog==0 .or. caj_tarj->abogado==xabog
            aAdd(aReng,{mae_cli->(cmpreturn(ctajud->titular,{|| nombre},1,.f.)),"T",caj_tarj->(recno()),ctabanc})
         endif
      endif
      dbSkip()
      work()
   enddo

   aReng:= aSort(aReng,,,{|x,y| x[1]<y[1]})

   For iReng:= 1 to len(aReng)
   titdj(@h,xfecP1,xfecP2)
   if aReng[iReng,2]=="C"
      select caj_cred
      dbGoto(aReng[iReng,3])
      mae_cred->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
      setComp(.t.)
      ? codop,;
         nrocred,;
         mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.)),;
         aReng[iReng,4],;
         abogado->(cmpreturn(caj_cred->abogado,{|| nombre},1,.f.))
      setComp(.f.)
   else
      select caj_tarj
      dbGoto(aReng[iReng,3])
      setComp(.t.)
      ? "TARJ.",str(caj_Tarj->titular),;
         mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.)),;
         aReng[iReng,4],;
         abogado->(cmpreturn(caj_tarj->abogado,{|| nombre},1,.f.))
      setComp(.f.)
   endif
   endfor
   eject
   endprn()
   enddo
Return

Procedure BcoPedSalDepJud()  //revisar ctabanc
   //Depositos Judiciales sin pagos
   local xabog
   xabog:= 0
   ctrldep:= "S"
   ctrlpag:= "S"
   xft:= fstday(mydate())
   xfd:= mydate()
   xfh:= mydate()
   While .t.
   nRecu(5,5,11,70)
   @ 6,6 Say "Abogado:"  color ngetcolor(6) Get xAbog  Picture "999" Valid {|| xx:= AyuAbogado(@xAbog),Say(abogado->nombre,6,30),xx}
   @ 7,6 Say "Control de Depositos:" Get CtrlDep Picture "!" valid ctrldep$"SN"
   @ 8,6 Say "Control de Pagos:" Get CtrlPag Picture "!" valid ctrlpag$"SN"
   @ 9,6 Say "Fecha desde:" Get xfd
   @10,6 Say "      hasta:" Get xfh
   read
   h:=1
   if lastkey()==27
      exit
   endif
   xbonos:= confirm("cuentas de:",{"Pesos","Bonos","Ambas"})
   if xbonos==0
      Loop
   endif
   aLista:= {}
   mae_cred->(dbSetOrder(3))
   cta_cte->(dbSetOrder(1))
   Select CtaJud
   dbSetOrder(1)
   dbGoTop()
   While !Eof()
      xok := .t.
      auxicta:= AllTrim(ctabanc)
      do case
         case xbonos==1
            //pesos
            bok := !left(auxicta,1)$"12"
         case xbonos==2
            //bonos
            bok := left(auxicta,1)$"12"
            otherwise
            bok:= .t.
      endcase
      if bok
         if fecha>=xfd .and. fecha<=xfh
            bok:= .t.
         else
            bok:= .f.
         endif
      endif	
      if bok
         if empty(titular)
            //es credito
            if en_ajc(codop,nrocred) .and. caj_cred->abogado==xabog .and. empty(caj_cred->cancela) .and. empty(caj_cred->fec3)
               //veo que no haya informes de saldos o que el informe sea < 10
               if ctrldep=="S"
                  depjud->(dbSetOrder(1))
                  depjud->(dbSeek(caj_cred->(codop+str(nrocred))+dtos(xft),.t.))
                  if depjud->(codop+str(nrocred))==caj_cred->(codop+str(nrocred))
                     //hay informe
                     while depjud->(!Eof() .and. codop+str(nrocred)==caj_cred->(codop+str(nrocred)))
                        if depjud->ctabanc==ctajud->ctabanc .and. depjud->importe > 10
                           xok:= .f.
                           exit
                        endif
                        depjud->(dbSkip())
                     enddo
                  endif
               endif
               //veo que no haya pagos
               if xok
                  fultpago:= ctod('')
                  cta_cte->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
                  while cta_cte->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
                     if cta_cte->codint==2 ;
                           .and. left(cta_cte->recibo,2)=="B3"
                        if cta_cte->fecalt>fultpago
                           fultpago:= cta_cte->fecalt
                        endif
                     endif
                     cta_cte->(dbskip())
                     work()
                  enddo
                  if ctrlpag=="S"
                     if fultpago >= xft
                        xok:= .f.
                     endif
                  endif
               endif
            else
               xok:= .f.
            endif
            if xok
               mae_cred->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
               mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
               aAdd(aLista,{titular,codop,nrocred,mae_cli->codigo,mae_cli->nombre,ctabanc})
            endif
         else
            //es tarjeta
            if en_ajt(titular) .and. caj_tarj->abogado==xabog .and. empty(caj_tarj->cancela) .and. empty(caj_tarj->fec3)
               //veo que no haya informes de saldos o que el informe sea < 10
               if ctrldep=="S"
                  depjud->(dbSetOrder(1))
                  depjud->(dbSeek(caj_tarj->(str(titular))+dtos(xft),.t.))
                  if depjud->titular==caj_tarj->titular
                     //hay informe
                     while depjud->(!Eof() .and. titular==caj_tarj->titular)
                        if depjud->ctabanc==ctajud->ctabanc .and. depjud->importe > 10
                           xok:= .f.
                           exit
                        endif
                        depjud->(dbSkip())
                     enddo
                  endif
               endif
               if xok
                  fultpago:= ctod('')
                  aj_tarj->(dBSeek(str(caj_tarj->titular),.f.))
                  while aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
                     if aj_tarj->codint==2
                        if aj_tarj->fecmov>fultpago
                           fultpago:= aj_tarj->fecmov
                        endif
                     endif
                     aj_tarj->(dbSkip())
                     work()
                  endDo
                  if ctrldep=="S"
                     if fultpago >= xft
                        xok:= .f.
                     endif
                  endif
               endif
            else
               xok:= .f.
            endif
            if xok
               mae_cli->(cmpreturn(ctajud->titular,,1,.f.))
               aAdd(aLista,{titular,codop,nrocred,mae_cli->codigo,mae_cli->nombre,ctabanc})
            endif
         endif
      endif
      dbSkip()
   enddo
   if len(aLista)>0
      aLista:= aSort(aLista,,,{|x,y| x[5]+str(x[4],8) < y[5]+str(y[4],8) })
      startprn(,1)
      For xreng:= 1 to len(aLista)
      tBcoPedSalDepJud(@h,xabog)
      setComp(.t.)
      ? "      FACIL S.A. C/"+aLista[xreng,5]
      setComp(.f.)
      ?? " CTA.N§",nNegrita(aLista[xreng,6])
      endfor
      ?
      ?
      ?
      ? Space(40),Replicate('-',30)
      ? Space(40),padc(alltrim(abogado->nombre),30)
      ? Space(40),padc('M.P.'+alltrim(abogado->matricula),30)
      eject
      endprn()
   endif
   enddo
Return

function tBcoPedSalDepJud(h,xabog)
   if h==1 .or. prow()>55
      if h>1
         ?
         ?
         ?
         ? Space(40),Replicate('-',30)
         ? Space(40),padc(alltrim(abogado->nombre),30)
         ? Space(40),padc('M.P.'+alltrim(abogado->matricula),30)
         eject
      endif
      ? "                                   Cordoba, ",strfec
      ?
      ? "   Gerente Banco Provincia de Cordoba:"
      ?
      ? "                                      Solicitamos resumen de Saldos de los"
      ? "   siguientes folios:"
      h++
   endif
return

function titdjsp(h,xFecP1,xfecP2,xabog,xdiri)
   if h==1 .or. prow()>55
      if h>1
         if xdiri==2
            ?
            ?
            ?
            ? Space(40),Replicate('-',30)
            ? Space(40),padc(alltrim(abogado->nombre),30)
            ? Space(40),padc('M.P.'+alltrim(abogado->matricula),30)
         endif
         eject
      endif
      if xdiri==1
         ? nExpande(empresa),"                    Hoja N§",Str(h,3)
         ?
      else
         ? "                                   Cordoba, ",strfec
         ?
         ? "   Gerente Banco Provincia de Cordoba:"
         ?
         ? "                                      Solicitamos resumen de Saldos de los"
         ? "   siguientes folios:"
      endif
      if h==1
         if xdiri==1
            ? "Dr.:",abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
            ?
            ? "                      Solicitamos informacion de los siguientes creditos"
            ? "pasados a juicio que no registran pagos. Periodo:",xFecP1,xFecP2
            ?
         endif
      endif
      if xdiri==1
         setComp(.t.)
         ? "--------------------------------------------------------------------"
         ? "  N§ Cuenta    Nombre                                  Cta.Bancaria "
         ? "--------------------------------------------------------------------"
         setComp(.f.)
      endif
      h++
   endif
return

Procedure DepJudSinPag()  //revisar ctabanc
   //Depositos Judiciales sin pagos
   local xfecP1
   local xfecP2
   local xabog
   local xdiri
   xfecP1:= fstday(mydate())
   xfecP2:= mydate()
   xfecCB1:= fstday(mydate())
   xfecCB2:= mydate()
   xabog:= 0
   xtp:= ctod('')
   While .t.
      nRecu(5,5,11,70)
      @ 6,6 Say "Abogado:"  color ngetcolor(6) Get xAbog  Picture "999" Valid {|| xx:= AyuAbogado(@xAbog),Say(abogado->nombre,6,30),xx}
      @ 7,6 Say "Pagos desde:" color ngetcolor(6) Get xFecP1 valid !empty(xFecP1)
      @ 8,6 Say "      hasta:" color ngetcolor(6) Get xFecP2 valid xFecP1<=xFecP2
      @ 9,6 Say "Carga de Cta.Banc. desde:" color ngetcolor(6) Get xFecCB1 valid !empty(xFecCB1)
      @10,6 Say "                   hasta:" color ngetcolor(6) Get xFecCB2 valid xFecCB1<=xFecCB2
      read
      h:=1
      if lastkey()==27
         exit
      endif
      xdiri:=confirm("Dirijido al",{"Abogado","Banco"})
      if xdiri==0
         Loop
      endif
      mae_cred->(dbSetOrder(3))
      cta_cte->(dbSetOrder(1))
      ctajud->(dbSetOrder(2))
      select caj_cred
      set filter to abogado==xabog .and. propio$"S " .and. empty(cancela) .and. empty(fec3) .and. (fecban>=xFecCB1 .and. fecban<=xFecCB2)
      startprn(,1)
      dbGotop()
      While !Eof()
         xok:= .f.
         xctaban:= ""
         if xccb=="S"
            xok:= ctajud->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
            while ctajud->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
               xctaban+= alltrim(ctajud->ctabanc)+" - "
               ctajud->(dbSkip())
            enddo
         else
            xok:= !ctajud->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
         endif
         if xok
            xpago:= 0
            fultpago:= ctod('')
            cta_cte->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
            while cta_cte->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
               if cta_cte->codint==2 ;
                     .and. cta_cte->fecalt>=xFecP1 ;
                     .and. cta_Cte->fecalt<=xFecP2 ;
                     .and. left(cta_cte->recibo,2)=="B3"
                  if cta_cte->fecalt>fultpago
                     fultpago:= cta_cte->fecalt
                  endif
                  xpago+= cta_cte->(haber-debe)
               endif
               cta_cte->(dbskip())
               work()
            enddo
            if empty(fultpago)
               titdjsp(@h,xfecP1,xfecP2,xabog,xdiri)
               mae_cred->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
               if xdiri==1
                  setComp(.t.)
                  ? codop,;
                     nrocred,;
                     mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.)),;
                     xctaban
                  setComp(.f.)
               else
                  setComp(.t.)
                  ? "      FACIL S.A. C/"+mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
                  setComp(.f.)
                  ?? " CTA.N§",nNegrita(xctaban)
               endif
            endif
         endif
         dbSkip()
      enddo
      aj_Tarj->(DbSetOrder(1))
      ctajud->(dbSetOrder(3))
      select caj_tarj
      set filter to abogado==xabog .and. empty(cancela) .and. empty(fec3) .and. (fecban>=xFecCB1 .and. fecban<=xFecCB2)
      dbGotop()
      While !Eof()
         xok:= .f.
         xctaban:= ""
         if xccb=="S"
            xok:= ctajud->(dBSeek(caj_tarj->(STR(TITULAR)),.f.))
            while ctajud->(!Eof() .and. Titular==caj_tarj->titular)
               xctaban+= alltrim(ctajud->ctabanc)+" - "
               ctajud->(dbSkip())
            enddo
         else
            xok:= !ctajud->(dBSeek(caj_tarj->(STR(TITULAR)),.f.))
         endif
         if xok
            xpago:= 0
            fultpago:= ctod('')
            aj_tarj->(dBSeek(str(caj_tarj->titular),.f.))
            while aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
               if aj_tarj->codint==2 ;
                     .and. aj_tarj->fecmov>=xFecP1 ;
                     .and. aj_tarj->fecmov<=xFecP2
                  if aj_tarj->fecmov>fultpago
                     fultpago:= aj_tarj->fecmov
                  endif
               endif
               aj_tarj->(dbSkip())
               work()
            endDo
            if empty(fultpago)
               titdjsp(@h,xfecP1,xfecP2,xabog,xdiri)
               if xdiri==1
                  setComp(.t.)
                  ? "TARJ.",str(caj_Tarj->titular),;
                     mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.)),;
                     xctaban
                  setComp(.f.)
               else
                  setComp(.t.)
                  ? "      FACIL S.A. C/"+mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.))
                  setComp(.f.)
                  ?? " CTA.N§",nNegrita(xctaban)
               endif
            endif
         endif
         dbSkip()
      enddo
      if xdiri==2
         ?
         ?
         ?
         ? Space(40),Replicate('-',30)
         ? Space(40),padc(alltrim(abogado->nombre),30)
         ? Space(40),padc('M.P.'+alltrim(abogado->matricula),30)
      endif
      eject
      endprn()
   enddo
Return


function titsp(h,xfec2,xabog,xtp)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? nExpande(empresa),"                    Hoja N§",Str(h,3)
      ?
      if h==1
         ? "Dr.:",abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
         ?
         if empty(xtp)
            ? "                      Solicitamos informacion de los siguientes creditos"
            ? "pasados a juicio que no registran pagos"
         else
            ? "                      Solicitamos informacion de los siguientes creditos"
            ? "pasados a juicio cuya ultima fecha de pago fue:"
         endif
         ?
         //? "Juicios hasta:",xfec2
      endif
      SetComp(.t.)
      if empty(xtp)
         ? "--------------------------------------------------------------------------------------------"
         ? "  N§ Credito        Nombre                              Fecha Juicio Cta.Bancaria           "
         ? "--------------------------------------------------------------------------------------------"
      else
         ? "--------------------------------------------------------------------------------------------"
         ? "  N§ Credito        Nombre                              Ultimo Pago  Cta.Bancaria           "
         ? "--------------------------------------------------------------------------------------------"
      endif
      SetComp(.f.)
      h++
   endif
return

Procedure InfMovVarios()
   Local Scr:= saveScreen()
   local fec1:= mydate()
   if !n_Login()
      Return
   endif
   if !Autorizado({"SUPER","SUPLENTE"})
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha:" Get fec1 Valid !Empty(fec1)
   read
   if lastkey()==27
      exit
   endif
   h:= 1
   startprn(,1)
   if fec1>=ctod("28/01/2002")
      //ver caja de matilde
      titMovCaj(@h,fec1)
      salp:= sald:= salb:= 0
      saladm->(dbSeek(fec1,.t.))
      saladm->(dbSkip(-1))
      ? "Caja Administracion: ",fec1
      setcomp(.t.)
      ? "------------------------------------------------------------------------------------"
      ? "COMPROB.     DETALLE     FECHA            TOTAL          PESOS      DOLARES        EUROS"
      ? "------------------------------------------------------------------------------------"
      // 123456789012 1234567890 12345678 12345678901234 12345678901234 123456789012 123456789012
      ? "             SALDO ANT.",saladm->fecha,saladm->saldo,saladm->psaldo,saladm->dsaldo,saladm->esaldo
      setcomp(.f.)
      salp:= saladm->psaldo
      sald:= saladm->dsaldo
      sale:= saladm->esaldo
      salb:= saladm->bsaldo
      salbn:= saladm->bnsaldo
      select transval
      dbSetOrder(1)
      dbSeek(dtos(fec1),.T.)
      while !Eof() .and. Fecha<=fec1
         titMovCaj(@h,fec1)
         if destino==0 
            if sucursal<>0
               if ingegr=="I"
                  setcomp(.t.)
                  ? str(id,12),"MOV.A CAJA",fecha,str(-(pesos+valep+cheques+dolar+euros+valed+bonos+lecop+valeb),14,2),str(-(pesos+valep+cheques),14,2),str(-(dolar+valed),12,2),str(-(euros),12,2)
                  setcomp(.f.)
                  salp-= pesos+valep+cheques
                  sald-= dolar+valed
                  sale-= euros
                  salb-= bonos+valeb
                  salbn-= lecop
               else
                  setcomp(.t.)
                  ? str(id,12),"MOV.DE CAJ",fecha,str(pesos+valep+cheques+dolar+valed+bonos+lecop+valeb,14,2),str(pesos+valep+cheques,14,2),str(dolar+valed,12,2),str(euros,12,2)
                  setcomp(.f.)
                  salp+= pesos+valep+cheques
                  sald+= dolar+valed
                  sale+= euros
                  salb+= bonos+valeb
                  salbn+= lecop
               endif
            else
               //canje de moneda en echo en administracion
               xmov:= "MOV.VARIOS"
               do case
                  case ingegr=="C"
                     xmov:= "CANJE VAL."
                  case ingegr=="R"
                     xmov:= "RETIRO FON"
                  case ingegr=="A"
                     xmov:= "APORTE FON"
               endcase
               setcomp(.t.)
               ? str(id,12),xmov,fecha,str(pesos+valep+cheques+dolar+valed+bonos+lecop+valeb,14,2),str(pesos+valep+cheques,14,2),str(dolar+valed,12,2),str(euros,12,2)
               setcomp(.f.)
               salp+= pesos+valep+cheques
               sald+= dolar+valed
               sale+= euros
               salb+= bonos+valeb
               salbn+= lecop 	  
            endif
         endif 
         dbSkip()
         work()
      Enddo
      select depobco
      dbSetOrder(1)
      if dbSeek(dtos(fec1),.f.)
         while !Eof() .and. Fecha<=fec1
            titMovCaj(@h,fec1)
            setcomp(.t.)
            if depext=="E"
               ? str(id,12),depext+str(id,5)+"/"+left(bco,3),fecha,str(monto,14,2)
               do case
                  case moneda=="D"
                     ?? "",Str(0,14,2),Str(monto,12,2),Str(0,12)
                     sald+= monto
                  case moneda=="E"
                     ?? "",Str(0,14,2),Str(0,12,2),Str(monto,12)
                     sale+= monto
                  case moneda=="B"
                     ?? "",Str(0,144,2),Str(0,12,2),Str(0,12,2),Str(monto,12,2),Str(0,12)
                     salb+= monto
                  case moneda=="N"
                     ?? "",Str(0,14,2),Str(0,12,2),Str(0,12,2),Str(0,12),Str(monto,12,2)
                     salbn+= monto
                  otherwise
                     ?? "",Str(monto,14,2),Str(0,12,2),Str(0,12,2),Str(0,12,2),Str(0,12)
                     salp+= monto
               endcase
            else
               ? str(id,12),depext+str(id,5)+"/"+left(bco,3),fecha,str(-monto,14,2)
               do case
                  case moneda=="D"
                     ?? "",Str(0,14,2),Str(-monto,12,2),Str(0,12,2)
                     sald-= monto
                  case moneda=="B"
                     ?? "",Str(0,14,2),Str(0,12,2),Str(0,12,2),Str(-monto,12,2),Str(0,12,2)
                     salb-= monto
                  case moneda=="N"
                     ?? "",Str(0,14,2),Str(0,12,2),Str(0,12,2),Str(0,12,2),Str(-monto,12,2)
                     salbn-= monto
                  case moneda=="E"
                     ?? "",Str(0,14,2),Str(0,12,2),Str(-monto,12,2)
                     sale-= monto
                  otherwise
                     ?? "",Str(-monto,14,2),Str(0,12,2),Str(0,12,2),Str(0,12,2),Str(0,12,2)
                     salp-= monto
               endcase
            endif
            setcomp(.f.)
            dbSkip()
            work()
         Enddo
      ENDIF
      //ver si hay plazos fijos
      if fec1>ctod("29/01/2004")
         plazofij->(dbSetOrder(2))
         plazofij->(DBSeek(Dtos(fec1),.t.))
         while plazofij->(!EOF() .and. fecha==fec1)
            if plazofij->interno==0
               titMovCaj(@h,fec1)
               setcomp(.t.)
               if plazofij->moneda=="D"
                  ? "PF"+str(plazofij->id,10),dtoc(plazofij->vto)+"  ",plazofij->fecha,str(-plazofij->importe,14,2)
                  ?? "",Str(0,14,2),Str(-plazofij->importe,12,2),Str(0,12,2),Str(0,12,2)
                  sald-= plazofij->importe
               else
                  ? "PF"+str(plazofij->id,10),dtoc(plazofij->vto)+"  ",plazofij->fecha,str(-plazofij->importe,14,2)
                  ?? "",Str(-plazofij->importe,14,2),Str(0,12,2),Str(0,12,2),Str(0,12,2)
                  salp-= plazofij->importe
               endif
               setcomp(.f.)
            endif
            plazofij->(dbSkip())
         enddo
         plazofij->(dbSetOrder(3))
         plazofij->(DBSeek(Dtos(fec1),.t.))
         while plazofij->(!EOF() .and. feccob==fec1)
            if plazofij->interno==0
               titMovCaj(@h,fec1)
               setcomp(.t.)
               if plazofij->moneda=="D"
                  ? "PF"+str(plazofij->id,10),dtoc(plazofij->fecha)+"  ",plazofij->feccob,str(plazofij->(importe+intgan-retgan),14,2)
                  ?? "",Str(0,14,2),Str(plazofij->(importe+intgan-retgan),12,2),Str(0,12,2),Str(0,12,2)
                  sald+= plazofij->(importe+intgan-retgan)
               else
                  ? "PF"+str(plazofij->id,10),dtoc(plazofij->fecha)+"  ",plazofij->feccob,str(plazofij->(importe+intgan-retgan),14,2)
                  ?? "",Str(plazofij->(importe+intgan-retgan),14,2),Str(0,12,2),Str(0,12,2),Str(0,12,2)
                  salp+= plazofij->(importe+intgan-retgan)
               endif
               setcomp(.f.)
            endif
            plazofij->(dbSkip())
         enddo
      endif

      titMovCaj(@h,fec1)
      setcomp(.t.)
      ? "             SALDO ACT.",fec1,str(salp+sald+sale+salb+salbn,14,2),str(salp,14,2),str(sald,12,2),str(sale,12,2)
      setcomp(.f.)
      //fin ver caja de matilde
   endif
   /// pases entre suc
   ? "PASES ENTRE SUCURSALES"
   select transval
   dbSetOrder(1)
   dbSeek(dtos(fec1),.T.)
   while !Eof() .and. Fecha<=fec1
      titMovCaj(@h,fec1)
      if destino<>0
         if ingegr=="I"
            setcomp(.t.)
            ? str(id,12),"De "+str(destino,2)+" a "+str(sucursal,2),fecha,str((pesos+valep+cheques+euros+dolar+valed+bonos+lecop+valeb),14,2),str((pesos+valep+cheques),14,2),str((dolar+valed),12,2),str(euros,12,2)
            setcomp(.f.)
         else
            setcomp(.t.)
            ? str(id,12),"De "+str(sucursal,2)+" a "+str(destino,2),fecha,str(pesos+valep+cheques+euros+dolar+valed+bonos+lecop+valeb,14,2),str(pesos+valep+cheques,14,2),str(dolar+valed,12,2),str(euros,12,2)
            setcomp(.f.)
         endif
      endif 
      dbSkip()
      work()
   Enddo

   /// fin pases

   ///cambios de moneda
   totip:= totib:= totibn:= totid:= totie:= 0
   totep:= toteb:= totebn:= toted:= totee:= 0
   select cam_mon
   dbSetOrder(1)
   if dbSeek(dtos(fec1),.F.)
      titMovCaj(@h,fec1)
      ? "CAMBIO DE MONEDA"
      ? "------------------------------------------------------------------------------"
      ? "N§ OP.     OPERACION"
      ? "------------------------------------------------------------------------------"
      while !Eof() .and. Fecha<=fec1
         xaccion:= ""
         do case
            case MONEDA==1
               xmon1:= "D"
            case MONEDA==2
               xmon1:= "B"
            case MONEDA==3
               xmon1:= "L"
            case MONEDA==5
               xmon1:= "E"
         endcase
         do case
            case MONPOR==1
               xmon2:= "D"
            case MONPOR==2
               xmon2:= "B"
            case MONPOR==3
               xmon2:= "L"
            case MONPOR==4
               xmon2:= "P"
            case MONPOR==5
               xmon2:= "E"
         endcase
         if CV==1 //compra
            do case
               case MONEDA==1     //1-dolar
                  do case
                     case MONPOR==1    //dolar
                        xAccion:= "ING.DOLAR - EGR.DOLAR"
                        totid+= IMPOR1
                        toted+= IMPOR2
                     case MONPOR==2    //lecor
                        xAccion:= "ING.DOLAR - EGR.LECOR"
                        totid+= IMPOR1
                        toteb+= IMPOR2
                     case MONPOR==3    //lecop
                        xAccion:= "ING.DOLAR - EGR.LECOP"
                        totid+= IMPOR1
                        totebn+= IMPOR2
                     case MONPOR==4    //pesos
                        xAccion:= "ING.DOLAR - EGR.PESOS"
                        totid+= IMPOR1
                        totep+= IMPOR2
                     case MONPOR==5    //euros
                        xAccion:= "ING.DOLAR - EGR.EUROS"
                        totid+= IMPOR1
                        totee+= IMPOR2
                  endcase
               case MONEDA==2     //2-lecor
                  do case
                     case MONPOR==1    //dolar
                        xAccion:= "ING.LECOR - EGR.DOLAR"
                        totib+= IMPOR1
                        toted+= IMPOR2
                     case MONPOR==2    //lecor
                        xAccion:= "ING.LECOR - EGR.LECOR"
                        totib+= IMPOR1
                        toteb+= IMPOR2
                     case MONPOR==3    //lecop
                        xAccion:= "ING.LECOR - EGR.LECOP"
                        totib+= IMPOR1
                        totebn+= IMPOR2
                     case MONPOR==4    //pesos
                        xAccion:= "ING.LECOR - EGR.PESOS"
                        totib+= IMPOR1
                        totep+= IMPOR2
                     case MONPOR==5    //euros
                        xAccion:= "ING.LECOR - EGR.EUROS"
                        totib+= IMPOR1
                        totee+= IMPOR2
                  endcase
               case MONEDA==3     //3-lecop
                  do case
                     case MONPOR==1    //dolar
                        xAccion:= "ING.LECOP - EGR.DOLAR"
                        totibn+= IMPOR1
                        toted+= IMPOR2
                     case MONPOR==2    //lecor
                        xAccion:= "ING.LECOP - EGR.LECOR"
                        totibn+= IMPOR1
                        toteb+= IMPOR2
                     case MONPOR==3    //lecop
                        xAccion:= "ING.LECOP - EGR.LECOP"
                        totibn+= IMPOR1
                        totebn+= IMPOR2
                     case MONPOR==4    //pesos
                        xAccion:= "ING.LECOP - EGR.PESOS"
                        totibn+= IMPOR1
                        totep+= IMPOR2
                     case MONPOR==5    //euros
                        xAccion:= "ING.LECOP - EGR.EUROS"
                        totibn+= IMPOR1
                        totee+= IMPOR2
                  endcase
               case MONEDA==5    //1-euros
                  do case
                     case MONPOR==1    //dolar
                        xAccion:= "ING.EUROS - EGR.DOLAR"
                        totie+= IMPOR1
                        toted+= IMPOR2
                     case MONPOR==2    //lecor
                        xAccion:= "ING.EUROS - EGR.LECOR"
                        totie+= IMPOR1
                        toteb+= IMPOR2
                     case MONPOR==3    //lecop
                        xAccion:= "ING.EUROS - EGR.LECOP"
                        totie+= IMPOR1
                        totebn+= IMPOR2
                     case MONPOR==4    //pesos
                        xAccion:= "ING.EUROS - EGR.PESOS"
                        totie+= IMPOR1
                        totep+= IMPOR2
                     case MONPOR==5    //euros
                        xAccion:= "ING.EUROS - EGR.EUROS"
                        totie+= IMPOR1
                        totee+= IMPOR2
                  endcase
            endcase
         else
            do case
               case MONEDA==1     //1-dolar
                  do case
                     case MONPOR==1    //dolar
                        xAccion:= "ING.DOLAR - EGR.DOLAR"
                        toted+= IMPOR1
                        totid+= IMPOR2
                     case MONPOR==2    //lecor
                        xAccion:= "ING.LECOR - EGR.DOLAR"
                        toted+= IMPOR1
                        totib+= IMPOR2
                     case MONPOR==3    //lecop
                        xAccion:= "ING.LECOP - EGR.DOLAR"
                        toted+= IMPOR1
                        totibn+= IMPOR2
                     case MONPOR==4    //pesos
                        xAccion:= "ING.PESOS - EGR.DOLAR"
                        toted+= IMPOR1
                        totip+= IMPOR2
                     case MONPOR==5    //euros
                        xAccion:= "ING.EUROS - EGR.DOLAR"
                        toted+= IMPOR1
                        totie+= IMPOR2
                  endcase
               case MONEDA==2     //2-lecor
                  do case
                     case MONPOR==1    //dolar
                        xAccion:= "ING.DOLAR - EGR.LECOR"
                        toteb+= IMPOR1
                        totid+= IMPOR2
                     case MONPOR==2    //lecor
                        xAccion:= "ING.LECOR - EGR.LECOR"
                        toteb+= IMPOR1
                        totib+= IMPOR2
                     case MONPOR==3    //lecop
                        xAccion:= "ING.LECOP - EGR.LECOR"
                        toteb+= IMPOR1
                        totibn+= IMPOR2
                     case MONPOR==4    //pesos
                        xAccion:= "ING.PESOS - EGR.LECOR"
                        toteb+= IMPOR1
                        totip+= IMPOR2
                     case MONPOR==5    //euros
                        xAccion:= "ING.EUROS - EGR.LECOR"
                        toteb+= IMPOR1
                        totie+= IMPOR2
                  endcase
               case MONEDA==3     //3-lecop
                  do case
                     case MONPOR==1    //dolar
                        xAccion:= "ING.DOLAR - EGR.LECOP"
                        totebn+= IMPOR1
                        totid+= IMPOR2
                     case MONPOR==2    //lecor
                        xAccion:= "ING.LECOR - EGR.LECOP"
                        totebn+= IMPOR1
                        totib+= IMPOR2
                     case MONPOR==3    //lecop
                        xAccion:= "ING.LECOP - EGR.LECOP"
                        totebn+= IMPOR1
                        totibn+= IMPOR2
                     case MONPOR==4    //pesos
                        xAccion:= "ING.PESOS - EGR.LECOP"
                        totebn+= IMPOR1
                        totip+= IMPOR2
                     case MONPOR==5    //euros
                        xAccion:= "ING.EUROS - EGR.LECOP"
                        totebn+= IMPOR1
                        totie+= IMPOR2
                  endcase
               case MONEDA==5     //EUROS
                  do case
                     case MONPOR==1    //dolar
                        xAccion:= "ING.DOLAR - EGR.EUROS"
                        totee+= IMPOR1
                        totid+= IMPOR2
                     case MONPOR==2    //lecor
                        xAccion:= "ING.LECOR - EGR.EUROS"
                        totee+= IMPOR1
                        totib+= IMPOR2
                     case MONPOR==3    //lecop
                        xAccion:= "ING.LECOP - EGR.EUROS"
                        totee+= IMPOR1
                        totibn+= IMPOR2
                     case MONPOR==4    //pesos
                        xAccion:= "ING.PESOS - EGR.EUROS"
                        totee+= IMPOR1
                        totip+= IMPOR2
                     case MONPOR==5    //euros
                        xAccion:= "ING.EUROS - EGR.EUROS"
                        totee+= IMPOR1
                        totie+= IMPOR2
                  endcase
            endcase
         endif
         ? id,xAccion,xmon1,Impor1,xmon2,Impor2
         dbSkip()
         work()
      Enddo
      ? Replicate("-",80)
      ? "                           PESOS    DOLARES      EUROS"
      ? "TOTAL DE INGRESO:",Str(totip,14,2),Str(totid,10,2),Str(totie,10,2)
      ? "         EGRESOS:",Str(totep,14,2),Str(toted,10,2),Str(totee,10,2)
      ? Replicate("-",80)
   endif
   /// fin cambio de moneda
   /// ver si hay cobros de mutos de rotagraf
   xtotcpp:= 0
   xtotcpd:= 0
   xcheques:= 0
   if fec1>=ctod("07/02/2006")
      select recibocp
      dbSetOrder(2)
      dbSeek(dtos(fec1),.t.)
      While recibocp->(!Eof() .and. Fecha<=Fec1)
         if xtotcpp+xtotcpd==0
            ? "Creditos Prendarios"
            ? "  Fecha  Recibos       Importe"
         endif
         if recibocp->moneda==2
            xtotcpd+= recibocp->(interes+capital-((pinteres+pcapital)/dolar))
            xtotcpp+= recibocp->(pinteres+pcapital)
            ? recibocp->fecha,recibocp->recibo,"U$S"+Alltrim(str(recibocp->(interes+capital-((pinteres+pcapital)/dolar)),14,2)),"$"+alltrim(str(recibocp->pinteres+pcapital,14,2))
         else
            xtotcpp+= recibocp->(interes+capital)
            ? recibocp->fecha,recibocp->recibo,"$"+alltrim(str(recibocp->interes+capital,14,2))
            if !empty(recibocp->cheque)
               ?? " CH:",recibocp->cheque
               xcheques+= recibocp->(interes+capital)
            endif	    
         endif
         recibocp->(dbSkip())
         work()
      EndDo
   else
      xtotcpp:= 0
      select ctactecp
      dbSetOrder(2)
      dbSeek(dtos(fec1),.t.)
      While ctactecp->(!Eof() .and. Fecha<=Fec1)
         if ctactecp->codint$"^PAGOG^PAGOI^PAGOP^PAGOC^"
            if xtotcpp==0
               ? "Creditos Prendarios"
               ? "  Fecha  Recibos       Cta Oper.    Importe"
            endif
            ? ctactecp->fecha,ctactecp->recibo,ctactecp->cuota,ctactecp->codint,str(ctactecp->(haber-debe),14,2)
            xtotcpp+= ctactecp->(haber-debe)
         endif
         ctactecp->(dbSkip())
         work()
      EndDo
   endif     
   if xtotcpp+xtotcpd<>0
      ? "Total Creditos Prendarios: $",str(xtotcpp,14,2),"U$S",str(xtotcpd,14,2)
      if xcheques<>0
         ? "Con cheques:",str(xcheques,14,2)      
      endif
   endif
   /// fin ver mutos de rotagraf
   /// pase de caja 2 a caja
   xpasedesuc:= 0
   aOpPD:= {}
   opago->(dbsetorder(1))
   cambioch->(dbsetorder(2)) 
   if cambioch->(dbseek(dtos(fec1),.f.))
      while cambioch->(!eof() .and. fecha==fec1)
         if cambioch->fecha>cambioch->date
            opago->(dbseek(cambioch->nroop,.f.))
            if opago->codint==9 .and. !opago->anulada .and. !empty(opago->fecegr)
               aadd(aOpPD,opago->(recno()))
               //operaciones a3 pd
               xpasedesuc+= opago->(efectivo+chterc+chprop+recgas)
            endif
         endif
         cambioch->(dbskip())
      enddo
   endif

   ///
   xtotop:= 0
   xtotopcp:= 0
   xtotopct:= 0
   xtotoprg:= 0
   xtotbonos:= 0
   xtotlecop:= 0
   xtotdolar:= 0
   xtotpesos:= 0
   xpaseasuc:= 0
   select opago
   dbSetOrder(3)
   if dbSeek(dtos(fec1),.f.) .or. len(aOpPD)>0
      titMovCaj(@h,fec1)
      ? "OPERACIONES A3/EGRESOS VARIOS"
      ? "------------------------------------------------------------------------------"
      ? "N§ OP.     FACTURA             EFECTIVO     CH.PROP.     CH.TERC.    REC.GASTO"
      ? "FIRMA/DETALLE"
      ? "------------------------------------------------------------------------------"
      // 1234567890 123456789012345 123456789012 123456789012 123456789012 123456789012
      for p:= 1 to len(aOpPD)
      titMovCaj(@h,fec1)
      opago->(dbgoto(aOpPD[p]))
      ? opago->id,opago->compr,opago->efectivo,opago->chprop,opago->chterc,opago->recgas
      if opago->pesos<>0
         ?? " $",AllTrim(Str(opago->pesos))
      endif
      if opago->dolar<>0
         ?? " U$S",AllTrim(Str(opago->dolar))
      endif
      if opago->bonos<>0
         ?? " BONOS",AllTrim(Str(opago->bonos))
      endif
      if opago->lecop<>0
         ?? " LECOP",AllTrim(Str(opago->lecop))
      endif
      xtotbonos+= opago->bonos
      xtotlecop+= opago->lecop
      xtotdolar+= opago->dolar
      xtotpesos+= opago->pesos
      ? "  ",alltrim(opago->firma)+"/"+alltrim(opago->detalle)
      if opago->numtira<>0
         ? "Tira N§",AllTrim(str(opago->numtira))
      endif
      DetaCh(opago->id,@h,fec1)
      xtotop+= opago->efectivo
      xtotopcp+= opago->chprop
      xtotopct+= opago->chterc
      xtotoprg+= opago->recgas
      endfor
      dbSeek(dtos(fec1),.f.)      
      while !eof() .and. fecegr<=fec1
         titMovCaj(@h,fec1)
         if !anulada
            if opago->codint<>5
               if opago->codint==9
                  xpaseasuc+= opago->(efectivo+chterc+chprop+recgas)
               else
                  ? opago->id,opago->compr,opago->efectivo,opago->chprop,opago->chterc,opago->recgas
                  if opago->pesos<>0
                     ?? " $",AllTrim(Str(opago->pesos))
                  endif
                  if opago->dolar<>0
                     ?? " U$S",AllTrim(Str(opago->dolar))
                  endif
                  if opago->bonos<>0
                     ?? " BONOS",AllTrim(Str(opago->bonos))
                  endif
                  if opago->lecop<>0
                     ?? " LECOP",AllTrim(Str(opago->lecop))
                  endif
                  xtotbonos+= opago->bonos
                  xtotlecop+= opago->lecop
                  xtotdolar+= opago->dolar
                  xtotpesos+= opago->pesos
                  ? "  ",alltrim(opago->firma)+"/"+alltrim(opago->detalle)
                  if opago->numtira<>0
                     ? "Tira N§",AllTrim(str(opago->numtira))
                  endif
                  DetaCh(opago->id,@h,fec1)
                  xtotop+= opago->efectivo
                  xtotopcp+= opago->chprop
                  xtotopct+= opago->chterc
                  xtotoprg+= opago->recgas
               endif
            endif
         else
            ? opago->id,"  ANULADO  "
         endif
         dbSkip()
      enddo
      ? "TOTAL GRL.",space(15),str(xtotop,12,2),str(xtotopcp,12,2),str(xtotopct,12,2),str(xtotoprg,12,2)
      ? "TOTAL DOLAR:",str(xtotdolar,10,2)
      if xpaseasuc<>0
         ? "PASE A CAJA 2:",str(xpaseasuc,15,2)
      endif
      if xpasedesuc<>0
         ? "PASE DE CAJA 2:",str(xpasedesuc,15,2)
      endif
      ?
   endif
   xtotbonos:= 0
   xtotlecop:= 0
   xtotdolar:= 0
   xtotpesos:= 0
   xtot1:= 0
   xtot2:= 0
   xtot3:= 0
   xtot4:= 0
   xtot5:= 0
   xtot6:= 0
   select opago
   dbSetOrder(3)
   if dbSeek(dtos(fec1),.f.)
      titMovCaj(@h,fec1)
      ? "EGRESO DE CH.TERCEROS"
      setComp(.t.)
      ? "--------------------------------------------------------------------------------------------------------"
      ? "N§ OP.     FACTURA             EFECTIVO        BONOS REC. CH.DEV.   REC.GASTOS  DEPOS.BANCO   EGR.VARIOS"
      ? "--------------------------------------------------------------------------------------------------------"
      setComp(.f.)
      // 1234567890 123456789012345 123456789012 123456789012 123456789012 123456789012 123456789012 123456789012
      while !eof() .and. fecegr<=fec1
         titMovCaj(@h,fec1)
         if !anulada
            if opago->codint==5
               setComp(.t.)
               ? opago->id,opago->compr,opago->ingefec,opago->ingbono,opago->ingchqdev,opago->recgas,opago->ingbanco,opago->ingotros
               setComp(.f.)
               if opago->pesos<>0
                  ?? " $",AllTrim(Str(opago->pesos))
               endif
               if opago->dolar<>0
                  ?? " U$S",AllTrim(Str(opago->dolar))
               endif
               if opago->bonos<>0
                  ?? " BONOS",AllTrim(Str(opago->bonos))
               endif
               if opago->lecop<>0
                  ?? " LECOP",AllTrim(Str(opago->lecop))
               endif
               xtotbonos+= opago->bonos
               xtotlecop+= opago->lecop
               xtotdolar+= opago->dolar
               xtotpesos+= opago->pesos
               if opago->numtira<>0
                  ? "Tira N§",AllTrim(str(opago->numtira))
               endif
               DetaCh(opago->id,@h,fec1)
               xtot1+= opago->ingefec
               xtot6+= opago->ingbono
               xtot2+= opago->ingchqdev
               xtot3+= opago->ingbanco
               xtot4+= opago->ingotros
               xtot5+= opago->recgas
            endif
         else
            ? opago->id,"  ANULADO  "
         endif
         dbSkip()
      enddo
      setComp(.t.)
      ? "TOTAL GRL.",space(15),str(xtot1,12,2),str(xtot6,12,2),str(xtot2,12,2),str(xtot5,12,2),str(xtot3,12,2),str(xtot4,12,2)
      setComp(.f.)
      ? "TOTAL DOLAR:",str(xtotdolar,10,2)
      ?
   endif
   xItotbonos:= 0
   xItotlecop:= 0
   xItotdolar:= 0
   xItotpesos:= 0
   xEtotbonos:= 0
   xEtotlecop:= 0
   xEtotdolar:= 0
   xEtotpesos:= 0
   xingval:= 0
   xing:= xegr:= 0
   select movcaja
   dbSetOrder(1)
   if dbSeek(dtos(fec1),.f.)
      titMovCaj(@h,fec1)
      ? "INGRESOS/EGRESOS VARIOS"
      ? "------------------------------------------------------------------------"
      ? "I/E  MOV. COMPROBANTE    DESCRIPCION                  INGRESO     EGRESO"
      ? "------------------------------------------------------------------------"
      //1 1234567 12345678901234 1234567890123456789012345 1234567890 1234567890
      while !Eof() .and. Fecha<=fec1
         titMovCaj(@h,fec1)
         ? movcaja->ingegr,movcaja->id,movcaja->nrocomp,movcaja->descrip
         if ingegr=="I"
            xposi:= pcol()
            ?? str(movcaja->monto,10,2)
            xing+= monto
            if movcaja->valores<>0
               ? Space(xposi),str(movcaja->valores,10,2)
               xingval+= movcaja->valores
            endif
         else
            ?? space(10),str(movcaja->monto,10,2)
            xegr+= monto
         endif
         if movcaja->numtira<>0
            ? "Tira N§",AllTrim(str(movcaja->numtira))
            if movcaja->pesos<>0
               ?? " $",AllTrim(Str(movcaja->pesos))
            endif
            if movcaja->dolar<>0
               ?? " U$S",AllTrim(Str(movcaja->dolar))
            endif
            if movcaja->bonos<>0
               ?? " BONOS",AllTrim(Str(movcaja->bonos))
            endif
            if movcaja->lecop<>0
               ?? " BONOS",AllTrim(Str(movcaja->lecop))
            endif
            if ingegr=="I"
               xItotbonos+= movcaja->bonos
               xItotlecop+= movcaja->lecop
               xItotdolar+= movcaja->dolar
               xItotpesos+= movcaja->pesos
            else
               xEtotbonos+= movcaja->bonos
               xEtotlecop+= movcaja->lecop
               xEtotdolar+= movcaja->dolar
               xEtotpesos+= movcaja->pesos
            endif
         endif
         dbSkip()
         work()
      Enddo
      ? "TOTAL GRL.                                       ",str(xing,10,2),str(xegr,10,2)
      if xingval > 0
         ? "INGRESO X CHEQUES DE TERCEROS                    ",str(xingval,10,2)
      endif
      ? "TOTAL INGRESOS DOLAR:",str(xItotdolar,10,2)
      ? "TOTAL EGRESOS  DOLAR:",str(xEtotdolar,10,2)
      ?
   endif
   //TRANSFERENCIAS
   xItotbonos:= 0
   xItotlecop:= 0
   xItotdolar:= 0
   xItotpesos:= 0
   xEtotbonos:= 0
   xEtotlecop:= 0
   xEtotdolar:= 0
   xEtotpesos:= 0
   select transf
   dbSetOrder(1)
   if dbSeek(dtos(fec1),.f.)
      titMovCaj(@h,fec1)
      ? "TRANSFERENCIAS DE VALORES"
      setcomp(.t.)
      ? "--------------------------------------------------------------------------"
      ? "      TIRA   FECHA       PESOS    DOLARES      PESOS    DOLARES     CAMBIO"
      ? "--------------------------------------------------------------------------"
      setcomp(.f.)
      //1234567890 12345678 1234567890 1234567890 1234567890 1234567890 1234567890
      while !Eof() .and. Fecha<=fec1
         titMovCaj(@h,fec1)
         setcomp(.t.)
         ? id,fecha,ipesos,idolar,epesos,edolar,str((ipesos+idolar+ibonos+ilecop)-(epesos+edolar+ebonos+elecop),10,2)
         if !empty(motivo)
            ? "Obs:",Motivo
         endif
         setcomp(.f.)
         xItotpesos+= Ipesos
         xItotdolar+= Idolar
         xItotbonos+= Ibonos
         xItotLECOP+= Ilecop
         xEtotpesos+= Epesos
         xEtotdolar+= Edolar
         xEtotbonos+= Ebonos
         xEtotLECOP+= Elecop
         dbSkip()
         work()
      Enddo
      setcomp(.t.)
      ? "TOTAL GRAL:        ",str(xItotpesos,10,2),str(xItotdolar,10,2),str(xEtotpesos,10,2),str(xEtotdolar,10,2),str((xitotpesos+xitotdolar+xitotbonos+xitotLECOP)-(xetotpesos+xetotdolar+xetotbonos+xEtotLECOP),10,2)
      ?
      setcomp(.f.)
   endif

   //FIN DE TRANSFERENCIAS
   if fec1<ctod("28/01/2002")
      xdepop:= 0
      xdepod:= 0
      xdepob:= 0
      xdepoe:= 0
      xextrp:= 0
      xextrd:= 0
      xextrb:= 0
      xextre:= 0
      select depobco
      dbSetOrder(1)
      if dbSeek(dtos(fec1),.f.)
         titMovCaj(@h,fec1)
         ? "DEPOSITOS/EXTRACCIONES"
         ? "-----------------------------------------------------------"
         ? "D/E  Mov. Comprob.       Banco    Extracciones  Depositos M"
         ? "-----------------------------------------------------------"
         //1 1234567 12345678901234 1234567890 1234567890 1234567890
         while !Eof() .and. Fecha<=fec1
            titMovCaj(@h,fec1)
            ? depext,id,nrocomp,bco,""
            if depext=="E"
               do case
                  case moneda=="D"
                     xextrd+= monto
                  case moneda=="E"
                     xextre+= monto
                  case moneda=="B"
                     xextrb+= monto
                     otherwise
                     xextrp+= monto
               endcase
               ?? monto
            else
               do case
                  case moneda=="D"
                     xdepod+= monto
                  case moneda=="E"
                     xdepoe+= monto
                  case moneda=="B"
                     xdepob+= monto
                     otherwise
                     xdepop+= monto
               endcase
               ?? space(10),monto
            endif
            ?? "",moneda
            dbSkip()
            work()
         Enddo
         ? "TOTAL GRL.                        $",Str(xextrp,10,2),str(xdepop,10,2)
         ? "TOTAL GRL.                      U$D",Str(xextrd,10,2),str(xdepod,10,2)
         ? "TOTAL GRL.                    EUROS",Str(xextre,10,2),str(xdepoe,10,2)
         ? "TOTAL GRL.                    BONOS",Str(xextrb,10,2),str(xdepob,10,2)
         ? "TOTAL GRL.                    TOTAL",Str(xextrp+xextrd+xextrb,10,2),str(xdepop+xdepod+xdepob,10,2)
         //1 1234567 12345678901234 1234567890 1234567890 1234567890
         ?
      endif
   endif

   xdifmon:= 0
   select difmon
   dbSetOrder(1)
   IF dbSeek(dtos(fec1),.f.)
      titMovCaj(@h,fec1)
      ? "DIFERENCIA DE MONEDA EXTRANJERA"
      ? "---------------------------------"
      ? "   MOV. COMPROBANTE         MONTO"
      ? "---------------------------------"
      // 1234567 12345678901234 1234567890
      while !Eof() .and. Fecha<=fec1
         titMovCaj(@h,fec1)
         ? id,nrocomp,monto
         xdifmon+= monto
         dbSkip()
         work()
      Enddo
      ? "TOTAL GRL.            ",str(xdifmon,10,2)
      // 1234567 12345678901234 1234567890
      ?
   Endif
   xTotDolar:= 0
   xTotBonos:= 0
   xTotLecop:= 0
   xTotEfe:= 0
   xTotBco:= 0
   select cupones
   dbSetOrder(7)
   if dbSeek(dtos(fec1),.f.)
      titMovCaj(@h,fec1)
      ? "EGRESOS POR PAGO DE IMPUESTOS Y SERVICIOS"
      ? "---------------------------------------------"
      ? "NROCUPON     CUENTA     IMPORTE"
      ? "---------------------------------------------"
      While cupones->(!Eof() .and. FechaConf==Fec1)
         titMovCaj(@h,fec1)
         ? nrocupon,cuentadeb,str(ANTICIPO+(TOTAL/(1+(COMISION/100))),10,2)
         if AllTrim(cupones->CuentaDeb)=="EFE"
            xtotEfe+= round(ANTICIPO+(TOTAL/(1+(COMISION/100))),2)
            xTotDolar+= cupones->dolar
            xTotBonos+= cupones->bonos
            xTotLecop+= cupones->lecop
         else
            xtotBco+= round(ANTICIPO+(TOTAL/(1+(COMISION/100))),2)
         endif
         cupones->(dbSkip())
      EndDo
      ? "Total Efectivo:",Str(xTotEfe,10,2),"Pesos:",Str(xTotEfe-(xTotDolar+xTotBonos+xTotLecop),8,2),"Dolar:",Str(xTotDolar,8,2)
      ? "         Banco:",Str(xTotBco,10,2)
      ? "    Total Grl.:",Str(xTotBco+xTotEfe,10,2)
   endif
   xpremioamigo:= 0
   select amigo
   dbSetOrder(1)
   if dbSeek(dtos(fec1),.t.)
      titMovCaj(@h,fec1)
      ? "PAGO DE PREMIOS"
      SetComp(.t.)
      ? "----------------------------------------------------------------------------------------------------------------"
      ? "FECHA  Mov. Compr.  Amigo                                    Cliente                                     Importe"
      ? "----------------------------------------------------------------------------------------------------------------"
      // 12345678 1234567890 1234567890123456789012345678901234567890 1234567890123456789012345678901234567890 1234567890
      SetComp(.f.)
      while !Eof() .and. Fecha==fec1
         titMovCaj(@h,fec1)
         SetComp(.t.)
         ? fecha,recibo,mae_cli->(cmpreturn(amigo->amigo,{|| nombre},1,.f.)),mae_cli->(cmpreturn(amigo->solic,{|| nombre},1,.f.)),str(amigo->importe,10,2)
         SetComp(.f.)
         xpremioamigo+= amigo->importe //pesos monto fijo
         dbSkip()
         work()
      Enddo
      ? "Total General:",Str(xpremioamigo,10,2)
   endif
   xefe:= 0
   select cheq_ter
   dbSetOrder("CHEQ")
   set filter to dev_fecin==fec1
   dbGoTop()
   if !Eof()
      titMovCaj(@h,fec1)
      ? "INGRESO POR CH.DEVUELTO"
      ? "---------------------------------------------"
      ? "N§CHEQUE   BCO.   VENC.    IMPORTE CUENTA"
      ? "---------------------------------------------"
      // 1234567890 123 12345678 1234567890 1234567890
      While !Eof()
         titMovCaj(@h,fec1)
         ? cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,cheq_Ter->importe_ch,cheq_ter->depos_cta
         xefe+= importe_ch
         dbSkip()
      enddo
      ? "Total General:",xefe
   endif
   set filter to
   ///poner las cargas de honorarios
   select cta_hono
   set order to 1
   if dbSeek(dtos(fec1),.f.)
      tothono:= 0
      titMovCaj(@h,fec1)
      ? "CARGA DE HONORARIOS DE ABOGADO"
      setcomp(.t.)
      ? "-----------------------------------------------------------------------------------------------"
      ? "CREDITO        CLIENTE                                  TIPO HONORARIO            MONTO ABOGADO"
      ? "-----------------------------------------------------------------------------------------------"
      setcomp(.f.)
      // 123 1234567890 1234567890123456789012345678901234567890 12345678901234567890 1234567890
      While !Eof() .and. fecha<=fec1
         titMovCaj(@h,fec1)
         mae_cred->(dbSetOrder(3))
         mae_cred->(dBSeek(cta_hono->(CODOP+STR(NROCRED,10)),.f.))
         en_ajc(codop,nrocred)
         setcomp(.t.)
         ? codop,nrocred,mae_Cli->(cmpreturn(mae_Cred->codsolic,{|| nombre},1,.f.)),;
            tiphono->(cmpreturn(cta_hono->codint,{|| descrip},1,.f.)),;
            str(monto,10,2),abogado->(cmpreturn(caj_cred->abogado,{|| nombre},1,.f.))
         setcomp(.f.)
         tothono+= monto
         dbSkip()
      enddo
      ? "Total General:",str(tothono,10,2)
   endif
   print_cierre(fec1)
   eject
   endprn(,,,,,pSubdiarios)
   enddo
Return

Procedure DetaCh(xop,h,fec1)
   local ca:= select()
   local xtot:= 0
   local ximpo:= 0
   local aRec:= {}
   chtpac->(dbSetOrder(1))
   select cheq_ter
   dbSetOrder("OPOP")
   if dbSeek(str(xop,5),.f.)
      While !Eof() .and. nro_op==xop
         titMovCaj(@h,fec1)
         if cheq_ter->pagoacta<>0
            if chtpac->(dbSeek(str(xop,10)+cheq_ter->nrocheque,.f.))
               ximpo:= chtpac->importe
               aAdd(aRec,chtpac->(recno()))
            else
               ximpo:= cheq_Ter->importe_ch
            endif
         else
            ximpo:= cheq_Ter->importe_ch
         endif
         setComp(.t.)
         ? "Ch:",cheq_ter->nrocheque,"Bco:",cheq_Ter->codbanco,"Vto:",cheq_Ter->vtocheque,"Cta.Egr.:",cheq_ter->depos_cta,"$",str(xImpo,10,2)
         setComp(.f.)
         xtot+= ximpo
         dbSkip()
      enddo
      ?? " SubTotal:",Str(xtot,14,2)
   endif
   xtot:= 0
   dbSetOrder("CHEQ_TE3")
   if dbSeek(xop,.f.)
      While !Eof() .and. dev_nroop==xop
         titMovCaj(@h,fec1)
         if cheq_ter->pagoacta<>0
            chtpac->(dbSeek(str(xop,10)+cheq_ter->nrocheque,.f.))
            ximpo:= chtpac->importe
            aAdd(aRec,chtpac->(recno()))
         else
            ximpo:= cheq_Ter->importe_ch
         endif
         setComp(.t.)
         ? "Ch Dev:",cheq_ter->nrocheque,"Bco:",cheq_Ter->codbanco,"Vto:",cheq_Ter->vtocheque,"Cta.Egr.:",cheq_ter->depos_cta,"$",str(ximpo,10,2)
         setComp(.f.)
         xtot+= ximpo
         dbSkip()
      enddo
      ?? " SubTotal:",Str(xtot,14,2)
   endif
   if chtpac->(dbSeek(str(xop,10),.f.))
      While chtpac->(!Eof() .and. nroop==xop)
         if aScan(aRec,chtpac->(recno()))==0
            ? "Pago a Cta Ch§:",chtpac->nrocheque,"$",chtpac->importe
         endif
         chtpac->(dbSkip())
      enddo
   endif
   select (ca)
return

Procedure titMovCaj(h,f)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "                               Emitido el:",date(),time()
      ? nExpande(empresa)
      ? nNegrita("Subdiario de movimentos varios de caja. Fecha:"+dtoc(f)+"  Hoja:"+str(h++,3))
      ?
   endif
return



Function lstCrexCom()
   local scr:= saveScreen()
   local xcomercio:= 0
   local xfec1:= mydate()
   local xfec2:= mydate()
   While .t.
      h:=1
      nRecu(5,5,11,70,"CREDITOS POR COMERCIO")
      @ 8,6 Say "Comercio:" Get xcomercio Picture "99999"      valid {|| xx:= ayuComercios(@xCOMERCIO),Say(COMERCIO->NOMBRE,8,35),xx}
      @ 9,6 Say "Desde:" get xfec1
      @10,6 Say "Hasta:" get xfec2 valid xfec2>=xfec1
      read
      if lastkey()==27
         exit
      endif
      startprn(,1)
      mae_cred->(dbSetOrder(4))
      mae_Cred->(dbSeek(dtos(xfec1),.t.))
      while mae_cred->(!Eof() .and. fecalta<=xfec2)
         if mae_Cred->comercio==xcomercio
            if h==1 .or. prow()>60
               if h>1
                  eject
               endif
               ? nExpande(empresa)
               ? nNegrita("Creditos otorgados al comercio:"+comercio->nombre+"   Hoja N§:"+str(h++,3))
               ? "Periodo:",xfec1,xfec2,"       Emitido el:",mydate()
               SetComp(.t.)
               ? "--------------------------------------------------------------------------------------------------"
               ? "COD.   CREDITO      DNI NOMBRE                                      CAPITAL CTAS. MORA 1§CT.ADEUD."
               ? "--------------------------------------------------------------------------------------------------"
               //123 1234567890 12345678 1234567890123456789012345678901234567890 1234567890 12/12 1234 12 12345678
               SetComp(.f.)
            endif
            SetComp(.t.)
            ? mae_cred->codop,mae_Cred->nrocred,mae_Cred->codsolic,mae_Cli->(cmpreturn(mae_Cred->codsolic,{|| nombre},1,.f.)),;
               mae_cred->capital,str(mae_cred->(cuotas-cuotadeu),2)+"/"+str(mae_cred->cuotas,2),;
               str(getmora(),4)
            xpc:= PrimCuotAdeu()
            if mae_cred->cuotadeu>0
               ?? "",str(xpc,2),VencimCuot(xpc)
            else
               ?? space(12)
            endif
            SetComp(.f.)
         endif
         work()
         mae_Cred->(dbSkip())
      enddo
      mae_cred->(dbSetOrder(1))
      eject
      endprn()
   enddo
   restore Screen From Scr
Return


Procedure DetaGasVar()
   local scr:= saveScreen()

   fec1:= mydate()
   fec2:= mydate()
   while .t.
      nrecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" get fec1 valid !empty(fec1)
      @ 7,6 Say "      hasta:" get fec2 valid fec2>=fec1
      read
      if lastkey()==27
         exit
      endif
      startprn(,1)
      ? nExpande(empresa)
      ? "Periodo:",fec1,fec2,"         Emision:",mydate()
      ?
      ? "Gastos Con Orden de Pago"
      setcomp(.t.)
      ? "   N§ OP.    FECHA  FIRMA           CONCEPTO                 COMPROBANTE              IMPORTE"
      setcomp(.f.)
      select opago
      dbSetOrder(3)
      dbSeek(dtos(fec1),.t.)
      xtotgas:= 0
      while !eof() .and. fecegr<=fec2
         if !anulada
            do case
               case codint==2 .or. codint==3
                  xtotgas+= opago->(efectivo+chterc+chprop+recgas)
                  setcomp(.t.)
                  ? opago->id,opago->fecegr,opago->firma,opago->detalle,opago->compr,str(opago->(efectivo+chterc+chprop+recgas),13,2)
                  setcomp(.f.)
            endcase
         endif
         dbSkip()
         work()
      enddo
      ? "Total Gastos Varios: ",str(xtotgas,15,2)
      eject
      endprn()
   enddo
   restore screen From Scr
return

//***********************************
//informes de movimientos de caja
Procedure InfIngresos()
   Local Scr:= saveScreen()
   local fec1:= mydate()
   local fec2:= mydate()
   if !n_Login()
      Return
   endif
   if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   While .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha Desde:" Get fec1 Valid !Empty(fec1)
      @ 7,6 Say "      Hasta:" Get fec2 Valid fec2>=fec1
      read
      if lastkey()==27
         exit
      endif
      h:= 1
      startprn(,1)
      xtot1:= 0
      xtot2:= 0
      xtot3:= 0
      xtot4:= 0
      xtot5:= 0
      xtot6:= 0
      select opago
      dbSetOrder(3)
      dbSeek(dtos(fec1),.t.)
      titIngCaj(@h,fec1,fec2)
      ? "EGRESO DE CH.TERCEROS x BANCO/EFECTIVO"
      setComp(.t.)
      ? "-----------------------------------------------------------------------------------------------------------------"
      ? "FECHA    N§ OP.     FACTURA             EFECTIVO        BONOS REC. CH.DEV.   REC.GASTOS  DEPOS.BANCO   EGR.VARIOS"
      ? "-----------------------------------------------------------------------------------------------------------------"
      setComp(.f.)
      // 1234567890 123456789012345 123456789012 123456789012 123456789012 123456789012 123456789012
      while !eof() .and. fecegr<=fec2
         if !anulada
            if opago->codint==5
               titIngCaj(@h,fec1,fec2)
               setComp(.t.)
               ? opago->fecegr,opago->id,opago->compr,opago->ingefec,opago->ingbono,opago->ingchqdev,opago->recgas,opago->ingbanco,opago->ingotros
               setComp(.f.)
               xtot1+= opago->ingefec
               xtot6+= opago->ingbono
               xtot2+= opago->ingchqdev
               xtot3+= opago->ingbanco
               xtot4+= opago->ingotros
               xtot5+= opago->recgas
            endif
         endif
         dbSkip()
      enddo
      setComp(.t.)
      ? "TOTAL GRL.",space(24),str(xtot1,12,2),str(xtot6,12,2),str(xtot2,12,2),str(xtot5,12,2),str(xtot3,12,2),str(xtot4,12,2)
      setComp(.f.)
      ? "TOTAL DE EFECTIVO:",str(xtot1+xtot2+xtot5,12,2)
      eject
      h:= 1
      xing:= xegr:= 0
      xval:= 0
      select movcaja
      dbSetOrder(1)
      dbSeek(dtos(fec1),.T.)
      titIngCaj(@h,fec1,fec2)
      ? "INGRESOS VARIOS"
      ? "----------------------------------------------------------------------------------"
      ? "FECHA       MOV. COMPROBANTE    DESCRIPCION                    INGRESO     VALORES"
      ? "----------------------------------------------------------------------------------"
      //12345678 1234567 12345678901234 1234567890123456789012345 123456789012 123456789012
      while !Eof() .and. Fecha<=fec2
         if ingegr=="I" .and. tipogas<>21
            titIngCaj(@h,fec1,fec2)
            ? movcaja->fecha,movcaja->id,movcaja->nrocomp,movcaja->descrip,str(movcaja->monto,12,2),str(movcaja->valores,12,2)
            xing+= monto
            xval+= valores
         endif
         dbSkip()
         work()
      Enddo
      ? "TOTAL GRL.                                              ",str(xing,12,2),str(xval,12,2)
      //1234567 12345678901234 1234567890123456789012345
      eject
      h:= 1
      titIngCaj(@h,fec1,fec2)
      xdepo:= 0
      xextr:= 0
      select depobco
      dbSetOrder(1)
      dbSeek(dtos(fec1),.t.)
      ? "EXTRACCIONES"
      ? "---------------------------------------------------------"
      ? "FECHA       Mov. Comprob.             Banco  Extracciones"
      ? "---------------------------------------------------------"
      //12345678 1234567 12345678901234 123456789012 123456789012
      while !Eof() .and. Fecha<=fec2
         if depext=="E"
            titIngCaj(@h,fec1,fec2)
            ? Fecha,id,nrocomp,bco,monto,moneda
            xextr+= monto
         endif
         dbSkip()
         work()
      Enddo
      ? "TOTAL GRL.                                ",Str(xextr,12,2)
      //1234567 12345678901234 1234567890 1234567890
      eject
      h:= 1
      xdifmon:= 0
      select difmon
      dbSetOrder(1)
      dbSeek(dtos(fec1),.t.)
      titIngCaj(@h,fec1,fec2)
      ? "DIFERENCIA DE MONEDA EXTRANJERA"
      ? "--------------------------------------------"
      ? "FECHA       MOV. COMPROBANTE           MONTO"
      ? "--------------------------------------------"
      // 12345678 1234567 12345678901234 123456789012
      while !Eof() .and. Fecha<=fec2
         titIngCaj(@h,fec1,fec2)
         ? Fecha,id,nrocomp,monto
         xdifmon+= monto
         dbSkip()
         work()
      Enddo
      ? "TOTAL GRL.                     ",str(xdifmon,12,2)
      eject
      h:= 1
      titIngCaj(@h,fec1,fec2)
      ? "SOBRANTES DE CAJA"
      ? "----------------"
      ? "FECHA   IMPORTE "
      ? "----------------"
      tfal:= tsob:= 0
      tDfal:= tDsob:= 0
      tBfal:= tBsob:= 0
      tBNfal:= tBNsob:= 0
      select mcdeta
      dbSetOrder(1)
      select arqueos
      dbSetOrder(2)
      dbSeek(dtos(fec1),.t.)
      While !Eof() .and. fecha<=fec2
         select mcdeta
         dbSeek(arqueos->id,.f.)
         while !Eof() .and. id==arqueos->id
            if left(nota,19)=="21-SOBRANTE DE CAJA" .and. codint<50
               auxdolar:= (ddebe-dhaber)
               auxbonos:= (bdebe-bhaber)
               auxlecop:= (bndebe-bnhaber)
               auxpesos:= (debe-haber)-(auxdolar+auxbonos+auxlecop)
               if auxpesos<>0
                  titIngCaj(@h,fec1,fec2)
                  tsob+= auxpesos
                  ? arqueos->fecha," $ ",str(auxpesos,12,2)
               endif
               if auxdolar<>0
                  titIngCaj(@h,fec1,fec2)
                  tdsob+= auxdolar
                  ? arqueos->fecha,"U$S",str(auxdolar,12,2)
               endif
               if auxbonos<>0
                  titIngCaj(@h,fec1,fec2)
                  tbsob+= auxbonos
                  ? arqueos->fecha,"BON",str(auxbonos,12,2)
               endif
               if auxlecop<>0
                  titIngCaj(@h,fec1,fec2)
                  tbnsob+= auxlecop
                  ? arqueos->fecha,"B.N",str(auxlecop,12,2)
               endif
            endif
            if codint==51
               titIngCaj(@h,fec1,fec2)
               tsob+= debe-haber
               ? arqueos->fecha," $ ",str(debe-haber,12,2)
            endif
            if codint==53
               titIngCaj(@h,fec1,fec2)
               tDsob+= debe-haber
               ? arqueos->fecha,"U$S",str(debe-haber,12,2)
            endif
            if codint==55
               titIngCaj(@h,fec1,fec2)
               tBsob+= debe-haber
               ? arqueos->fecha,"BON",str(debe-haber,12,2)
            endif
            if codint==57
               titIngCaj(@h,fec1,fec2)
               tBNsob+= debe-haber
               ? arqueos->fecha,"B.N",str(debe-haber,12,2)
            endif
            dbSkip()
         enddo
         select arqueos
         dbSkip()
      enddo
      dbsetorder(1)
      select mcdeta
      ? "Total de Sobrantes: $ ",str(tsob,12,2)
      ? "                   U$S",str(tDsob,12,2)
      //   ? "                   BON",str(tBsob,12,2)
      // ? "                   B.N",str(tBNsob,12,2)
      eject
      h:= 1
      xefe:= 0
      select cheq_ter
      dbSetOrder("CHEQ")
      set filter to dev_fecin>=fec1 .and. dev_fecin<=fec2
      dbGoTop()
      if !Eof()
         titIngCaj(@h,fec1,fec2)
         ? "INGRESO POR CH.DEVUELTO"
         ? "-------------------------------------------------"
         ? "N.CHEQUE   BCO.   VENC.      IMPORTE   CUENTA"
         ? "-------------------------------------------------"
         // 1234567890 123 12345678 123456789012 123456789012
         While !Eof()
            titIngCaj(@h,fec1,fec2)
            ? cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,cheq_Ter->importe_ch,cheq_ter->depos_cta
            xefe+= importe_ch
            dbSkip()
         enddo
         ? "Total General:",xefe
      endif
      set filter to
      eject
      endprn()
   enddo
Return

Procedure titIngCaj(h,f,f2)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "                               Emitido el:",date(),time()
      ? nExpande(empresa)
      ? nNegrita("Ingresos Varios de caja. Fecha:"+dtoc(f)+" "+dtoc(f2)+"  Hoja:"+str(h++,3))
      ?
   endif
return

Procedure InfEgresos()
   Local Scr:= saveScreen()
   local fec1:= mydate()
   local fec2:= mydate()
   if !n_Login()
      Return
   endif
   if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" Get fec1 Valid !Empty(fec1)
   @ 7,6 Say "      hasta:" Get fec2 Valid fec2>=fec1
   read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   h:= 1
   xtotop:= 0
   xtotopcp:= 0
   xtotopct:= 0
   xtotoprg:= 0
   pdxtotop:= 0
   pdxtotopcp:= 0
   pdxtotopct:= 0
   pdxtotoprg:= 0
   pd2xtotop:= 0
   pd2xtotopcp:= 0
   pd2xtotopct:= 0
   pd2xtotoprg:= 0
   select opago
   dbSetOrder(3)
   dbSeek(dtos(fec1),.t.)
   titEgrCaj(@h,fec1,fec2)
   ? "OPERACIONES A3"
   SetComp(.t.)
   ? "---------------------------------------------------------------------------------------"
   ? "FECHA    N§ OP.     FACTURA             EFECTIVO     CH.PROP.     CH.TERC.    REC.GASTO"
   ? "FIRMA/DETALLE"
   ? "---------------------------------------------------------------------------------------"
   SetComp(.f.)
   // 1234567890 123456789012345 123456789012 123456789012 123456789012 123456789012
   while !eof() .and. fecegr<=fec2
      if !anulada
         if opago->codint==1 //and 9
            titEgrCaj(@h,fec1,fec2)
            SetComp(.t.)
            ? opago->fecegr,opago->id,opago->compr,opago->efectivo,opago->chprop,opago->chterc,opago->recgas
            ? "    +>",alltrim(opago->firma)+"/"+alltrim(opago->detalle)
            SetComp(.f.)
            xtotop+= opago->efectivo
            xtotopcp+= opago->chprop
            xtotopct+= opago->chterc
            xtotoprg+= opago->recgas
         endif
         if opago->codint==9
            pdxtotop+= opago->efectivo
            pdxtotopcp+= opago->chprop
            pdxtotopct+= opago->chterc
            pdxtotoprg+= opago->recgas
         endif
      endif
      dbSkip()
   enddo

   opago->(dbsetorder(1))
   cambioch->(dbsetorder(2)) 
   cambioch->(dbseek(dtos(fec1),.t.))
   while cambioch->(!eof() .and. fecha<=fec2)
      if cambioch->fecha>cambioch->date
         opago->(dbseek(cambioch->nroop,.f.))
         if opago->codint==9 .and. !opago->anulada .and. !empty(opago->fecegr)
            titEgrCaj(@h,fec1,fec2)
            SetComp(.t.)
            ? cambioch->fecha,opago->id,opago->compr,opago->efectivo,opago->chprop,opago->chterc,opago->recgas
            ? "    +>",alltrim(opago->firma)+"/"+alltrim(opago->detalle)
            SetComp(.f.)
            xtotop+= opago->efectivo
            xtotopcp+= opago->chprop
            xtotopct+= opago->chterc
            xtotoprg+= opago->recgas
            pd2xtotop+= opago->efectivo
            pd2xtotopcp+= opago->chprop
            pd2xtotopct+= opago->chterc
            pd2xtotoprg+= opago->recgas
         endif
      endif
      cambioch->(dbskip())
   enddo

   SetComp(.t.)
   ? "TOTAL GRL.",space(24),str(xtotop,12,2),str(xtotopcp,12,2),str(xtotopct,12,2),str(xtotoprg,12,2)
   ? "PASE SUC 2",space(24),str(pdxtotop,12,2),str(pdxtotopcp,12,2),str(pdxtotopct,12,2),str(pdxtotoprg,12,2)
   ? "PASE DE S2",space(24),str(pd2xtotop,12,2),str(pd2xtotopcp,12,2),str(pd2xtotopct,12,2),str(pd2xtotoprg,12,2)
   SetComp(.f.)
   ? "TOTAL EFECTIVO:",str(xtotop+xtotoprg,12,2)
   eject
   h:= 1
   xtotop:= 0
   xtotopcp:= 0
   xtotopct:= 0
   xtotoprg:= 0
   select opago
   dbSetOrder(3)
   dbSeek(dtos(fec1),.t.)
   titEgrCaj(@h,fec1,fec2)
   ? "EGRESOS VARIOS CON ORDEN DE PAGO"
   SetComp(.t.)
   ? "---------------------------------------------------------------------------------------"
   ? "FECHA    N§ OP.     FACTURA             EFECTIVO     CH.PROP.     CH.TERC.    REC.GASTO"
   ? "FIRMA/DETALLE"
   ? "---------------------------------------------------------------------------------------"
   SetComp(.f.)
   // 1234567890 123456789012345 123456789012 123456789012 123456789012 123456789012
   while !eof() .and. fecegr<=fec2
      if !anulada
         if opago->codint<>5 .and. opago->codint<>4 .and. opago->codint<>1 .and. opago->codint<>9
            titEgrCaj(@h,fec1,fec2)
            SetComp(.t.)
            ? opago->fecegr,opago->id,opago->compr,opago->efectivo,opago->chprop,opago->chterc,opago->recgas
            ? "    +>",alltrim(opago->firma)+"/"+alltrim(opago->detalle)
            SetComp(.f.)
            xtotop+= opago->efectivo
            xtotopcp+= opago->chprop
            xtotopct+= opago->chterc
            xtotoprg+= opago->recgas
         endif
      endif
      dbSkip()
   enddo
   SetComp(.t.)
   ? "TOTAL GRL.",space(24),str(xtotop,12,2),str(xtotopcp,12,2),str(xtotopct,12,2),str(xtotoprg,12,2)
   SetComp(.f.)
   ? "TOTAL EFECTIVO:",str(xtotop+xtotoprg,12,2)
   eject
   h:= 1
   aTotAbo:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   xtotop:= 0
   xtotopcp:= 0
   xtotopct:= 0
   xtotoprg:= 0
   select opago
   dbSetOrder(3)
   dbSeek(dtos(fec1),.t.)
   titEgrCaj(@h,fec1,fec2)
   ? "GASTOS JUDICIALES"
   SetComp(.t.)
   ? "---------------------------------------------------------------------------------------"
   ? "FECHA    N§ OP.     FACTURA             EFECTIVO     CH.PROP.     CH.TERC.    REC.GASTO"
   ? "FIRMA/DETALLE"
   ? "---------------------------------------------------------------------------------------"
   SetComp(.f.)
   // 1234567890 123456789012345 123456789012 123456789012 123456789012 123456789012
   while !eof() .and. fecegr<=fec2
      if !anulada
         if opago->codint==4
            titEgrCaj(@h,fec1,fec2)
            SetComp(.t.)
            ? opago->fecegr,opago->id,opago->compr,opago->efectivo,opago->chprop,opago->chterc,opago->recgas
            ? "    +>",alltrim(opago->firma)+"/"+alltrim(opago->detalle)
            SetComp(.f.)
            xtotop+= opago->efectivo
            xtotopcp+= opago->chprop
            xtotopct+= opago->chterc
            xtotoprg+= opago->recgas
            aTotAbo[opago->abogado]+= opago->(efectivo+chprop+chterc+recgas)
         endif
      endif
      dbSkip()
   enddo
   SetComp(.t.)
   ? "TOTAL GRL.",space(24),str(xtotop,12,2),str(xtotopcp,12,2),str(xtotopct,12,2),str(xtotoprg,12,2)
   SetComp(.f.)
   ? "TOTAL EFECTIVO:",str(xtotop+xtotoprg,12,2)
   for g:= 1 to len(aTotAbo)
   if aTotAbo[g]<>0
      ? "TOTAL:",abogado->(cmpreturn(g,{|| nombre},1,.f.)),str(aTotAbo[g],12,2)
   endif
   endfor
   eject
   h:= 1
   xing:= xegr:= 0
   select movcaja
   dbSetOrder(1)
   dbSeek(dtos(fec1),.t.)
   titEgrCaj(@h,fec1,fec2)
   ? "EGRESOS VARIOS"
   ? "----------------------------------------------------------------------"
   ? "FECHA       MOV. COMPROBANTE    DESCRIPCION                     EGRESO"
   ? "----------------------------------------------------------------------"
   //12345678 1234567 12345678901234 1234567890123456789012345 123456789012
   while !Eof() .and. Fecha<=fec2
      if ingegr=="E" .and. tipogas<>20
         titEgrCaj(@h,fec1,fec2)
         ? movcaja->fecha,movcaja->id,movcaja->nrocomp,movcaja->descrip,str(movcaja->monto,12,2)
         xegr+= monto
      endif
      dbSkip()
      work()
   Enddo
   ? "TOTAL GRL.                                              ",str(xegr,12,2)
   //1 1234567 12345678901234 1234567890123456789012345
   eject
   h:= 1
   xdepo:= 0
   xextr:= 0
   titEgrCaj(@h,fec1,fec2)
   select depobco
   dbSetOrder(1)
   dbSeek(dtos(fec1),.t.)
   ? "DEPOSITOS"
   ? "-------------------------------------------------------"
   ? "FECHA       Mov. Comprob.       Banco         Depositos"
   ? "-------------------------------------------------------"
   //12345678 1234567 12345678901234 1234567890 123456789012
   while !Eof() .and. Fecha<=fec2
      if depext=="D"
         titEgrCaj(@h,fec1,fec2)
         ? depext,id,nrocomp,bco,""
         ?? monto
         ?? "",moneda
         xdepo+= monto
      endif
      dbSkip()
      work()
   Enddo
   ? "TOTAL GRL.                                ",str(xdepo,12,2)
   //1 1234567 12345678901234 1234567890 1234567890 123456789012
   eject
   h:= 1
   titEgrCaj(@h,fec1,fec2)
   ? "PAGO DE PREMIOS"
   SetComp(.t.)
   ? "----------------------------------------------------------------------------------------------------------------"
   ? "FECHA  Mov. Compr.  Amigo                                    Cliente                                     Importe"
   ? "----------------------------------------------------------------------------------------------------------------"
   // 12345678 1234567890 1234567890123456789012345678901234567890 1234567890123456789012345678901234567890 1234567890
   SetComp(.f.)
   xpremioamigo:= 0
   select amigo
   dbSetOrder(1)
   dbSeek(dtos(fec1),.t.)
   while !Eof() .and. Fecha<=fec2
      titEgrCaj(@h,fec1,fec2)
      SetComp(.t.)
      ? fecha,recibo,mae_cli->(cmpreturn(amigo->amigo,{|| nombre},1,.f.)),mae_cli->(cmpreturn(amigo->solic,{|| nombre},1,.f.)),str(amigo->importe,10,2)
      SetComp(.f.)
      xpremioamigo+= amigo->importe //pesos monto fijo
      dbSkip()
      work()
   Enddo
   ? "Total General:",Str(xpremioamigo,12,2)
   eject
   h:= 1
   titEgrCaj(@h,fec1,fec2)
   ? "FALTANTES DE CAJA"
   ? "----------------"
   ? "FECHA   IMPORTE "
   ? "----------------"
   tfal:= tsob:= 0
   tDfal:= tDsob:= 0
   tBfal:= tBsob:= 0
   tBNfal:= tBNsob:= 0
   select mcdeta
   dbSetOrder(1)
   select arqueos
   dbSetOrder(2)
   dbSeek(dtos(fec1),.t.)
   While !Eof() .and. fecha<=fec2
      select mcdeta
      dbSeek(arqueos->id,.f.)
      while !Eof() .and. id==arqueos->id
         if left(nota,19)=="20-FALTANTE DE CAJA" .and. codint<50
            auxdolar:= (dhaber-ddebe)
            auxbonos:= (bhaber-bdebe)
            auxlecop:= (bnhaber-bndebe)
            auxpesos:= (haber-debe)-(auxdolar+auxbonos+auxlecop)
            if auxpesos<>0
               titIngCaj(@h,fec1,fec2)
               tfal+= auxpesos
               ? arqueos->fecha," $ ",str(auxpesos,12,2)
            endif
            if auxdolar<>0
               titIngCaj(@h,fec1,fec2)
               tdfal+= auxdolar
               ? arqueos->fecha,"U$S",str(auxdolar,12,2)
            endif
            if auxbonos<>0
               titIngCaj(@h,fec1,fec2)
               tbfal+= auxbonos
               ? arqueos->fecha,"BON",str(auxbonos,12,2)
            endif
            if auxlecop<>0
               titIngCaj(@h,fec1,fec2)
               tbnfal+= auxlecop
               ? arqueos->fecha,"B.N",str(auxlecop,12,2)
            endif
         endif
         if codint==50
            titIngCaj(@h,fec1,fec2)
            tfal+= haber-debe
            ? arqueos->fecha," $ ",str(haber-debe,12,2)
         endif
         if codint==52
            titIngCaj(@h,fec1,fec2)
            tdfal+= haber-debe
            ? arqueos->fecha,"U$S",str(haber-debe,12,2)
         endif
         if codint==54
            titIngCaj(@h,fec1,fec2)
            tbfal+= haber-debe
            ? arqueos->fecha,"BON",str(haber-debe,12,2)
         endif
         if codint==56
            titIngCaj(@h,fec1,fec2)
            tbNfal+= haber-debe
            ? arqueos->fecha,"B.N",str(haber-debe,12,2)
         endif
         dbSkip()
      enddo
      select arqueos
      dbSkip()
   enddo
   dbsetorder(1)
   select mcdeta
   ? "Total de Faltantes: $ ",str(tfal,12,2)
   ? "                   U$S",str(tDfal,12,2)
   //   ? "                   BON",str(tBfal,10,2)
   //   ? "                   B.N",str(tBNfal,10,2)
   eject
   endprn()
   enddo
Return

Procedure titEgrCaj(h,f,f2)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "                               Emitido el:",date(),time()
      ? nExpande(empresa)
      ? nNegrita("Egresos Varios de caja. Fecha:"+dtoc(f)+" "+dtoc(f2)+"  Hoja:"+str(h++,3))
      ?
   endif
return


Function chtStatus(fegr,sAbog,fingabo)
   Local rta:= 0
   local aEGJ:= {}
   local io:= ctagjch->(indexord())
   local rn:= ctagjch->(recno())
   local i
   local sAbo
   /*  1 -> en cartera
    2 -> en transito
    3 -> egresado
    4 -> devuelto
    5 -> recuperado
    6 -> en abogado
    7 -> recuperado en abogado
*/
   fingabo:= ctod("")
   if empty(cheq_ter->egreso_che)
      /* solo puede estar en cartera */
      if cheq_Ter->dev_che
         rta:= 4
      else
         rta:= 1
      endif
      fegr:= ctod('')
      if cheq_Ter->dev_che
         if !empty(cheq_ter->dev_nroop)
            rta:= 5
            if empty(cheq_ter->dev_fecout)
               fegr:= cheq_ter->egreso_che
            else
               fegr:= cheq_ter->dev_fecout
            endif
         endif
      endif
   else
      if !cheq_Ter->dev_che
         //opciones validas 2 o 3
         //busco la orden de pago y me fijo si esta confirmada
         if opago->(dbSeek(cheq_Ter->nro_op,.f.))
            if empty(opago->fecegr)
               rta:= 2
            else
               rta:= 3
               fegr:= opago->fecegr
            endif
         else
            rta:= 3
            fegr:= cheq_ter->egreso_che
         endif
      else
         if cheq_ter->nrodeop==1
            rta:= 5
            if empty(cheq_ter->dev_fecout)
               fegr:= cheq_ter->egreso_che
            else
               fegr:= cheq_ter->dev_fecout
            endif
         else
            //opciones validas 4 o 5
            if empty(cheq_ter->dev_nroop)
               rta:= 4
            else
               /* cambiado para chequear que la op este confirmada 21/05/2018
               rta:= 5
     	       if empty(cheq_ter->dev_fecout)
  	          fegr:= cheq_ter->egreso_che
	       else
  	          fegr:= cheq_ter->dev_fecout
	       endif
		*/
               if opago->(dbSeek(cheq_Ter->dev_nroop,.f.))
                  if empty(opago->fecegr)
                     rta:= 4 //no egreso
                  else
                     rta:= 5  //egreso
                     fegr:= opago->fecegr
                  endif
               else
                  //si no encuentro la op... es como estaba antes 21/05/2018
                  rta:= 4 //5
                  /*
     	    	    if empty(cheq_ter->dev_fecout)
  	        	fegr:= cheq_ter->egreso_che
	    	    else
  	        	fegr:= cheq_ter->dev_fecout
	    	    endif
		    */
               endif
            endif
         endif
      endif
   endif
   sAbog:= ""
   ctagjch->(dbsetorder(2))
   ctagjch->(dbseek("CHD"+cheq_ter->nrocheque+"     ",.f.))
   fingabo:= ctagjch->fecha
   while ctagjch->(!eof() .and. comprob==cheq_ter->nrocheque+"     ")
      if ascan(aEGJ,ctagjch->entgj_id)==0
         aAdd(aEGJ,ctagjch->entgj_id)
      endif
      ctagjch->(dbskip())
   enddo
   ctagjch->(dbsetorder(io))
   ctagjch->(dbgoto(rn))
   if len(aEGJ)>0
   //cheque en abogado
   if rta==5
      rta:= 7 //lo paso de recuperado a recuperado en abogado
   else
      fegr:= ctod("")
      rta:= 6
   endif
   for i:= 1 to len(aEGJ)
   entgj->(dbsetorder(1))
   entgj->(dbseek(aEGJ[i],.f.))
   sabo:= left(alltrim(abogado->(cmpreturn(entgj->abogado,{|| nombre},1,.f.))),4)
   if !sAbo$sAbog
      sAbog+= "-"+sabo
   endif
   if !empty(entgj->cancelado)
      rta:= 7	     
      //recuperado por cancelacion de la cuenta
      if empty(fegr)
         fegr:= entgj->cancelado
      endif
   endif
   endfor
   sAbog:= substr(sAbog,2)
   endif
Return RTA



//****************
Procedure LstCheq(xmodo)

   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   ifnil(@xmodo,.t.)
   FACIL:= "/datos/sistema/facil/"
   nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
   xfec1:= mydate()
   xfec2:= mydate()
   _Modo:= "A"
   lOrden:= {"VENCIMIENTO","EGRESO","CARGA","DEVUELTOS"}
   xOrden:= 1
   lCartera:= {"EN CARTERA","EGRESADOS","AMBOS"}
   aStatus:= {"CART","TRAN","EGRE","DEV.","REC.","ABO.","RE.A"}
   xCartera:= 1
   lRecu:= .f.
   lObs:= .f.
   xCta:= space(5)
   While .t.
      nRecu(5,5,22,70)
      @ 6,6 Say "Fecha desde:" get xFec1
      @ 7,6 Say "      hasta:" get xFec2 Valid xFec2>=xFec1
      @ 8,18,12,42 Get xOrden   LISTBOX lOrden   CAPTION "Orden por:" ;
         Valid {|| x:= xOrden==1 .or. xOrden==3,xCartera:= if(x,xCartera,2),.t.}
      @13,18,17,42 Get xCartera LISTBOX lCartera CAPTION "Condicion:" ;
         When {|| x:= xOrden==1 .or. xOrden==3,xCartera:= if(x,xCartera,2),x}
      if xmodo
         @18,6 Say "Inc.Ch.Recup." Get lRecu CHECKBOX STYLE "[X ]" When xOrden==4
         @19,6 Say "Con Obs.:" Get lObs CHECKBOX STYLE "[X ]"
         @20,6 Say "Cuenta Egreso:" Get xCta Picture "@!" when xCartera==2
      endif
      @ 21,6 Say "PF de Facil/Conta/Ambos:" Get _Modo Picture "!" valid _Modo$"FCA"
      Read
      if lastkey()==27
         exit
      endif
      h:= 1
      tit1:= ""
      tit2:= ""
      startprn(,1)
      if xmodo
         select cheq_ter
         //case de orden y bucle
         do case
            case xOrden==1
               dbSetOrder("VENCIMTO")
               dbSeek(dtos(xFec1),.t.)
               bBlo:= {|| VTOCHEQUE <= xFec2}
               tit2:= "POR VENCIMIENTO"
            case xOrden==2
               dbSetOrder("EGRESOCH")
               dbSeek(dtos(xFec1),.t.)
               bBlo:= {|| EGRESO_CHE <= xFec2}
               tit2:= "POR EGRESO"
            case xOrden==3
               dbSetOrder("FECHACAR")
               dbSeek(dtos(xFec1),.t.)
               bBlo:= {|| FECHACARGA <= xFec2}
               tit2:= "POR FECHA DE CARGA"
            case xOrden==4
               xCartera:= 3
               dbSetOrder("VENCIMTO")
               bBlo:= {|| .t.}
               IF lRecu
                  tit2:= "CH.DEVUELTOS (todos)"
                  set filter to dev_fecin>=xfec1 .and. dev_fecin<=xfec2
               else
                  tit2:= "CH.DEVUELTOS (sin recuperar)"
                  set filter to if(nrodeop<>1,(dev_fecin>=xfec1 .and. dev_fecin<=xfec2 .and. empty(dev_nroop)),(empty(egreso_che) .and. dev_che))
               endif
               dbGoTop()
         endcase
         do case
            Case xCartera==1
               //ifBlo:= {|| Empty(EGRESO_CHE)}
               ifBlo:= {|| str(chtStatus(),1)$"124" }
               tit1:= "CHEQUES EN CARTERA"
            Case xCartera==2
               if empty(xCta)
                  ifBlo:= {|| str(chtStatus(),1)$"35" }
                  tit1:= "CHEQUES EGRESADOS"
               else
                  ifBlo:= {|| str(chtStatus(),1)$"35" .and. Depos_cta==xCta}
                  tit1:= "CHEQUES EGRESADOS POR CUENTA "+xCta
               endif
            Case xCartera==3
               ifBlo:= {|| .t.}
               tit1:= ""
         EndCase
         if lObs
            ifBlo2:= {|| lTieneObs }
            tit2+= " (Solo cheques con problemas)"
         else
            ifBlo2:= {|| .t. }
         endif
         While !Eof() .and. eval(bBlo)
            if Eval(ifBlo)
               Cli:= ""
               Lib:= ""
               lTieneObs:= TieneObs(@Cli,@Lib)
               if Eval(ifBlo2)
                  TituLst(@h,tit1,tit2,xfec1,xfec2,.F.)
                  setComp(.t.)
                  ? nrocheque,codbanco,aStatus[chtstatus()],vtocheque,importe_ch,pagoacta,fondogar,fechacarga,depos_cta,egreso_che,""
                  xxcol:= pcol()
                  ?? cli
                  if cheq_ter->cliente<>cheq_ter->cli2 .and. cheq_ter->cli2<>0
                     ? space(xxcol)+Lib
                  endif
                  if cheq_ter->nro_op<>0
                     opago->(dbSeek(cheq_ter->nro_op,.f.))
                     ? space(xxcol)+"OP: "+str(cheq_ter->nro_op)+" "
                     ?? AllTrim(opago->firma),AllTrim(opago->detalle)
                  endif
                  setComp(.f.)
               endif
            endif
            dbSkip()
            work()
         Enddo
         Set Filter To
         ?
         ? nNegrita("Plazo Fijo")
         setComp(.t.)
         ? "-------------------------------------------------------------------------------"
         ? "N§ P.Fijo  BCO EST.  VENCIM. IMP.DEPOS.   INT.GAN.  F.CARGA   RET.GAN.   EGRESO"
         ? "-------------------------------------------------------------------------------"
         //   1234567890 123 cart 12345678 1234567890 1234567890 12345678 1234567890 12345678
         setComp(.f.)
      else
         tit1:= ""
         tit2:= ""
      endif
      Select PlazoFij
      //case de orden y bucle
      do case
         case xOrden==1
            dbSetOrder(4) //vto
            dbSeek(dtos(xFec1),.t.)
            bBlo:= {|| VTO <= xFec2}
            if !xmodo
               xtit1:= "POR VENCIMIENTO"
            endif
         case xOrden==2
            dbSetOrder(3) //egreso
            dbSeek(dtos(xFec1),.t.)
            bBlo:= {|| FECCOB <= xFec2}
            if !xmodo
               xtit1:= "POR EGRESO"
            endif
         case xOrden==3
            dbSetOrder(2)  //CARGA
            dbSeek(dtos(xFec1),.t.)
            bBlo:= {|| FECHA <= xFec2}
            if !xmodo
               xtit1:= "POR FECHA DE CARGA"
            endif
         case xOrden==4
            xCartera:= 3
            bBlo:= {|| .f.}
      endcase
      do case
         Case xCartera==1
            ifBlo:= {|| if(interno==0,empty(feccob),feccob>date()) }
            if !xmodo
               xtit2:= "EN CARTERA"
            endif
         Case xCartera==2
            ifBlo:= {|| if(interno==0,!empty(feccob),feccob<=date()) }
            if !xmodo
               xtit2:= "COBRADOS"
            endif
         Case xCartera==3
            ifBlo:= {|| .t.}
            if !xmodo
               xtit2:= "TODOS"
            endif
      EndCase
      _totint:= 0
      _totcap:= 0
      _totret:= 0
      totporbco:= {}
      While !Eof() .and. eval(bBlo)
         if Eval(ifBlo)
            do case
               case _modo=="A"
                  _okk:= .t.
               case _modo=="F"
                  if plazofij->interno<>0
                     //es online
                     _okk:= .t.
                  else
                     _okk:= plazofij->retgan<>0
                  endif
               case _modo=="C"
                  if plazofij->interno<>0
                     //es online
                     _okk:= .f.
                  else
                     _okk:= plazofij->retgan==0
                  endif
            endcase
            if _okk
               TituLst(@h,tit1,tit2,xfec1,xfec2,.T.)
               setComp(.t.)
               ? id,bco,if(interno==0,if(empty(feccob),"CART","COBR"),if(feccob>date(),"CAR*","COB*")),vto,importe,intgan,fecha,retgan,feccob,""
               setComp(.f.)
               _totcap+= importe
               _totint+= intgan
               _totret+= retgan
               auxxpos:= aScan(totporbco,{|x| x[1]==bco })
               if auxxpos==0
                  aAdd(totporbco,{bco, importe, intgan, retgan })
               else
                  totporbco[auxxpos,2]+= importe
                  totporbco[auxxpos,3]+= intgan
                  totporbco[auxxpos,4]+= retgan
               endif
            endif
         endif
         dbSkip()
         work()
      Enddo
      ? '--------------------------------------------------------------------------------------------'
      ? "Cod                  Capital                Interes            Retenciones"
      for auxxpos:= 1 to len(totporbco)
         ? totporbco[auxxpos,1],":",transform(totporbco[auxxpos,2],"999,999,999,999,999.99"),transform(totporbco[auxxpos,3],"999,999,999,999,999.99"),transform(totporbco[auxxpos,4],"999,999,999,999,999.99")
      end for
      ? "Total",transform(_totcap,"999,999,999,999,999.99"),transform(_totint,"999,999,999,999,999.99"),transform(_totret,"999,999,999,999,999.99")
      Eject
      EndPrn()
   EndDo
   fCli->(nuse())
Return

Function TituLst(h,tit1,tit2,f1,f2,PF)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "                               Emitido el:",date(),time()
      if PF
         ? "Listado de Plazos Fijos                  Hoja N§",Str(h++,3)
      else
         ? "Listado de Cheques de Terceros:          Hoja N§",Str(h++,3)
      endif
      ? nNegrita(tit1)
      ? nNegrita(tit2)
      ? "Periodo:",F1,F2
      if pf
         setComp(.t.)
         ? "-------------------------------------------------------------------------------"
         ? "N§ P.Fijo  BCO EST.  VENCIM. IMP.DEPOS.   INT.GAN.  F.CARGA   RET.GAN.   EGRESO"
         ? "-------------------------------------------------------------------------------"
         //   1234567890 123 cart 12345678 1234567890 1234567890 12345678 1234567890 12345678
         setComp(.f.)
      else
         ? Replicate("-",80)
         setComp(.t.)
         ? "CHEQUE     BCO ESTADO   VENCIM.   IMPORTE PAGO A CTA  FONDO GAR. F.CARGA     EGRESO      CLIENTE/LIBRADOR/PROVEEDOR"
         setComp(.f.)
         ? Replicate("-",80)
      endif
   endif
Return

Function TieneObs(Cli,Lib)
   Local lRta
   lRta:= .f.
   Cli:= cliente()
   if !empty(fcli->obsche)
      lRta:= .t.
   endif
   if cheq_ter->cliente<>cheq_ter->cli2 .and. cheq_ter->cli2<>0
      Lib:= librador()
      if !empty(fcli->obsche)
         lRta:= .t.
      endif
   endif
Return lRta

Function Cliente()

   If fCli->(DbSeek(Cheq_Ter->cliente,.F.)) .and. cheq_ter->cliente<>0
      Return PadR((Str(Cheq_Ter->cliente,8)+"-"+AllTrim(fCli->NOMBRE))+if(empty(fcli->obsche),""," /"+alltrim(fcli->obsche)),50)
   Else
      Return PadR(Str(Cheq_Ter->cliente,8)+"-No Registrado ",50)
   Endif

Function Librador()

   if cheq_ter->cliente<>cheq_ter->cli2 .and. cheq_ter->cli2<>0
      If fCli->(DbSeek(Cheq_Ter->cli2,.F.))
         Return PadR((Str(Cheq_Ter->cli2,8)+"-"+AllTrim(fCli->NOMBRE))+if(empty(fcli->obsche),""," /"+alltrim(fcli->obsche)),50)
      Else
         Return PadR((Str(Cheq_Ter->cli2,8)+"-No Registrado "),50)
      Endif
   else
      return Space(50)
   endif

//*********

Function Est()

   If Dev_Che
      Return(" (Dev) ")
   Else
      Return("  OK   ")
   Endif


//************************
Function LstBanco()
   //Listado de Cta Cte. Banc.
   Local xBanco:= space(10)
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   xFec1:= xFec2:= mydate()
   xOrdenPor:= " "
   xCHC:= "T"
   While .t.
      nRecu(5,5,15,70)
      @ 6,6 Say "BANCO:" get xbanco Picture "@!" valid ayuBancos(@xbanco)
      @ 7,6 Say "DESDE:" get xFec1
      @ 8,6 Say "HASTA:" get xFec2 valid xFec2>=xFec1
      @ 9,6 Say "ORDEN POR: [C]arga [A]creditacion:" Get xOrdenPor Picture "!" ;
         valid xOrdenPor$"CA"
      @10,6 Say "Cheques Confirmardos [S/N/T]:" Get xCHC Picture "!" ;
         valid xCHC$"SNT"
      Read
      If lastkey()==27
         Exit
      EndIf
      aResumen:= {}
      StartPrn(,1)
      if xOrdenPor=="C"
         ctaban->(dbSetOrder(2)) //por carga
         bBloq:= {|| !Eof() .and. ctaban->ctabanc==xBanco .and. ctaban->FecEmis<=xFec2}
      else
         ctaban->(dbSetOrder(3)) //por acred.
         bBloq:= {|| !Eof() .and. ctaban->ctabanc==xBanco .and. ctaban->FecAcre<=xFec2}
      endif
      do case
         case xCHC=="S"
            ifbl:= {|| !Empty(ctaban->FecConf)}
         case xCHC=="N"
            ifbl:= {|| Empty(ctaban->FecConf)}
         case xCHC=="T"
            ifbl:= {|| .t.}
      endcase
      aMov:= {}
      ctaban->(dbSeek(xBanco+dtos(xFec1),.t.))
      While ctaban->(Eval(bBloq))
         if ctaban->(Eval(ifbl))
            xpos:= ascan(aResumen,{|x| x[1]==ctaban->codmov})
            if xpos==0
               aAdd(aResumen,{ctaban->codmov,0,0})
               xpos:= len(aResumen)
            endif
            aResumen[xpos,2]+= ctaban->debe
            aResumen[xpos,3]+= ctaban->haber
            if xOrdenPor=="C"
               aAdd(aMov,{"M",ctaban->(recno()),ctaban->fecemis})
            else
               aAdd(aMov,{"M",ctaban->(recno()),ctaban->fecAcre})
            endif
            /*
         ? ctaban->fecemis,;
           ctaban->codmov,;
           ctaban->compid,;
           ctaban->fecacre,;
           ctaban->debe,;
           ctaban->haber,;
           ctaban->detalle,;
           ctaban->fecconf,;
	         "MOV:"+str(ctaban->nromov),;
	         "OP:"+str(ctaban->nroop),;
	         "INT:"+str(ctaban->nroint)
         */
         endif
         ctaban->(dbSkip())
      EndDo
      if val(xbanco)==810
         plazofij->(dbsetorder(2)) // dtos(fecha)
         plazofij->(dbseek(dtos(xfec1),.t.))
         while plazofij->(!eof() .and. fecha<=xfec2)
            if plazofij->interno>0
               //es online y del macro
               if xOrdenPor=="C"
                  aAdd(aMov,{"P",plazofij->(recno()),plazofij->fecha})
               else
                  aAdd(aMov,{"P",plazofij->(recno()),plazofij->feccob})
               endif  
               xpos:= ascan(aResumen,{|x| x[1]=="DEP-PFOL"})
               if xpos==0
                  aAdd(aResumen,{"DEP-PFOL",0,0})
                  xpos:= len(aResumen)
               endif
               aResumen[xpos,2]+= plazofij->importe
               aResumen[xpos,3]+= 0
            endif
            plazofij->(dbskip())
         enddo
         plazofij->(dbsetorder(3)) // dtos(feccob)
         plazofij->(dbseek(dtos(xfec1),.t.))
         while plazofij->(!eof() .and. feccob<=xfec2)
            if plazofij->interno>0
               //es online y del macro
               if xOrdenPor=="C"
                  aAdd(aMov,{"C",plazofij->(recno()),plazofij->fecha})
               else
                  aAdd(aMov,{"C",plazofij->(recno()),plazofij->feccob})
               endif  
               xpos:= ascan(aResumen,{|x| x[1]=="COB-PFOL"})
               if xpos==0
                  aAdd(aResumen,{"COB-PFOL",0,0})
                  xpos:= len(aResumen)
               endif
               aResumen[xpos,2]+= 0
               aResumen[xpos,3]+= plazofij->(importe-intgan-retgan)
            endif
            plazofij->(dbskip())
         enddo
      endif
      //agregar los fondos de inversion... depositos y extraccion

      fondos->(dbgotop())
      while fondos->(!eof())
         //fondos->id
         //fondos->fondoinv
         if alltrim(fondos->bco)==alltrim(xbanco)
            fondomov->(dbsetorder(2)) //str(fondo)+dtos(fecha)+hora+str(id)
            fondomov->(dbseek(str(fondos->id)+dtos(xfec1),.t.))
            while fondomov->(!eof() .and. fondomov->fondo_id==fondos->id .and. fecha<=xfec2)
               if alltrim(fondomov->bco)==alltrim(xbanco)
                  if (alltrim(fondomov->tipo)=="DEPOSITO" .or. alltrim(fondomov->tipo)=="EXTRACCION")
                     aAdd(aMov,{"F",fondomov->(recno()),fondomov->fecha})
                     xpos:= ascan(aResumen,{|x| x[1]==fondos->abrev})
                     if xpos==0
                        aAdd(aResumen,{fondos->abrev,0,0})
                        xpos:= len(aResumen)
                     endif
                     aResumen[xpos,2]+= fondomov->egreso
                     aResumen[xpos,3]+= fondomov->ingreso
                  endif
               endif
               fondomov->(dbskip())
            enddo
         end if
         fondos->(dbskip())
      enddo
      aMov:= aSort(aMov,,,{|x,y| dtos(x[3])+x[1]+str(x[2],7)<dtos(y[3])+y[1]+str(y[2],7)})
      for m:= 1 to len(aMov)
      do case
         case aMov[m,1]=="P"
            plazofij->(dbgoto(aMov[m,2]))
            ? plazofij->fecha,;
               "DEP-PFOL  ",;
               plazofij->id,;
               plazofij->feccob,;
               str(plazofij->importe,10,2),;
               str(0,10,2),;
               "Deposito Plazo Fijo Online"
         case aMov[m,1]=="C"
            plazofij->(dbgoto(aMov[m,2]))
            ? plazofij->fecha,;
               "COB-PFOL  ",;
               plazofij->id,;
               plazofij->feccob,;
               str(0,10,2),;
               str(plazofij->(importe-intgan-retgan),10,2),;
               "Cobranza Plazo Fijo Online"
         case aMov[m,1]=="F"
            fondomov->(dbgoto(aMov[m,2]))
            fondos->(dbseek(fondomov->fondo_id,.f.))
            ? fondomov->fecha,;
               fondos->abrev,;
               fondomov->id,;
               fondomov->fecha,;
               str(fondomov->egreso,10,2),;
               str(fondomov->ingreso,10,2),;
               fondos->fondoinv
         case aMov[m,1]=="M"
            ctaban->(dbgoto(aMov[m,2]))
            ? ctaban->fecemis,;
               ctaban->codmov+"  ",;
               ctaban->compid,;
               ctaban->fecacre,;
               ctaban->debe,;
               ctaban->haber,;
               ctaban->detalle,;
               ctaban->fecconf,;
               "MOV:"+str(ctaban->nromov),;
               "OP:"+str(ctaban->nroop),;
               "INT:"+str(ctaban->nroint)
      endcase
      end for


      For r:= 1 to len(aResumen)
      ? padr(aResumen[r,1],10,"."),str(aResumen[r,2],15,2),str(aResumen[r,3],15,2),str(aResumen[r,2]-aResumen[r,3],15,2)
      end for
      Eject
      EndPrn()
   EndDo
Return

Procedure InfOPSC()
   Local Scr:= saveScreen()
   local fec1:= mydate()
   local fec2:= mydate()
   if !n_Login()
      Return
   endif
   if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   While .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" Get fec1 Valid !Empty(fec1)
      @ 7,6 Say "      hasta:" Get fec2 Valid fec2>=fec1
      read
      if lastkey()==27
         exit
      endif
      startprn(,1)
      h:= 1
      xtotop:= 0
      xtotopcp:= 0
      xtotopct:= 0
      xtotoprg:= 0
      select opago
      dbSetOrder(2)
      dbSeek(dtos(fec1),.t.)
      titEgrCaj(@h,fec1,fec2)
      ? "O.PAGOS SIN CONFIRMAR"
      SetComp(.t.)
      ? "---------------------------------------------------------------------------------------"
      ? "FECHA    N§ OP.     FACTURA             EFECTIVO     CH.PROP.     CH.TERC.    REC.GASTO"
      ? "FIRMA/DETALLE"
      ? "---------------------------------------------------------------------------------------"
      SetComp(.f.)
      // 1234567890 123456789012345 123456789012 123456789012 123456789012 123456789012
      while !eof() .and. fecha<=fec2
         if !anulada .and. empty(fecegr)
            titEgrCaj(@h,fec1,fec2)
            SetComp(.t.)
            ? opago->fecha,opago->id,opago->compr,opago->efectivo,opago->chprop,opago->chterc,opago->recgas
            ? "    +>",alltrim(opago->firma)+"/"+alltrim(opago->detalle)
            SetComp(.f.)
            xtotop+= opago->efectivo
            xtotopcp+= opago->chprop
            xtotopct+= opago->chterc
            xtotoprg+= opago->recgas
         endif
         dbSkip()
      enddo
      SetComp(.t.)
      ? "TOTAL GRL.",space(24),str(xtotop,12,2),str(xtotopcp,12,2),str(xtotopct,12,2),str(xtotoprg,12,2)
      SetComp(.f.)
      ? "TOTAL EFECTIVO:",str(xtotop+xtotoprg,12,2)
      eject
      endprn()
   enddo
Return

Procedure InfDebitos()
   local scr:= saveScreen()
   xfec1:= xfec2:= mydate()
   while .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" get xfec1 valid !Empty(xFec1)
      @ 7,6 Say "Fecha hasta:" get xfec2 valid xfec2>=xfec1
      read
      if lastkey()==K_ESC
         exit
      endif
      //pago de servicios
      xTotEfe:= 0
      xTotBco:= 0
      select cupones
      dbSetOrder(7)
      dbSeek(dtos(xfec1),.t.)
      h:= 1
      startprn(,1)
      While cupones->(!Eof() .and. FechaConf<=xFec2)
         if h==1 .or. prow()>60
            if h>1
               eject
            endif
            ? "                               Emitido el:",date(),time()
            ? nExpande(empresa)
            ? nNegrita("Listado de Debitos Automaticos pagados         N§"+str(h++,3))
            ? "Periodo:",xfec1,xfec2
            ? "Fec.Pago    Cupon Cuenta     Total Pag."
            ? "---------------------------------------"
            // 12345678 12345678 1234567890 1234567890
         endif
         if AllTrim(cupones->CuentaDeb)=="EFE"
            xtotEfe+= round(ANTICIPO+(TOTAL/(1+(COMISION/100))),2)
         else
            xtotBco+= round(ANTICIPO+(TOTAL/(1+(COMISION/100))),2)
         endif
         ? Fechaconf,nrocupon,cuentadeb,str(round(ANTICIPO+(TOTAL/(1+(COMISION/100))),2),10,2)
         cupones->(dbSkip())
      EndDo
      ? "Total Efectivo:",Str(xTotEfe,10,2)
      ? "         Banco:",Str(xTotBco,10,2)
      ? "    Total Grl.:",Str(xTotBco+xTotEfe,10,2)
      eject
      endprn()
   enddo
   restore Screen from scr
Return


Function titu_CxEsp(h,forzado)
   if h==1 .or. prow()>60 .or. forzado
      if h>1
         eject
      endif
      ? nExpande("LISTADO DE CREDITOS POR EMPRESA (SIN PAGOS)")
      ?
      ? nNegrita("                                               Hoja:"+Str(h,3))
      ? nNegrita("VENCIM. TOPE:"+dtoc(xfecvto)+"     FECHA DE EMISION:"+DTOC(mydate()))
      h++
   endif
Return

//*********************************
// listado de morosos de creditos por empresas
//
Function CredxEmpSP()
   local scr:= saveScreen(),h
   local btarj:= {|| !PROPIO$NOPROPIO}
   While .t.
      xfecvto:= mydate()
      h:= 1
      xCod:= "   "
      xModo:= " "
      nRecu(10,10,20,70)
      @ 11,11 Say "[F]acil,[E]xtra.Jud,[A]mbos:" get xModo Valid xModo$"FAE" Picture "!"
      @ 12,11 Say "Codigo:" Get xCod Picture "@!"
      @ 13,11 Say "Vencimiento Hasta:" Get xFecVto
      Read
      if lastKey()==27
         exit
      endif
      StartPrn(,1)
      cta_cte->(dbSetOrder(1))
      aStru:= {}
      aAdd(aStru,{"codop"  ,"C", 3,0})
      aAdd(aStru,{"nrocred","N",10,0})
      aAdd(aStru,{"dni"    ,"N", 8,0})
      aAdd(aStru,{"abogado","N", 3,0})
      aAdd(aStru,{"mora"   ,"N", 5,0})
      aAdd(aStru,{"saldo"  ,"N",10,2})
      aAdd(aStru,{"fec2"   ,"D", 8,0})
      aAdd(aStru,{"fec3"   ,"D", 8,0})
      aAdd(aStru,{"cancela","D", 8,0})
      aAdd(aStru,{"fultpag","D", 8,0})
      aAdd(aStru,{"monto"  ,"N",10,2})
      aAdd(aStru,{"empresa","C",50,0})
      tmp:= getnomdbfaux("crm")
      dbCreate(tmp,aStru)
      nUse(tmp,{},.f.)
      nArea:= Select()
      index on empresa+Str(mora)+codop+str(nrocred) to (left(tmp,8))
      mae_Cred->(dbSetOrder(3))
      if !Empty(xCod)
         mae_Cred->(dbSeek(xCod,.f.))
         xblo:= {|| mae_cred->(!Eof() .and. codop==xCod)}
      else
         mae_Cred->(dbGoTop())
         xblo:= {|| mae_cred->(!Eof())}
      endif
      While Eval(xblo)
         if mae_cred->(eval(btarj))
            nMora:= GetMora()
            judi:= En_ajc(mae_cred->codop,mae_cred->nrocred)
            ok:= .t.
            if judi
               ok:= str(caj_cred->abogado,1)$"045"
            endif
            if ok
               ok:= .f.
               do case
                  case xModo=="A"
                     ok:= .t.
                  case xModo=="F"
                     ok:= !judi
                     otherwise
                     ok:= judi
               endCase
            endif
            if ok .and. mae_cred->fecvto <= xfecvto
               cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
               xconpagos:= .f.
               xSaldo:= 0
               xpago:= 0
               xfultpag:= ctod('')
               while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                  if cta_cte->codint==2
                     xconpagos:= .t.
                     if cta_cte->fecalt>=xfultpag
                        xpago:= cta_cte->(haber-debe)
                        xfultpag:= cta_cte->fecalt
                     endif
                  endif
                  xSaldo+= cta_cte->(debe-haber)
                  cta_Cte->(dbSkip())
               endDo
               if !xconpagos
                  (nArea)->(dbAppend())
                  replace (nArea)->codop with mae_cred->codop
                  replace (nArea)->nrocred with mae_cred->nrocred
                  replace (nArea)->dni with mae_cred->codsolic
                  replace (nArea)->mora with nMora
                  replace (nArea)->monto with xPago
                  replace (nArea)->fultpag with xfultpag
                  replace (nArea)->empresa with empresas->(cmpreturn(mae_cred->emprecod,{|| nombre},1,.f.))
                  if xModo$"AE" .and. judi
                     if caj_cred->abogado==0
                        replace (nArea)->abogado with 4
                     else
                        replace (nArea)->abogado with caj_cred->abogado
                     endif
                     replace (nArea)->fec2    with caj_cred->fec2
                     replace (nArea)->fec3    with caj_cred->fec3
                     replace (nArea)->cancela with caj_cred->cancela
                  endif
                  replace (nArea)->saldo with xSaldo
               endif
            endif
         endif
         mae_Cred->(dbSkip())
         work()
      endDo
      (nArea)->(dbGoTop())
      pv:= .t.
      xMora:= -1
      mTotal:= aTotal:= gTotal:= 0
      miTotal:= aiTotal:= giTotal:= 0
      While (nArea)->(!Eof())
         titu_CxEsp(@h,.f.)
         xEmpresa:= (nArea)->Empresa
         ? nNegrita("Empresa:" +xEmpresa)
         aTotal:= 0
         aiTotal:= 0
         While (nArea)->(!Eof() .and. empresa==xempresa)
            titu_CxEsp(@h,.f.)
            xMora:= (nArea)->mora
            ? nNegrita("MORA:"+str(xMora,5))
            mTotal:= 0
            miTotal:= 0
            While (nArea)->(!Eof() .and. empresa==xempresa .and. mora==xmora)
               titu_CxEsp(@h,.f.)
               SetComp(.t.)
               ? (nArea)->codop,(nArea)->nrocred,(nArea)->dni,mae_cli->(cmpReturn((nArea)->dni,{|| nombre },1,.f.)),(nArea)->saldo
               SetComp(.f.)
               pv:= .f.
               aTotal+= (nArea)->Saldo
               mTotal+= (nArea)->Saldo
               gTotal+= (nArea)->Saldo
               (nArea)->(dbSkip())
            EndDo
         EndDo
      Enddo
      ? "TOTAL GENERAL:",Str(gTotal,15,2)
      eject
      EndPrn()
      (nArea)->(nUse())
      fErase(tmp)
      fErase(left(tmp,8)+'.ntx')
   EndDo
   Restore Screen From Scr
Return

Function titu_CxERP(h,forzado)
   if h==1 .or. prow()>60 .or. forzado
      if h>1
         eject
      endif
      ? nExpande("EMPRESA CON CREDITOS REITERADOS")
      ?
      ? nNegrita("                                               Hoja:"+Str(h,3))
      ? nNegrita("CANT. MINIMA:"+Str(xmin,3)+"     FECHA DE EMISION:"+DTOC(mydate()))
      h++
   endif
Return

Function CredxEmpRep()
   local scr:= saveScreen(),h
   local btarj:= {|| !PROPIO$NOPROPIO}
   While .t.
      xfec1:= mydate()
      xfec2:= mydate()
      h:= 1
      xCod:= "   "
      xModo:= " "
      xMin:= 0
      nRecu(10,10,20,70)
      @ 11,11 Say "Codigo:" Get xCod Picture "@!"
      @ 12,11 Say "Fecha Otorg.:" Get xFec1 Valid !empty(xFec1)
      @ 13,11 Say "      Hasta.:" Get xFec2 Valid xFec2>=xFec1
      @ 14,11 Say "Cant.Minima.:" Get xMin  Valid xMin>0
      Read
      if lastKey()==27
         exit
      endif
      StartPrn(,1)
      cta_cte->(dbSetOrder(1))
      aStru:= {}
      aAdd(aStru,{"codop"  ,"C", 3,0})
      aAdd(aStru,{"nrocred","N",10,0})
      aAdd(aStru,{"dni"    ,"N", 8,0})
      aAdd(aStru,{"empresa","C",50,0})
      tmp:= getnomdbfaux("crm")
      dbCreate(tmp,aStru)
      nUse(tmp,{},.f.)
      nArea:= Select()
      index on empresa+codop+str(nrocred) to (left(tmp,8))
      if empty(xcod)
         ifbl:= {|| .t.}
      else
         ifbl:= {|| mae_cred->codop==xcod}
      endif
      mae_Cred->(dbSetOrder(4))
      mae_Cred->(dbSeek(dtos(xFec1),.t.))
      While mae_cred->(!Eof() .and. fecalta<=xFec2)
         if mae_cred->(eval(btarj)) .and. eval(ifbl)
            (nArea)->(dbAppend())
            replace (nArea)->codop with mae_cred->codop
            replace (nArea)->nrocred with mae_cred->nrocred
            replace (nArea)->dni with mae_cred->codsolic
            replace (nArea)->empresa with empresas->(cmpreturn(mae_cred->emprecod,{|| nombre},1,.f.))
         endif
         mae_Cred->(dbSkip())
         work()
      endDo
      (nArea)->(dbGoTop())
      While (nArea)->(!Eof())
         xEmpresa:= (nArea)->Empresa
         xRecno:= (nArea)->(recno())
         xcont:= 0
         While (nArea)->(!Eof() .and. empresa==xempresa)
            xcont++
            (nArea)->(dbSkip())
         EndDo
         if xcont>=xmin
            (nArea)->(dbGoto(xRecno))
            titu_CxERP(@h,.f.)
            ? nNegrita("Empresa:" +xEmpresa+"  Cant:"+Str(xcont,4))
            While (nArea)->(!Eof() .and. empresa==xempresa)
               titu_CxERP(@h,.f.)
               ? (nArea)->codop,(nArea)->nrocred,(nArea)->dni,mae_cli->(cmpReturn((nArea)->dni,{|| nombre },1,.f.))
               (nArea)->(dbSkip())
            EndDo
         Endif
      Enddo
      eject
      EndPrn()
      (nArea)->(nUse())
      fErase(tmp)
      fErase(left(tmp,8)+'.ntx')
   EndDo
   Restore Screen From Scr
Return

Procedure InfIngEgr()
   Local aStru:= {}
   xfec1:= xfec2:= mydate()
   aAdd(astru,{"IE"       ,"C", 1,0})
   aAdd(astru,{"TIPOOP"   ,"C",10,0})
   aAdd(astru,{"FECHA"    ,"D", 8,0})
   aAdd(astru,{"FECEGR"   ,"D", 8,0})
   aAdd(astru,{"CODINT"   ,"N", 2,0})
   aAdd(astru,{"TIPOGAS"  ,"N", 5,0})
   aAdd(astru,{"OPAGO"    ,"N",10,0})
   aAdd(astru,{"COMPR"    ,"C",15,0})
   aAdd(astru,{"FIRMA"    ,"C",20,0})
   aAdd(astru,{"EFECTIVO" ,"N",14,2})
   aAdd(astru,{"CHPROP"   ,"N",14,2})
   aAdd(astru,{"CHTERC"   ,"N",14,2})
   aAdd(astru,{"RECGAS"   ,"N",14,2})
   aAdd(astru,{"INGEFEC"  ,"N",14,2})
   aAdd(astru,{"INGBONO"  ,"N",14,2})
   aAdd(astru,{"INGBANCO" ,"N",14,2})
   aAdd(astru,{"INGOTROS" ,"N",14,2})
   aAdd(astru,{"INGCHQDEV","N",14,2})
   aAdd(astru,{"DETALLE"  ,"C",25,0})
   tmpdbf:= getnomdbfaux("IE")
   dbCreate(tmpdbf,astru)
   nuse(tmpdbf,,.f.,.t.,,"IE")
   tmpntx:= getnomdbfaux("IE",".NTX")
   while .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" Get xFec1 valid !Empty(xFec1)
      @ 7,6 Say "      hasta:" Get xFec2 valid xFec2>=xFec1
      Read
      if lastkey()==27
         exit
      endif
      ie->(ndbZap())
      index on ie+dtos(fecegr)+tipoop to (tmpntx)

      select opago
      dbSetOrder(3)
      dbSeek(dtos(xFec1),.t.)
      while !Eof() .and. fecegr<=xFec2
         if !anulada
            ie->(ndbAppend())
            ie->CODINT     := codint
            do case
               case codint==1
                  ie->IE         := "E"
                  ie->TIPOOP     := "-OPERAC.A3"
               case codint==2
                  ie->IE         := "E"
                  ie->TIPOOP     := "-GTO VAR. "
               case codint==3
                  ie->IE         := "E"
                  ie->TIPOOP     := "-G. DEV.CH"
               case codint==4
                  ie->IE         := "E"
                  if abogado==0 .or. abogado==5
                     ie->TIPOOP     := "-G.JUDI. 4"
                  else
                     ie->TIPOOP     := "-G.JUDI."+Str(abogado,2)
                  endif
               case codint==5
                  ie->IE         := "I"
                  ie->TIPOOP     := "EGRES.CHT."
               case codint==6
                  ie->IE         := "E"
                  ie->TIPOOP     := "-CAMBIO CH"
               case codint==7
                  ie->IE         := "E"
                  ie->TIPOOP     := "-PAGO FAC."
               case codint==8
                  ie->IE         := "E"
                  ie->TIPOOP     := "-P.CTA.CTE"
               case codint==9
                  ie->IE         := "E"
                  ie->TIPOOP     := "-PASE A S2"
            endcase
            ie->FECHA      := fecha
            ie->FECEGR     := fecegr
            if codint<>9
               ie->TIPOGAS    := tipogas
               ie->OPAGO      := id
               ie->COMPR      := compr
               ie->FIRMA      := firma
            endif
            if codint==5
               ie->EFECTIVO   := ingefec+ingchqdev
               ie->RECGAS     := recgas
               ie->INGEFEC    := ingefec
               ie->INGBONO    := ingbono
               ie->INGBANCO   := ingbanco
               ie->INGOTROS   := ingotros
               ie->INGCHQDEV  := ingchqdev
            else
               ie->EFECTIVO   := efectivo+recgas
               ie->CHPROP     := chprop
               ie->CHTERC     := chterc
               ie->RECGAS     := recgas
            endif
            ie->DETALLE    := detalle
         endif
         skip
      enddo

      opago->(dbsetorder(1))
      cambioch->(dbsetorder(2)) 
      cambioch->(dbseek(dtos(xfec1),.t.))
      while cambioch->(!eof() .and. fecha<=xfec2)
         if cambioch->fecha>cambioch->date
            opago->(dbseek(cambioch->nroop,.f.))
            if opago->codint==9 .and. !opago->anulada .and. !empty(opago->fecegr)
               //operaciones a3 pd

               ie->(ndbAppend())
               ie->CODINT     := codint
               ie->IE         := "E"
               ie->TIPOOP     := "-OPE.A3 PD"

               ie->FECHA      := cambioch->fecha
               ie->FECEGR     := cambioch->fecha

               ie->TIPOGAS    := tipogas
               ie->OPAGO      := id
               ie->COMPR      := compr
               ie->FIRMA      := firma
               ie->EFECTIVO   := efectivo+recgas
               ie->CHPROP     := chprop
               ie->CHTERC     := chterc
               ie->RECGAS     := recgas
               ie->DETALLE    := detalle

               ie->(ndbAppend())
               ie->CODINT     := codint
               ie->IE         := "I"
               ie->TIPOOP     := "-PASE D S2"

               ie->FECHA      := cambioch->fecha
               ie->FECEGR     := cambioch->fecha

               ie->EFECTIVO   := efectivo+recgas
               ie->CHPROP     := chprop
               ie->CHTERC     := chterc
               ie->RECGAS     := recgas
               ie->DETALLE    := detalle

            endif
         endif
         cambioch->(dbskip())
      enddo
	

      select movcaja
      dbSetOrder(1)
      dbSeek(dtos(xFec1),.t.)
      while !Eof() .and. Fecha<=xFec2
         if tipogas>=20 .and. tipogas<=21
            if pesos<>0
               if ingegr=="E"
                  ie->(ndbAppend())
                  ie->IE         := "E"
                  ie->TIPOOP     := "FALTANTE $"
                  ie->FECHA      := fecha
                  ie->FECEGR     := fecha
                  ie->TIPOGAS    := tipogas
                  ie->OPAGO      := id
                  ie->COMPR      := nrocomp
                  ie->EFECTIVO   := pesos
                  ie->DETALLE    := descrip
               else
                  ie->(ndbAppend())
                  ie->IE         := "I"
                  ie->TIPOOP     := "SOBRANTE $"
                  ie->FECHA      := fecha
                  ie->FECEGR     := fecha
                  ie->TIPOGAS    := tipogas
                  ie->OPAGO      := id
                  ie->COMPR      := nrocomp
                  ie->EFECTIVO   := pesos
                  ie->DETALLE    := descrip
               endif
            endif
            if dolar<>0
               if ingegr=="E"
                  ie->(ndbAppend())
                  ie->IE         := "E"
                  ie->TIPOOP     := "FALTANTE D"
                  ie->FECHA      := fecha
                  ie->FECEGR     := fecha
                  ie->TIPOGAS    := tipogas
                  ie->OPAGO      := id
                  ie->COMPR      := nrocomp
                  ie->EFECTIVO   := dolar
                  ie->DETALLE    := descrip
               else
                  ie->(ndbAppend())
                  ie->IE         := "I"
                  ie->TIPOOP     := "SOBRANTE D"
                  ie->FECHA      := fecha
                  ie->FECEGR     := fecha
                  ie->TIPOGAS    := tipogas
                  ie->OPAGO      := id
                  ie->COMPR      := nrocomp
                  ie->EFECTIVO   := dolar
                  ie->DETALLE    := descrip
               endif
            endif
            if bonos<>0
               if ingegr=="E"
                  ie->(ndbAppend())
                  ie->IE         := "E"
                  ie->TIPOOP     := "FALTANTE B"
                  ie->FECHA      := fecha
                  ie->FECEGR     := fecha
                  ie->TIPOGAS    := tipogas
                  ie->OPAGO      := id
                  ie->COMPR      := nrocomp
                  ie->EFECTIVO   := bonos
                  ie->DETALLE    := descrip
               else
                  ie->(ndbAppend())
                  ie->IE         := "I"
                  ie->TIPOOP     := "SOBRANTE B"
                  ie->FECHA      := fecha
                  ie->FECEGR     := fecha
                  ie->TIPOGAS    := tipogas
                  ie->OPAGO      := id
                  ie->COMPR      := nrocomp
                  ie->EFECTIVO   := bonos
                  ie->DETALLE    := descrip
               endif
            endif
            if lecop<>0
               if ingegr=="E"
                  ie->(ndbAppend())
                  ie->IE         := "E"
                  ie->TIPOOP     := "FALTANTE L"
                  ie->FECHA      := fecha
                  ie->FECEGR     := fecha
                  ie->TIPOGAS    := tipogas
                  ie->OPAGO      := id
                  ie->COMPR      := nrocomp
                  ie->EFECTIVO   := lecop
                  ie->DETALLE    := descrip
               else
                  ie->(ndbAppend())
                  ie->IE         := "I"
                  ie->TIPOOP     := "SOBRANTE L"
                  ie->FECHA      := fecha
                  ie->FECEGR     := fecha
                  ie->TIPOGAS    := tipogas
                  ie->OPAGO      := id
                  ie->COMPR      := nrocomp
                  ie->EFECTIVO   := lecop
                  ie->DETALLE    := descrip
               endif
            endif
         else
            if ingegr=="E"
               ie->(ndbAppend())
               ie->IE         := "E"
               ie->TIPOOP     := "EGR.VARIOS"
               ie->FECHA      := fecha
               ie->FECEGR     := fecha
               ie->TIPOGAS    := tipogas
               ie->OPAGO      := id
               ie->COMPR      := nrocomp
               ie->EFECTIVO   := monto
               ie->DETALLE    := descrip
            else
               ie->(ndbAppend())
               ie->IE         := "I"
               ie->TIPOOP     := "ING.VARIOS"
               ie->FECHA      := fecha
               ie->FECEGR     := fecha
               ie->TIPOGAS    := tipogas
               ie->OPAGO      := id
               ie->COMPR      := nrocomp
               ie->EFECTIVO   := monto
               ie->DETALLE    := descrip
            endif
         endif
         Skip
      Enddo
      select depobco
      dbSetOrder(1)
      dbSeek(dtos(xFec1),.t.)
      while !Eof() .and. Fecha<=xFec2
         if depext=="D"
            ie->(ndbAppend())
            ie->IE         := "E"
            ie->TIPOOP     := "DEP.EFECT."+MONEDA
            ie->FECHA      := fecha
            ie->FECEGR     := fecha
            ie->OPAGO      := id
            ie->COMPR      := nrocomp
            ie->FIRMA      := bco
            ie->EFECTIVO   := monto
         else
            ie->(ndbAppend())
            ie->IE         := "I"
            ie->TIPOOP     := "EXT.EFECT."+MONEDA
            ie->FECHA      := fecha
            ie->FECEGR     := fecha
            ie->OPAGO      := id
            ie->COMPR      := nrocomp
            ie->FIRMA      := bco
            ie->EFECTIVO   := monto
         endif
         Skip
      Enddo
      //pago de servicios
      select cupones
      dbSetOrder(7)
      dbSeek(dtos(xfec1),.t.)
      While cupones->(!Eof() .and. FechaConf<=xFec2)
         if AllTrim(cupones->CuentaDeb)=="EFE"
            ie->(ndbAppend())
            ie->IE         := "E"
            ie->TIPOOP     := "IMP./SER."
            ie->FECHA      := fechaconf
            ie->FECEGR     := fechaconf
            ie->OPAGO      := nrocupon
            ie->COMPR      := alltrim(str(nrocupon))
            ie->FIRMA      := str(titular)+" "+mae_cli->(cmpreturn(cupones->titular,{|| nombre},1,.f.))
            ie->EFECTIVO   := ANTICIPO+(TOTAL/(1+(COMISION/100)))
         else
            ie->(ndbAppend())
            ie->IE         := "E"
            ie->TIPOOP     := "IMP./SER."
            ie->FECHA      := fechaconf
            ie->FECEGR     := fechaconf
            ie->OPAGO      := nrocupon
            ie->COMPR      := alltrim(str(nrocupon))
            ie->FIRMA      := str(titular)+" "+mae_cli->(cmpreturn(cupones->titular,{|| nombre},1,.f.))
            ie->CHPROP     := ANTICIPO+(TOTAL/(1+(COMISION/100)))
         endif
         cupones->(dbSkip())
      EndDo
      select amigo
      dbSetOrder(1)
      dbSeek(dtos(xFec1),.t.)
      while !Eof() .and. Fecha<=xFec2
         ie->(ndbAppend())
         ie->IE         := "E"
         ie->TIPOOP     := "PREMIOS   "
         ie->FECHA      := fecha
         ie->FECEGR     := fecha
         ie->COMPR      := alltrim(str(recibo))
         ie->FIRMA      := mae_cli->(cmpreturn(amigo->amigo,{|| nombre},1,.f.))
         ie->EFECTIVO   := importe
         Skip
      Enddo
      select mcdeta
      dbSetOrder(1)
      select arqueos
      dbSetOrder(2)
      dbSeek(dtos(xfec1),.t.)
      While !Eof() .and. fecha<=xfec2
         select mcdeta
         dbSeek(arqueos->id,.f.)
         while !Eof() .and. id==arqueos->id
            if codint==50
               ie->(ndbAppend())
               ie->IE         := "E"
               ie->TIPOOP     := "FALTANTE $"
               ie->FECHA      := arqueos->fecha
               ie->FECEGR     := arqueos->fecha
               ie->EFECTIVO   := haber-debe
            endif
            if codint==52
               ie->(ndbAppend())
               ie->IE         := "E"
               ie->TIPOOP     := "FALTANTE D"
               ie->FECHA      := arqueos->fecha
               ie->FECEGR     := arqueos->fecha
               ie->EFECTIVO   := haber-debe
            endif
            if codint==54
               ie->(ndbAppend())
               ie->IE         := "E"
               ie->TIPOOP     := "FALTANTE B"
               ie->FECHA      := arqueos->fecha
               ie->FECEGR     := arqueos->fecha
               ie->EFECTIVO   := haber-debe
            endif
            if codint==56
               ie->(ndbAppend())
               ie->IE         := "E"
               ie->TIPOOP     := "FALTANTE L"
               ie->FECHA      := arqueos->fecha
               ie->FECEGR     := arqueos->fecha
               ie->EFECTIVO   := haber-debe
            endif
            if codint==51
               ie->(ndbAppend())
               ie->IE         := "I"
               ie->TIPOOP     := "SOBRANTE $"
               ie->FECHA      := arqueos->fecha
               ie->FECEGR     := arqueos->fecha
               ie->EFECTIVO   := debe-haber
            endif
            if codint==53
               ie->(ndbAppend())
               ie->IE         := "I"
               ie->TIPOOP     := "SOBRANTE D"
               ie->FECHA      := arqueos->fecha
               ie->FECEGR     := arqueos->fecha
               ie->EFECTIVO   := debe-haber
            endif
            if codint==55
               ie->(ndbAppend())
               ie->IE         := "I"
               ie->TIPOOP     := "SOBRANTE B"
               ie->FECHA      := arqueos->fecha
               ie->FECEGR     := arqueos->fecha
               ie->EFECTIVO   := debe-haber
            endif
            if codint==57
               ie->(ndbAppend())
               ie->IE         := "I"
               ie->TIPOOP     := "SOBRANTE L"
               ie->FECHA      := arqueos->fecha
               ie->FECEGR     := arqueos->fecha
               ie->EFECTIVO   := debe-haber
            endif
            Skip
         enddo
         select arqueos
         Skip
      enddo
      dbsetorder(1)
      select difmon
      dbSetOrder(1)
      dbSeek(dtos(xfec1),.t.)
      while !Eof() .and. Fecha<=xfec2
         ie->(ndbAppend())
         ie->IE         := "I"
         ie->TIPOOP     := "MONEDA EX."
         ie->OPAGO      := id
         ie->COMPR      := nrocomp
         ie->FECHA      := fecha
         ie->FECEGR     := fecha
         ie->EFECTIVO   := monto
         Skip
      Enddo
      startprn(,1)
      h:= 1
      setOrientation(1)
      select ie
      dbGoTop()
      While !Eof()
         xie:= IE
         if xie=="I"
            xsubtit:= "INGRESOS"
         else
            xsubtit:= "EGRESOS"
         endif
         h:= 1
         titingegr(@h,xsubtit)
         tefectivo:= tchprop:= tchterc:= trecgas:= tingefec:= tingbono:= tingbanco:= tingchqdev:= 0
         While !Eof() .and. xie==IE
            titingegr(@h,xsubtit)
            xfecha:= fecegr
            defectivo:= dchprop:= dchterc:= drecgas:= dingefec:= dingbono:= dingbanco:= dingchqdev:= 0
            While !Eof() .and. xie==IE .and. xfecha==fecegr
               titingegr(@h,xsubtit)
               xtipoop:= tipoop
               While !Eof() .and. xie==IE .and. xfecha==fecegr .and. xtipoop==tipoop
                  titingegr(@h,xsubtit)
                  setcomp(.t.)
                  ? xfecha,xtipoop,opago,compr,firma,detalle,efectivo,chprop,chterc,str(recgas,10,1),str(ingefec,11,1),str(ingbanco,11,1),str(ingchqdev,10,1)
                  setcomp(.f.)
                  defectivo+= efectivo
                  dchprop+=   chprop
                  dchterc+=   chterc
                  drecgas+=   recgas
                  dingefec+=  ingefec
                  dingbono+=  ingbono
                  dingbanco+= ingbanco
                  dingchqdev+=ingchqdev
                  tefectivo+= efectivo
                  tchprop+=   chprop
                  tchterc+=   chterc
                  trecgas+=   recgas
                  tingefec+=  ingefec
                  tingbono+=  ingbono
                  tingbanco+= ingbanco
                  tingchqdev+=ingchqdev
                  dbSkip()
               enddo
            enddo
            /*
         setcomp(.t.)
         ? PadL("Total del dia:",93),str(defectivo,10,2),str(dchprop,10,2),str(dchterc,10,2),str(drecgas,10,2),str(dingefec,10,2),str(dingbono,10,2),str(dingbanco,10,2),str(dingchqdev,10,2)
         setcomp(.f.)
         */
         enddo
         setcomp(.t.)
         ? PadL("Total General:",93),str(tefectivo,14,2),str(tchprop,14,2),str(tchterc,14,2),str(trecgas,10,2),str(tingefec,11,2),str(tingbanco,11,2),str(tingchqdev,10,2)
         setcomp(.f.)
         eject
      enddo
      //resumen
      index on ie+tipoop+dtos(fecegr) to (tmpntx)
      tgrecgas:= 0
      h:= 1
      dbGoTop()
      While !Eof()
         xie:= IE
         titingegr(@h,"Resumen")
         if xie=="I"
            ? "RESUMEN DE INGRESOS"
         else
            ? "RESUMEN DE EGRESOS"
         endif
         tefectivo:= tchprop:= tchterc:= trecgas:= tingefec:= tingbono:= tingbanco:= tingchqdev:= 0
         While !Eof() .and. xie==IE
            defectivo:= dchprop:= dchterc:= drecgas:= dingefec:= dingbono:= dingbanco:= dingchqdev:= 0
            xtipoop:= tipoop
            While !Eof() .and. xie==IE .and. xtipoop==tipoop
               defectivo+= efectivo
               dchprop+=   chprop
               dchterc+=   chterc
               drecgas+=   recgas
               dingefec+=  ingefec
               dingbono+=  ingbono
               dingbanco+= ingbanco
               dingchqdev+=ingchqdev
               tefectivo+= efectivo
               tchprop+=   chprop
               tchterc+=   chterc
               trecgas+=   recgas
               tingefec+=  ingefec
               tingbono+=  ingbono
               tingbanco+= ingbanco
               tingchqdev+=ingchqdev
               tgrecgas+= recgas
               dbSkip()
            enddo
            titingegr(@h,"Resumen")
            setcomp(.t.)
            ? PadL("Tipo de Operacion: "+xtipoop,93),str(defectivo,14,2),str(dchprop,14,2),str(dchterc,14,2),str(drecgas,10,2),str(dingefec,11,2),str(dingbanco,11,2),str(dingchqdev,10,2)
            setcomp(.f.)
         enddo
         setcomp(.t.)
         ? PadL("Total General:",93),str(tefectivo,14,2),str(tchprop,14,2),str(tchterc,14,2),str(trecgas,10,2),str(tingefec,11,2),str(tingbanco,11,2),str(tingchqdev,10,2)
         setcomp(.f.)
      enddo
      ? "Total de Recupero de Gastos x Ch.Dev.:",str(tgrecgas,10,2)
      //resumen
      Eject
      setOrientation(0)
      EndPrn()
   enddo
   ie->(dbclosearea())
   ferase(tmpdbf)
   ferase(tmpntx)
Return

Procedure titingegr(h,xst)
   if h==1 .or. prow()>38
      if h>1
         eject
      endif
      ? nExpande(empresa)
      ? xst,"    Periodo:",xFec1,xFec2,"            Emision:",mydate(),"Hoja N§",str(h++,3)
      setcomp(.t.)
      ? "----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------"
      ? "  FECHA  TIPO OPER. O.PAGO/MOV COMPROBANTE     FIRMA                DETALLE                         EFECTIVO      CH.PROPIO       CH.TERC. ING.R.GAS.  CH X EFEC.  CH X BANCO REC.CH.DEV"
      ? "----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------"
      setcomp(.f.)
   endif
return

Procedure CtrlJuiciosSP() //revisar ctabanc
   //creditos en judiciales sin pagos
   local xabog,xPeri
   xabog:= 0
   xPeri:= "  /    "
   While .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Abogado:" color ngetcolor(6) Get xAbog  Picture "999" Valid {|| x:= AyuAbogado(@xAbog),say(abogado->nombre,6,40),x}
      @ 7,6 Say "Periodo:" color ngetcolor(6) Get xPeri Picture "99/9999" valid !empty(ctod('01/'+xperi))
      read
      h:=1
      if lastkey()==27
         exit
      endif
      xdiri:= 1 //confirm("Dirijido al",{"Abogado","Banco"})
      if xdiri==0
         Loop
      endif
      xbonos:= confirm("cuentas de:",{"Pesos","Bonos","Ambas"})
      if xbonos==0
         Loop
      endif
      xFec1:= ctod('01/'+xperi)
      xFec2:= lstday(xFec1)
      infabog->(dbSetOrder(1))
      mae_cred->(dbSetOrder(3))
      cta_cte->(dbSetOrder(1))
      select caj_cred
      set filter to !empty(fec2) .and. abogado==xabog .and. propio$"S " .and. empty(cancela) .and. empty(fec3)
      startprn(,1)
      dbGotop()
      While !Eof()
         //ver fecha de pedido de informes.
         pagoenperi:= .f.
         xpago:= 0
         fultpago:= ctod('')
         cta_cte->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
         while cta_cte->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
            if cta_cte->codint==2 .and. cta_cte->fecalt>=fec2 .and. left(cta_cte->recibo,2)=="B3"
               if cta_cte->fecalt>=xFec1 .and. cta_cte->fecalt<=xFec2
                  pagoenperi:= .t.
               endif
               if cta_cte->fecalt>fultpago
                  fultpago:= cta_cte->fecalt
               endif
               xpago+= cta_cte->(haber-debe)
            endif
            cta_cte->(dbskip())
         enddo
         if pagoenperi .and. fultpago<=xFec2
            auxicta:= AllTrim(GetCtaJud(caj_cred->codop,caj_cred->nrocred,nil))
            do case
               case xbonos==1
                  //pesos
                  xok := !left(auxicta,1)$"12"
               case xbonos==2
                  //bonos
                  xok := left(auxicta,1)$"12"
                  otherwise
                  xok:= .t.
            endcase
            if xok
               titJuiciosSP(@h,xfec1,xabog)
               mae_cred->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
               if xdiri==1
                  setComp(.t.)
                  ? "    ",codop,nrocred,mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
                  ?? "",fultpago
                  ?? "",auxicta
                  setComp(.f.)
               else
                  setComp(.t.)
                  ? "      FACIL S.A. C/"+mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
                  setComp(.f.)
                  ?? " CTA.N§",nNegrita(auxicta)
               endif
            endif
         endif
         dbSkip()
      enddo
      aj_tarj->(dbSetOrder(1))
      select caj_tarj
      set filter to !empty(fec2) .and. abogado==xabog .and. propio$"S " .and. empty(cancela) .and. empty(fec3)
      dbGotop()
      While !Eof()
         xpago:= 0
         pagoenperi:= .f.
         fultpago:= ctod('')
         aj_tarj->(dBSeek(str(caj_tarj->titular),.f.))
         while aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
            if aj_tarj->codint==2 .and. aj_tarj->fecmov>=fec2
               if aj_tarj->fecmov>=xFec1 .and. aj_tarj->fecmov<=xFec2
                  pagoenperi:= .t.
               endif
               if aj_tarj->fecmov>fultpago
                  fultpago:= aj_tarj->fecmov
               endif
               xpago+= aj_tarj->(haber-debe)
            endif
            aj_Tarj->(dbskip())
         enddo
         if pagoenperi .and. fultpago<=xFec2
            auxicta:= AllTrim(GetCtaJud(,,caj_tarj->titular))
            do case
               case xbonos==1
                  //pesos
                  xok := !left(auxicta,1)$"12"
               case xbonos==2
                  //bonos
                  xok := left(auxicta,1)$"12"
                  otherwise
                  xok:= .t.
            endcase
            if xok
               titJuiciosSP(@h,xfec1,xabog)
               //no pago nada
               tarjetas->(dBSeek(caj_tarj->titular,.f.))
               if xdiri==1
                  setComp(.t.)
                  ? caj_tarj->ntarj,mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.))
                  ?? "",fultpago
                  ?? "",auxicta
                  setComp(.f.)
               else
                  setComp(.t.)
                  ? "      FACIL S.A. C/"+mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.))
                  setComp(.f.)
                  ?? " CTA.N§",nNegrita(auxicta)
               endif
            endif
         endif
         dbSkip()
      enddo
      if xdiri==2
         ?
         ?
         ?
         ? Space(40),Replicate('-',30)
         ? Space(40),padc(alltrim(abogado->nombre),30)
         ? Space(40),padc('M.P.'+alltrim(abogado->matricula),30)
      endif
      eject
      endprn()
   enddo
Return

function titJuiciosSP(h,xfec1,xabog)
   if h==1 .or. prow()>55
      if h>1
         if xdiri==2
            ?
            ?
            ?
            ? Space(40),Replicate('-',30)
            ? Space(40),padc(alltrim(abogado->nombre),30)
            ? Space(40),padc('M.P.'+alltrim(abogado->matricula),30)
         endif
         eject
      endif
      if xdiri==1
         ? nExpande(empresa),"                    Hoja N§",Str(h,3)
         ?
      else
         ? "                                   Cordoba, ",strfec
         ?
         ? "   Gerente Banco Provincia de Cordoba:"
         ?
         ? "                                      Solicitamos resumen de Saldos de los"
         ? "   siguientes folios:"
      endif
      if h==1
         if xdiri==1
            ? "Dr.:",abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
            ?
            ? "                 Solicitamos informacion de los siguientes creditos"
            ? "que no registran pagos desde el "+dtoc(lstday(xfec1)+1)+" y si registran pagos en el"
            ? "mes de",tmes(xFec1)
            ?
         endif
      endif
      if xdiri==1
         SetComp(.t.)
         ? "--------------------------------------------------------------------------------------------"
         ? "  N§ Credito        Nombre                              Ultimo Pago  Cta.Bancaria           "
         ? "--------------------------------------------------------------------------------------------"
         SetComp(.f.)
      endif
      h++
   endif
return

