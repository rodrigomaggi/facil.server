#INCLUDE "print.ch"
#INCLUDE "inkey.ch"

Procedure CobCTLegales()
local aDatos:= {}
local aStru:= {}
local aTarj:= {}
local auxdbf
local i
local aAux
local __recibo
local abona
local totalgeneral

if !n_Login()
   return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   return
endif

xcan:= " "
rAbo:= 0
nRecu(1,1,5,70)
@ 2,2 Say "Abogado:" color ngetcolor(6) Get rAbo  Picture "999" Valid {|| x:= AyuAbogado(@rAbo),say(abogado->nombre,2,40),x}
@ 3,2 Say "Cancela: (S/N)" get xcan Picture "!" valid xcan$"SN"
read
if lastkey()==27
   return
endif
xcyo:= .f.

aAdd(aStru,{"DNI"     ,"N", 8,0})
aAdd(aStru,{"TITULAR" ,"N", 8,0})
aAdd(aStru,{"CP"      ,"N",7,2})
aAdd(aStru,{"SEN"     ,"C",1,0})
///por credito
aAdd(aStru,{"CODOP"   ,"C", 3,0})
aAdd(aStru,{"NROCRED" ,"N",10,0})

auxdbf:= getnomdbfaux("tar",".dbf")
dbCreate(auxdbf,aStru)
nuse(auxdbf,,.f.,.t.,,"AUXTARJ")
For i:= 1 to 30
   auxtarj->(ndbAppend())
EndFor
auxtarj->(dbGotop())

aAdd(aDatos,{"DNI"                 ,"M","DNI"                    ,"99999999"  ,".T.","tcenabo(dni,rabo)"           ,Nil   })
aAdd(aDatos,{"CLIENTE"             ,"V","getnomcli(DNI)"         ,"@!"        ,".F.",".T."          ,Nil   })
aAdd(aDatos,{"TARJETA"             ,"M","TARJETA"                ,"99999999"  ,".T.","buscatarj(rabo)"           ,Nil   })
aAdd(aDatos,{"COD"                 ,"M","CODOP"                  ,"@!"        ,".T.","buscacred(rabo)"           ,Nil   })
aAdd(aDatos,{"CRED"                ,"M","NROCRED"                ,"9999999999",".T.","nValiCred(CODOP,NROCRED,rabo)"           ,Nil   })
aAdd(aDatos,{"MONTO"               ,"M","CP"                     ,"9999.99"   ,".T.","vcp()"           ,Nil   })
aAdd(aDatos,{"Cancela"             ,"V","if(empty(Sen),'     ','Falta')"     ,"@!"        ,".F.",".T."          ,Nil   })

auxtarj->(abmTabla(4,,20,,aDatos,3, , , , ,{|ob| TTotales(ob)}))

aTarjetas:= {}
totalgeneral:= 0
__Recibo:= ""

if confirm("Emite recibo",{"Si","No"})==1

   auxtarj->(dbGoTop())
   while auxtarj->(!eof())

      xtitu:= auxtarj->titular
      ximpo:= round(auxtarj->CP,2)

      if !empty(xtitu) .and. ximpo>0
         if empty(__Recibo)
            if "/S"$upper(_param1)
               _numrec:= 0
               @ 1,1 Say "Recibo Nº" get _numrec Picture "99999999" valid _numrec>0
               Read
               if val(__LSUC)==3
                  __Recibo:= "B3-"+AllTrim(Str(_numrec))
               else	 
                  __Recibo:= "B5-"+AllTrim(Str(_numrec))
               endif	 
	    else
	       if val(__LSUC)==3
                  _numrec:= actRecurso(34)
                  __Recibo:= "B3-"+AllTrim(Str(_numrec))
	       else   
                  _numrec:= actRecurso(65)
                  __Recibo:= "B5-"+AllTrim(Str(_numrec))
	       endif   
	    endif
         endif
         aAdd(aTarj,{xtitu,ximpo})

         tarjetas->(cmpReturn(auxtarj->Titular,,1,.f.))

         aDatos:= {}

         mSaldo:= Saldo_AJT(xtitu,tarjetas->ntarj,@aDatos,.f.)

         xNroInt:= caj_tarj->nroint

         if xcan=="S"
            xxDescu:= 0
            if xImpo<aDatos[1]
               xxDescu:= aDatos[1]-xImpo
            endif
         else
            xxdescu:= 0
            aDatos[3]:= 0
         endif

         auxcap:= 0
         //actualizar intereses
         if Round(aDatos[3],2)!=0
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xtitu
            replace aj_tarj->FECMOV   with myDate()
            replace aj_tarj->DEBE     with aDatos[3]
            replace aj_tarj->HABER    with 0
            replace aj_tarj->CODINT   with 7
            replace aj_tarj->RECIBO   with _numrec
            replace aj_tarj->SUCURSAL with val(__LSUC)
            replace aj_tarj->NROINT   with xNroInt
            auxcap-= aDatos[3]
            aj_tarj->(ndbunlock())
            aj_tarj->(dbCommit())
         endif
         aj_tarj->(ndbAppend())
         replace aj_tarj->TITULAR  with xtitu
         replace aj_tarj->FECMOV   with myDate()
         replace aj_tarj->DEBE     with 0
         replace aj_tarj->HABER    with xImpo
         replace aj_tarj->CODINT   with 2
         replace aj_tarj->RECIBO   with _numrec
         replace aj_tarj->SUCURSAL with val(__LSUC)
         replace aj_tarj->NROINT   with xNroInt
         auxcap+= xImpo
         aj_tarj->(ndbunlock())
         aj_tarj->(dbCommit())
         if xxDescu>0
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xtitu
            replace aj_tarj->FECMOV   with myDate()
            replace aj_tarj->DEBE     with 0
            replace aj_tarj->HABER    with xxDescu
            replace aj_tarj->CODINT   with 4
            replace aj_tarj->RECIBO   with _numrec
            replace aj_tarj->SUCURSAL with val(__LSUC)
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
                  impuinte->fecha:= myDate()
                  impuinte->recibo:= __B3+AllTrim(Str(_numrec))
                  impuinte->titular:= Caj_tarj->titular
                  impuinte->monto:= tAImpu
                  tAImpu:= 0
               else
                  //imputo el total del recibo
                  impuinte->(ndbAppend())
                  impuinte->fecha:= myDate()
                  impuinte->recibo:= __B3+AllTrim(Str(_numrec))
                  impuinte->titular:= caj_tarj->titular
                  impuinte->monto:= auxcap
                  tAImpu-= auxcap
               endif
            endif
         endif

         rec_fac->(ndbAppend())
         replace rec_fac->titular with xtitu
         replace rec_fac->recibo  with __B3+AllTrim(Str(_numrec))
         replace rec_fac->fecha   with myDate()
         replace rec_fac->total   with ximpo
         replace rec_fac->totp    with ximpo
         replace rec_fac->pesos   with ximpo
         replace rec_fac->userid  with n_UserId()
         replace rec_fac->aboco   with if(xcyo,-1,0)
         rec_Fac->(ndbunlock())
         rec_Fac->(dbcommit())
         promesas->(dbSetOrder(1))
         promesas->(dbSeek(str(xtitu,8),.f.))
         while promesas->(!Eof() .and. codigo==xtitu)
            if promesas->fecha <= myDate() .and. empty(promesas->recibo)
               promesas->(nrlock())
               promesas->recibo:= rec_fac->recibo
               promesas->fecrecibo:= myDate()
            endif
            promesas->(dbSkip())
         enddo
         if xCan == "S"
            mSaldo:= Saldo_AJT(xtitu,tarjetas->ntarj,@aDatos)
            caj_tarj->(nrLock())
            replace caj_tarj->cancela with myDate()
            if mSaldo<0
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with xtitu
               replace aj_tarj->FECMOV   with myDate()
               replace aj_tarj->DEBE     with Abs(mSaldo)
               replace aj_tarj->HABER    with 0
               replace aj_tarj->CODINT   with 7
               replace aj_tarj->RECIBO   with _numrec
               replace aj_tarj->SUCURSAL with val(__LSUC)
               replace aj_tarj->NROINT   with xNroInt
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            if mSaldo>0
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with xtitu
               replace aj_tarj->FECMOV   with myDate()
               replace aj_tarj->DEBE     with 0
               replace aj_tarj->HABER    with Abs(mSaldo)
               replace aj_tarj->CODINT   with 4
               replace aj_tarj->RECIBO   with _numrec
               replace aj_tarj->SUCURSAL with val(__LSUC)
               replace aj_tarj->NROINT   with xNroInt
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            aj_Tarj->(ordSetFocus(1))
            aj_Tarj->(dbSeek(str(xtitu,8),.f.))
            while aj_tarj->(!Eof() .and. titular==xtitu)
               if empty(aj_tarj->abogado)
                  aj_tarj->(nRLock())
                  Replace aj_Tarj->abogado with rabo
                  aj_tarj->(ndbunlock())
                  aj_tarj->(dbCommit())
               endif
               aj_tarj->(dbSkip())
            endDo
         endif
      endif

      auxtarj->(dbSkip())
   enddo

   tAnticipo:= 0
   xrecendolar:= .f.
   concer:= .t.
   num_de_tira:= 0

   if !empty(__Recibo)
      PrintRecTJud(_numrec,"N",xcyo)
   endif

   dbunlockAll()
   dbCommitAll()
endif

auxtarj->(dbclosearea())
ferase(auxdbf)

Return

Function tcenabo(x,rabo)
local rta:= .f.
local xtarj:= .f.
local xcred:= .f.
local xcod:= ""
local xcre:= 0
local xopc:= 0
if empty(x)
   return .f.
endif
if caj_tarj->(cmpreturn(x,,1,.f.))
   if caj_tarj->abogado==rabo
      xtarj:= .t.
   endif
endif
if mae_cred->(dbsetorder(1))
   mae_cred->(dbseek(x,.f.))
   while mae_cred->(!eof() .and. codsolic==x)
      if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
         if caj_cred->abogado==rabo .and. empty(caj_cred->cancela)
            xcred:= .t.
            xcod:= mae_cred->codop
            xcre:= mae_cred->nrocred
         endif
      endif
      mae_cred->(dbskip())
   enddo
endif
do case
case xtarj .and. xcred
   xopc:= confirm("Cliente con credito y tarjeta en abogado",{"Credito","Tarjeta"})
case xtarj
   xopc:= 2
case xcred
   xopc:= 1
otherwise
   Error("cliente no tiene ni tarjeta ni credito en el abogado")
endcase
field->codop:= ""
field->nrocred:= 0
field->titular:= 0
do case
case xopc==1
   //credito
   rta:= .t.
   field->codop:= xcod
   field->nrocred:= xcre
case xopc==2
   //tarjeta
   rta:= .t.
   field->titular:= x
endcase
return rta


Procedure CobTLegales()
local aDatos:= {}
local aStru:= {}
local aTarj:= {}
local auxdbf
local i
local aAux
local __recibo
local abona
local totalgeneral

if !n_Login()
   return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   return
endif

xcan:= " "
rAbo:= 0
nRecu(1,1,5,70)
@ 2,2 Say "Abogado:" color ngetcolor(6) Get rAbo  Picture "999" Valid {|| x:= AyuAbogado(@rAbo),say(abogado->nombre,2,40),x}
@ 3,2 Say "Cancela: (S/N)" get xcan Picture "!" valid xcan$"SN"
read
if lastkey()==27
   return
endif
xcyo:= .f.

aAdd(aStru,{"TITULAR" ,"N", 8,0})
aAdd(aStru,{"CP"      ,"N",7,2})
aAdd(aStru,{"SEN"     ,"C",1,0})

auxdbf:= getnomdbfaux("tar",".dbf")
dbCreate(auxdbf,aStru)
nuse(auxdbf,,.f.,.t.,,"AUXTARJ")
For i:= 1 to 30
   auxtarj->(ndbAppend())
EndFor
auxtarj->(dbGotop())

aAdd(aDatos,{"TITULAR"             ,"M","TITULAR"                ,"99999999"  ,".T.","buscatarj(rabo)"           ,Nil   })
aAdd(aDatos,{"CLIENTE"             ,"V","getnomcli(titular)"     ,"@!"        ,".F.",".T."          ,Nil   })
aAdd(aDatos,{"MONTO"               ,"M","CP"                     ,"9999.99"   ,".T.","vcp()"           ,Nil   })
aAdd(aDatos,{"Cancela"             ,"V","if(empty(Sen),'     ','Falta')"     ,"@!"        ,".F.",".T."          ,Nil   })

auxtarj->(abmTabla(4,,20,,aDatos,3, , , , ,{|ob| TTotales(ob)}))

aTarjetas:= {}
totalgeneral:= 0
__Recibo:= "" 

if confirm("Emite recibo",{"Si","No"})==1

   auxtarj->(dbGoTop())
   while auxtarj->(!eof())

      xtitu:= auxtarj->titular
      ximpo:= round(auxtarj->CP,2)

      if !empty(xtitu) .and. ximpo>0
         if empty(__Recibo)
            if "/S"$upper(_param1)
               _numrec:= 0
               @ 1,1 Say "Recibo Nº" get _numrec Picture "99999999" valid _numrec>0
               Read
               if val(__LSUC)==3
                  __Recibo:= "B3-"+AllTrim(Str(_numrec))
               else	 
                  __Recibo:= "B5-"+AllTrim(Str(_numrec))
               endif	 
	    else   
	       if val(__LSUC)==3
                  _numrec:= actRecurso(34)
                  __Recibo:= "B3-"+AllTrim(Str(_numrec))
	       else   
                  _numrec:= actRecurso(65)
                  __Recibo:= "B5-"+AllTrim(Str(_numrec))
	       endif   
	    endif   
         endif
         aAdd(aTarj,{xtitu,ximpo})

         tarjetas->(cmpReturn(auxtarj->Titular,,1,.f.))

         aDatos:= {}

         mSaldo:= Saldo_AJT(xtitu,tarjetas->ntarj,@aDatos,.f.)

         xNroInt:= caj_tarj->nroint

         if xcan=="S"
            xxDescu:= 0
            if xImpo<aDatos[1]
               xxDescu:= aDatos[1]-xImpo
            endif
         else
            xxdescu:= 0
            aDatos[3]:= 0
         endif

         auxcap:= 0
         //actualizar intereses
         if Round(aDatos[3],2)!=0
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xtitu
            replace aj_tarj->FECMOV   with myDate()
            replace aj_tarj->DEBE     with aDatos[3]
            replace aj_tarj->HABER    with 0
            replace aj_tarj->CODINT   with 7
            replace aj_tarj->RECIBO   with _numrec
            replace aj_tarj->SUCURSAL with val(__LSUC)
            replace aj_tarj->NROINT   with xNroInt
            auxcap-= aDatos[3]
            aj_tarj->(ndbunlock())
            aj_tarj->(dbCommit())
         endif
         aj_tarj->(ndbAppend())
         replace aj_tarj->TITULAR  with xtitu
         replace aj_tarj->FECMOV   with myDate()
         replace aj_tarj->DEBE     with 0
         replace aj_tarj->HABER    with xImpo
         replace aj_tarj->CODINT   with 2
         replace aj_tarj->RECIBO   with _numrec
         replace aj_tarj->SUCURSAL with val(__LSUC)
         replace aj_tarj->NROINT   with xNroInt
         auxcap+= xImpo
         aj_tarj->(ndbunlock())
         aj_tarj->(dbCommit())
         if xxDescu>0
            aj_tarj->(ndbAppend())
            replace aj_tarj->TITULAR  with xtitu
            replace aj_tarj->FECMOV   with myDate()
            replace aj_tarj->DEBE     with 0
            replace aj_tarj->HABER    with xxDescu
            replace aj_tarj->CODINT   with 4
            replace aj_tarj->RECIBO   with _numrec
            replace aj_tarj->SUCURSAL with val(__LSUC)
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
                  impuinte->fecha:= myDate()
                  impuinte->recibo:= __B3+AllTrim(Str(_numrec))
                  impuinte->titular:= Caj_tarj->titular
                  impuinte->monto:= tAImpu
                  tAImpu:= 0
               else
                  //imputo el total del recibo
                  impuinte->(ndbAppend())
                  impuinte->fecha:= myDate()
                  impuinte->recibo:= __B3+AllTrim(Str(_numrec))
                  impuinte->titular:= caj_tarj->titular
                  impuinte->monto:= auxcap
                  tAImpu-= auxcap
               endif
            endif
         endif

         rec_fac->(ndbAppend())
         replace rec_fac->titular with xtitu
         replace rec_fac->recibo  with __B3+AllTrim(Str(_numrec))
         replace rec_fac->fecha   with myDate()
         replace rec_fac->total   with ximpo
         replace rec_fac->totp    with ximpo
         replace rec_fac->pesos   with ximpo
         replace rec_fac->userid  with n_UserId()
         replace rec_fac->aboco   with if(xcyo,-1,0)
         rec_Fac->(ndbunlock())
         rec_Fac->(dbcommit())
         promesas->(dbSetOrder(1))
         promesas->(dbSeek(str(xtitu,8),.f.))
         while promesas->(!Eof() .and. codigo==xtitu)
            if promesas->fecha <= myDate() .and. empty(promesas->recibo)
               promesas->(nrlock())
               promesas->recibo:= rec_fac->recibo
               promesas->fecrecibo:= myDate()
            endif
            promesas->(dbSkip())
         enddo
         if xCan == "S"
            mSaldo:= Saldo_AJT(xtitu,tarjetas->ntarj,@aDatos)
            caj_tarj->(nrLock())
            replace caj_tarj->cancela with myDate()
            if mSaldo<0
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with xtitu
               replace aj_tarj->FECMOV   with myDate()
               replace aj_tarj->DEBE     with Abs(mSaldo)
               replace aj_tarj->HABER    with 0
               replace aj_tarj->CODINT   with 7
               replace aj_tarj->RECIBO   with _numrec
               replace aj_tarj->SUCURSAL with val(__LSUC)
               replace aj_tarj->NROINT   with xNroInt
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            if mSaldo>0
               aj_tarj->(ndbAppend())
               replace aj_tarj->TITULAR  with xtitu
               replace aj_tarj->FECMOV   with myDate()
               replace aj_tarj->DEBE     with 0
               replace aj_tarj->HABER    with Abs(mSaldo)
               replace aj_tarj->CODINT   with 4
               replace aj_tarj->RECIBO   with _numrec
               replace aj_tarj->SUCURSAL with val(__LSUC)
               replace aj_tarj->NROINT   with xNroInt
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            aj_Tarj->(ordSetFocus(1))
            aj_Tarj->(dbSeek(str(xtitu,8),.f.))
            while aj_tarj->(!Eof() .and. titular==xtitu)
               if empty(aj_tarj->abogado)
                  aj_tarj->(nRLock())
                  Replace aj_Tarj->abogado with rabo
                  aj_tarj->(ndbunlock())
                  aj_tarj->(dbCommit())
               endif
               aj_tarj->(dbSkip())
            endDo
         endif
      endif

      auxtarj->(dbSkip())
   enddo

   tAnticipo:= 0
   xrecendolar:= .f.
   concer:= .t.
   num_de_tira:= 0

   if !empty(__Recibo)
      PrintRecTJud(_numrec,"N",xcyo)
   endif

   dbunlockAll()
   dbCommitAll()
endif

auxtarj->(dbclosearea())
ferase(auxdbf)

Return

Procedure TTotales(ob)
local r:= row()
local c:= col()
local rec:= recno()
local tCP := 0

select auxtarj
sum all CP to tCP
@ 21,65 Say "Total $ " + Str(tCP ,7,2)
dbgoto(rec)
if !empty(titular)
   if tarjetas->(cmpReturn(auxtarj->Titular,,1,.f.))
      if xcan=="S"
         //ver monto para cancelar

         aDatos:= {}

         _obs:= ""
         xda:= 0
	 xfda:= ctod("")
	 xuda:= ""
         mSaldo:= Saldo_AJT(titular,tarjetas->ntarj,@aDatos,.f.,@xda,@xfda,@xuda)

         xNroInt:= caj_tarj->nroint
	 
	 _mc:= aDatos[1]
	 if !empty(xfda)
	    if xfda>=mydate()
	       _mc:= xda
	       _obs:= " Aut.:"+n_whoami(xuda)
	    else
	       if xda>aDatos[1]
	          _mc:= xda
  	          _obs:= " Aut.:"+n_whoami(xuda)
	       endif
	    endif
	 endif

         @ 1,1 Say "Monto para cancelar: "+Str(_mc,10,2)+_obs
         if cp > 0 .and. cp < round(_mc,2)
            @ 03,45 Say "No alcanza para cancelar"
            if !Autorizado("EXTRASUP")
               auxtarj->cp:= 0
            else
               if empty(auxtarj->sen)
                  Error("Atencion no alcanza para cancelar","Faltan $"+str(_mc-cp,10,2))
                  auxtarj->sen:= "X"
               endif
            endif
         else
            @ 03,45 Say "                        "
         endif
      endif
   endif
else
   @ 03,45 Say "                        "
   @ 01,01 Say "                                                "
endif

setPos(r,c)
return


Procedure buscatarj(rabo)
local scr:= savescreen()
local rta
local xtitu
local getlist:= {}
local xini:= "  "
local xiniciales:= ""
local xnom:= ""
local xxdni:= 0
local verifica:= 0 //1=dni /2=nombre
xTitu:= field->titular
if empty(xtitu)
   rta:= ayuCli(@xTitu)
   verifica:= 1
else
   rta:= .t.
   verifica:= 2
endif
if rta
   rta:= .f.
   if tarjetas->(cmpReturn(xTitu,,1,.f.))
      xtitu:= tarjetas->titular
      if en_ajt(xtitu,,tarjetas->ntarj)
         if caj_tarj->abogado==rabo .and. empty(caj_tarj->cancela) .and. !empty(caj_tarj->fec2)
            rta:= .t.
         endif
      endif
   endif
endif
if rta
   nRecu(5,5,7,70)
   if verifica==1
      @ 6,6 Say "Ingrese ultimos tres numeros del DNI para confirmar" Get xxDNI Picture "999"
      read
      if lastkey()==27
         rta:= .f.
      else
         mae_cli->(cmpreturn(xtitu,,1,.f.))
         rta:= substr(str(xtitu,8),6,3)==strzero(xxdni,3)
         if !rta
            Error("Error en el DNI","Verifique")
         endif      
      endif
   else        
      @ 6,6 Say "Ingrese iniciales para confirmar" Get xINI Picture "!!" valid len(alltrim(xini))==2
      read
      if lastkey()==27
         rta:= .f.
      else
         mae_cli->(cmpreturn(xtitu,,1,.f.))
         xnom:= alltrim(mae_cli->nombre)
         xiniciales:= left(xnom,2)
         rta:= xiniciales==xini
         if !rta
            Error("Error en las iniciales","Verifique")
         endif      
      endif
   endif
endif
if rta
   field->titular:= xtitu
endif
restore Screen from scr
Return rta



Procedure PrepJud()
Local Scr:= SaveScreen()
Local xdni:= 0
local bg:= 7
xmodo:= " "
xsuper:= .f.
_fv:= ctod("")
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
      @ 3,2 Say "F9 - Moratoria F8 - Cobrador F10 - Accion F7 - Baja Bol. F4 - Alta Bol."
      ok9:= SetKey(K_F9,{|| moratoria(xmodo,.f.)})
      ok8:= SetKey(K_F8,{|| cobrador(xdni)})
      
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
   //ver si es contratado
   xvco:= getVencCont(xdni)
   if !empty(xvco)
      ? rm("vencimiento del contrato "+dtoc(xvco),12,1)
   endif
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
          if infocob->dta=="D"
             aAdd(aMsg,{"Informe solicitado: Domiciliario"})
          endif
          if infocob->dta=="T"
             aAdd(aMsg,{"Informe solicitado: Laboral"})
          endif
          if !empty(infocob->fecinfo)
             aAdd(aMsg,{Mae_Cli->(cmpreturn(xdni,{|| alltrim(nombre)},1,.f.,.t.))+" en Cobrador. Inf.Dom. "+dtoc(infoCob->fecinfo)})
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
          if !empty(infocob->fecinfoT)
             aAdd(aMsg[len(aMsg)],"Informe Laboral "+dtoc(infocob->fecinfot))
          endif
          if !empty(AllTrim(infoCob->informe1T))
             aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1T))
          endif
          if !empty(AllTrim(infoCob->informe2T))
             aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2T))
          endif
          if !empty(AllTrim(infoCob->informe3T))
             aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3T))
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
   xsexo:= ""
   sevdni:= val(rdni(xdni,@xsexo))
   fh:= ctod("")
   cantseven:= iSeven(sevdni,xsexo,ctod(""),,,,,@fh)
   if cantseven[1]<0
      ? "SEVEN SIN CONTROLAR"
   else
      if cantseven[1]+cantseven[2]>0
         ? "EN SEVEN * "
         if cantseven[1]>0
            ?? "MASC."+str(cantseven[3],2)+"/"+str(cantseven[1],2)+" * "
         endif
         if cantseven[2]>0
            ?? "FEM."+str(cantseven[4],2)+"/"+str(cantseven[2],2)+" * "
         endif
         if !empty(fh)
            ?? " Fec.",fh
         endif
      else
         ? "NO ESTA EN SEVEN Fec.",fh
      endif
   endif
   /*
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
   */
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
   verSolTarj(xdni,.f.)
   if tarjetas->(cmpReturn(xdni,,1,.f.)) .and. tarjetas->titular==xdni
      xversaldo:= 0
      tarjetas->(cmpReturn(xdni,,1,.f.))
      ? "TARJETA:",tarjetas->ntarj,"Sol.",alltrim(str(tarjetas->nrosol))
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
               if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 .or. Cta_Tarj->CodInt==13 .or. Cta_tarj->codint==12// pagos y Cartas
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
	    else   
               if xpagos<0
                  ?? " AJUSTE:",rm(str(xpagos,10,2),10,1)
               endif
	    endif   
            liquida->(dbSkip(-1))
            for xaux:= 1 to 5
               if liquida->titular==xdni
                  ? "VENC.:",left(tmes(liquida->fecvenc),3)+"-"+str(year(liquida->fecvenc),4),"SALDO:",rm(str(liquida->(sald_act+dsald_act),10,2),10,1)
                  //ver pagos
                  cierres->(cmpReturn(str(liquida->ano,4)+str(liquida->mes,2),,1,.f.))
                  pagores:= 0
                  Cta_Tarj->(ordSetFocus(1))
                  Cta_Tarj->(cmpReturn(Str(xdni,8)+dtos(liquida->feccierre+1),,1,.t.))
                  While Cta_Tarj->(!Eof() .and. Titular==xdni .and. fecmov<=cierres->feccierre)
                     if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 .or. Cta_Tarj->CodInt==13 .or. Cta_tarj->codint==12
                        Pagores+= Cta_tarj->(Haber-Debe)
                     endif
                     Cta_Tarj->(dbSkip())
                  EndDo
                  if pagores>0
                     ?? " PAGO:",rm(str(pagores,10,2),10,1)
                  else   
                     if pagores<0
                        ?? " AJUSTE:",rm(str(pagores,10,2),10,1)
                     endif
                  endif
                  liquida->(dbSkip(-1))
               else
                  exit
               endif
            endfor
            liquida->(dbgoto(xrec))
         else
            ? "SALDO RES:",RM(str(0,8,2),10,1)
            ?? " COMP.FUT.:",RM(str(fcomprastar(xdni,month(myDate()),year(myDate())),8,2),10,1)
            xfup:= ctod('')
            xpagos:= 0
            xsaldo:= 0
            Cta_Tarj->(ordSetFocus(1))
            Cta_Tarj->(cmpReturn(Str(xdni,8),,1,.t.))
            While Cta_Tarj->(!Eof() .and. Titular==xdni)
               if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 .or. Cta_Tarj->CodInt==13 .or. Cta_tarj->codint==12// pagos y Cartas
                  xPagos+= Cta_tarj->(Haber-Debe)
                  xfup:= cta_Tarj->fecmov
               endif
               xsaldo+= cta_tarj->(debe-haber)
               Cta_Tarj->(dbSkip())
            EndDo
            ?? " ULT.PAG:",RM(DTOC(xfup),10,1),"SALDO:",RM(str(xsaldo,8,2),10,1)
            ? " PAGO:",rm(str(xpagos,10,2),10,1)
         endif
         carmtar->(dbSetOrder(1))
         if carmtar->(dbSeek(str(xdni),.f.,.t.))
            ? "CARTA DE MORATORIA:",carmtar->fecha,carmtar->fecven,carmtar->importe
         endif
         if moratarj->(cmpReturn(str(xdni,8),,1,.f.))
            ? "MORATORIA DE TARJETA"
            rtaMorato:= enMoratoria(,,tarjetas->titular,.f.)
            moratarj->(dbSetOrder(1))
            moratarj->(cmpReturn(str(xdni+1,8),,1,.t.))
            moratarj->(dbSkip(-1))
            ? "EMISION:",moratarj->fecha,"PLAN A:",moratarj->plan_a
            ? "Plan:",moratarj->planact,"VTO:",moratarj->FecVen
            if moratarj->planact=="C"
               ?? " Anticipo:",moratarj->anti,str(moratarj->(plan_c/cuotas),10,2),"x",moratarj->cuotas,moratarj->plan_c
               ? "-----------------------------------------------------"
               ? "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios"
               ? "-----------------------------------------------------"
               For i:= 1 to len(rtaMorato[14])
                  ? str(i,2),str(rtaMorato[14,i,1],10,2),rtaMorato[14,i,2],str(rtaMorato[14,i,3],10,2),rtaMorato[14,i,4],Str(rtaMorato[14,i,5],10,2)
               EndFor
            Endif
         endif
         ///////////
         if en_ajt(xdni)
            xDeuda:= 0
            xdDeuda:= 0
            fCierre:= ctod('')
            if !empty(caj_Tarj->fec2)
               fecjuicio:= caj_tarj->fec2
            else
               fecjuicio:= myDate()
            endif
            CalcuTarj(@fCierre,@xDeuda,fecjuicio,,,@xddeuda)
         else
            xDeuda:= 0
            xdDeuda:= 0
            fCierre:= ctod('')
            fecjuicio:= myDate()
            CalcuTarj(@fCierre,@xDeuda,fecjuicio,,,@xdDeuda)
         endif
	 if xDeuda>0 .or. xdDeuda>0
            ? RM("PASE A JUICIO POR $ "+str(xDeuda,10,2)+" U$S "+str(xdDeuda,10,2)+" VTO:"+left(tmes(lstday(fcierre)+1),3)+"-"+str(year(lstday(fcierre)+1),4),12,1)
	 endif    
         ///////////
      endif
   endif
   //ver creditos
   xrncred:= 0
   mae_cred->(dbSetOrder(1))
   mae_cred->(dbSeek(xdni,.f.))
   while mae_cred->(!Eof() .and. codsolic==xdni)
      if Autorizado("EXTRASUP")
         menscr->(dbsetorder(1))
         if menscr->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
            while menscr->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
               ? rm(replicate("^",70),7,3)
               ? rm(padr(menscr->codop+" "+str(menscr->nrocred)+" "+dtoc(menscr->fecha)+" "+menscr->hora+" "+n_whoami(menscr->userid),70),7,3)
               if !empty(menscr->mens1)
                  ? rm(menscr->mens1,7,3)
               endif
               if !empty(menscr->mens2)
                  ? rm(menscr->mens2,7,3)
               endif
               if !empty(menscr->mens3)
                  ? rm(menscr->mens3,7,3)
               endif
               if !empty(menscr->mens4)
                  ? rm(menscr->mens4,7,3)
               endif
               menscr->(dbskip())
            enddo
         endif   
      endif
      if mae_Cred->propio$"S "
         xversaldo:= 0
         tDias := 0
         tPunit:= 0
         tSaldo:= 0
         aDatos:= {}
         aStr:= {}
         aColor:= {}
         aMSG:= {}
         xveracta:= .f.
         xsaldoacta:= 0
         nStatusActa:= statusacta(@xsaldoacta)
         do case
         case nStatusActa==0
            //sin acta
            xveracta:= .f.
         case nStatusActa==1
            //con acta //sin acuerdo
            xveracta:= .t.
         case nStatusActa==2
            //con acta //con acuerdo
            xveracta:= .t.
         case nStatusActa==3
            //cancelada
            xveracta:= .t.
         endcase
         if carhipo->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
            if empty(carhipo->fecinfo)
               ? "Carta para Creditos Hipotecarios Enviada el",carhipo->fecha
            else
               ? carhipo->fecinfo,"Informe de Vivienda Unica:"
               if carhipo->VU=="S"
                  ?? " Es Vivienda Unica - ",carhipo->Obs
               else
                  ?? " No es Es Vivienda Unica - ",carhipo->Obs
               endif
            endif
         endif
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
            if !empty(caj_cred->fec3)
               ?? " EN INCOBRABLE",caj_cred->fec3
            endif
         else
            if mae_cred->cuotadeu>0 .or. xveracta
               ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
               ? mae_Cred->codop,mae_Cred->nrocred,"CART.ACTIVA"
               xversaldo:= 1
            endif
         endif
         //ver arreglo de dolares
         verActaCred(1)
         if xversaldo==1
            cod:= mae_Cred->codop
            cre:= mae_Cred->nrocred
            cimp:= 0
            //////
            tanticipo:= 0
            aPagos:= {}
            aCuotas:= {}
            Mae_oper->(cmpReturn(Cod,,1,.f.))

            CVS:= .f.
            CERVU:= .f.
            saldoAnti:= ConsRec(cod,cre,,.f.)
            if carhipo->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
               if empty(carhipo->fecinfo)
                  CERVU:= .t.
               else
                  if carhipo->VU=="S"
                     CERVU:= .f.
                     CVS:= .t.
                  else
                     CERVU:= .t.
                  endif
               endif
               if en_AJC(cod,cre)
                  if !(str(caj_cred->abogado,1)$"0456" .or. (caj_cred->abogado==30))
                     CERVU:= .f.
                     CVS:= .f.
                  endif
               endif
            else
               if mae_oper->moneda==2
                  if str(statusacta(),1)$"023" //sin acta o con acta firmada o cancelada
                     CVS:= .f.
                  else //acta sin firmar
                     CVS:= .t.
                     if en_AJC(cod,cre)
                        if !(str(caj_cred->abogado,1)$"0456" .or. (caj_cred->abogado==30))
                           cvs:= .f.
                        endif
                     endif
                  endif
               endif
            endif
            xpagocon:= 0
            if CERVU .or. cvs .or. saldoanti>0
            //if mae_oper->moneda==2
               ///////////////////////////////////////
               MontoCER:= 0
               MontoCVS:= 0
               XCER:= 0
               xCVS:= 0
               if CERVU
                  xCER:= GetCER(myDate())
                  MontoCER:= mae_cred->impcuota*xCER
               else
                  if CVS
                     xCVS:= GetCVS(myDate())
                     MontoCVS:= mae_cred->impcuota*xCVS
                  endif
               endif
               xgastos:= mae_cred->gastos
               aPagos:= {}
               rec_dol->(dbSetOrder(2))
               rec_dol->(dbSeek(cod+str(cre,10),.f.))
               while rec_dol->(!Eof() .and. codop==cod .and. nrocred==cre)
                  if rec_dol->(total-tomado)>0
                     aAdd(aPagos,{rec_dol->(recno()),rec_dol->total,rec_dol->tomado,rec_dol->fecha,rec_dol->(total-tomado),{}})
                     tanticipo+= rec_dol->(total-tomado)
                  endif
                  rec_dol->(dbSkip())
               enddo
               aCuotas:= {}
               ultcanc:= 0
               For I:= 1 to mae_cred->cuotas
                   saldoCuot:= SaldoCuota(I)
                   if saldocuot>0
                      aAdd(aCuotas,{I,saldoCuot+MontoCER+MontoCVS+xGastos,UltPago(I),vencimcuot(I),{},xGastos})
                      xGastos:= 0
                      subind:= len(aCuotas)
                      lcancela:= .f.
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
                               xpuni:= round((aCuotas[subind,2]-(aCuotas[subind,6]+montocer+montoCVS))*xtasa,2)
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
                            lcancela:= .t.
                            ultcanc:= I
                            exit
                         endif
                      EndFor
                   else
                      ultcanc:= I
                   endif
               endFor
               ///////////////////////////////////////
            else
               xCER:= 0
               MontoCER:= 0
               xCVS:= 0
               MontoCVs:= 0
            endif
            //////
            //mostrar cuadro de credito
            cuotasAdeuCtrl:= 0
            For I:= 1 To Mae_Cred->Cuotas
                auxadd:= .t.
                if Empty(mae_Cred->cancelado)
                   if !en_AJC(cod,cre)
                      punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                   else
                      if !empty(caj_Cred->fec2) .and. empty(caj_cred->fec3)
                         punitAux:= 0
                      else
                         punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                      endif
                   endif
                   saldoCuot:= SaldoCuota(I)
                   dp:= DiasPunit(I)
                   up:= UltPago(I)
                   ///
                   if (CERVU .or. cvs .or. saldoanti>0) .and. SaldoCuot>0
                   //if mae_oper->moneda==2 .and. SaldoCuot>0
                      auxsaldo:= SaldoCuot
                      subind:= aScan(aCuotas,{|x| x[1]==I})
                      SaldoCuot:= round(aCuotas[subind,2],2)
                      xpuni:= 0
                      xpagos:= 0
                      xgastos:= 0
                      For subpag:= 1 to len(aCuotas[subind,5])
                          p:= aCuotas[subind,5,subpag,1]
                          xpuni  += aCuotas[subind,5,subpag,2]
                          xpagos += aCuotas[subind,5,subpag,3]
                          xgastos+= aCuotas[subind,5,subpag,4]
                          up:= aPagos[p,4]
                      EndFor
                      auxpunit:= xpuni
                      dp:= 0
                      if VencimCuot(I)<myDate()
                         if up>VencimCuot(I)
                            dp:= myDate()-up
                         else
			    if mae_oper->diavenc2==0
                               dp:= myDate()-VencimCuot(I)
			    else
                               if fstday(VencimCuot(I))==fstDay(myDate()) .or. mae_oper->diavenc2==17
                                  dp:= myDate()-(fstday(VencimCuot(I))+mae_oper->diavenc2) // el dia 7 del mes en curso
                               else
                                  dp:= myDate()-fstday(VencimCuot(I))
                               endif
			    endif
                         endif
                         xtasa:= mae_oper->TasaInt/30*dp
                         xpuni+= max((SaldoCuot-(montocer+montocvs)),0)*xtasa
                      endif
                      SaldoCuot-= auxpunit
                      auxadd:= .f.
                      aAdd(aDatos,{I,VencimCuot(I),up,dp,Round(xpuni,2),0,0,0,0})
                      aDatos[i,6]:= Round(SaldoCuot+Round(aDatos[i,5],2),2)
                   endif
                   ///
                else
                   punitAux:= 0
                   saldoCuot:= 0
                   dp:= 0
                   up:= CUltPago(I)
                endif
                if auxadd
                   aAdd(aDatos,{I,VencimCuot(I),up,dp,Round(SaldoCuot*PunitAux,2),0})
                   aDatos[i,6]:= Round(SaldoCuot+Round(aDatos[i,5],2),2)
                endif

                xAgrega:= .f.
                if empty(aDatos[i,3]) .and. fstday(aDatos[i,2]) >= lstday(lstday(myDate())+1)+1
                   cimp++
                else
                   if i > mae_cred->(cuotas-cuotadeu)-3
                      xAgrega:= .t.
                   endif
                endif

                if xAgrega
                   aAdd(aStr,Str(aDatos[i,1],2)+'¦'+DtoC(aDatos[i,2])+'¦'+DtoC(aDatos[i,3])+'¦'+Str(aDatos[i,4],4)+'¦'+Str(aDatos[i,5],7,2)+'¦'+Str(aDatos[i,6],7,2))
                   do case
                   case !empty(aDatos[i,6]) .and. aDatos[i,2]<myDate()
                        //cuota vencida
                        if i==PrimCuotAdeu()
                           // primer cuota impaga
                           aAdd(aColor,{12,bg})
                        else
                           aAdd(aColor,{4,bg})
                        endif
                   case !empty(aDatos[i,6])
                        //cuota impaga no vencida
                        if i==PrimCuotAdeu()
                           // primer cuota impaga
                           aAdd(aColor,{15,bg})
                        else
                           aAdd(aColor,{8,bg})
                        endif
                   otherwise
                        //cuota paga
                        aAdd(aColor,{8,bg})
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
               aAdd(aStr,"Restan "+Str(cimp,3)+" cuotas por            ¦"+Str(cimp*(mae_cred->impcuota*(1+xCER+xCVS)),7,2))
               aAdd(aColor,{12,bg})
            endif
            ? "Fecha:",Mae_Cred->FecAlta
            ?? space(34-pcol()),"CT¦ VENCIM.¦ULT.PAGO¦DIAS¦PUNITO.¦ SALDO "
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
            carmora->(dbSetOrder(1))
            if carmora->(dbSeek(mae_cred->(codop+str(nrocred)),.f.,.t.))
               ? "CARTA DE MORATORIA: Emision:",carmora->fecha,"Vto:",carmora->fecven,"Imp.:",carmora->importe
            endif
            if moracred->(cmpReturn(cod+Str(cre,10),,1,.f.))
               ? "MORATORIA DE CREDITO"
               while moracred->(!eof() .and. codop==cod .and. cre==nrocred)
                  ? "EMISION:",moracred->fecha,"PLAN A:",moracred->plan_a,"Plan:",moracred->planact,"VTO:",moracred->FecVen
                  moracred->(dbSkip())
               enddo
               rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred,,.f.)
               moracred->(dbSetOrder(1))
               moracred->(cmpReturn(cod+Str(cre+1,10),,1,.t.))
               moracred->(dbSkip(-1))
               //? "EMISION:",moracred->fecha,"PLAN A:",moracred->plan_a
               //? "Plan:",moracred->planact,"VTO:",moracred->FecVen
               if moracred->planact=="C"
                  ?? " Anticipo:",moracred->anti,str(moracred->(plan_c/cuotas),10,2),"x",moracred->cuotas,moracred->plan_c
                  ? "-----------------------------------------------------"
                  ? "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios"
                  ? "-----------------------------------------------------"
                  For i:= 1 to len(rtaMorato[12])
                     ? str(i,2),str(rtaMorato[12,i,1],10,2),rtaMorato[12,i,2],str(rtaMorato[12,i,3],10,2),rtaMorato[12,i,4],Str(rtaMorato[12,i,5],10,2)
                  EndFor
               endif
            endif
            if mae_Cred->codgara<>0 .and. infocob->(cmpReturn(mae_Cred->codgara,,1,.f.))
               pv:= .t.
               While infoCob->(!Eof() .and. titular==mae_cred->codgara)
                   if infocob->dta=="D"
                      aAdd(aMsg,{"Informe solicitado: Domiciliario"})
                   endif
                   if infocob->dta=="T"
                      aAdd(aMsg,{"Informe solicitado: Laboral"})
                   endif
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
                   if !empty(infocob->fecinfoT)
                      aAdd(aMsg[len(aMsg)],"Informe Laboral "+dtoc(infocob->fecinfot))
                   endif
                   if !empty(AllTrim(infoCob->informe1T))
                      aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1T))
                   endif
                   if !empty(AllTrim(infoCob->informe2T))
                      aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2T))
                   endif
                   if !empty(AllTrim(infoCob->informe3T))
                      aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3T))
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
         xveracta:= .f.
         xsaldoacta:= 0
         nStatusActa:= statusacta(@xsaldoacta)
         do case
         case nStatusActa==0
            //sin acta
            xveracta:= .f.
         case nStatusActa==1
            //con acta //sin acuerdo
            xveracta:= .t.
         case nStatusActa==2
            //con acta //con acuerdo
            xveracta:= .t.
         case nStatusActa==3
            //cancelada
            xveracta:= .t.
         endcase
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
            if mae_cred->cuotadeu>0 .or. xveracta
               ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1)
               ? rm("GAR.:",10,1),mae_Cred->codop,mae_Cred->nrocred,"CART.ACTIVA"
               xversaldo:= 1
            endif
         endif
         verActaCred(1)
         if xversaldo==1
            cod:= mae_Cred->codop
            cre:= mae_Cred->nrocred
            cimp:= 0
            //mostrar cuadro de credito
            cuotasAdeuCtrl:= 0
            For I:= 1 To Mae_Cred->Cuotas
                if Empty(mae_Cred->cancelado)
                   if !en_AJC(cod,cre)
                      punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                   else
                      if !empty(caj_Cred->fec2) .and. empty(caj_cred->fec3)
                         punitAux:= 0
                      else
                         punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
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
                if empty(aDatos[i,3]) .and. fstday(aDatos[i,2]) >= lstday(lstday(myDate())+1)+1
                   cimp++
                else
                   if i > mae_cred->(cuotas-cuotadeu)-3
                      xAgrega:= .t.
                   endif
                endif

                if xAgrega
                   aAdd(aStr,Str(aDatos[i,1],2)+'¦'+DtoC(aDatos[i,2])+'¦'+DtoC(aDatos[i,3])+'¦'+Str(aDatos[i,4],4)+'¦'+Str(aDatos[i,5],7,2)+'¦'+Str(aDatos[i,6],7,2))
                   do case
                   case !empty(aDatos[i,6]) .and. aDatos[i,2]<myDate()
                        //cuota vencida
                        if i==PrimCuotAdeu()
                           // primer cuota impaga
                           aAdd(aColor,{12,bg})
                        else
                           aAdd(aColor,{4,bg})
                        endif
                   case !empty(aDatos[i,6])
                        //cuota impaga no vencida
                        if i==PrimCuotAdeu()
                           // primer cuota impaga
                           aAdd(aColor,{15,bg})
                        else
                           aAdd(aColor,{8,bg})
                        endif
                   otherwise
                        //cuota paga
                        aAdd(aColor,{8,bg})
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
               aAdd(aStr,"Restan "+Str(cimp,3)+" cuotas por            ¦"+Str(cimp*mae_cred->impcuota,7,2))
               aAdd(aColor,{12,bg})
            endif
            ? "Fecha:",Mae_Cred->FecAlta
            ?? space(34-pcol()),"CT¦ VENCIM.¦ULT.PAGO¦DIAS¦PUNITO.¦ SALDO "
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
            carmora->(dbSetOrder(1))
            if carmora->(dbSeek(mae_cred->(codop+str(nrocred)),.f.,.t.))
               ? "CARTA DE MORATORIA: Emision:",carmora->fecha,"Vto:",carmora->fecven,"Imp.:",carmora->importe
            endif
            if moracred->(cmpReturn(cod+Str(cre,10),,1,.f.))
               ? "MORATORIA DE CREDITO"
               rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred,,.f.)
               ? "EMISION:",moracred->fecha,"PLAN A:",moracred->plan_a
               ? "Plan Actual:",rtaMorato[7]
               if rtaMorato[7]=="C"
                  ?? " Anticipo:",moracred->anti,str(moracred->(plan_c/cuotas),10,2),"x",moracred->cuotas,moracred->plan_c
                  ? "-----------------------------------------------------"
                  ? "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios"
                  ? "-----------------------------------------------------"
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
                   if infocob->dta=="D"
                      aAdd(aMsg,{"Informe solicitado: Domiciliario"})
                   endif
                   if infocob->dta=="T"
                      aAdd(aMsg,{"Informe solicitado: Laboral"})
                   endif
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
                   if !empty(infocob->fecinfoT)
                      aAdd(aMsg[len(aMsg)],"Informe Laboral "+dtoc(infocob->fecinfot))
                   endif
                   if !empty(AllTrim(infoCob->informe1T))
                      aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1T))
                   endif
                   if !empty(AllTrim(infoCob->informe2T))
                      aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2T))
                   endif
                   if !empty(AllTrim(infoCob->informe3T))
                      aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3T))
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
      if !xsuper
         if tarjetas->(cmpReturn(xdni,,1,.f.)) .and. tarjetas->titular==xdni
            ? "F5 -> para registrar moratoria de tarjeta"
            ok5:= SetKey(K_F5,{|| tprncartamora(xdni)})
         endif
      endif
   else
      mae_Cred->(dbGoto(xrncred))
      xmodo:= "A"
      if !xsuper
         if mae_cred->((cuotadeu*impcuota)+gastos) > 0
            ? "MONTO PARA MORATORIA DE CREDITO:",Str(mae_cred->((cuotadeu*impcuota)+gastos),10,2)," F6 -> para registrar moratoria"
            ok6:= SetKey(K_F6,{|| prncartamora()})
         endif
         if tarjetas->(cmpReturn(xdni,,1,.f.)) .and. tarjetas->titular==xdni
            ? "F5 -> para registrar moratoria de tarjeta"
            ok5:= SetKey(K_F5,{|| tprncartamora(xdni)})
         endif
      endif
   endif
   ? "************************ FIN DE INFORME ********************"
   EndPrn()
   if !xsuper
      setkey(K_F9,ok9)
      setkey(K_F8,ok8)
      if tarjetas->(cmpReturn(xdni,,1,.f.)) .and. tarjetas->titular==xdni
         setkey(K_F5,ok5)
      endif
      if xrncred>0
         if mae_cred->((cuotadeu*impcuota)+gastos) > 0
            setkey(K_F6,ok6)
         endif
      endif
   else
   endif
   setkey(K_F10,ok10)
   setkey(K_F7,ok7)
   setkey(K_F4,ok4)
   dbunlockall()
   dbcommitall()
Enddo
Restore Screen From Scr
Return

Function GetHono(cod,cre,rabo)
local rta:= {}

   Cta_Hono->(dbSetOrder(2))
   if Cta_Hono->(dbSeek(COD+STR(CRE,10),.f.))
      While Cta_Hono->(!Eof() .and. codop==cod .and. nrocred==cre)
         if rabo==nil .or. rabo==cta_hono->abogado
            xpos:= aScan(rta,{|x| x[1]==cta_hono->abogado})
            if xpos==0
               aAdd(rta,{cta_hono->abogado,Cta_Hono->Monto,0,0,Cta_Hono->Monto})
            else
               rta[xpos,2]+= Cta_Hono->Monto
               rta[xpos,5]+= Cta_Hono->Monto
            endif
         endif
         Cta_Hono->(dbSkip())
      enddo
   endif
   Cta_Hono->(dbSetOrder(1))
   HonoCred->(dbSetOrder(1))
   if HonoCred->(dbSeek(COD+STR(CRE,10),.f.))
      While HonoCred->(!Eof() .and. codop==cod .and. nrocred==cre)
         if rabo==nil .or. rabo==honocred->abogado
            xpos:= aScan(rta,{|x| x[1]==honoCred->abogado})
            if xpos==0
               aAdd(rta,{honoCred->abogado,0,honocred->monto,honocred->descu,-(honocred->monto+honocred->descu)})
            else
               rta[xpos,3]+= honocred->monto
               rta[xpos,4]+= honocred->descu
               rta[xpos,5]-= honocred->monto
               rta[xpos,5]-= honocred->descu
            endif
         endif
         HonoCred->(dbSkip())
      enddo
   endif
   Return rta


Procedure CobLegales()
local aDatos:= {}
local aStru:= {}
local a20Hono:= {}
local a23Hono:= {}
local aCred:= {}
local auxdbf
local i
local aAux
local rec20hono
local rec23hono
local __recibo
local phono
local abona
local totalgeneral

if !n_Login()
   return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   return
endif

xcan:= " "
rAbo:= 0
nRecu(1,1,5,70)
@ 2,2 Say "Abogado:" color ngetcolor(6) Get rAbo  Picture "999" Valid {|| x:= AyuAbogado(@rAbo),say(abogado->nombre,2,40),x}
@ 3,2 Say "Cancela: (S/N)" get xcan Picture "!" valid xcan$"SN"
read
if lastkey()==27
   return
endif
xcyo:= .f.

aAdd(aStru,{"DNI"     ,"N", 8,0})
aAdd(aStru,{"CODOP"   ,"C", 3,0})
aAdd(aStru,{"NROCRED" ,"N",10,0})
aAdd(aStru,{"H20P"    ,"N",7,2})
aAdd(aStru,{"H23P"    ,"N",7,2})
aAdd(aStru,{"HBP"     ,"N",7,2})
aAdd(aStru,{"HBN"     ,"N",7,2})
aAdd(aStru,{"HD"      ,"N",7,2})
aAdd(aStru,{"CP"      ,"N",7,2})
aAdd(aStru,{"CBP"     ,"N",7,2})
aAdd(aStru,{"CBN"     ,"N",7,2})
aAdd(aStru,{"CD"      ,"N",7,2})
aAdd(aStru,{"SEN"     ,"C",1,0})

auxdbf:= getnomdbfaux("cre",".dbf")
dbCreate(auxdbf,aStru)
nuse(auxdbf,,.f.,.t.,,"AUXCRED")
For i:= 1 to 30
   auxcred->(ndbAppend())
EndFor
auxcred->(dbGotop())

aAdd(aDatos,{"DNI"                 ,"M","DNI"                    ,"99999999"  ,".T.","dnibuscacred(rabo)"           ,Nil   })
aAdd(aDatos,{"COD"                 ,"M","CODOP"                  ,"@!"        ,"empty(dni)","buscacred(rabo)"           ,Nil   })
aAdd(aDatos,{"CRED"                ,"M","NROCRED"                ,"9999999999","empty(dni)","nValiCred(CODOP,NROCRED,rabo)"           ,Nil   })
aAdd(aDatos,{"CLIENTE"             ,"V","_CLIENTE(CODOP,NROCRED)" ,"@!"        ,".F.",".T."          ,Nil   })
aAdd(aDatos,{"CRE.$"               ,"M","CP"                     ,"9999.99"   ,".T.","vcp()"           ,Nil   })
aAdd(aDatos,{"Cancela"             ,"V","if(empty(Sen),'     ','Falta')"     ,"@!"        ,".F.",".T."          ,Nil   })

ok5:= setkey(K_F5,{|| consuhono(,,23)})
ok6:= setkey(K_F6,{|| consuhono(,,20)})
auxcred->(abmTabla(4,,20,,aDatos,3, , , , ,{|ob| poneTotales(ob)}))
setkey(K_F5,ok5)
setkey(K_F6,ok6)

aCreditos:= {}
totalgeneral:= 0
total20hono:= 0
total23hono:= 0
rec20hono:= 0
rec23hono:= 0
__Recibo:= ""

if confirm("Emite recibo",{"Si","No"})==1
   if "/S"$upper(_param1)
      _numrec:= 0
      @ 1,1 Say "Recibo Nº" get _numrec Picture "99999999" valid _numrec>0
      Read
      if val(__LSUC)==3
         __Recibo:= "B3-"+AllTrim(Str(_numrec))
      else	 
         __Recibo:= "B5-"+AllTrim(Str(_numrec))
      endif	 
   endif


   auxcred->(dbGoTop())
   while auxcred->(!eof())

      xcod:= auxcred->codop
      xcred:= auxcred->nrocred

      if ValiCred(xCOD,xCRED,rabo)

         /*
         phono20:= auxcred->H20P

         if phono20>0
            if rec20hono==0
               rec20hono:= ActRecurso(54)
            endif
            honocred->(ndbAppend())
            replace honocred->reciboh with rec20hono
            replace honocred->codop   with xcod
            replace honocred->nrocred with xcred
            replace honocred->fecPago with myDate()
            replace honocred->Monto   with phono20
            replace honocred->abogado with 20
            replace honocred->pesos   with auxcred->H20P
            if rabo<20
               replace honocred->hono2 with phono20*0.20
            endif
            total20hono+= phono20
            aAdd(a20Hono,{xcod,xcred,phono20,auxcred->H20P,0,0,0})

         endif

         phono23:= auxcred->H23P

         if phono23>0
            if rec23hono==0
               rec23hono:= ActRecurso(54)
            endif
            honocred->(ndbAppend())
            replace honocred->reciboh with rec23hono
            replace honocred->codop   with xcod
            replace honocred->nrocred with xcred
            replace honocred->fecPago with myDate()
            replace honocred->Monto   with phono23
            replace honocred->abogado with 23
            replace honocred->pesos   with auxcred->H23P
            if rabo<20
               replace honocred->hono2 with phono23*0.20
            endif
            total23hono+= phono23
            aAdd(a23Hono,{xcod,xcred,phono23,auxcred->H23P,0,0,0})

         endif
	 */

         abona:= round(auxcred->CP+auxcred->CBN+auxcred->CBP+auxcred->CD,2)

         if abona>0
            if empty(__Recibo)
	       if val(__LSUC)==3
                  _numrec:= actRecurso(34)
                  __Recibo:= "B3-"+AllTrim(Str(_numrec))
               else  
                  _numrec:= actRecurso(65)
                  __Recibo:= "B5-"+AllTrim(Str(_numrec))
               endif
            endif
            aAdd(aCred,{xcod,xcred,abona,auxcred->CP,auxcred->CBP,auxcred->CBN,auxcred->CD})

            aDatos:= {}
            aAux:= {}
            gasto:= Mae_Cred->Gastos
            if abona > gasto
               abona -= gasto
            else
               gasto := abona
               abona:= 0
            endif
            tSaldo:= 0
            tDias:= 0
            tPunit:= 0
            cuotasAdeuCtrl:= 0

            For I:= 1 To Mae_Cred->Cuotas
                punitAux:= 0
                saldoCuot:= SaldoCuota(I)
                dp:= DiasPunit(I)
                up:= UltPago(I)
                aAdd(aDatos,{I,VencimCuot(I),up,dp,Round(SaldoCuot*PunitAux,2),0,0,0,0})
                aDatos[i,6]:= Round(SaldoCuot+Round(aDatos[i,5],2),2)
                if abs(round(aDatos[i,6],2))>=0.01
                   cuotasAdeuCtrl++
                endif
                tDias += aDatos[i,4]
                tPunit+= aDatos[i,5]
                tSaldo+= aDatos[i,6]
            EndFor

            descu:= 0
            gastosjudi:= 0

            if round(abona,2)>round(tSaldo,2)
               gasto+= Round(abona-tSaldo,2)
               gastosjudi:= Round(abona-tSaldo,2)
               abona-= gastosjudi
            else
               if xcan=="S"
                  //poner descuento
                  descu:= tsaldo-abona
               endif
            endif

            abonaAux:= round(abona+gasto,2)
            gastoAux:= round(gasto,2)
            descuAux:= descu
            totalaux:= 0

            For i:= nPrimCuotAdeu() to len(aDatos)
                aAdd(aAux,{0,0,0})
                totalAux:= Round(aDatos[i,6],2)
                aAux[len(aAux),2]:= Round(gastoAux,2)
                totalAux+=Round(gastoAux,2)
                gastoAux:= 0
                if Round(totalAux,2)>Round(descuAux,2)
                   aAux[len(aAux),3]:= Round(descuAux,2)
                   totalAux-= Round(descuAux,2)
                   descuAux:= 0
                   if Round(totalAux,2)>=Round(abonaAux,2)
                      aAux[len(aAux),1]:= Round(abonaAux,2)
                      totalAux-= Round(abonaAux,2)
                      abonaAux:= 0
                      exit
                   else
                      aAux[len(aAux),1]:= Round(totalAux,2)
                      abonaAux-= Round(totalAux,2)
                   endif
                else
                   aAux[len(aAux),3]:= Round(totalAux,2)
                   descuAux-= Round(totalAux,2)
                endif
            EndFor
            For i:= 1 to len(aAux)
               if empty(round(aAux[i,1],2)) .and. empty(round(aAux[i,2],2)) .and. empty(round(aAux[i,3],2))
                  exit
               endif

               nu:= n_UserId()

               if !empty(round(aAux[i,2],2))
                  //gastos cta. devengado
                  cta_cte->(ndbAppend())
                  replace cta_cte->USERID  with nu
                  replace cta_cte->CODIGO  with mae_cred->codsolic
                  replace cta_cte->DEBE    with aAux[i,2]
                  replace cta_cte->HABER   with 0
                  replace cta_cte->CODOP   with mae_Cred->codop
                  replace cta_cte->NROCRED with mae_cred->nrocred
                  replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
                  replace cta_cte->FECALT  with myDate()
                  replace cta_cte->FECMOV  with myDate()
                  replace cta_cte->CODINT  with 5
                  replace cta_cte->RECIBO  with __Recibo
                  cta_cte->(ndbunlock())
               endif
               if !empty(round(aAux[i,1],2))
                  //pago de cuota
                  cta_cte->(ndbAppend())
                  replace cta_cte->USERID  with nu
                  replace cta_cte->CODIGO  with mae_cred->codsolic
                  replace cta_cte->DEBE    with 0
                  replace cta_cte->HABER   with aAux[i,1]
                  replace cta_cte->CODOP   with mae_Cred->codop
                  replace cta_cte->NROCRED with mae_cred->nrocred
                  replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
                  replace cta_cte->FECALT  with myDate()
                  replace cta_cte->FECMOV  with myDate()
                  replace cta_cte->CODINT  with 2
                  replace cta_cte->RECIBO  with __Recibo
                  totalGeneral+= aAux[i,1]
                  cta_cte->(ndbunlock())
               endif
               if !empty(round(aAux[i,3],2))
                  //descuento de cuota
                  cta_cte->(ndbAppend())
                  replace cta_cte->USERID  with nu
                  replace cta_cte->CODIGO  with mae_cred->codsolic
                  replace cta_cte->DEBE    with 0
                  replace cta_cte->HABER   with aAux[i,3]
                  replace cta_cte->CODOP   with mae_Cred->codop
                  replace cta_cte->NROCRED with mae_cred->nrocred
                  replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
                  replace cta_cte->FECALT  with myDate()
                  replace cta_cte->FECMOV  with myDate()
                  replace cta_cte->CODINT  with 4
                  replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
                  cta_cte->(ndbunlock())
               endif
               cta_cte->(ndbunlock())
            EndFor
            ImputaPagos(__Recibo,.t.,0)
            cuotasAdeuCtrl:= 0
            For I:= 1 To Mae_Cred->Cuotas
                saldcuot:= Round(SaldoCuota(I),2)
                if abs(saldCuot)>=0.01
                   cuotasAdeuCtrl++
                endif
            EndFor
            if xCan == "S"
               caj_cred->(nrlock())
               replace caj_cred->cancela with myDate()
               caj_Cred->(ndbunlock())
               caj_Cred->(dbCommit())
            endif
            mae_cred->(nRLock())
            Replace mae_cred->cuotAdeu  with cuotasAdeuCtrl
            Replace mae_cred->Gastos with max(mae_cred->Gastos-Gasto+Gastosjudi,0)
            if gastosjudi>0
	       if mae_cred->codop=="RM "
	          mae_cred->(addmoviRM(codop,nrocred,0,gastosjudi,"GASTOS CR:"+alltrim(codop)+"/"+alltrim(str(nrocred,10,0))))
	       endif	  
               gastoscr->(ndbAppend())
               gastoscr->CODOP   := mae_cred->codop
               gastoscr->NROCRED := mae_cred->nrocred
               gastoscr->MONTO   := gastosjudi
               gastoscr->FECHA   := myDate()
               gastoscr->CODIGO  := 10
               gastoscr->RECIBO  := __Recibo
               gastoscr->GXIJ    := .f.
            endif
            rec_fac->(ndbAppend())
            replace rec_fac->codop   with mae_cred->codop
            replace rec_fac->nrocred with mae_cred->nrocred
            replace rec_fac->factura with mae_cred->factura
            replace rec_fac->recibo  with __Recibo
            replace rec_fac->fecha   with myDate()
            replace rec_fac->total   with auxcred->CP+auxcred->CBN+auxcred->CBP+auxcred->CD
            replace rec_fac->totp    with auxcred->CP+auxcred->CBN+auxcred->CBP+auxcred->CD
            replace rec_fac->totd    with 0
            replace rec_fac->totb    with 0
            replace rec_fac->pesos   with auxcred->CP
            replace rec_fac->dolar   with auxcred->CD
            replace rec_fac->bonos   with auxcred->CBP
            replace rec_fac->lecop   with auxcred->CBN
            replace rec_fac->abogado with rabo
	    replace rec_fac->aboco   with if(xcyo,-1,0)
            if mae_cred->codop=="RM "
               mae_cred->(addmoviRM(codop,nrocred,round(rec_fac->total,2),0,"RE:"+alltrim(__recibo)+" CR:"+alltrim(codop)+"/"+alltrim(str(nrocred)),__recibo))
            endif	  
         endif
      endif

      auxcred->(dbSkip())
   enddo

   tAnticipo:= 0
   xrecendolar:= .f.
   concer:= .t.
   num_de_tira:= 0

   if !empty(__Recibo)
      PrintRecJud(__Recibo,"N",max(rec23hono,rec20hono),,xcyo)
   endif
   /*
   if rec20hono<>0
      prnLoteHono(rec20hono,20,rabo)
   endif
   if rec23hono<>0
      prnLoteHono(rec23hono,23,rabo)
   endif
   */

   dbunlockAll()
   dbCommitAll()
endif

auxcred->(dbclosearea())
ferase(auxdbf)

Return

Function vcp()
field->sen:= " "
return field->cp >= 0

Function nValiCred(Cod,Cre,rabo)
local rta
local scr:= saveScreen()
local getlist:= {}
local xini:= "  "
local xiniciales:= ""
local xnom:= ""
local xxdni:= 0

rta:= ValiCred(Cod,Cre,rabo)
if rta
   nrecu(5,5,7,70)
   @ 6,6 Say "Ingrese iniciales para confirmar" Get xINI Picture "!!" valid len(alltrim(xini))==2
   read
   if lastkey()==27
      rta:= .f.
   else
      mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
      xnom:= alltrim(mae_cli->nombre)
      xiniciales:= left(xnom,2)
      rta:= xiniciales==xini
      if !rta
         Error("Error en las iniciales","Verifique")
      endif      
   endif
endif
restore screen from scr
return rta

Function dnibuscacred(rabo)
local rta:= .f.
local msg:= ""
if !empty(auxcred->dni)
   //buscar creditos en este abogado con este dni
   mae_cred->(dbsetorder(1))
   if mae_cred->(dbseek(auxcred->dni,.f.))
      while mae_cred->(!eof() .and. codsolic<=auxcred->dni)
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            if caj_cred->abogado==rabo .and. empty(caj_cred->cancela)
               auxcred->codop:= mae_cred->codop
               auxcred->nrocred:= mae_cred->nrocred	    
	       rta:= .t.
	    endif
         endif
         mae_cred->(dbskip())
      enddo   
      if !rta
         msg:= "CLIENTE NO TIENE CREDITOS PENDIENTES EN ESTE ABOGADO"         
      endif
   else
      msg:= "ESTE CLIENTE NO TENE CREDITOS"
   endif
else
   rta:= .t.
endif
if !empty(msg)
   error(msg)
endif
return rta


Function buscacred(rabo) 
local rta
local cod
local cre
local scr:= saveScreen()
local getlist:= {}
local xxcred:= 0
if empty(auxcred->codop)
   cod:= auxcred->codop
   cre:= auxcred->nrocred
   ayudaCred(@Cre,@Cod,1)
   rta:= ValiCred(Cod,Cre,rabo)
   if rta
      //validar el codigo y el credito
      nRecu(5,5,7,70)
      @ 6,6 Say "Validar el numero de credito" Get xxcred Picture "9999999999" valid xxcred>0
      read
      if lastkey()==27
         rta:= .f.
      else
         rta:= cre==xxcred
	 if !rta
	    Error("Error en el numero de credito","verifique")
	 endif
      endif
   endif     
   if rta    
      auxcred->codop:= cod
      auxcred->nrocred:= cre
   else
      auxcred->codop:= ""
      auxcred->nrocred:= 0
   endif
else
   rta:= .t.
endif
restore Screen from scr
return rta

Function valihono(rabo)
local rta:= .t.
local salhono:= 0
local tothono:= 0
if rabo==20
   tothono:= H20P
endif
if rabo==23
   tothono:= H23P
endif
if round(tothono,2)>0
   //if ValiCred(CODOP,NROCRED,rabo)
      saldoh:= getHono(codop,nrocred,rabo) //caj_cred->hono
      if len(saldoh)>0
         salhono:= saldoh[1,5]
      endif
   //endif
   if round(tothono,2) > round(salhono,2)
      Error("El monto de honorarios","Supera el saldo","Verifique")
      rta:= .f.
   endif
endif

return rta

Procedure ConsuHono(cod,cre,rabo)
local scr:= saveScreen()
local r:= row()
local c:= col()
local saldoh:= 0
local aStr:= {}
if cod==nil
   cod:= codop
   cre:= nrocred
endif
if ValiCred(COD,cre,rabo)
   aAdd(aStr,"Honorarios:")
   Cta_Hono->(dbSetOrder(2))
   Cta_Hono->(dbSeek(COD+STR(CRE,10),.f.))
   While Cta_Hono->(!Eof() .and. codop==cod .and. nrocred==cre)
      if cta_hono->abogado==rabo
         aAdd(aStr,dtoc(Cta_Hono->fecha)+" "+tiphono->(cmpreturn(Cta_Hono->codint,{|| descrip},1,.f.))+" $"+AllTrim(Str(Cta_Hono->Monto)))
      endif
      Cta_Hono->(dbSkip())
   enddo
   Cta_Hono->(dbSetOrder(1))
   HonoCred->(dbSetOrder(1))
   HonoCred->(dbSeek(COD+STR(CRE,10),.f.))
   While HonoCred->(!Eof() .and. codop==cod .and. nrocred==cre)
      if honocred->abogado==rabo
         aAdd(aStr,"Recibo: "+dtoc(honocred->fecpago)+" "+Str(honocred->reciboh)+" $"+Str(honocred->Monto,8,2)+" Desc."+Str(honocred->Descu,6,2)+" "+AllTrim(honocred->obs))
      endif
      HonoCred->(dbSkip())
   enddo
   confirm("Honorarios:",aStr,5,5,"M")
endif

setPos(r,c)
Restore Screen From Scr
Return

Procedure PoneTotales(ob)
local r:= row()
local c:= col()
local rec:= recno()
local saldoh:= 0
local tH20P := 0
local tH23P := 0
local tHBP:= 0
local tHBN:= 0
local tHD := 0
local tCP := 0
local tCBP:= 0
local tCBN:= 0
local tCD := 0
select auxcred
sum all H20P,H23P,HBP,HBN,HD,CP,CBP,CBN,CD to tH20P,tH23P,tHBP,tHBN,tHD,tCP,tCBP,tCBN,tCD
@ 01,45 Say " F5 - Hon.Gonzalez F6 - Hon.Elcar "
@ 21,50 Say "Hon.Elc." + Str(tH20P ,7,2)
@ 22,50 Say "Hon.Gon." + Str(tH23P ,7,2)
@ 21,65 Say "Cre. $  " + Str(tCP ,7,2)
dbgoto(rec)
if ValiCred(CODOP,NROCRED,rabo)
   if xcan=="S"
      //ver monto para cancelar
      Mae_oper->(cmpReturn(auxcred->Codop,,1,.f.))
      nnPagos:= nnGastos:= nnDeudaIni:= 0
      xda:= 0
      xfda:= ctod("")
      xuda:= ""
      xPuniJ:= JPunitorios(if(caj_cred->fec2>ctod('22/10/2008'),0.01,mae_oper->TasaJInt),@nnPagos,@nnGastos,@nnDeudaIni,,,@xda,@xfda,@xuda)
      __obs:= ""
      if !empty(xfda) 
         if xfda>=mydate()
            _mc:= xda
            __obs:= " Aut.: "+n_whoami(xuda)
         else
            if nnDeudaIni+nnGastos+xPuniJ-nnPagos>xda
               _mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
            else
               _mc:= xda
               __obs:= " Aut.: "+n_whoami(xuda)
	    endif
	 endif   
      else
         _mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
      endif	    	 
      @ 1,1 Say "Monto para cancelar: "+Str(_mc,10,2)+__obs
      if cp > 0 .and. cp < round(_mc,2)
         @ 03,45 Say "No alcanza para cancelar"
         if !Autorizado("EXTRASUP")
            auxcred->cp:= 0
         else
            if empty(auxcred->sen)
               Error("Atencion no alcanza para cancelar","Faltan $"+str((_mc)-cp,10,2))
               auxcred->sen:= "X"
            endif
         endif
      else
         @ 03,45 Say "                        "
      endif
   endif
   saldoh:= getHono(codop,nrocred,20) //caj_cred->hono
   if len(saldoh)>0
      @ 21,01 Say "Honorarios Elcar: "+Str(saldoh[1,2],10,2)+" Saldo: "+Str(saldoh[1,5],10,2)
   else
      @ 21,01 Say "Honorarios Elcar: "+Str(0,10,2)+" Saldo: "+Str(0,10,2)
   endif
   saldoh:= getHono(codop,nrocred,23) //caj_cred->hono
   if len(saldoh)>0
      @ 22,01 Say "Honorarios Gonz.: "+Str(saldoh[1,2],10,2)+" Saldo: "+Str(saldoh[1,5],10,2)
   else
      @ 22,01 Say "Honorarios Gonz.: "+Str(0,10,2)+" Saldo: "+Str(0,10,2)
   endif
else
   @ 03,45 Say "                        "
   @ 01,01 Say "                                                 "
   @ 21,01 Say "                                                 "
   @ 22,01 Say "                                                 "
endif

setPos(r,c)
return

Function ValiCred(xCOD,xCRED,rabo)
local rta:= .f.
if mae_cred->(cmpreturn(xcod+str(xcred,10),,3,.f.))
   if !mae_cred->propio$NOPROPIO
      if en_ajc(mae_cred->codop,mae_cred->nrocred) .and. !empty(caj_cred->fec2) .and. empty(caj_cred->cancela)
         if caj_cred->abogado==rabo
            rta:= .t.
         else
            if caj_cred->aboant==rabo
               rta:= .t.
            endif
         endif
      endif
   endif      
endif
return rta

Function _Cliente(xcod,xcred)
mae_cred->(cmpreturn(xcod+str(xcred,10),,3,.f.))
Return getnomcli(mae_cred->codsolic)

Procedure prnLoteHono(rechono,xabo,rabo)
local r1:= r2:= r3:= ""
local d1:= d2:= d3:= ""
local b1:= b2:= b3:= ""
local bn1:= bn2:= bn3:= ""
local tp:= td:= tb:= tbn:= 0
local th:= 0
honocred->(dbSetOrder(3))
honocred->(dbSeek(dtos(myDate()),.f.))
while honocred->(!Eof() .and. honocred->fecpago==myDate())
   if honocred->reciboh==rechono
      tp+=  honocred->pesos
      tb+=  honocred->bonos
      tbn+= honocred->lecop
      td+=  honocred->dolar
      th+= honocred->hono2
   endif
   honocred->(dbSkip())
enddo
GetNumLet(tp ,2,75,75,75,'*',@r1,@r2,@r3,'Pesos ')
GetNumLet(td ,2,75,75,75,'*',@d1,@d2,@d3,'Dolares ')
GetNumLet(tb ,2,75,75,75,'*',@b1,@b2,@b3,'Lecop CBA. ')
GetNumLet(tbn,2,75,75,75,'*',@bn1,@bn2,@bn3,'Lecop NAC. ')
StartPrint(pLaser,1)
For copia:= 1 to 2
   if copia==1
      ? nNegrita("                                              Original")
   else
      ? nNegrita("                                                Copia")
   endif
   ?
   ? "                                             Recibo Nº:",StrZero(rechono,8)
   ? "                                                 Fecha:",myDate()
   ?
   ? "Recibi del Dr:",Alltrim(Abogado->(cmpReturn(rabo,{|| Nombre},1,.f.))),"la suma de"
   if tp<>0
      ? r1
      ? r2
   endif
   if tb<>0
      ? b1
      ? b2
   endif
   if tbn<>0
      ? bn1
      ? bn2
   endif
   if td<>0
      ? d1
      ? d2
   endif
   ? "Correspondientes a honorarios por juicios"
   honocred->(dbSetOrder(3))
   honocred->(dbSeek(dtos(myDate()),.f.))
   while honocred->(!Eof() .and. honocred->fecpago==myDate())
      if honocred->reciboh==rechono
         mae_cred->(cmpreturn(honocred->codop+str(honocred->nrocred,10),,3,.f.))
         setComp(.t.)
         ? honocred->codop,honocred->nrocred,mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre+' -'+Str(codigo) },1,.f.)),;
           "$"+str(honocred->pesos,7,2)
         if honocred->bonos<>0
         ?? " B.P."+str(honocred->bonos,7,2)
         endif
         if honocred->lecop<>0
         ?? " B.N."+str(honocred->lecop,7,2)
         endif
         if honocred->dolar<>0
         ?? " U$S"+str(honocred->dolar,7,2)
         endif
         setComp(.f.)
      endif
      honocred->(dbSkip())
   enddo
   ? "                                Total en $:",str(tp,10,2)
   if tb<>0
   ? "                             Lecop Cordoba:",str(tb,10,2)
   endif
   if tbn<>0
   ? "                            Lecop Nacional:",str(tbn,10,2)
   endif
   if td<>0
   ? "                                   Dolares:",str(td,10,2)
   endif
   ?
   ?
   ?
   if rabo<>xabo
      do case
      case xabo==20
         ? "               ---------------------------------------------"
         ? "               Por Cuenta y Orden de Dr. Elcar Jesus Godoy."
         ? "                                       (Sello de Caja)"
      case xabo==23
         ? "               --------------------------------------------------"
         ? "               Por Cuenta y Orden de Dr. Gonzalez Edgardo Alberto"
         ? "                                       (Sello de Caja)"
      otherwise
         ? "               --------------------------------------------------"
         ? "                                       (Sello de Caja)"
      endcase
      if xabo==20 .or. xabo==23
         ?
         ? "% honorarios pactados Dr. "+Alltrim(Abogado->(cmpReturn(rabo,{|| Nombre},1,.f.)))+":"+str(th,10,2)
         ?
      endif
   else
      ? "               --------------------------------------------------"
      ? "                                       (Sello de Caja)"
   endif
   ?
   ? "Abog Nº",rabo
   Eject
endfor
EndPrint()
Return
