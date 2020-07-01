/*
ÚÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄ¿
³ AGENDA    ³  ACTIV     ³  ACT_ACC   ³  ACC_ACT   ³
ÃÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄ´
³ AGENDA1   ³  ACTIV1    ³  ACT_ACC1  ³  ACC_ACT1  ³
³ AGENDA2   ³            ³  ACT_ACC2  ³            ³
ÃÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄ´
³ID         ³ ID         ³ ID         ³ ACC_ID     ³
³ACTIV_ID   ³ DESCRIP    ³ ACTIV_ID   ³ ACTIV_ID   ³
³CODOP      ³            ³ ACCION     ³ DIAS       ³
³NROCRED    ³            ³            ³            ³
³FECHA      ³            ³            ³            ³
³DETALLE    ³            ³            ³            ³
³REALIZADO  ³            ³            ³            ³
³ACC_ID     ³            ³            ³            ³
ÀÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÙ
*/
#include "inkey.ch"
#include "print.ch"
#include "getmemo.ch"
Carred(.f.)

pLaser:= "\\SERVER\LASER\"+upper(alltrim(netname()))+".PRN" //"LPT7"
if upper(alltrim(netname()))=="WS8"
   pRecibos:= "LPT1"
else
   pRecibos:= "\\WS8\RECIBOS\"+upper(alltrim(netname()))+".PRN" //"LPT4"
endif
if upper(alltrim(netname()))=="WS7"
   pRecLeg:= "LPT2"
   pFacturas:= "LPT1"
else
   pRecLeg:= "\\WS7\LEGALES\"+upper(alltrim(netname()))+".PRN" //"LPT5"
   pFacturas:= "\\WS7\FACTURAS\"+upper(alltrim(netname()))+".PRN" //"LPT6"
endif
if upper(alltrim(netname()))=="WS3"
   pChorroTinta:= "LPT1"
else
   pChorrotinta:= "\\WS3\HP640C\"+upper(alltrim(netname()))+".PRN" //"LPT9"
endif
if upper(alltrim(netname()))=="WS2"
   pContinuos:= "LPT1"
else
   pContinuos:= "\\WS2\CARROAN\"+upper(alltrim(netname()))+".PRN" //"LPT8"
endif
if upper(alltrim(netname()))=="WS10"
   prnDef("LPT1")
else
   prnDef(pLaser)
endif

tirap:= {}
_lstVal:= 0
_strVal:= ""
_curVal:= 0
_lstOper:= " "
_Deci:= 2
Setfec()
Setcal()
nAgenda()
Return

Procedure nAgenda()
Local Scr:= SaveScreen()
Local fecAge:= date()
Local maxReng:= 11
Local RengAct:= 1
Local RengIni:= 1
Local xTecla
Local maxAct:= 0
Local nAct_id:= 0
Local display:= .t.
While .t.
   if display
      nAct_id:= 0
      dispAge(fecAge,RengAct,RengIni,maxReng,@nAct_Id)
      display:= .f.
   endif
   agenda->(dbSetOrder(2))
   agenda->(dbSeek(dtos(fecAge),.f.))
   xTecla:= nInkey(0)
   maxAct:= 0
   while agenda->(!Eof() .and. fecha<=fecage)
      maxAct++
      agenda->(dbSkip())
   enddo
   Do Case
   Case xTecla==K_ESC
      exit
   Case xTecla==K_UP
      if RengAct>1
         RengAct--
         display:= .t.
      endif
      if RengIni > RengAct
         RengIni:= RengAct
      endif
   Case xTecla==K_DOWN
      if RengAct < maxAct
         RengAct++
         display:= .t.
         if RengAct>RengIni+maxReng-1
            RengIni++
         endif
      endif
   Case xTecla==K_LEFT
      fecage--
      display:= .t.
      RengAct:= 1
      RengIni:= 1
   Case xTecla==K_RIGHT
      fecage++
      display:= .t.
      RengAct:= 1
      RengIni:= 1
   Case xTecla==K_ENTER
      SolicitarAcc(nAct_Id)
      display:= .t.
   Case xTecla==K_HOME
      fecage:= date()
      display:= .t.
      RengAct:= 1
      RengIni:= 1
   Case upper(chr(xTecla))=="F"
      auxifecha:= fecage
      @ 0,0 Say "Fecha:" Color "W+/B" Get auxifecha valid !empty(auxifecha)
      Read
      if lastkey()<>K_ESC
         fecage:= auxifecha
         display:= .t.
         RengAct:= 1
         RengIni:= 1
      endif
   Case upper(chr(xTecla))=="A"
      //agregar tarea
      CargarAgenda(nil,FecAge)
      display:= .t.
   Case upper(chr(xTecla))=="P"
      //listar pendientes
      ListarPend(FecAge)
   Case upper(chr(xTecla))=="N"
      //notas
      CargarNotas()
   Case xTecla==K_F5
      AbmActiv()
   EndCase
EndDo
Restore Screen From Scr
Return

Procedure CargarNotas()
Local Scr:= SaveScreen()
Local codop
Local nNroCred
Local cAsunto
While .t.
   cCodOp:= space(3)
   nNroCred:= 0
   cAsunto:= Space(50)
   cNota:= ""
   dFecha:= date()
   nRecu(5,5,22,70)
   @ 6,6 Say "Credito:" Get cCodop Picture "@!" valid !empty(cCodOp)
   @ 6,19 Get nNroCred Picture "9999999999" valid nNroCred > 0 .and. demanda->(cmpreturn(cCodop+str(nNroCred,10),,3,.f.))
   @ 7,6 Say "Asunto:" Get cAsunto Picture "@!"
   @ 8,6 Say "" MEMO cNota TOP 8 LEFT 5 BOTTOM 19 RIGHT 70 EDIT .T.
   @ 21,6 Say "Fecha:" Get dFecha
   Read
   if lastkey()==27
      Restore Screen From Scr
      exit
   endif
   if confirm("Confirma datos",{"Si","No"})==1
      notas->(ndbappend())
      notas->fecha:= dFecha
      notas->codop:= cCodOp
      notas->nrocred:= nNroCred
      notas->asunto:= cAsunto
      notas->nota:= cNota
      notas->(dbunlock())
      notas->(dbcommit())
   endif
Enddo
Restore Screen From Scr
Return

Procedure DispAge(fecAge,RengAct,RengIni,maxReng,nAct_id)
local xrow:= 0
local auxreng:= 1
local cColor
local oc
local srealizado
oc:= SetColor("W+/B")
@ 0,0 CLEAR TO maxrow(),maxcol()
@ xrow,0 Say "Fecha: "+dtoc(fecAge)+" "+dia(fecage)+"  <F-Fecha> <A-Agregar> <P-Pend.> <F5-ABM> <N-Nota>"
xrow++
@ xrow,0 Say "Credito-DNI-Deudor-Confirmacion-Accion a Seguir/Actividad-Detalle"
xrow++
SetColor(oc)
agenda->(dbSetOrder(2))
if agenda->(dbSeek(dtos(fecAge),.f.))
   while agenda->(!eof() .and. fecha==fecAge)
      if auxreng>=RengIni .and. auxReng<=RengIni+maxReng-1
         if auxreng==RengAct
            nAct_id:= agenda->id
            cColor:= "I"
         else
            if empty(agenda->realizado)
               cColor:= "W+/B"
            else
               cColor:= "W/B"
            endif
         endif
         demanda->(cmpreturn(agenda->(codop+str(nrocred)),,3,.f.))
         if !empty(agenda->realizado)
            srealizado:= " "+dtoc(agenda->realizado)+"-"+ACT_ACC->(cmpreturn(agenda->Acc_Id,{|| alltrim(accion)},1,.f.))
         else
            srealizado:= " "
         endif
         Activ->(cmpreturn(agenda->Activ_Id,,1,.f.))
         @ xrow  ,0 Say agenda->(allTrim(codop)+"/"+AllTrim(str(nrocred)))+" "+str(demanda->documento)+"-"+alltrim(demanda->deudor)+sRealizado+if(auxreng==RengAct,""," ") color cColor
         @ xrow+1,0 Say "JUZ:"+alltrim(demanda->juzgado)+"/"+alltrim(activ->descrip)+"/"+allTrim(agenda->detalle) color cColor
         xrow+=2
      endif
      auxreng++
      agenda->(dbSkip())
   EndDo
endif
Return

Procedure CargarAgenda(nID,dFecha,cCodOp,nNroCred)
Local Scr:= SaveScreen()
Local cDetalle:= Space(50)
Local xId
if nId==nil
   //solicitar actividad y credito
   nId:= 0
   cCodOp:= space(3)
   nNroCred:= 0
   nRecu(5,5,8,40)
   @ 6,6 Say "Actividad:" Get nId Picture "9999999999" valid AyuActiv(nId)
   @ 7,6 Say "Credito:" Get cCodop Picture "@!" valid !empty(cCodOp)
   @ 7,19 Get nNroCred Picture "9999999999" valid nNroCred > 0 .and. demanda->(cmpreturn(cCodop+str(nNroCred,10),,3,.f.))
   Read
   if lastkey()==27
      Restore Screen From Scr
      Return
   endif
endif
if Activ->(cmpreturn(nId,,1,.f.))
   nRecu(5,5,10,70)
   @ 6,6 Say "Actividad: "+Activ->Descrip
   @ 7,6 Say "    Fecha:" Get dFecha Valid !empty(dFecha)
   @ 8,6 Say "  Detalle:" Get cDetalle Picture "@!"
   Read
   if lastkey()<>27
      agenda->(dbSetOrder(1))
      agenda->(dbGoBottom())
      xId:= agenda->id+1
      agenda->(ndbappend())
      agenda->id       := xId
      agenda->activ_id := nId
      agenda->CODOP    := cCodop
      agenda->NROCRED  := nNroCred
      agenda->FECHA    := dFecha
      agenda->DETALLE  := cDetalle
      agenda->FEC_CAR  := date()
      agenda->HORA_CAR := time()
      agenda->(dbunlock())
      agenda->(dbcommit())
   endif
endif
Restore Screen From Scr
Return

Procedure SolicitarAcc(nID)
Local Scr:= saveScreen()
Local aAcc:= {}
Local aId:= {}
Local aAct:= {}
Local xop
Local i
Local cCodOp
Local nNroCred
Local auxfec
Agenda->(dbSetOrder(1))
if Agenda->(dbSeek(nId,.f.)) .and. empty(agenda->realizado)
   Agenda->(nrlock())
   cCodOp:= Agenda->Codop
   nNroCred:= Agenda->nroCred
   Act_Acc->(dbSetOrder(2))
   Act_Acc->(dbSeek(Str(Agenda->Activ_id),.f.))
   While Act_Acc->(!Eof() .and. Activ_id==Agenda->Activ_id)
      aAdd(aAcc,Act_Acc->Accion)
      aAdd(aId,Act_Acc->id)
      Act_Acc->(dbSkip())
   Enddo
   if len(aAcc)>0
      xop:= Confirm("Eliga Opcion",aAcc,5,5,"M")
      if xop>0
         Agenda->Realizado:= date()
         Agenda->Acc_id:= aId[xop]
         Acc_Act->(dbSetOrder(1))
         Acc_Act->(dbSeek(Str(aId[xop],10),.f.))
         While Acc_Act->(!Eof() .and. Acc_id==aId[xop])
            aAdd(aAct,{Acc_Act->Activ_id,Acc_Act->dias})
            Acc_Act->(dbSkip())
         EndDo
         For i:= 1 to len(aAct)
            auxfec:= date()+aAct[i,2]
            if dow(auxfec)==1
               auxfec++
            else
               if dow(auxfec)==7
                  auxfec+=2
               endif
            endif
            CargarAgenda(aAct[i,1],auxfec,cCodOp,nNroCred)
         EndFor
      endif
   else
      if Confirm("Confirma Actividad Realizada",{"Si","No"})==1
         Agenda->Realizado:= date()
      endif
   endif
   dbCommitAll()
   dbUnLockAll()
endif
Restore Screen From Scr
Return

Procedure AbmActiv()

Local aDatos:= {}, aIndices:= {},ok5

aAdd(aDatos,{"CODIGO"              ,"M","ID"         ,"9999999999"  ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"DESCRIP"             ,"M","DESCRIP"    ,"@!"          ,".T.",".T."               ,Nil   })

aAdd(aIndices,{"CODIGO:" ,1,'',.T.,.T.})
ok5:= setkey(K_F5,{|| AccxAct(Activ->id)})
activ->(abmTabla(,,,,aDatos,1,,aIndices))
setkey(K_F5,ok5)
Return

Procedure AccxAct(nId)

Local aDatos:= {}
local aIndices:= {}
Local filtro
Local bAlta
local ok5

actid:= nId

aAdd(aDatos,{"ACCION"              ,"M","ACCION"     ,"@!"          ,".T.",".T."               ,Nil   })

filtro:= {2,str(nid,10),"activ_id=="+alltrim(str(nid)),".T.","id"}
bAlta:= {|oB| Alta_Acc(oB)}
ok5:= setkey(K_F5,{|| ActxAcc(act_acc->id)})
act_acc->(abmTabla(,,,,aDatos,1,,,bAlta,filtro))
setkey(K_F5,ok5)

Return

Procedure Alta_Acc(oB)
local oc,scr:=SaveScreen(),alta:= Confirm("CONFIRMA ALTA:",{"SI","NO"})==1
local cAccion:= Space(60),po
if alta
   nRecu(10,10,12,55)
   oc:= setCursor(1)
   @ 11,11 Say "ACCION:" Color nGetColor(6) Get cAccion Picture "@!@S35" valid !Empty(cAccion)
   Read
   setCursor(oc)
   if lastkey()!=27 .and. Confirm("CONFIRMA:",{"SI","NO"})==1
      po:= act_acc->(indexord())
      act_acc->(dbSetOrder(1))
      act_acc->(dbGoBottom())
      newid:= act_acc->id+1
      act_acc->(dbSetOrder(po))
      act_acc->(nDBAppend())
      replace act_acc->id       with newid
      replace act_acc->activ_id with actid
      replace act_acc->accion   with cAccion
      act_acc->(ndbunlock())
      act_acc->(dbCommit())
   endif
endif
Restore Screen From Scr
Return .f.


Procedure ActxAcc(nId)

Local aDatos:= {}
local aIndices:= {}
Local filtro
Local bAlta

accid:= nId

aAdd(aDatos,{"COD.ACT."            ,"M","ACTIV_ID"            ,"@!"          ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"ACTIVIDAD"           ,"V","GETACTIV(ACTIV_ID)"  ,"@!"          ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"DIAS"                ,"M","DIAS"                ,"9999"        ,".T.",".T."               ,Nil   })

filtro:= {1,str(nid,10),"acc_id=="+alltrim(str(nid)),".T.","activ_id"}
bAlta:= {|oB| Alta_Act(oB)}
acc_act->(abmTabla(,,,,aDatos,1,,,bAlta,filtro))

Return

Function GetActiv(nid)
Return activ->(cmpreturn(nid,{|| descrip},1,.f.,.t.))


Procedure Alta_Act(oB)
local oc,scr:=SaveScreen(),alta:= Confirm("CONFIRMA ALTA:",{"SI","NO"})==1
local nAct_id:= 0,nDias:= 0
if alta
   nRecu(10,10,13,55)
   oc:= setCursor(1)
   @ 11,11 Say "ACT.:" Color nGetColor(6) Get nAct_id Picture "9999999999" valid ayuActiv(nAct_id)
   @ 12,11 Say "DIAS:" Color nGetColor(6) Get nDias   Picture "9999" valid nDias>=0
   Read
   setCursor(oc)
   if lastkey()!=27 .and. Confirm("CONFIRMA:",{"SI","NO"})==1
      acc_act->(nDBAppend())
      replace acc_act->acc_id   with accid
      replace acc_act->activ_id with nAct_id
      replace acc_act->dias     with nDias
      acc_act->(ndbunlock())
      acc_act->(dbCommit())
   endif
endif
Restore Screen From Scr
Return .f.

Function AyuActiv(x)
local rta:= .f.
if empty(x)
   ayuda2("CODIGO DESCRIPCION","STR(ID)+'³'+DESCRIP","STR(ID)","ACTIV",{{"C¢digo:",1}})
   rta:= .f.
else
   rta:= activ->(cmpReturn(x,,1,.f.))
endif
@ prow(),pcol()+2 Say activ->descrip
Return rta

Procedure ListarPend(f)
local faux
local pv
local h:= 1
local xcod
local xcre
StartPrn(,1)
titListPend(@h,f)
agenda->(dbSetOrder(2))
agenda->(dbGoTop())
while agenda->(!Eof() .and. fecha <= f)
   faux := agenda->fecha
   pv:= .t.
   while agenda->(!Eof() .and. fecha == faux)
      if empty(agenda->realizado)
         if pv
            titListPend(@h,f)
            ? "Fecha:",faux,dia(faux)
            ? replicate("Ä",80)
            pv:= .f.
         endif
         demanda->(cmpreturn(agenda->(codop+str(nrocred)),,3,.f.))
         ? agenda->(allTrim(codop)+"/"+AllTrim(str(nrocred)))+" "+str(demanda->documento)+"-"+alltrim(demanda->deudor),"JUZ:"+alltrim(demanda->juzgado)
         xcod:= agenda->codop
         xcre:= agenda->nrocred
         while agenda->(!Eof() .and. fecha == faux .and. codop==xcod .and. nrocred==xcre)
            if empty(agenda->realizado)
               titListPend(@h,f)
               Activ->(cmpreturn(agenda->Activ_Id,,1,.f.))
               ? alltrim(activ->descrip)+"/"+allTrim(agenda->detalle)
            endif
            agenda->(dbSkip())
         enddo
         ? replicate("Ä",80)
      else
         agenda->(dbSkip())
      endif
   enddo
EndDo
Eject
EndPrn()
Return

Procedure titListPend(h,f)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "TAREAS PENDIENTES AL:",f,"    EMITIDO EL:",date(),time(),"  HOJA N§",Str(h++,3)
   ? replicate("Ä",80)
endif
return
