#include "print.ch"
#include "inkey.ch"

local xop
carred(.f.)
Empresa:= "FACIL S.A."
plaser:= "\\SERVER\LASER\PPP" //GetPRN("LASER")
prndef(plaser)
pFecha:= date()
SetKey(K_ALT_F,{|| cambioFecha()})
suc:= val(GetEnv("SUC"))
_caja:= 1
__B3:= "B3-"
if suc==4
   _caja:= 2
   __B3:= "B5-"
endif
while .t.
   cls
   @ 3,5 Say "FECHA DE PROCESO: "+dtoc(pFecha)
   @ 5,5 PROMPT "CARGA ARQUEO    "
   @ 7,5 PROMPT "CONFIRMA ARQUEO "
   @ 9,5 PROMPT "PLANILLA DE CAJA"
   @11,5 PROMPT "PLANILLA DE CAJA ACUMULADA"
   menu to xop
   do case
   case xop==0
      exit
   case xop==1
      cargaarqueo()
   case xop==2
      confarqueo()
   case xop==3
      if "^"+upper(alltrim(netname()))+"^"$"^:1.0^:10.0^:3.0^"
         plaser:= 'laser'
         prndef(plaser)
      endif
      pcaja(.F.)
      plaser:= GetPRN("LASER")
      prndef(plaser)
   case xop==4
      if "^"+upper(alltrim(netname()))+"^"$"^:1.0^:10.0^:3.0^"
         plaser:= 'laser'
         prndef(plaser)
      endif
      if getclave("R9?")
         pcaja(.T.,.T.)
      endif
      plaser:= GetPRN("LASER")
      prndef(plaser)
   endcase
enddo
return

Function gmoneda(x)
local rta
do case
case x=="D"
   rta:= "DOLARES"
case x=="B"
   rta:= "BONOS  "
case x=="L"
   rta:= "LECOP  "
case x=="E"
   rta:= "EUROS  "
otherwise
   rta:= "PESOS  "
endcase
return rta

Procedure cargaArqueo()
local aStru:= {}
local dbfaux,vdbfaux
local aDatos:= {}

if !n_Login()
   Return
endif
arqueos->(dbSetOrder(2))
if arqueos->(dbSeek(dtos(pfecha)+str(_caja,10),.f.))
   Error("Arqueo ya cargado por cajero")
   return
endif

aAdd(aStru,{"OBS","C",20,0})
aAdd(aStru,{"VALOR","N",10,2})
aAdd(aStru,{"MONEDA","C",1,0})
vdbfaux:= getnomdbfaux("VAL",".DBF")
dbCreate(vdbfaux,aStru)
nuse(vdbfaux,{},.f.,.t.,,"VALTMP")
for i:= 1 to 20
   valtmp->(ndbAppend())
endfor
valtmp->(dbgotop())

aStru:= {}
aAdd(aStru,{"MONEDA","C",10,0})
aAdd(aStru,{"UNIDAD","N", 6,2})
aAdd(aStru,{"CANTI" ,"N",10,0})
dbfaux:= getnomdbfaux("ARQ",".DBF")
dbCreate(dbfaux,aStru)
nuse(dbfaux,{},.f.,.t.,,"ARQTMP")
select monedas
go top
while !Eof()
   arqtmp->(ndbAppend())
   arqtmp->moneda:= gmoneda(monedas->moneda)
   arqtmp->unidad:= monedas->unidad
   arqtmp->canti:= 0
   dbskip()
enddo

aAdd(aDatos,{"MONEDA"              ,"V","MONEDA"         ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"UNIDAD"              ,"V","UNIDAD"         ,"999.99"    ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"CANTIDAD"            ,"M","CANTI"          ,"9999999999",".T.","canti>=0"          ,Nil   })
aAdd(aDatos,{"TOTAL"               ,"V","UNIDAD*CANTI"   ,"9999999.99",".T.",".T."               ,Nil   })

totvales:= {0,0,0,0,0}
While .t.
   select arqtmp
   dbgotop()
   arqtmp->(abmTabla(,,18,,aDatos,,{|| .F.},,{|| .F.},,{|| showtotal(1)}))
   xsalir:= .t.
   select arqtmp
   dbgotop()
   while !Eof()
      if canti>0
         xsalir:= .f.
      endif
      dbskip()
   enddo
   select valtmp
   dbgotop()
   while !Eof()
      if valor>0
         xsalir:= .f.
      endif
      dbskip()
   enddo
   if xsalir
      exit
   endif
   if confirm("Confirma Arqueo:",{"Si","No"},10,30,"B")==1
      nid:= ActRecurso(41)
      arqueos->(ndbappend())
      arqueos->ID:= nid
      arqueos->CAJA:= _caja
      arqueos->CAJERO:= n_userid()
      arqueos->SUPERVISOR:= ""
      arqueos->FECHA:= pFecha
      arqueos->HORA:= time()
      select arqtmp
      dbgotop()
      while !Eof()
         if canti>0
            billete->(ndbappend())
            billete->ID:= nid
            billete->MONEDA:= left(moneda,1)
            billete->UNIDAD:= unidad
            billete->CANT:= canti
         endif
         dbskip()
      enddo
      select valtmp
      dbgotop()
      while !Eof()
         if valor>0
            vales->(ndbappend())
            vales->ID:= nid
            vales->OBS:= OBS
            vales->valor:= valor
            vales->moneda:= moneda
         endif
         dbskip()
      enddo
      exit
   endif
enddo

arqtmp->(nuse())
ferase(dbfaux)
valtmp->(nuse())
ferase(vdbfaux)
Return

Procedure confArqueo()
local aStru:= {}
local dbfaux,vdbfaux
local aDatos:= {}

if !n_Login()
   Return
endif
supid:= n_userid()


arqueos->(dbSetOrder(2))
if !arqueos->(dbSeek(dtos(pfecha)+str(_caja,10),.f.))
   Error("Arqueo no realizado por cajero")
   return
endif
if !empty(arqueos->supervisor)
   error("Arqueo ya confirmado por controlador")
   if confirm("Reimprime",{"No","Si"},10,30,"B")==2
      prnarq(arqueos->id,.t.)
   endif
   return
endif

if arqueos->cajero==supid
   error("El Arqueo fue realizado por la misma persona")
   return
endif

totcred:= 0
tothipo:= 0
totpren:= 0
totcom := 0
select mae_cred
dbSetOrder(4)
dbSeek(dtos(pfecha),.f.)
while !Eof() .and. fecalta==pfecha
   mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
   if mae_oper->sucursal==suc
      do case
      case alltrim(mae_oper->LINEA)=="HIPO"
         tothipo++
      case alltrim(mae_oper->LINEA)=="PREN"
         totpren++
      OtherWise
         totcred++
      endcase
   endif
   dbSkip()
enddo

Error("Total de Pagares "+str(totcred,5),"Total de Hipotecarios "+str(tothipo,5),"Total de Prendarios "+str(totpren,5))

totvales:= {0,0,0,0,0}

aAdd(aStru,{"OBS","C",20,0})
aAdd(aStru,{"OBS2","C",20,0})
aAdd(aStru,{"VALOR","N",10,2})
aAdd(aStru,{"VALOR2","N",10,2})
aAdd(aStru,{"MONEDA","C",1,0})
aAdd(aStru,{"MONEDA2","C",1,0})
aAdd(aStru,{"REG","N",7,0})
vdbfaux:= getnomdbfaux("VAL",".DBF")
dbCreate(vdbfaux,aStru)
nuse(vdbfaux,{},.f.,.t.,,"VALTMP")
select vales
dbSeek(arqueos->id,.f.)
while vales->(!Eof() .and. id==arqueos->id)
   valtmp->(ndbAppend())
   valtmp->obs:= vales->obs
   valtmp->obs2:= vales->obs
   valtmp->valor:= vales->valor
   valtmp->valor2:= vales->valor
   valtmp->moneda:= vales->moneda
   valtmp->moneda2:= vales->moneda
   valtmp->reg := vales->(recno())
   do case
   case vales->moneda=="D"
      totvales[2]+= vales->valor
   case vales->moneda=="B"
      totvales[3]+= vales->valor
   case vales->moneda=="L"
      totvales[4]+= vales->valor
   case vales->moneda=="E"
      totvales[5]+= vales->valor
   otherwise
      totvales[1]+= vales->valor
   endcase
   vales->(dbSkip())
enddo
valtmp->(dbgotop())

aStru:= {}
aAdd(aStru,{"MONEDA","C",10,0})
aAdd(aStru,{"UNIDAD","N", 6,2})
aAdd(aStru,{"CANTI" ,"N",10,0})
dbfaux:= getnomdbfaux("ARQ",".DBF")
dbCreate(dbfaux,aStru)
nuse(dbfaux,{},.f.,.t.,,"ARQTMP")
select monedas
go top
while !Eof()
   arqtmp->(ndbAppend())
   arqtmp->moneda:= gmoneda(monedas->moneda)
   arqtmp->unidad:= monedas->unidad
   billete->(dbSeek(arqtmp->(STR(arqueos->ID,10)+left(MONEDA,1)+STR(UNIDAD)),.f.))
   arqtmp->canti:= billete->cant
   dbskip()
enddo

aAdd(aDatos,{"MONEDA"              ,"V","MONEDA"         ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"UNIDAD"              ,"V","UNIDAD"         ,"999.99"    ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"CANTIDAD"            ,"M","CANTI"          ,"9999999999",".T.","canti>=0"          ,Nil   })
aAdd(aDatos,{"TOTAL"               ,"V","UNIDAD*CANTI"   ,"9999999.99",".T.",".T."               ,Nil   })

While .t.
   select arqtmp
   dbgotop()
   arqtmp->(abmTabla(,,18,,aDatos,,{|| .F.},,{|| .F.},,{|| showtotal(2)}))
   xsalir:= .t.
   select arqtmp
   dbgotop()
   while !Eof()
      if canti>0
         xsalir:= .f.
      endif
      dbskip()
   enddo
   select valtmp
   dbgotop()
   while !Eof()
      if valor>0
         xsalir:= .f.
      endif
      dbskip()
   enddo
   if xsalir
      exit
   endif

   //controlar arqueo con arqueo del cajero
   arqueos->(dbSetOrder(2))
   if !arqueos->(dbSeek(dtos(pfecha)+str(_caja,10),.f.))
      Error("ARQUEO AUN NO REALIZADO POR CAJERO")
      loop
   else
      arqueos->(nrlock())
      xid:= arqueos->id
      billete->(dbSetOrder(1))
      billete->(dbSeek(str(xid,10),.f.))
      xtotb:= 0
      xtotbn:= 0
      xtote:= 0
      xtotd:= 0
      xtotp:= 0
      xtotv:= 0
      xcanb:= 0
      xcanbn:= 0
      xcane:= 0
      xcand:= 0
      xcanp:= 0
      xcanv:= 0
      while billete->(!Eof())
         do case
         case billete->moneda=="D"
            xcand+= billete->cant
            xtotd+= billete->(cant*unidad)
         case billete->moneda=="B"
            xcanb+= billete->cant
            xtotb+= billete->(cant*unidad)
         case billete->moneda=="L"
            xcanbn+= billete->cant
            xtotbn+= billete->(cant*unidad)
         case billete->moneda=="E"
            xcane+= billete->cant
            xtote+= billete->(cant*unidad)
         case billete->moneda=="P"
            xcanp+= billete->cant
            xtotp+= billete->(cant*unidad)
         endcase
         billete->(dbSkip())
      enddo
      aError:= {}
      xerror:= .f.
      xxtotp:= 0
      xxtotb:= 0
      xxtotbn:= 0
      xxtote:= 0
      xxtotd:= 0
      xxtotv:= 0
      xxcanb:= 0
      xxcanbn:= 0
      xxcane:= 0
      xxcand:= 0
      xxcanp:= 0
      xxcanv:= 0
      arqtmp->(dbgotop())
      while arqtmp->(!Eof())
         if arqtmp->canti>0
            do case
            case arqtmp->moneda=="PESOS     "
               xxcanp+= arqtmp->canti
               xxtotp+= arqtmp->(canti*unidad)
            case arqtmp->moneda=="BONOS     "
               xxcanb+= arqtmp->canti
               xxtotb+= arqtmp->(canti*unidad)
            case arqtmp->moneda=="LECOP     "
               xxcanbn+= arqtmp->canti
               xxtotbn+= arqtmp->(canti*unidad)
            case arqtmp->moneda=="DOLARES   "
               xxcand+= arqtmp->canti
               xxtotd+= arqtmp->(canti*unidad)
            case arqtmp->moneda=="EUROS     "
               xxcane+= arqtmp->canti
               xxtote+= arqtmp->(canti*unidad)
            endcase
            if billete->(dbSeek(arqtmp->(STR(xID,10)+left(MONEDA,1)+STR(UNIDAD)),.f.))
               if billete->cant<>arqtmp->canti
                  xerror:= .t.
                  aAdd(aError,{billete->moneda,billete->unidad,billete->cant,arqtmp->canti,billete->(recno())})
               endif
            else
               xerror:= .t.
               aAdd(aError,{left(arqtmp->moneda,1),arqtmp->unidad,0,arqtmp->canti,0})
            endif
         else
            if billete->(dbSeek(arqtmp->(STR(xID,10)+left(MONEDA,1)+STR(UNIDAD)),.f.))
               xerror:= .t.
               aAdd(aError,{billete->moneda,billete->unidad,billete->cant,0,billete->(recno())})
            endif
         endif
         arqtmp->(dbskip())
      enddo
      verror:= {}
      valtmp->(dbgotop())
      while valtmp->(!Eof())
         if valtmp->valor<>valtmp->valor2 .or. valtmp->obs<>valtmp->obs2 .or. valtmp->moneda<>valtmp->moneda2
            aAdd(vError,valtmp->(recno()))
            xerror:= .t.
         endif
         valtmp->(dbskip())
      enddo
      xacepta:= .t.
      if xerror
         startprn(.T.,1)
         ? "Error en conteo de billetes"
         ? "MONEDA UNIDAD   P/CAJERO P/SUPERVIS."
         for i:= 1 to len(aError)
             ? gmoneda(aError[i,1]),Str(aError[i,2],6,2),Str(aError[i,3],10),str(aError[i,4],10)
         endfor
         for i:= 1 to len(verror)
            valtmp->(dbgoto(verror[i]))
            ? "CAJERO.....:",valtmp->obs2,valtmp->valor2,valtmp->moneda2
            ? "CONTROLADOR:",valtmp->obs,valtmp->valor,valtmp->moneda
            ?
         endfor
         endprn()
         xacepta:= confirm("Acepta los Cambios",{"No","Si"},10,30,"B")==2
         if !xacepta
            loop
         else
            mendesde("Sr. Cajero Ingrese su clave","para conf. cambios")
            if !n_login()
               menhasta()
               loop
            endif
            menhasta()
            if n_userid()<>arqueos->cajero
               Error("El cajero no es el mismo","que hizo el arqueo")
               Loop
            endif
         endif
      endif
   endif

   if confirm("Confirma Arqueo:",{"Si","No"},10,30,"B")==1
      arqueos->PAGARES:= totcred
      arqueos->HIPO   := tothipo
      arqueos->PREN   := totpren
      arqueos->SUPERVISOR:= supid
      arqueos->FECHACONF:= pFecha
      arqueos->HORACONF:= time()
      arqueos->(dbunlock())
      arqueos->(dbcommit())
      if xerror
         //modificar arqueo
         for i:= 1 to len(aError)
            if aError[i,5]==0
               //es decir hay que agregar en el arch. de billetes
               billete->(ndbappend())
               billete->ID:= xid
               billete->MONEDA:= aError[i,1]
               billete->UNIDAD:= aError[i,2]
               billete->CANT:= aError[i,4]
            else
               //es una modif. del arch billetes
               billete->(dbGoto(aError[i,5]))
               billete->(nrlock())
               if aError[i,4]==0
                  //hay que borrar del conteo
                  billete->(dbDelete())
               else
                  billete->CANT:= aError[i,4]
               endif
               billete->(dbunlock())
               billete->(dbcommit())
            endif
         endfor
         for i:= 1 to len(vError)
            valtmp->(dbgoto(verror[i]))
            if valtmp->reg==0
               vales->(ndbAppend())
               vales->id:= xid
               vales->obs:= valtmp->obs
               vales->valor:= valtmp->valor
               vales->moneda:= valtmp->moneda
            else
               vales->(dbgoto(valtmp->reg))
               vales->(nrlock())
               if valtmp->valor==0
                  vales->(dbDelete())
               else
                  vales->obs:= valtmp->obs
                  vales->valor:= valtmp->valor
                  vales->moneda:= valtmp->moneda
               endif
            endif
         endfor
      endif
      prnArq(xid,.f.)
      exit
   endif
enddo

arqtmp->(nuse())
ferase(dbfaux)
valtmp->(nuse())
ferase(vdbfaux)
Return


Procedure showtotal(xmodo)
local rn:= recno()
local xtotP:= 0
local xtotD:= 0
local xtotE:= 0
local xtotB:= 0
local xtotBN:= 0
local xtotV:= 0
dbgotop()
while !Eof()
   do case
   case moneda=="PESOS     "
      xtotp+= unidad*canti
   case moneda=="BONOS     "
      xtotb+= unidad*canti
   case moneda=="LECOP     "
      xtotbn+= unidad*canti
   case moneda=="DOLARES   "
      xtotd+= unidad*canti
   case moneda=="EUROS     "
      xtote+= unidad*canti
   endcase
   dbSkip()
enddo
dbgoto(rn)
if lastkey()==K_F5
   totvales:= cargavales(xtotp,xtotd,xtotb,xtotbn,xtote,xmodo)
endif
xtotp+= totvales[1]
xtotd+= totvales[2]
xtotb+= totvales[3]
xtotbn+= totvales[4]
xtote+= totvales[5]
Say("PESOS:"+Str(xtotp,10,2),20,50)
Say("DOLAR:"+Str(xtotd,10,2),21,50)
Say("EUROS:"+Str(xtote,10,2),22,50)
Say("TOTAL:"+Str(xtotb+xtotd+xtotp+xtotbn+xtote,10,2),24,50)
Say("F5 Vales",24,10)
return

Procedure vShowtot(stp,std,stb,stbn,ste)
local rn:= valtmp->(recno())
valtmp->(dbGotop())
while valtmp->(!eof())
   do case
   case valtmp->moneda=="D"
      std+= valtmp->valor
   case valtmp->moneda=="B"
      stb+= valtmp->valor
   case valtmp->moneda=="L"
      stbn+= valtmp->valor
   case valtmp->moneda=="E"
      ste+= valtmp->valor
   otherwise
      stp+= valtmp->valor
   endcase
   valtmp->(dbSkip())
enddo
valtmp->(dbgoto(rn))
Say("PESOS:"+Str(stp,10,2),20,50)
Say("DOLAR:"+Str(std,10,2),21,50)
Say("EUROS:"+Str(ste,10,2),22,50)
Say("TOTAL:"+Str(stb+std+stp+stbn+ste,10,2),24,50)
return

Function cargavales(subtotp,subtotd,subtotb,subtotbn,subtote,xmodo)
local rta:= {0,0,0,0,0}
local aDatos:= {}
xmone:= "PD"
p:= "P"

aAdd(aDatos,{"OBS"                 ,"M","OBS"            ,"@!"        ,".T.","!empty(obs)"       ,Nil   })
aAdd(aDatos,{"VALOR"               ,"M","VALOR"          ,"9999999.99",".T.","valor>=0"          ,Nil   })
aAdd(aDatos,{"MONEDA"              ,"M","MONEDA"         ,"!"         ,".T.","MONEDA$xmone"      ,"P"   })

if xmodo==1
   valtmp->(abmTabla(,,19,,aDatos,,{|| .F.},,{|| .F.},,{|| vshowtot(subtotp,subtotd,subtotb,subtotbn,subtote)}))
else
   valtmp->(abmTabla(,,19,,aDatos,,{|| .F.},,,,{|| vshowtot(subtotp,subtotd,subtotb,subtotbn,subtote)}))
endif

valtmp->(dbGotop())
while valtmp->(!eof())
   do case
   case valtmp->moneda=="D"
      rta[2]+= valtmp->valor
   case valtmp->moneda=="B"
      rta[3]+= valtmp->valor
   case valtmp->moneda=="L"
      rta[4]+= valtmp->valor
   case valtmp->moneda=="E"
      rta[5]+= valtmp->valor
   otherwise
      rta[1]+= valtmp->valor
   endcase
   valtmp->(dbSkip())
enddo
valtmp->(dbgotop())

Return rta

Procedure prnArq(xid,reimpre)
arqueos->(dbSetOrder(1))
if arqueos->(dbSeek(xid,.f.))
   startprn(.F.,1)
   ? "CAJA:",alltrim(str(_caja))
   ? "ARQUEO:",str(arqueos->id,10),"               FECHA:",arqueos->fecha,arqueos->hora
   ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   ? "MONEDA     UNIDAD   CANTIDAD      TOTAL"
   ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   xtotg:= 0
   xtotp:= 0
   xtotd:= 0
   xtotb:= 0
   xtotbn:= 0
   xtote:= 0
   select billete
   billete->(dbSeek(str(arqueos->id),.f.))
   while !Eof() .and. id==arqueos->id
      xtot:= 0
      xmoneda:= moneda
      while !eof() .and. id==arqueos->id .and. moneda==xmoneda
         if cant>0
            ? padr(gmoneda(moneda),10),unidad,cant,str(unidad*cant,10,2)
            xtot+= unidad*cant
            do case
            case moneda=="D"
               xtotd+= unidad*cant
            case moneda=="B"
               xtotb+= unidad*cant
            case moneda=="L"
               xtotbn+= unidad*cant
            case moneda=="E"
               xtote+= unidad*cant
            otherwise
               xtotp+= unidad*cant
            endcase
            xtotg+= unidad*cant
         endif
         dbskip()
      enddo
      if xtot>0
         ? "TOTAL "+padR(gmoneda(xmoneda),10)+"            ",str(xtot,10,2)
         ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
      endif
   enddo
   totvales:= {0,0,0,0,0}
   select vales
   vales->(dbSeek(arqueos->id,.f.))
   while !Eof() .and. id==arqueos->id
      ? "VALE   ",vales->obs,vales->valor,vales->moneda
      do case
      case vales->moneda=="D"
         totvales[2]+= vales->valor
         xtotd+= vales->valor
      case vales->moneda=="B"
         totvales[3]+= vales->valor
         xtotb+= vales->valor
      case vales->moneda=="L"
         totvales[4]+= vales->valor
         xtotbn+= vales->valor
      case vales->moneda=="E"
         totvales[5]+= vales->valor
         xtote+= vales->valor
      otherwise
         totvales[1]+= vales->valor
         xtotp+= vales->valor
      endcase
      xtotg+= vales->valor
      dbSkip()
   enddo
   if totvales[1]<>0
      ? "TOTAL VALES $               ",str(totvales[1],10,2)
      ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   endif
   if totvales[2]<>0
      ? "TOTAL VALES U$S             ",str(totvales[2],10,2)
      ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   endif
   if totvales[3]<>0
      ? "TOTAL VALES BONOS           ",str(totvales[3],10,2)
      ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   endif
   if totvales[4]<>0
      ? "TOTAL VALES BONOS NAC.      ",str(totvales[4],10,2)
      ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   endif
   if totvales[5]<>0
      ? "TOTAL VALES EUROS           ",str(totvales[5],10,2)
      ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   endif
   ? "TOTAL GENERAL $             ",str(xtotp,10,2)
   ? "TOTAL GENERAL U$S           ",str(xtotd,10,2)
   ? "TOTAL GENERAL EUROS         ",str(xtote,10,2)
   ? "TOTAL GENERAL               ",str(xtotg,10,2)
   ?
   ? "CANTIDAD DE PAGARES..:",arqueos->pagares
   ? "CANTIDAD DE PRENDAS..:",arqueos->pren
   ? "CANTIDAD DE HIPOTECAS:",arqueos->hipo
   ?
   ?
   ?
   ? "    컴컴컴컴컴컴컴컴컴컴�           컴컴컴컴컴컴컴컴컴컴�"
   ? "       FIRMA DE CAJERO               FIRMA DE CONTROLADOR"
   ? "       "+n_whoami(arqueos->cajero)+"                       "+n_whoami(arqueos->supervisor)
   eject
   endprn(1,.f.,,,,pLaser)
endif
return

*********************
Function ActRecurso(x,lpt,tprn)
Local rta
//rta:= val(recursos->(cmpReturn(x,{|| nRLock(),lpt:= ObtPuertoForm(x),tprn:= ObtTparaF(x),Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),lpt:= pLaser,tprn:= 1,Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta





Function cambioFecha()
local getlist:= {}
@ 3,5 Say "FECHA DE PROCESO:" get pFecha valid pFecha<=date() .and. pFecha>param->utras
read
Return pFecha
