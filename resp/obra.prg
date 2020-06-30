#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"
#include "button.ch"   // Menu definitions

STATIC ok1
STATIC ok2
STATIC ok3
STATIC ok4
STATIC ok5
STATIC ok6
STATIC ok7
STATIC ok8
STATIC ok9
STATIC ok10
STATIC ok11
STATIC ok12
STATIC scr


Procedure main(param1)
Local Op:=0
Local oInfo

Local __scr:= savescreen()
Local xxx:= '                           '
Local aResult:= {}
Local oResult:= {}
Local t
Local oM
Local ltc
Local m
Local oSM
Local lmc
Local sm
Local mmm
Local aR:= {}
Local oR:= {}
Local smmm

//REQUEST HB_CODEPAGE

////////////
_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

CondicionIva:={"1-RESP. INSC.",;
               "2-RESP. NO INSC.",;
               "3-EXENTO",;
               "4-MONOTRIBUTO",;
               "5-CONS.FINAL"}

aCIva:={"R.I.",;
        "N.I.",;
        "EXE.",;
        "MONO",;
        "C.F."}

aTipoComp:={"1-FACTURA",;
            "2-N.CR.",;
            "3-N.DEB.",;
            "4-TCK.",;
            "5-P.CAJA",;
            "6-RECIBO",;
            "7-LIQUIDACION"}

aTComp:={{"FACT.",1},;
         {"N.CR.",-1},;
         {"N.DB.",1},;
         {"TCK. ",1},;
         {"P.CAJ",1},;
         {"RECI.",1},;
         {"LIQ. ",1}}

Private _UltDni:= 0

Private Gstation:=Right(lnetname(),8)

_obraid:= 1

tirap:= {}
_lstVal:= 0
_strVal:= ""
_curVal:= 0
_lstOper:= " "
_Deci:= 2
If Param1==NIL
   Param1:=""
endif
NOPROPIO  := "NF"
Carred(.f.)

_ivains:= nII()*100

_param1:= param1

__laser:= GetPrn("LASER")

   pLaser:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pFacturas   := GetPrn("FACTURAS") //+upper(alltrim(lnetname()))+".PRN"
   pCreditos   := GetPrn("CREDITOS") //+upper(alltrim(lnetname()))+".PRN"
   ///////////
   //:10 es el contador x
   //:11 es dante x
   //:13 damian x
   //:14 roman
   //:15 notebook
   //:16 rodrigo x
   if upper(alltrim(lnetname()))$"^:10.0^:13.0^"
      pLaser:= "hp1600" //"/datos/sistema/spooler/"
      pFacturas:= "hp1600" //"/datos/sistema/spooler/"
      pCreditos:= "hp1600" //"/datos/sistema/spooler/"
   endif
   if upper(alltrim(lnetname()))$"^:14.0^"
      pLaser:= "scx4300"
      pFacturas:= "scx4300" 
      pCreditos:= "scx4300" 
   endif
   if upper(alltrim(lnetname()))$"^:11.0^"
      pLaser:= "xerox3125"
      pFacturas:= "xerox3125" 
      pCreditos:= "xerox3125" 
   endif

   pRecibos    := GetPrn("RECIBOS") //+upper(alltrim(lnetname()))+".PRN"
   pRecLeg     := GetPrn("RECLEG") //+upper(alltrim(lnetname()))+".PRN"
   pChorroTinta:= GetPrn("CHORROT") //+upper(alltrim(lnetname()))+".PRN"

   pContinuos:= plaser

   prnDef(pLaser)

// Allow mouse actions to take place
SET( _SET_EVENTMASK, INKEY_ALL )

// Make the mouse cursor visible
msetcursor(.T.)

StrFec :=Str(Day(myDate()),2)+' de '+AllTrim(tMes(Month(myDate())))+' de '+Str(year(myDate()),4)+'.'
Colores()
BorraAux()
Setfec()
Setcal()
Set Confirm ON

if !selectobra()
   return
endif

oInfo=MENU_Create()

DO WHILE .t.
   nSele:= MenuModal(oInfo,1,maxrow(),1,79,"r/w")
   if nSele == 999
      exit
   endif
   if nSele == 1
      __scr:= savescreen()
      while .t.
         nRecu(2,4,4,50)
         xxx:= '                           '
         @ 3,5 Say "BUSCAR:" get xxx
         read
	 if lastkey()==27
	    exit
         endif	
         aResult:= {}
         oResult:= {}
         //buscar en los caption
         for t:= 1 to oInfo:itemcount
             oM := oInfo:aItems[t]:data
	     ltc:= alltrim(oInfo:aItems[t]:caption)
	     for m:= 1 to oM:itemcount
	         if upper(alltrim(xxx))$upper(strtran(oM:aItems[m]:caption+oM:aItems[m]:message,'&',''))
	            ///aca encontramos algo
		    aAdd(aResult,strtran(ltc+" | "+alltrim(oM:aItems[m]:caption)+" | "+alltrim(oM:aItems[m]:message),"&",""))
		    aAdd(oResult,oM:aItems[m])
	         endif
	         if oM:aItems[m]:ispopup()	         	
	            oSM:= oM:aItems[m]:data
		    lmc:= alltrim(oM:aItems[m]:caption)
      	            for sm:= 1 to oSM:itemcount
  	                if upper(alltrim(xxx))$upper(strtran(oSM:aItems[sm]:caption+oSM:aItems[sm]:message,'&',''))
  	                   ///aca encontramos algo
   		           aAdd(aResult,strtran(ltc+" | "+lmc+" | "+alltrim(oSM:aItems[sm]:caption)+" | "+alltrim(oSM:aItems[sm]:message),"&",""))
		           aAdd(oResult,oSM:aItems[sm])			
	                endif
	            endfor
	         endif	
	    endfor
         endfor	
         if len(aResult)>0
            mmm:= Confirm("Seleccione:",aResult,5,5,"M")
            if mmm>0
               if oResult[mmm]:ispopup()
	          aR:= {}
	          oR:= {}
                  oSM:= oResult[mmm]:data
	          lmc:= alltrim(aResult[mmm])
      	          for sm:= 1 to oSM:itemcount
		      aAdd(aR,strtran(+alltrim(oSM:aItems[sm]:caption)+" | "+alltrim(oSM:aItems[sm]:message),"&",""))
		      aAdd(oR,oSM:aItems[sm])			
	          endfor	
                  smmm:= Confirm("Seleccione:",aR,5,5,"M")
	          if smmm>0
  	             EVAL( oR[smmm]:Data, oR[smmm] )
	          endif
	       else
	          EVAL( oResult[mmm]:Data, oResult[mmm] )
	       endif
            endif
         endif
      enddo
      restore screen from __scr
   endif
ENDDO

MenDesde()
Close Data
MenHasta()
Cls
Return



Function GetPrn(p)
local rta:= ""
local w
p:= upper(padr(p,8))
//w:= upper(padr(upper(alltrim(lnetname())),8))
if puertos->(dbSeek(p,.f.))
   if getenv("SUC")=="4"
      rta:= alltrim(puertos->queue4)
   else
      rta:= alltrim(puertos->queue) //+alltrim(w)+".prn"
   endif
endif
return alltrim(rta)

function MENU_Create()
local oTopBar, oPopUp, oPopUp1, oItem

oTopBar := TopBar( 0, 0, 78)
oTopBar:ColorSpec :="b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"

oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Archivos",oPopUp) )
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"

   oItem :=MenuItem( "ABM &Tipo Material",{|| ini(),abmtipomat(),fin() },,"ABM Tipos de Materiales.")
   oPopUp:AddItem( oItem)
   oItem :=MenuItem( "ABM &Materiales",{|| ini(),abmmateriales(),fin() },,"ABM Materiales.")
   oPopUp:AddItem( oItem)
   oItem :=MenuItem( "ABM &Depositos",{|| ini(),abmdepositos(),fin() },,"ABM Depositos.")
   oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Salida    (F10)   ",{|| .t. },K_F10,"Fin del trabajo.",999)
   oPopUp:AddItem( oItem)

oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Cargas",oPopUp) )
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"

   oItem :=MenuItem( "Carga &Stock" ,{|| ini(),cargastk(),fin() },,"Carga de Productos al Stock.")
   oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Movimiento Stock",{|| ini(),movstk(),fin() },,"Movimiento de Stock.")
   oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Consulta/Borra Movimiento Stock",{|| ini(),consultamov(),fin() },,"Consulta/Borra Movimiento de Stock.")
   oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Cuenta Corriente",{|| ini(),consuctacte(),fin() },,"Cuenta corriente.")
   oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Presupuestos",{|| ini(),presupuesto(),fin() },,"Presupuestos.")
   oPopUp:AddItem( oItem)

oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Informes",oPopUp) )
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"

   oItem :=MenuItem( "Informe de &Stock" ,{|| ini(),infostk(),fin() },,"Informe de Stock.")
   oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Movimientos de Stock" ,{|| ini(),infomovstk(),fin() },,"Informe de Movimientos de Stock.")
   oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Informe Presupuestos" ,{|| ini(),infoPresu(),fin() },,"Informe de Presupuestos.")
   oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Informe Costos" ,{|| ini(),infocomprasstk(),fin() },,"Informe de Costos.")
   oPopUp:AddItem( oItem)
   

oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( alltrim(obras->obra),oPopUp) )

return ( oTopBar)

**********
Function ini()
ok1:= SetKey(K_F1)
ok2:= SetKey(K_F2)
ok3:= SetKey(K_F3)
ok4:= SetKey(K_F4)
ok5:= SetKey(K_F5)
ok6:= SetKey(K_F6)
ok7:= SetKey(K_F7)
ok8:= SetKey(K_F8)
ok9:= SetKey(K_F9)
ok10:= SetKey(K_F10)
ok11:= SetKey(K_F11)
ok12:= SetKey(K_F12)
scr:= SaveScreen()
dbCommitAll()
dbUnLockAll()
Close Data
StrFec :=Str(Day(myDate()),2)+' de '+AllTrim(tMes(Month(myDate())))+' de '+Str(year(myDate()),4)+'.'
return

function fin()
SetKey(K_F1,ok1)
SetKey(K_F2,ok2)
SetKey(K_F3,ok3)
SetKey(K_F4,ok4)
SetKey(K_F5,ok5)
SetKey(K_F6,ok6)
SetKey(K_F7,ok7)
SetKey(K_F8,ok8)
SetKey(K_F9,ok9)
SetKey(K_F10,ok10)
SetKey(K_F11,ok11)
SetKey(K_F12,ok12)
dbCommitAll()
dbUnLockAll()
Close Data
Restore Screen From scr
Return

function infostk()
startprn(,1)
select material
dbsetorder(3)
dbgotop()
h:= 1
while !eof()
   titinfostk(@h)
   xtipo:= tipo
   ? xtipo,nExpande(tipomat->(cmpreturn(xtipo,{|| descrip},1,.f.)))
   while !eof() .and. tipo==xtipo
      titinfostk(@h)
      setcomp(.t.)
      ? codigo,descrip,precio
      deposito->(dbgotop())
      while deposito->(!eof())
         ?? "",str(getstk(material->codigo,deposito->codigo),10,2)
	 deposito->(dbskip())
      enddo       
      setcomp(.f.)
      dbskip()
   enddo
enddo
eject
endprn()
return

Procedure titinfostk(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "LISTADO DE STOCK DE MATERIALES AL:",date(),time(),"Hoja:",str(h++,4)
   setcomp(.t.)
   ? "CODIGO       DETALLE                                                PRECIO"
   deposito->(dbgotop())
   while deposito->(!eof())
       ?? "",padl(alltrim(left(deposito->nombre,10)),10)
       deposito->(dbskip())
   enddo
   setcomp(.f.)
endif
return

Procedure titinfocompras(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "LISTADO DE COMPRAS DE MATERIALES AL:",date(),time(),"Hoja:",str(h++,4)
   ? "CODIGO       DETALLE                                                P.P.P."
   ? "  FECHA     FACTURA        CANTIDAD  PRECIO UNI.      COSTO"
endif
return

function infocomprasstk()
startprn(,1)
select compmat
set filter to obraid==_obraid
select material
dbsetorder(3)
dbgotop()
ttcant:= 0
ttcosto:= 0
h:= 1
while !eof()
   titinfocompras(@h)
   xtipo:= tipo
   tcant:= 0
   tcosto:= 0
   xpvt:= .t.
   while !eof() .and. tipo==xtipo
      xpvm:= .t.
      if compmat->(dbseek(material->codigo,.f.))
         xcant:= 0
	 xcosto:= 0
         while compmat->(!eof() .and. codigo==material->codigo)
            titinfocompras(@h)
	    if xpvt
               ? "############",nExpande(tipomat->(cmpreturn(xtipo,{|| descrip},1,.f.))),"############"
	       xpvt:= .f.
	    endif
	    if xpvm
               ? codigo,descrip,precio
	       xpvm:= .f.
	    endif	       
	    ? compmat->fecha,compmat->factura,compmat->cantidad,compmat->precio,str(compmat->(cantidad*precio),10,2)
            xcant+= compmat->cantidad
	    xcosto+= compmat->(cantidad*precio)
            tcant+= compmat->cantidad
	    tcosto+= compmat->(cantidad*precio)
            ttcant+= compmat->cantidad
	    ttcosto+= compmat->(cantidad*precio)
	    compmat->(dbskip())
	 enddo
	 if !xpvm
            ? "     TOTAL DE",codigo,str(xcant,10,2),space(12),str(xcosto,10,2)
	 endif
      endif
      dbskip()
   enddo
   if !xpvt
      ? "  TOTAL DE",tipomat->descrip,str(tcant,10,2),space(12),str(tcosto,10,2)
   endif      
enddo
? "             TOTAL DE OBRA",str(ttcant,10,2),space(12),str(ttcosto,10,2)
eject
endprn()
return


function infomovstk()
xFec1:= mydate()
xFec2:= mydate()
xCodigo:= space(12)
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" Get xFec1
   @ 7,6 Say "      hasta:" Get xFec2 valid xFec2>=xFec1
   @ 8,6 Say "Material: (-1 todos) " Get xcodigo valid {|| rta:= val(xcodigo)==-1 .or. ayumateriales(@xcodigo),rta}
   read
   if lastkey()==27
      exit
   endif
   h:= 1
   startprn(,1)
   select deposito
   dbgotop()
   acol:= {}
   while !eof()
      aAdd(acol,deposito->codigo)
      dbskip()
   enddo
   select movstk
   set filter to obraid==_obraid
   if val(xcodigo)==-1
      set order to 2
      dbseek(dtos(xFec1),.t.)
      bbloq:= {|| !eof() .and. fecha<=xFec2}
      bbloq2:= {|| !eof() .and. fecha==xFec}
   else
      set order to 1
      dbseek(xcodigo+dtos(xFec1),.t.)
      bbloq:= {|| !eof() .and. codigo==xcodigo .and. fecha<=xFec2}
      bbloq2:= {|| !eof() .and. codigo==xcodigo .and. fecha==xFec}
   endif
   titinfomovstk(@h,xcodigo)
   while eval(bbloq)
      xfec:= fecha
      titinfomovstk(@h,xcodigo)
      ? nExpande(dtoc(xFec))
      while eval(bbloq)
         xdepdes:= left(deposito->(cmpreturn(movstk->depdes,{|| nombre},1,.f.,.t.)),5)
         if movstk->depori==0
            xtipomov:= movstk->tipomov+"-"+xdepdes
         else
            xdepori:= left(deposito->(cmpreturn(movstk->depori,{|| nombre},1,.f.,.t.)),5)
            xtipomov:= xdepori+"-"+xdepdes
         endif      
         titinfomovstk(@h,xcodigo)
	 setcomp(.t.)
         if val(xcodigo)==-1
            ? codigo+"|"+material->(cmpreturn(movstk->codigo,{|| descrip},1,.f.))+"|"+str(id)+"|"+dtoc(fecha)+"|"+xtipomov+"|"
	 else
	    ? str(id)+"|"+dtoc(fecha)+"|"+xtipomov+"|"
         endif	 
	 for i:= 1 to len(aCol)
  	    do case
	    case movstk->depori==aCol[i]
  	       ?? str(-cantidad,10,2)+"|"
	    case movstk->depdes==aCol[i]
  	       ?? str(cantidad,10,2)+"|"
	    otherwise
	       ?? space(10)+"|"
	    endcase
	 endfor
	 setcomp(.f.)
         dbskip()
      enddo
   enddo
   set order to 1
   set filter to
   eject()
   endprn()
enddo
return

function titinfomovstk(h,xcodigo)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "LISTADO DE MOVIMENTOS MATERIALES AL:",date(),time(),"Hoja:",str(h++,4)
   setcomp(.t.)
   if val(xcodigo)<>-1
      ? "        ID|  FECHA | MOVIMIENTO|"
   else                                                                                                    
      ? "CODIGO      |DETALLE                                           |        ID|  FECHA | MOVIMIENTO|"
   endif
   deposito->(dbgotop())
   while deposito->(!eof())
       ?? padl(alltrim(left(deposito->nombre,10)),10)+"|"
       deposito->(dbskip())
   enddo
   setcomp(.f.)
   if val(xcodigo)<>-1
      ? nExpande(xcodigo+" "+material->(cmpreturn(xcodigo,{|| descrip},1,.f.)))
   endif
endif
return


function valifact(FR)
local rta:= .f.
local x
local xletra
local xsuc:= 0
local xnumero:= 0
local xguion:= 0
local xparte0:= xparte1:= xparte2:= ""
if fr=="F"
   x:= alltrim(compmat->factura)
else
   x:= alltrim(compmat->remito)
endif
if empty(x)
   rta:= .t.
else
   xletra:= left(x,1)
   if if(fr=="F",xletra$"ABC",xletra$"X")
      for i:= 2 to len(x)
         if substr(x,i,1)$"-0123456789"
	    if substr(x,i,1)$"-"
	       xguion++
	    else
	       do case
	       case xguion==0
	          xparte0+= substr(x,i,1)
	       case xguion==1
	          xparte1+= substr(x,i,1)
	       case xguion==2
	          xparte2+= substr(x,i,1)
	       otherwise
		  exit
	       endcase
	    endif
	 else
	    exit
	 endif
      endfor
      if !empty(xparte0) .and. !empty(xparte1) .and. !empty(xparte2)
         rta:= .f.
      else
         if xguion>2
	    rta:= .f.
         else
	    do case
	    case empty(xparte2) .and. empty(xparte1) .and. empty(xparte0)
	        rta:= .f.
	    case empty(xparte2) .and. empty(xparte1) .and. !empty(xparte0)
	        //A123 --- A-0000-00000123
		if len(xparte0)<=8 .and. val(xparte0)>0
  	           xsuc:= "0000"
		   xnumero:= strzero(val(xparte0),8)
	           rta:= .t.
		else
		   rta:= .f.
		endif
	    case empty(xparte2) .and. !empty(xparte1) .and. !empty(xparte0)
	        //A123-3333 A-0123-00003333
		if (len(xparte1)<=8 .and. val(xparte1)>0) .and. (len(xparte0)<=4 .and. val(xparte0)>=0)
  	           xsuc:= strzero(val(xparte0),4)
 		   xnumero:= strzero(val(xparte1),8)
	           rta:= .t.
		else
		   rta:= .f.
		endif
	    case !empty(xparte2) .and. !empty(xparte1) .and. empty(xparte0)
	        //A-123-3333 A-0123-00003333
		if (len(xparte2)<=8 .and. val(xparte2)>0) .and. (len(xparte1)<=4 .and. val(xparte1)>=0)
  	           xsuc:= strzero(val(xparte1),4)
 		   xnumero:= strzero(val(xparte2),8)
	           rta:= .t.
		else
		   rta:= .f.
		endif
            otherwise
	        rta:= .f.
	    endcase
	 endif
      endif
   endif
   if rta
      if fr=="F"
         compmat->factura:= xletra+"-"+xsuc+"-"+xnumero
      else
         compmat->remito:= xletra+"-"+xsuc+"-"+xnumero
      endif
   endif
endif
return rta

function consuctacte()
local xcodigo:= space(12)
local xprov:= 0
local xfirma:= space(35)
local xcuit:= space(13)
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"V","CODIGO"                ,"@!"               ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"CANTIDAD"            ,"V","CANTIDAD"              ,"9999999.99"       ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"PRECIO"              ,"V","PRECIO"                ,"9999999.99"       ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"FECHA"               ,"V","FECHA"                 ,""                 ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"FACTURA"             ,"M","FACTURA"               ,"@!"  ,".T.","valifact('F')"  ,Nil   })
aAdd(aDatos,{"REMITO"              ,"M","REMITO"                ,"@!"  ,".T.","valifact('R')"  ,Nil   })

aAdd(aIndices,{"ID:",1,'',.t.,.t.})

while .t.
   xcant:= 0
   xdescrip:= space(50)
   xprecio:= 0
   xletra:= " "
   xsuc:= 0
   xnro:= 0
   xdeposito:= 0
   xRsuc:= 0
   xRNro:= 0
   nRecu(2,5,20,70)
   @ 3,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= xprov==-1 .or. ayuprov(@xprov),xfirma:=if(xprov==-1,Space(35),proveed->nombre),xcuit:=if(xprov==-1,space(13),proveed->cuit) ,say(xfirma,4,15),x}
   @ 4,6 Say "Nombre:" color "W+/B" get xfirma Picture "@!" when xprov==-1
   @ 5,6 Say "CUIT:" color "W+/B" get xcuit Picture "99-99999999-9" when xprov==-1
   Read
   if lastkey()==27
      exit
   endif
   select compmat
   set filter to proveedor==xprov .and. obraid==_obraid
   set order to 2 
   dbgotop()
   
   bbloque:= {|| verdeta()}

   compmat->(abmTabla(6,,,,aDatos,2,{|| .f. },aIndices,{|| .f. },,bbloque))
   
   set filter to
enddo
return

function verdeta()
local xr:= row()
local xc:= col()
nrecu(1,1,5,80)
@ 2,2 Say "Remito: "+compmat->remito
@ 3,2 Say "Factura: "+compmat->factura
if !empty(compmat->factura)
   xletra:= left(compmat->factura,1)
   xsuc:= val(substr(compmat->factura,3,4))
   xnro:= val(substr(compmat->factura,8,8))
   if compras->(dbseek(compmat->(str(proveedor))+xletra+str(xsuc,4)+str(xnro,8),.f.))
      @ 4,2 Say "Total: $"+str(compras->total)
      
      if compras->saldo<>0
         xsaldo:= 0
         xfeccomp:= ctod("")
         ximporte:= 0
         xservpers:= 0
         xpfd:= ctod('')
         xpfh:= ctod('')
         xvto:= ctod('')
         xhaycompra:= .f.
         xultnropago:= 0
         xultpago:= ctod('')
         ctaprov->(dbsetorder(1))
	 ctaprov->(dbseek(compmat->(str(proveedor)+factura),.f.))
         while ctaprov->(!Eof() .and. prov_id==compmat->proveedor .and. nrocomp==compmat->factura)
            xsaldo+= ctaprov->(debe-haber)
            if ctaprov->codint==1
               xfeccomp:= compras->fecha
     	       ximporte:= compras->total
	       xvto    := compras->vto
	       xservpers:= compras->servpers
	       xpfd:= compras->pfd
	       xpfh:= compras->pfh
   	       xhaycompra:= .t.
	       if compras->opago>xultnropago
                  xultnropago:= compras->opago
	          xultpago:= compras->date
	       endif	  
            endif
   	    if ctaprov->nroop>xultnropago
   	       xultnropago:= ctaprov->nroop
	       xultpago:= ctaprov->fecha
	    endif
            ctaprov->(dbSkip())
         enddo
      
         if xhaycompra
            @ 4,23 Say "OP:"+str(xultnropago,10)+" "+dtoc(xultpago)+" Saldo:"+str(xsaldo,10,2)
         endif	 
      else
         @ 4,23 Say "OP:"+str(compras->opago)+" "+dtoc(compras->date)     
      endif
   endif
endif
setpos(xr,xc)
return

function movstk()
local xcodigo:= space(12)
local xprov:= 0
local xfirma:= space(35)
local xcuit:= space(13)
while .t.
   xcant:= 0
   xdescrip:= space(50)
   xprecio:= 0
   xletra:= " "
   xsuc:= 0
   xnro:= 0
   xdeposito:= 0
   xorigen:= 0
   sdepo1:= space(31)
   sdepo2:= space(31)
   xRsuc:= 0
   xRNro:= 0
   nRecu(5,5,20,70)
   @ 6,6 Say "Material:" Get xcodigo valid {|| rta:= ayumateriales(@xcodigo),xprecio:= material->precio,xdescrip:= material->descrip,rta}
   @ 7,6 Say "Descripcion:" Get xdescrip when .f.
   @ 8,6 Say "Precio Unitario:" Get xprecio Picture "9999999.99" when .f.
   @ 9,6 Say "Origen:" Get xorigen Picture "99999" valid ayudepo(@xorigen)
   @ 9,20 Get sdepo1 when {|| sdepo1:= deposito->nombre+" "+str(getstk(xcodigo,xorigen),10,2),.f.}
   @10,6 Say "Deposito:" Get xdeposito Picture "99999" valid ayudepo(@xdeposito) .and. xdeposito<>xorigen
   @10,22 Get sdepo2 when {|| sdepo2:= deposito->nombre+" "+str(getstk(xcodigo,xdeposito),10,2),.f.}
   @11,6 Say "Cantidad:" Get xcant Picture "9999999.99" valid xcant>0 .and. xcant<=getstk(xcodigo,xorigen)
   Read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma Carga de Stock",{"Si","No"})==1
      xid:= savemovstk(xcodigo,xcant,"MOVI.",xdeposito,xorigen)
      Error("Movimiento Grabado")
   endif
enddo
return

function consultamov()
local xid:= 0
while .t.
   nRecu(5,5,11,70)
   @ 6,6 Say "ID:" Get xID Picture "9999999999" valid xID > 0
   read
   if lastkey()==27
      exit
   endif
   movstk->(dbsetorder(3))
   if !movstk->(dbseek(xid,.f.))
      Error("Movimiento no encontrado")
      Loop
   endif   
   @ 7,6 Say "Fecha: "+dtoc(movstk->fecha)+" "+movstk->hora+" OBRA:"+str(movstk->obraid)
   @ 8,6 Say "Codigo: "+movstk->codigo
   xdepdes:= left(deposito->(cmpreturn(movstk->depdes,{|| nombre},1,.f.,.t.)),5)
   if movstk->depori==0
      xtipomov:= movstk->tipomov+"-"+xdepdes
   else
      xdepori:= left(deposito->(cmpreturn(movstk->depori,{|| nombre},1,.f.,.t.)),5)
      xtipomov:= xdepori+"-"+xdepdes
   endif         
   @ 9,6 Say "Cantiad: "+str(movstk->cantidad)+" "+xtipomov
   xBorra:= "N"
   @10,6 Say "Borra Movimiento:" Get xBorra Picture "!" valid xBorra$"SN"
   read
   if lastkey()==27
      loop
   endif
   if xBorra=="S"
      material->(dbsetorder(1))
      if !material->(dbseek(movstk->codigo,.f.))
         Error("Material no encontrado en el archivo de materiales","Movimiento No borrado")
	 Loop
      endif
      if movstk->tipomov=="INGR."
         //anular el ingreso
	 compmat->(dbsetorder(3))
         if !compmat->(dbseek(xid,.f.))
	    Error("Error en archivo de compras de materiales","Movimiento NO borrado")
	    Loop
	 endif
	 compmat->(nrlock())
	 compmat->(dbdelete())
	 material->(nrlock())
	 material->precio:= getppp(movstk->codigo) //guardar el precio promedio ponderado
      endif
      movstk->(nrlock())
      movstk->(dbdelete())
      dbunlockall()
      dbcommitall()
      Error("Movimiento Borrado")
      compmat->(dbsetorder(1))
      material->(dbsetorder(1))
      movstk->(dbsetorder(1))
   endif
enddo
return

function presupuesto()
local xcodigo:= space(12)
local xprov:= 0
local xfirma:= space(35)
local xcuit:= space(13)
local xobs:= space(60)
while .t.
   xcant:= 0
   xdescrip:= space(50)
   xprecio:= 0
   xFecha:= mydate()
   nRecu(2,5,20,70)
   @ 3,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= xprov==-1 .or. ayuprov(@xprov),xfirma:=if(xprov==-1,Space(35),proveed->nombre),xcuit:=if(xprov==-1,space(13),proveed->cuit) ,say(xfirma,4,15),x}
   @ 4,6 Say "Nombre:" color "W+/B" get xfirma Picture "@!" when xprov==-1
   @ 5,6 Say "Material:" Get xcodigo valid {|| rta:= ayumateriales(@xcodigo),xprecio:= material->precio,xdescrip:= material->descrip,rta}
   @ 6,6 Say "Descripcion:" Get xdescrip when {|| muestroant(xcodigo),.f.}
   @ 7,6 Say "Precio Unitario:" Get xprecio Picture "9999999.99"
   @ 8,6 Say "Cantidad:" Get xcant Picture "9999999.99" valid xcant>0
   @ 9,6 Say "Obs:" Get xobs Picture "@!" 
   @10,6 Say "Fecha Presupuesto:" Get xFecha valid !empty(xFecha)
   Read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma Carga de Presupuesto",{"Si","No"})==1
      presup->(ndbappend())
      presup->proveedor:= xprov
      presup->firma:= xfirma
      presup->fecpres:= xfecha
      presup->fecha:= date()
      presup->hora:= time()
      presup->codigo:= xcodigo
      presup->cantidad:= xcant
      presup->precio:= xprecio
      presup->obs:= xobs
      presup->(dbunlock())
      presup->(dbcommit())                  
   endif
enddo
return

function muestroant(xcodigo)
xr:= 10
if presup->(dbseek(xcodigo,.f.,.t.))
   while presup->(!bof() .and. codigo==xcodigo)
      @ xr,6 say presup->firma+" "+dtoc(presup->fecpres)+" $"+str(presup->precio)
      @ xr+1,6 say "^---Cant:"+alltrim(str(presup->cantidad))+" "+alltrim(presup->obs)
      presup->(dbskip(-1))
      xr+= 2
      if xr==20
         exit
      endif
   enddo
endif
return

Procedure InfoPresu()
xDesc:= space(15)
xTipoMat:= 0
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Tipo de Material:" get xTipoMat Picture "99999" valid ayutipomat(@xTipoMat)
   @ 7,6 Say "     Descripcion:" get xDesc when {|| xDesc:= tipomat->descrip,.f.}
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   material->(dbsetorder(3))
   material->(dbseek(str(xTipoMat,5),.f.))
   while material->(!eof() .and. tipo==xTipoMat)
      if presup->(dbseek(material->codigo,.f.,.t.))
         ? material->codigo,material->descrip,material->precio
         while presup->(!bof() .and. codigo==material->codigo)
	    ? presup->firma,presup->fecpres," $",presup->precio
            ? "^---Cant:",presup->cantidad,presup->obs
            presup->(dbskip(-1))
         enddo
	 ? "-----------------------------------------------------------"
      endif      
      material->(dbskip())
   enddo
   eject
   endprn()
Enddo
Return

function selectobra()
local scr:= savescreen()
_obraid:= 0
if ayuda2("ID OBRA","STR(ID)+'¦'+OBRA",,"obras",{{"Código:",1}})
   _obraid:= obras->id
   restore screen from scr
   return .t.
endif
xobra:= space(20)
nRecu(5,5,10,70,"NUEVA OBRA")
@ 8,6 Say "OBRA:" Get xObra Picture "@!" valid !empty(xObra)
read
if lastkey()==27
   restore screen from scr
   return .f.
endif
obras->(dbgobottom())
_obraid:= obras->id+1
obras->(ndbappend())
obras->id:= _obraid
obras->obra:= xobra
obras->(dbunlock())
obras->(dbcommit())
restore screen from scr
return .t.


function cargastk()
local xcodigo:= space(12)
local xprov:= 0
local xfirma:= space(35)
local xcuit:= space(13)
while .t.
   xcant:= 0
   xdescrip:= space(50)
   xprecio:= 0
   xletra:= " "
   xsuc:= 0
   xnro:= 0
   xdeposito:= 0
   xRsuc:= 0
   xRNro:= 0
   nRecu(2,5,20,70)
   @ 3,6 Say "Proveedor:" color "W+/B" get xprov Picture "9999999999" valid {|| x:= xprov==-1 .or. ayuprov(@xprov),xfirma:=if(xprov==-1,Space(35),proveed->nombre),xcuit:=if(xprov==-1,space(13),proveed->cuit) ,say(xfirma,4,15),x}
   @ 4,6 Say "Nombre:" color "W+/B" get xfirma Picture "@!" when xprov==-1
   @ 5,6 Say "CUIT:" color "W+/B" get xcuit Picture "99-99999999-9" when xprov==-1
   @ 6,6 Say "Material:" Get xcodigo valid {|| rta:= ayumateriales(@xcodigo),xprecio:= material->precio,xdescrip:= material->descrip,rta}
   @ 7,6 Say "Descripcion:" Get xdescrip when .f.
   @ 8,6 Say "Precio Unitario:" Get xprecio Picture "9999999.99"
   @ 9,6 Say "Cantidad:" Get xcant Picture "9999999.99" valid xcant>0
   @10,6 Say "Factura:" Get xLetra Picture "!" valid xLetra$" ABC"
   @10,17 Say "-" Get xSuc Picture "9999" valid xsuc>=0 when xletra<>" "
   @10,24 Say "-" Get xNro Picture "99999999" valid xnro>0 when xletra<>" "
   @11,6 Say "Remito: X" 
   @11,17 Say "-" Get xRSuc Picture "9999" valid xRsuc>=0 
   @11,24 Say "-" Get xRNro Picture "99999999" valid if(xRSuc>0,xRnro>0,xRnro>=0)
   @12,6 Say "Deposito:" Get xdeposito Picture "99999" valid ayudepo(@xdeposito)
   xdeponombre:= space(20)
   @12,22 Get xdeponombre when {|| xdeponombre:= deposito->nombre,.f.}
   Read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma Carga de Stock",{"Si","No"})==1
      material->(nrlock())
      xid:= savemovstk(xcodigo,xcant,"INGR.",xdeposito)
      compmat->(ndbappend())
      compmat->obraid:= _obraid
      compmat->movstkid:= xid
      compmat->proveedor:= xprov
      compmat->fecha:= date()
      compmat->hora:= time()
      if xRNro>0
         compmat->remito:= "X-"+strzero(xrsuc,4)+"-"+strzero(xrnro,8)
      endif
      if xletra<>" "
         compmat->factura:= xletra+"-"+strzero(xsuc,4)+"-"+strzero(xnro,8)
      endif
      compmat->codigo:= xcodigo
      compmat->deposito:= xdeposito
      compmat->cantidad:= xcant
      compmat->precio:= xprecio    
      compmat->(dbunlock())
      compmat->(dbcommit())
      material->precio:= getppp(xcodigo) //guardar el precio promedio ponderado
      material->(dbunlock())
      material->(dbcommit())
   endif
enddo
return

function getppp(xcodigo)
local t1:= 0
local t2:= 0
local rn:= compmat->(recno())
compmat->(dbsetorder(1))
compmat->(dbseek(xcodigo,.f.))
while compmat->(!eof() .and. codigo==xcodigo)
   t1+= compmat->(precio*cantidad)
   T2+= compmat->cantidad
   compmat->(dbskip())
enddo
compmat->(dbgoto(rn))
return t1/t2

function savemovstk(xcodigo,xcant,xtm,xdeposito,xorigen)
local xid:= 0
xid:= actrecurso(77)
ifnil(@xorigen,0)
movstk->(ndbappend())
movstk->obraid:= _obraid
movstk->id:= xid
movstk->fecha:= date()
movstk->hora:= time()
movstk->codigo:= xcodigo
movstk->depori:= xorigen
movstk->depdes:= xdeposito
movstk->cantidad:= xcant
movstk->tipomov:= xtm
movstk->(dbunlock())
movstk->(dbcommit())
return xid

function getstk(xcodigo,xdeposito,fecultmov,cantultmov,tipoultmov)
local rta:= 0
local xdep:= ""
fecultmov:= ctod("")
cantultmov:= 0
tipoultmov:= space(10)
movstk->(dbsetorder(1))
movstk->(dbseek(xcodigo,.f.))
while movstk->(!eof() .and. codigo==xcodigo)
   if movstk->obraid == _obraid
      if movstk->depdes==xdeposito
         rta+= movstk->cantidad
         fecultmov:= movstk->fecha
         cantultmov:= movstk->cantidad
         if movstk->depori==0
            tipoultmov:= movstk->tipomov+space(5)
         else
            xdep:= left(deposito->(cmpreturn(movstk->depori,{|| nombre},1,.f.,.t.)),5)
	    if movstk->tipomov=="MOVI."
               tipoultmov:= "ORIG."+xdep
	    else
               tipoultmov:= movstk->tipomov+xdep
   	    endif
         endif
      endif
      if movstk->depori==xdeposito
         rta-= movstk->cantidad
         fecultmov:= movstk->fecha
         cantultmov:= -movstk->cantidad
         if movstk->depdes==0
            tipoultmov:= movstk->tipomov+space(5)
         else
            xdep:= left(deposito->(cmpreturn(movstk->depdes,{|| nombre},1,.f.,.t.)),5)
	    if movstk->tipomov=="MOVI."
               tipoultmov:= "DEST."+xdep
	    else
               tipoultmov:= movstk->tipomov+xdep
   	    endif
         endif
      endif
   endif
   movstk->(dbskip())
enddo
return rta


Function ayuprov(x)
local ca:= select()
local rta:= .f.
if x==0
   if ayuda2("ID ENTIDAD        CUIT","STR(ID)+'¦'+NOMBRE+'¦'+CUIT",,"proveed",{{"Nombre:",2},{"CUIT..:",3},{"Código:",1}})
      x:= proveed->id
      rta:= .t.
   else
      rta:= .f.
   endif
else
   if proveed->(cmpreturn(x,,1,.f.))
      rta:= .t.
   else
      rta:= .f.
   endif
endif
return rta

Function ayudepo(x)
local ca:= select()
local rta:= .f.
if x==0
   if ayuda2("CODIGO DEPOSITO","STR(CODIGO)+'¦'+NOMBRE",,"deposito",{{"Código:",1}})
      x:= deposito->codigo
      rta:= .t.
   else
      rta:= .f.
   endif
else
   if deposito->(cmpreturn(x,,1,.f.))
      rta:= .t.
   else
      rta:= .f.
   endif
endif
return rta


Function ayumateriales(x)
local rta:= .f.
if empty(x)
   if ayuda2("CODIGO DESCRIPCION   PRECIO","CODIGO+'³'+DESCRIP+'³'+STR(PRECIO)",,"MATERIAL",{{"Nombre:",2},{"Código:",1}})
      x:= material->codigo
      rta:= .t.
   else
      rta:= .f.
   endif
else
   rta:= material->(cmpReturn(x,,1,.f.))
endif
return rta

Function abmmateriales()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"M","CODIGO"                ,"@!"               ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"DESCRIPCION"         ,"M","DESCRIP"               ,"@!"               ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"TIPO"                ,"M","TIPO"                  ,"99999"            ,".T.","x:= material->tipo,rta:= ayutipomat(@x),if(rta,material->tipo:= x,nil),rta"  ,Nil   })
aAdd(aDatos,{"TIPO"                ,"F","TIPO(material->tipo)"  ,"@!"               ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"PRECIO"              ,"M","PRECIO"                ,"9999999.99"       ,".T.",".T."  ,Nil   })

aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})
aAdd(aIndices,{"DESCRIPCION:",2,'',.t.,.t.})
deposito->(dbgotop())
xcd:= 0
while deposito->(!eof())
   xcd++
   deposito->(dbskip())
enddo

bbloque:= {|| verstkxdep(xcd)}

material->(abmTabla(xcd+3,,,,aDatos,2,,aIndices,,,bbloque))

Return nil

function verstkxdep(xcd)
nrecu(1,1,xcd+2,78)
deposito->(dbgotop())
r:= 2
while deposito->(!eof())
   fecultmov:= ctod("")
   cantultmov:= 0
   tipoultmov:= space(10)
   @ r,2 Say deposito->nombre+" "+str(getstk(material->codigo,deposito->codigo,@fecultmov,@cantultmov,@tipoultmov),10,2)+" "+tipoultmov+" "+str(cantultmov,10,2)+" "+dtoc(fecultmov)
   r++
   deposito->(dbskip())
enddo
return

Function ayutipomat(x)
local rta:= .f.
if empty(x)
   if ayuda2("CODIGO DESCRIPCION","str(CODIGO)+'³'+DESCRIP",,"TIPOMAT",{{"Nombre:",2},{"Código:",1}})
      x:= tipomat->codigo
      rta:= .t.
   else
      rta:= .f.
   endif
else
   rta:= tipomat->(cmpReturn(x,,1,.f.))
endif
return rta

Function tipo(x)
return tipomat->(cmpReturn(x,{|| descrip},1,.f.))


Function abmtipomat()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"M","CODIGO"                ,"99999"            ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"DESCRIPCION"         ,"M","DESCRIP"               ,"@!"               ,".T.",".T."  ,Nil   })

aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})
aAdd(aIndices,{"DESCRIPCION:",2,'',.t.,.t.})

tipomat->(abmTabla(,,,,aDatos,,,aIndices))

Return nil

Function abmdepositos()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"M","CODIGO"                ,"99999"            ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"NOMBRE"              ,"M","NOMBRE"                ,"@!"               ,".T.",".T."  ,Nil   })

aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

deposito->(abmTabla(,,,,aDatos,,,aIndices))

Return nil

*********************
Function ActRecurso(x,lpt,tprn)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),lpt:= pLaser,tprn:= 1,Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta
