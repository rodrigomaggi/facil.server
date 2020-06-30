#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"
#include "button.ch"   // Menu definitions
//#include "ord.ch"
//#include "set.ch"
//#include "ads.ch"


Procedure main(param1)
Local Op:=0
Local oInfo

////////////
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

//browser := '/home/rodrigo/firefox/firefox '
browser := '/usr/bin/firefox '
//browser := '/usr/bin/epiphany-browser --new-window '
//_mail	:= alltrim(getenv('HOME'))+'/thunderbird/thunderbird '
_mail	:= '/usr/bin/thunderbird '
//_mail	:= '/usr/local/thunderbird/thunderbird '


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

/*   REQUEST _ADS
   rddRegister( "ADS", 1 )
   rddsetdefault( "ADS" )

   SET SERVER LOCAL //REMOTE

   AdsSetFileType(ADS_NTX)
  */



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
cierres->(dbsetorder(2))
cierres->(dbseek(mydate(),.t.))
cierres->(dbskip(-1))
if cierres->tem==0
   Error("Error en TEM de tarjetas de credito")
   _tem:= param->tem
else
   _tem:= cierres->tem/1.21 //  param->tem //2.5 
   param->(nrlock())
   param->tem:= _tem
   param->(dbunlock())
   param->(dbcommit())
endif

_ivains:= nII()*100
FinPuntos:= ctod('31/05/2004')
__sisadm:= .f.

if "/L"$upper(param1)
   __sisleg:= .t.
else
   __sisleg:= .f.
endif
if "/A"$upper(param1)
   __sisadm:= .t.
endif


_id:= 0.65
xPuniMax:= "2002 5"

_param1:= param1

__laser:= GetPrn("LASER")

if "/M"$upper(param1)
   mailTarj()
   return
endif

if "/C"$upper(param1)
   crmail()
   return
endif

if "/S"$upper(param1)
   pRecibos:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pRecLeg:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pFacturas:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pLaser:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pContinuos:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pChorroTinta:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pCreditos:= __laser
   prnDef(pLaser)
else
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
endif

// Allow mouse actions to take place
SET( _SET_EVENTMASK, INKEY_ALL )

// Make the mouse cursor visible
msetcursor(.T.)

empresa   := EmpDat("EMPRESA")
Telef     := EmpDat("TELEFONO")
Direcc    := EmpDat("DOMICILIO")
mcuit     := EmpDat("CUIT")
mingbru   := EmpDat("INGBR")
mWWW      := EmpDat("WWW")
mEMail    := EmpDat("EMAIL")
Competencia:= EmpDat("COMPETENCIA")
FecIniAct:= EmpDat("FECINIACT")
if year(myDate())<2000
   Error("Verifique fecha")
   return
endif
StrFec :=Str(Day(myDate()),2)+' de '+AllTrim(tMes(Month(myDate())))+' de '+Str(year(myDate()),4)+'.'
Colores()
BorraAux()
Setfec()
Setcal()
//SetKey(K_ALT_F8,{|| SendMsg()})
//SetKey(K_ALT_F5,{|| PromesaPago()})
*SetBlankScr()
Set Confirm ON

/*
@ 0,0,maxrow(),maxcol() Box Replicate('¦',9) Color nGetColor(8)
@ 5,0 Say "¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦"  Color nGetColor(8)
@ 6,0 Say "¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦"  Color nGetColor(8)
@ 7,0 Say "¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦"  Color nGetColor(8)
@ 8,0 Say "¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦"  Color nGetColor(8)
@ 9,0 Say "¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦"  Color nGetColor(8)
@10,0 Say "¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦"  Color nGetColor(8)
@11,0 Say "¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦"  Color nGetColor(8)
@12,0 Say "¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦"  Color nGetColor(8)
@13,0 Say "¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦¦"  Color nGetColor(8)
*/
//cls
if empty(val(getEnv("SUC")))
   Error("Estacion no valida para operar","verifique!!!")
   Cls
   Return
endif
__GESUC:= allTrim(GetEnv("SUC"))
if val(__GESUC)==4
   __rpv:= .f.
   __LSUC:= "5"
   __B3:= "B5-"
   __caja:= 2
   __tiraaux:= "/datos/sistema/tkt.aux"
   __tira:= "/datos/sistema/tkt2.txt"
   __tira2:= "/datos/sistema/tkt.txt"
else
   __rpv:= .f.
   __LSUC:= "3"
   __B3:= "B3-"
   __caja:= 1
   __tiraaux:= "/datos/sistema/tkt.aux"
   __tira:= "/datos/sistema/tkt.txt"
   __tira2:= "/datos/sistema/tkt2.txt"
endif

If "/I"$Upper(param1)
  nIndices()
Endif
Close Data
// Create the menu
if __sisleg
   oInfo=LMENU_Create()
else
   if __sisadm
      oInfo=AMENU_Create()
   else
      oInfo=MENU_Create()
   endif      
endif

if file("c:\prnrem")
   plaser:= memoRead("c:\prnrem")
   prnDef(pLaser)
endif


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
oItem :=MenuItem( "Abm de: &Tarjetas de Credito ",oPopUp1,,"Altas, bajas y modificaciones de Tarjetas de Credito." )
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Solicitud/Renovacion   ",{|| menu1pr(1091)},,"Solicitud/Renovacion de tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Recepcion de Plasticos ",{|| menu1pr(10914)},,"Recepcion de Plasticos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anular solicitud       ",{|| menu1pr(10912)},,"Anular Solicitud de Tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Control de  Solicitud  ",{|| menu1pr(10911)},,"Control de Solicitud de tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Carga de Limites       ",{|| menu1pr(10913)},,"Carga de Limites de Credito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Altas                  ",{|| menu1pr(1083)},,"Agregar Tarjetas de Credito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Altas Provisorias      ",{|| menu1pr(10831)},,"Agregar Tarjetas de Credito Provisoria.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Modificaciones         ",{|| menu1pr(1082)},,"Modificaciones de Tarjetas de Credito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Recibe Resumen de Cta  ",{|| menu1pr(10821)},,"Recibe Resumen de Cuenta.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Gtos Emision Resumen   ",{|| menu1pr(10822)},,"Gastos de Emision de Resumen.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Recibo de Tarjeta      ",{|| menu1pr(1094)},,"Recibo de Tarjeta.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Consulta               ",{|| menu1pr(1081) },,"Consulta de Tarjetas de Credito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Disco Tarjetas         ",{|| menu1pr(1087)},,"Carga de disco de tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Bloquear pedido Tarjetas",{|| menu1pr(10872)},,"Bloquear o desbloquear pedidos de tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado Disco Tarjetas ",{|| menu1pr(10871)},,"Listado de disco de tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cambio Nº de Solicitud ",{|| menu1pr(1092)},,"Cambio de Nº Solicitud.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Repedido de Plastico   ",{|| menu1pr(1097)},,"Repedido de Plastico.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anula Pedido de Plast. ",{|| menu1pr(10971)},,"Anulacion de Pedido de Plastico.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Autoriza Ped. de Plast.",{|| menu1pr(10972)},,"Autoriza Pedido de Plastico.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado para Reparto   ",{|| menu1pr(1093)},,"Listado para Reparto por barrio.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cartas de Recep.no env.",{|| menu1pr(1095)},,"Cartas de Recepcion no enviadas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Cartas ...  ",{|| menu1pr(1096)},,"Listado de Cartas de Recepcion no enviadas.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "Controles Tar&jetas de Credito   ",oPopUp1,,"Controles de Tarjetas de Credito." )
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Sin Limites Cargados   ",{|| menu1pr(1090)},,"Listado de Tarjetas sin limites cargados.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas sin Activar   ",{|| menu1pr(1098)},,"Tarjetas sin activar.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Soliciutdes sin Activar",{|| menu1pr(1099)},,"Solicitudes sin activar.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas Activadas     ",{|| menu1pr(1100)},,"Tarjetas Activadas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Control Tarjeta Nuevas ",{|| menu1pr(1088)},,"Control de tarjetas nuevas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Ca&mbios                ",{|| menu1pr(1085)},,"Control de Cambios de Tarjetas de Credito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Control Mov.Tarjetas   ",{|| menu1pr(1101)},,"Control de Movimientos de Tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Act. de Tarjeta S/Pagos",{|| menu1pr(1102)},,"Activaciones de Tarjetas Sin pagos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Solicitudes Pendientes ",{|| menu1pr(1103)},,"Solicitudes Pendientes.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas S/Gtos de Res.",{|| menu1pr(1104)},,"Tarjetas sin gastos de Resumen.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Solicitudes            ",{|| menu1pr(1105)},,"Listado de Solicitudes Alfabetico.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas en transito   ",{|| menu1pr(10963)},,"Listado de Tarjetas en transito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas sin grabar WAB",{|| menu1pr(10964)},,"Listado de Tarjetas que no tienen grabado el archivo WAB.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas Reactivadas   ",{|| menu1pr(59991)},,"Listado de Tarjetas Reactivadas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas Sin Comp.Fut. ",{|| menu1pr(59992)},,"Listado de Tarjetas Sin Compras Futuras.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Control Tarjetas en Trans",{|| menu1pr(59993)},,"Control de Tarjetas en Transito.")
   oPopUp1:AddItem( oItem)


oItem :=MenuItem( "&Entrega de Tarjetas    ",{|| menu1pr(10961)},,"Entrega de tarjetas.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Devolucion de Tarjetas ",{|| menu1pr(10962)},,"Devolucion de Tarjetas")
oPopUp:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Planes Tarjetas de Credito   ",oPopUp1,,"Planes de tarjetas de Creditos." )
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Planes Especiales      ",{|| menu1pr(1089)},,"Altas, bajas y modificaciones de planes especiales de tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Plan  General          ",{|| menu1pr(10891)},,"Altas, bajas y modificaciones de plan general de tarjetas.")
   oPopUp1:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "Abm de: &Varios                ",oPopUp1,,"Altas, bajas y modificaciones varias.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "Abm de: Co&bradores            ",{|| menu1pr(115)},,"Altas, bajas y modificaciones de cobradores.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: Mot&ivos Tarjetas      ",{|| menu1pr(109)},,"Altas, bajas y modificaciones de Motivos de Cambio de Tarjetas de Credito." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: &Feriados              ",{|| menu1pr(110)},,"Altas, bajas y modificaciones de feriados.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: S&ervicios (Deb.Autom.)",{|| menu1pr(112)},,"Altas, bajas y modificaciones de servicios con debito automatico.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: C&ajas                 ",{|| menu1pr(105)},,"Altas, bajas y modificaciones de Cajas de Jubilacion." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: E&stados               ",{|| menu1pr(106)},,"Altas, bajas y modificaciones de Estados de Credito." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: &Rechazos de Cartas    ",{|| menu1pr(117)},,"Altas, bajas y modificaciones de Rechazos de Cartas." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: &Tipos de Cartas       ",{|| menu1pr(118)},,"Altas, bajas y modificaciones de Tipos de Cartas." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: &Tipos de Gastos       ",{|| menu1pr(119)},,"Altas, bajas y modificaciones de Tipos de Gastos." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: &Carpetas              ",{|| menu1pr(1191)},,"Altas, bajas y modificaciones de Carpetas." )
   oPopUp1:AddItem( oItem)
oItem :=MenuItem( "Abm de: &Clientes" ,{|| menu1pr(101) }, ,"Altas, bajas y modificaciones de Clientes.", 101)
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: &Barrios               ",{|| menu1pr(102) },,"Altas, bajas y modificaciones de Barrios." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: &Localidades           ",{|| menu1pr(1022) },,"Altas, bajas y modificaciones de Localidades." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: &Zonas                 ",{|| menu1pr(1021) },,"Altas, bajas y modificaciones de Zonas." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: C&omercios             ",{|| menu1pr(103) },,"Altas, bajas y modificaciones de Comercios." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: T&ipos de Comercio     ",{|| menu1pr(1031) },,"Altas, bajas y modificaciones de Tipos de Comercios." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: Co&digos de Operacion  ",{|| menu1pr(107) },,"Altas, bajas y modificaciones de Codigos de Operacion." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: E&mpresas              ",{|| menu1pr(104) },,"Altas, bajas y modificaciones de Empresas." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Abm Tipo de Unidades ",{|| menu1pr(9971) },,"Tipo de Unidades")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: &Rubros                ",{|| menu1pr(1041) },,"Altas, bajas y modificaciones de Rubros." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: &Circulares            ",{|| menu1pr(120) },,"Altas, bajas y modificaciones de Circular." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Abm QUIEBRAS                  ",{|| menu1pr(9972) },,"QUIEBRAS")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "Consulta de Co&mercios BC      ",{|| menu1pr(1032) },,"Consultas de Comercios BLUE Card." )
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Creditos",oPopUp) )

oItem :=MenuItem( "&Carga (F6)              ",{|| menu1pr(201) },K_F6,"Carga de Creditos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Recibos (F8)            ",{|| menu1pr(202) },K_F8,"Consulta de Creditos y Emision de recibos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "C&uenta Corriente        ",{|| menu1pr(203) },,"Estado de la Cuenta Corriente de un credito.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Acta de Cancelacion     ",{|| menu1pr(2032) },,"Acta de Cancelacion de Creditos en Dolares.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Recibo de Act.Monetaria ",{|| menu1pr(2033) },,"Recibo de Actualizacion monetaria.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Recibos Credito en Abog.",{|| menu1pr(2031) },,"Recibos Creditos en Abogado")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Recibos Tarjeta en Abog.",{|| menu1pr(20314) },,"Recibos Tarjetas en Abogado")
oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Anulacion de Comprobantes",oPopUp1,,"Anulacion de Comprobantes")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Anula. Recibo Act.Monet.",{|| menu1pr(20331) },,"Anulacion Recibo de Actualizacion monetaria.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anulacion Recibos Hono. ",{|| menu1pr(20312) },,"Anulacion de Recibos de Honorarios Creditos en Abogado Interno")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anulacion Recibos       ",{|| menu1pr(204) },,"Anulacion de Recibos de Creditos y FACIL Card.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "A&nulacion Facturas      ",{|| menu1pr(205) },,"Anulacion de Facturas (Creditos).")
   oPopUp1:AddItem( oItem)
oItem :=MenuItem( "M&odificacion Clientes   ",{|| menu1pr(206) },,"Modificacion de Datos de Clientes.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Modificacion Creditos   ",{|| menu1pr(207) },,"Modificacion de Datos de Creditos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Modificacion Contratos  ",{|| menu1pr(2071) },,"Modificacion de Datos de Creditos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Recibo de Mutuales (Imp)",{|| menu1pr(208) },,"Impresion de recibos de mutuales.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Recibo de Abogados (Imp)",{|| menu1pr(209) },,"Impresion de recibos de abogados.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Modifica Tira           ",{|| menu1pr(210) },,"Modificacion de Tira.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Creditos Exentos        ",{|| menu1pr(211) },,"Creditos Exentos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Mutuales Ingreso/Egreso ",{|| menu1pr(212) },,"Creditos en mutuales Ingreso/Egreso.")
oPopUp:AddItem( oItem)
//oItem :=MenuItem( "&Mutuales Garante (3Edad)",{|| menu1pr(213) },,"Mutual 3 Edad garantia de creditos.")
//oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Confirmacion de Datos   ",{|| menu1pr(214) },,"Confirmacion de Datos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Confirmacion de InfoCome",{|| menu1pr(2141) },,"Confirmacion de InfoCome.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Impresion de Informes   ",{|| menu1pr(2143) },,"Impresion de Informes de Creditos Nuevos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Informe de Conf.de Datos",{|| menu1pr(215) },,"Informe de Confirmacion de Datos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Carga Rechazos de Creditos",{|| menu1pr(217) },,"Informe de Confirmacion de Datos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Consulta SEVEN          ",{|| menu1pr(2142) },,"Consulta SEVEN")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Consulta BCRA           ",{|| menu1pr(21422) },,"Consulta BCRA")
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Autorizaciones",oPopUp) )

oItem :=MenuItem( "&Carga        (F3) ",{|| menu1pr(301) },K_F3,"Carga de Autorizaciones de Creditos a Comercios y Tarjetas de Credito.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Anulacion Tarjetas",{|| menu1pr(302) },,"Anulacion de Autorizaciones Tarjetas de Credito.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Presupuesto  (F4) ",{|| menu1pr(303) },K_F4,"Presupuesto de Creditos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Presup Adelantos  ",{|| menu1pr(3031) },,"Presupuesto de Adelantos en Efectivo.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Ver Cambio Moneda ",{|| menu1pr(3032) },,"Ver Cambio de Moneda.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Control de Limites",{|| menu1pr(304) },,"Listado de Autorizaciones")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Ventas p/vendedor ",{|| menu1pr(305) },,"Ventas por vendedor")
oPopUp:AddItem( oItem)


// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Cupones",oPopUp) )

oItem :=MenuItem( "&Carga         (F7) ",{|| menu1pr(401) },K_F7,"Carga de Cupones de Tarjetas de Creditos.")
oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Liquidacion        ",oPopUp1,,"Liquidacion de Tarjeta de Credito.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Sin Limites Cargados   ",{|| menu1pr(1090)},,"Listado de Tarjetas sin limites cargados.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Fechas de Cierre      ",{|| menu1pr(111)},,"Altas, bajas y modificaciones de fechas de cierre de tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Total de Cupones ",{|| menu1pr(60821) },,"Total de Cupones Presentados entre dos fechas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "T&otales de Cobranzas    ",{|| menu1pr(60510)},,"Totales de Cobranzas de Tarjetas por periodo ")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Debitos por entrar ",{|| menu1pr(6063)},,"Debitos automaticos por entrar en proxima liquidacion.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "C&arga de Debitos ",{|| menu1pr(701) },,"Carga de los debitos automaticos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Gen. Liq. de Debitos",{|| menu1pr(7021)},,"Generacion Liquidacion mensual de debitos automaticos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Debitos por &Servicios",{|| menu1pr(6061)},,"Informe de los debitos agrupados por Servicio.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Co&ntrol Difer. Tarjetas         ",{|| menu1pr(510) },,"Diferencias entre saldo resumen+proy.compras y saldo cta.cte.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "G&astos de Resumen",{|| menu1pr(40211)},,"Gastos de Emision de Resumen.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "G&eneracion de Liquidacion",{|| menu1pr(4021)},,"Generacion de Resúmenes de Tarjetas de Credito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Total de Cu&pones x Cierres",{|| menu1pr(6082) },,"Total de Cupones Por Cierres.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Resumen de Liquidacion ",{|| menu1pr(4023)},,"Informe de Resúmenes de Tarjetas de Credito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Resu&men Detallado",{|| menu1pr(40231)},,"Informe Detallado de Resúmenes de Tarjetas de Credito.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Resumenes        ",oPopUp1,,"Resumenes de Tarjeta de Credito.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Impresion  ",{|| menu1pr(4022)},,"Impresion de Resúmenes de Tarjetas de Credito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "I&mpres.Ind.",{|| menu1pr(4024)},,"Impresion de Resúmenes de Tarjetas de Credito (Individual).")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "R&esumen II ",{|| menu1pr(4025)},,"Impresion de Resúmenes con saldo menor a 15 sin compras futuras.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Pie Resumen",{|| menu1pr(4026)},,"Pie del Resumen de Tarjetas.")
   oPopUp1:AddItem( oItem)
   oPopUp1:AddItem( MenuItem( MENU_SEPARATOR ) )
   oItem :=MenuItem( "&Sobres Res.",{|| menu1pr(4028)},,"Sobres para envio de Resumenes")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Ctrl.Envios",{|| menu1pr(4027)},,"Control de Envios de Resumenes Tarjetas de Credito")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Sob.Sin Res",{|| menu1pr(4029)},,"Sobres para envio de Folleto sin Resumen")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Vencimientos",{|| menu1pr(40291)},,"Listado de Deudores. Proximo Vencimiento")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Impresion PDF",{|| menu1pr(40221)},,"Impresion de Resúmenes de Tarjetas de Credito. FORMATO PDF")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Vencimientos x mail",{|| menu1pr(40222)},,"Envio de mails de Resumen de Tarjeta de Credito")
   oPopUp1:AddItem( oItem)

oItem :=MenuItem( "C&obros        (F9) ",{|| menu1pr(403) },K_F9,"Cobros de Tarjetas de Credito.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "C&uenta Corriente   ",{|| menu1pr(404) },,"Informe de Cuentas Corrientes de Tarjetas de Creditos.")
oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "Co&mercios          ",oPopUp1,,"Emision Orden de Pago de Cupones a Comercios.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Orden de Pago      ",{|| menu1pr(4051)},,"Emision Orden de Pago de Cupones a Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Orden de Pago Cred.",{|| menu1pr(40511)},,"Emision Orden de Pago de Creditos a Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anulacion de Orden ",{|| menu1pr(4052)},,"Anulacion de Orden de Pago de Cupones a Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Pagos a Comercios  ",{|| menu1pr(4053)},,"Pagos a Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Resma de Cheques   ",{|| menu1pr(40533)},,"Carga de Resma de Cheques.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cheques a Comercios",{|| menu1pr(40531)},,"Cheques a Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cheques x Comercio ",{|| menu1pr(405313)},,"Cheques x Comercio.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Reimpresion Cheques",{|| menu1pr(405312)},,"Reimpresion Cheques a Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anulacion Ch. Com. ",{|| menu1pr(40532)},,"Anulacion de Cheques a Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cuenta Corriente   ",{|| menu1pr(4054)},,"Cuenta Corriente de Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cons.Cup.x Ord.Pag.",{|| menu1pr(4055)},,"Consulta de Cupones por Orden de Pago.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Reimpresion Or.Pag.",{|| menu1pr(4056)},,"Reimpresion de Orden de Pago.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Modif.Forma Pago   ",{|| menu1pr(4057)},,"Modificacion de Forma de Pago.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Comerc. ",{|| menu1pr(4058)},,"Listado de Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&diskette de Comerc.",{|| menu1pr(4059)},,"Disquette de Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Creditos x Comercio",{|| menu1pr(4060)},,"Listado de Creditos por Comercios.")
   oPopUp1:AddItem( oItem)
oItem :=MenuItem( "&Modif. Cupones     ",{|| menu1pr(406) },,"Modificacion y Bajas de Cupones.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Consulta de Cupones",{|| menu1pr(407) },,"Consulta de Cupones.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Compras sin liquidar.",{|| menu1pr(408)},,"Compras sin liquidar.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Ver Fechas de Pago.  ",{|| menu1pr(4081)},,"Ver Fechas de Pago.")
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Varios",oPopUp) )

oItem :=MenuItem( "&SEVEN COMPLETO    ",{|| menu1pr(50712)},,"Proceso de Seven Completo")
oPopUp:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&SEVEN PARCIAL            ",oPopUp1,,"Menu de SEVEN.")
oPopUp:AddItem( oItem)

   oItem :=MenuItem( "&Actualiza Morosos A1813  ",{|| menu1pr(50711)},,"Actualiza archivo de Morosos SEVEN")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Seven Alquileres         ",{|| menu1pr(507111)},,"Seven Alquiler")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Altas al seven CREDITOS  ",{|| menu1pr(5071)},,"Altas al SEVEN Creditos")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "A&ltas al seven FACIL CARD ",{|| menu1pr(5072)},,"Altas al SEVEN Tarjetas")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Al&tas al seven A.J.CREDI.",{|| menu1pr(5073)},,"Altas al SEVEN Creditos en A.Judicial")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Alta&s al seven A.J.TARJ. ",{|| menu1pr(5074)},,"Altas al SEVEN Tarjetas en A.Judicial")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "L&istado de Altas         ",{|| menu1pr(5075)},,"Listado de Altas al SEVEN")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Bajas al seven CREDITOS  ",{|| menu1pr(5076)},,"Bajas al SEVEN Creditos")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "B&ajas al seven FACIL CARD ",{|| menu1pr(5077)},,"Bajas al SEVEN Tarjetas")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "B&ajas al seven A.J. CRED ",{|| menu1pr(5078)},,"Bajas al SEVEN A.Judicial de Creditos")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "B&ajas al seven A.J. FACIL ",{|| menu1pr(5079)},,"Bajas al SEVEN A.Judicial de Tarjetas")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Li&stado de Bajas         ",{|| menu1pr(5080)},,"Listado de Bajas al SEVEN")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Disco de SEVEN           ",{|| menu1pr(5081)},,"Disco de Seven")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Mantenimiento &Altas      ",{|| menu1pr(5084)},,"Mantenimiento de Altas al Seven")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Mantenimiento &Bajas      ",{|| menu1pr(5085)},,"Mantenimiento de Bajas al Seven")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Mantenimiento &Nuevo      ",{|| menu1pr(5086)},,"Mantenimiento de Altas y Bajas al Seven nuevo")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Cambios de Estado         ",{|| menu1pr(5087)},,"Cambios de Estado")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Actualizacion Base de Dato",{|| menu1pr(50871)},,"Actualizacion de Base de Datos")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Control de Archivos ......",{|| menu1pr(50872)},,"Control de Archivos.....")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Mail                      ",{|| menu1pr(50873)},,"Mail")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "No controlar un credito o tarjeta",{|| menu1pr(508731)},,"No controlar un credito o tarjeta")
   oPopUp1:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "C&artas de mora           ",oPopUp1,,"Emision de Cartas de Mora.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Impresion de Cartas Tarj/Cred  ",{|| menu1pr(5050)},,"Impresion de Cartas de Tarjeta y Credito")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Cartas Tarj/Cred    ",{|| menu1pr(50501)},,"Listado de Cartas de Tarjeta y Credito")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Carga de Mora 1, 2 y 3         ",{|| menu1pr(5051)},,"Carga de Cartas de Mora 1, 2 y 3")
   oPopUp1:AddItem( oItem)
   //oItem :=MenuItem( "&Impresion de Mora 1, 2 y 3     ",{|| menu1pr(5052)},,"Impresion de Cartas de Mora 1, 2 y 3")
   //oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Ca&rga Morosos de FACIL          ",{|| menu1pr(5053)},,"Emision de Cartas de Mora 1 FACIL Card")
   oPopUp1:AddItem( oItem)
   //oItem :=MenuItem( "Impr&esion Morosos de FACIL      ",{|| menu1pr(5054)},,"Impresion de Cartas de Mora 1 FACIL Card")
   //oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Car&tas de FACIL Individual      ",{|| menu1pr(5055)},,"Carga e Impresion de Cartas de Mora 1 FACIL Card INDIVIDUAL")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anular cartas de mora 1, 2 y 3 ",{|| menu1pr(5056)},,"Anular Cartas de Mora 1, 2 y 3")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anular cartas de FACIL Card     ",{|| menu1pr(5057)},,"Anular Cartas de FACIL Card")
   oPopUp1:AddItem( oItem)
   //oItem :=MenuItem( "&Listar cartas de FACIL Card     ",{|| menu1pr(5058)},,"Listar Cartas de FACIL Card")
   //oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Carga Carta Indep. Credito     ",{|| menu1pr(5059)},,"Carga Independiente Cartas de Creditos")
   oPopUp1:AddItem( oItem)
   //oItem :=MenuItem( "&Listar cartas de Creditos      ",{|| menu1pr(5060)},,"Listar Cartas de Creditos")
   //oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anular cartas de Creditos Indi.",{|| menu1pr(5067)},,"Anular Cartas de Creditos Individual")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cartas a Empresas              ",{|| menu1pr(50671)},,"Cartas a Empresas")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Estadisticas de Cartas         ",{|| menu1pr(50672)},,"Estadisticas de Cartas")
   oPopUp1:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Llamados por teleprom   ",oPopUp1,,"Llamados por teleprom.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&LLamados por creditos  ",{|| menu1pr(50901)},,"Llamados por creditos")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&LLamados por Tarjetas  ",{|| menu1pr(509011)},,"Llamados por Tarjetas")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Grabar LLamados        ",{|| menu1pr(50902)},,"Grabar Llamados")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de LLamados    ",{|| menu1pr(50903)},,"Listado de Llamados")
   oPopUp1:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "C&artas Varios            ",oPopUp1,,"Cartas Varios.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Cartas No Recibidas ",{|| menu1pr(8242)},,"Listado de Cartas no Recibidas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Cartas              ",{|| menu1pr(8249)},,"Listado de Cartas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Cartas Efrain       ",{|| menu1pr(82493)},,"Listado de Cartas Efrain.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Cartas SerCor       ",{|| menu1pr(82492)},,"Listado de Cartas SerCor.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Curso de Cartas                ",{|| menu1pr(82491)},,"Curso de Cartas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cartas Devueltas.              ",{|| menu1pr(824) },,"Cartas devueltas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Reactivar envio de Cartas.     ",{|| menu1pr(825) },,"Reactivar envio de Cartas.")
   oPopUp1:AddItem( oItem)
// oItem :=MenuItem( "&Recepcion de cartas de Seven   ",{|| menu1pr(8241)},,"Recepcion de Cartas de Seven.")
// oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Promocion dia de la madre      ",{|| menu1pr(82411)},,"Promocion dia de la Madre.")
   oPopUp1:AddItem( oItem)

oItem :=MenuItem( "&Cambio de Moneda (F1)    ",{|| menu1pr(5030) },K_F1,"Cambio de Moneda.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Indexacion               ",{|| menu1pr(501) },,"Reorganizacion de Indices.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Consultas (F2)           ",{|| menu1pr(503) },K_F2,"Consultas de documentos.")
oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "Accion &Judicial          ",oPopUp1,,"Creditos en Accion Judicial.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Consulta de Ext.Jud.          ",{|| menu1pr(5068)},,"Prep. de Ext.Judiciales")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Prep. de Ext.Judic.",{|| menu1pr(5069)},,"Listado de Prep. de Ext.Judic.")
   oPopUp1:AddItem( oItem)

oItem :=MenuItem( "&Tabla de cuotas          ",{|| menu1pr(504) },,"Tabla de Monto de Cuota según Capital.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Consulta &Detallada",{|| menu1pr(509) },,"Consulta de Cliente.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Listado &Canc.A.J.  SEVEN ",{|| menu1pr(5082) },,"Listado de Cancelados de Accion judicial en Seven")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Listado Incobr. &no SEVEN ",{|| menu1pr(5083) },,"Listado de Incobrables que no figuren en SEVEN")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Control Tarjetas II      ",{|| menu1pr(511) },,"Importes no liquidados en el periodo xx.")
oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Creditos        ",oPopUp1,,"Varios sobre Creditos.")
oPopUp:AddItem( oItem)

   oItem :=MenuItem( "&Cartas Invitacion a Creditos   ",{|| menu1pr(50502)},,"Cartas de Invitacion a Creditos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Cartas de Invitacion",{|| menu1pr(50503)},,"Listado de Cartas de Invitacion a Creditos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cartas creditos en dolares     ",{|| menu1pr(8243)},,"Cartas de Creditos en dolares.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cartas creditos hipotecarios   ",{|| menu1pr(8245)},,"Cartas de Creditos Hipotecarios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Vivienda Unica                 ",{|| menu1pr(82451)},,"Carga de Datos Sobre vivienda unica.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado Cartas Creditos en Dol.",{|| menu1pr(8244)},,"Listado Cartas de Creditos en dolares.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado Cartas Creditos Hipotecarios.",{|| menu1pr(82441)},,"Listado Cartas de Creditos Hipotecarios.")
   oPopUp1:AddItem( oItem)

oItem :=MenuItem( "&Salida    (F10)   ",{|| .t. },K_F10,"Fin del trabajo.",999)
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&BUSCAR    (ALT_F8)   ",{|| .t. },K_ALT_F8,"Buscar dentro del menu.",1)
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Gestion de Archivo  ",{|| menu1pr(997) },,"")
oPopUp:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Promociones         ",oPopUp1,,"Promociones.")
oPopUp:AddItem( oItem)

   oItem :=MenuItem( "&ABM Promociones   ",{|| menu1pr(99901)},,"ABM Promociones.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&ABM Premios       ",{|| menu1pr(99902)},,"ABM Premios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado Promociones",{|| menu1pr(99903)},,"Listado de Promociones.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&tests",{|| menu1pr(99904)},,"Listado de Promociones.")
   oPopUp1:AddItem( oItem)



// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Informes",oPopUp) )

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Pronosticos     ",oPopUp1,,"Pronosticos de Cobranzas.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Ctas.Decl.Impagas  ",{|| menu1pr(6013)},,"Deudores en Gestion. Cuotas Declaradas en IVA y no cobradas.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Subdiarios     ",oPopUp1,,"Subdiarios.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Altas Creditos        ",{|| menu1pr(6031)},,"Informes de creditos otorgados en un periodo.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Recibos               ",{|| menu1pr(6033)},,"Informe de Recibos emitidos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Cupones por C&omercio    ",{|| menu1pr(6052)},,"Informe de los Cupones de uno o de todos los Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Cupones C&argados        ",{|| menu1pr(6054)},,"Informe de los Cupones Cargados en un dia.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Pa&gos a Comercios       ",{|| menu1pr(6055)},,"Informe de los pagos a comercios de un periodo.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Cambios de &Domicilio    ",{|| menu1pr(6060)},,"Listados de Cambios de Domicilio.")
   oPopUp1:AddItem( oItem)
   oPopUp1:AddItem( MenuItem( MENU_SEPARATOR ) )
   oItem :=MenuItem( "&Saldos Creditos       ",{|| menu1pr(6032)},,"Informe resumen de las Cuentas Corrientes.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Saldo de Tarjetas     ",{|| menu1pr(6035)},,"Informes de Saldos de Tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Saldo de Tarjetas Leg.",{|| menu1pr(60355)},,"Informes de Saldos de Tarjetas en legales.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Saldo de MUTUOS       ",{|| menu1pr(60357)},,"Informes de Saldos de Mutuos.")
   oPopUp1:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Creditos        ",oPopUp1,,"Informes sobre Creditos.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Cancelados            ",{|| menu1pr(6034)},,"Informe de Creditos Cancelados.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Actas Canceladas      ",{|| menu1pr(60341)},,"Informe de Actas Canceladas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Actas Sin Firmar      ",{|| menu1pr(60342)},,"Informe de Actas Sin Firmar.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Actas Vencidas        ",{|| menu1pr(60343)},,"Informe de Actas Vencidas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Planilla de Mutuales  ",{|| menu1pr(6037)},,"Planilla de Mutuales.")
   oPopUp1:AddItem( oItem)
//   oItem :=MenuItem( "&Mutual 3 Edad (Credit)",{|| menu1pr(60371)},,"Planilla Para Presentacion de Creditos de Mutual 3 Edad.")
//   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Recibos Anulados      ",{|| menu1pr(6038)},,"Recibos Anulados.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Creditos no Cancelados",{|| menu1pr(6039)},,"Creditos No Cancelados.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Marcar Pagares Sellados",{|| menu1pr(60391)},,"Marcar Pagares Sellados.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Informe de Legales    ",{|| menu1pr(6040)},,"Creditos En Legales.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Dist.Capital Interes  ",{|| menu1pr(216) },,"Distribucion de Capital e Interes.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Sellados de Pagares   ",{|| menu1pr(216999) },,"Sellados de Pagares.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Creditos en Incobrab. ",{|| menu1pr(100002) },,"Creditos en Incobrable.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Creditos que no operan",{|| menu1pr(100003)},,"Creditos que no operan.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Creditos RM           ",{|| menu1pr(100004)},,"Creditos RM.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Control de Ant Clientes ",{|| menu1pr(100005)},,"Control de Ant. a Clientes.")
   oPopUp1:AddItem( oItem)


oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Tarjetas/Cup.   ",oPopUp1,,"Informe de Tarjetas de Creditos y Cupones.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Proyeccion de Deuda     ",{|| menu1pr(6051)},,"Proyeccion de Deudas de Tarjetas de Creditos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cupones por liquidacion ",{|| menu1pr(6053)},,"Informe de los Cupones procesados en una liquidacion.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Retenciones a Comercios ",{|| menu1pr(60551)},,"Informe de Retenciones a Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Ordenes de Pagos a Com. ",{|| menu1pr(6056)},,"Informe de las ordenes de pagos a comercios de cupones presentados en xx dia.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Or&denes de Pagos a Pagar",{|| menu1pr(6058)},,"Informe de las ordenes de pagos a comercios de cupones por fecha de pago ")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Or&denes de Pagos(Carga) ",{|| menu1pr(60581)},,"Informe de las ordenes de pagos a comercios de cupones por fecha de carga ")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Ord.Sin Abonar S/Cheques",{|| menu1pr(60582)},,"Informe de las ordenes de pagos a comercios sin abonar y sin cheques")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas Vencidas       ",{|| menu1pr(6059)},,"Informe de Tarjetas vencidas en un determinado periodo ")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Resumen Cupones x liq   ",{|| menu1pr(60511)},,"Resumen Informe de los Cupones procesados en una liquidacion.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Tarjetas     ",{|| menu1pr(60512)},,"Listado de Tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Inven.de Tarjetas Leg.",{|| menu1pr(60356)},,"Informes de Inventario de Tarjetas en legales.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas que no operan",{|| menu1pr(100001)},,"Tarjetas que no opera.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cupones > 3000        ",{|| menu1pr(2)},,"Cupones > 3000.")
   oPopUp1:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Autorizaciones  ",oPopUp1,,"Informes sobre Autorizaciones.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Creditos  ",{|| menu1pr(6041)},,"Informe de Autorizaciones de Creditos a Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas  ",{|| menu1pr(6042)},,"Informe de Autorizaciones de Tarjetas de Credito.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Debitos         ",oPopUp1,,"Informes de los debitos automaticos.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "por &Titular        ",{|| menu1pr(6062)},,"Informe de los debitos servidos a un Titular.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Bajas de Debitos   ",{|| menu1pr(6064)},,"Baja de Debitos Automaticos.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Boletin         ",oPopUp1,,"Boletin Protectivo.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Alta/Baja/Consulta   (ALT+F2) ",{|| menu1pr(5068)},K_ALT_F2,"Alta/Bajas/Consultas para boletin")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: Bo&letin               ",{|| menu1pr(113) },,"Altas, bajas y modificaciones de boletin protectivo.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Control de Cambios    ",{|| menu1pr(6071)},,"Informe de cambios efectuados al Boletin Protectivo.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Impresion             ",{|| menu1pr(6072)},,"Impresion del Boletin Protectivo.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado por motivo    ",{|| menu1pr(6073)},,"Listado de tarjetas en Bol.Protectivo.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Pagina Web            ",{|| menu1pr(6074)},,"Impresion del Boletin Protectivo en Pagina Web.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Posibles Altas y Bajas",{|| menu1pr(6075)},,"Posibles Altas y Bajas")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Control x DNI         ",{|| menu1pr(5005)},,"Control x DNI")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Legales         ",oPopUp1,,"Listado de legales.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas en legal dgi",{|| menu1pr(608711)},,"Listado de tarjetas en legales.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Creditos en legal dgi",{|| menu1pr(608721)},,"Listado de creditos en legales.")
   oPopUp1:AddItem( oItem)



oItem :=MenuItem( "&Cup.en Juicio   ",{|| menu1pr(60822) },,"Total de Cupones Presentados entre dos fechas.")
oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&IVA Ventas      ",oPopUp1,,"IVA Ventas.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Creditos Cart.Activa ",{|| menu1pr(60831)},,"Iva ventas de creditos Cartera Activa.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Creditos C.Act.Deta. ",{|| menu1pr(60331)},,"Informe de Recibos emitidos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Legales (Cred.y F.C.)",{|| menu1pr(60832)},,"Iva ventas de legales (creditos y FACIL Card).")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Legales (Detallado)  ",{|| menu1pr(60833)},,"Iva ventas de legales (creditos y FACIL Card).")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cupones Financiacion ",{|| menu1pr(60834)},,"Iva ventas de cupones con financiacion propia.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Resumenes Facil Card ",{|| menu1pr(60841) },,"Resumenes Facil Card.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "O&rd. de Pagos (IVA)  ",{|| menu1pr(6057)},,"Informe del iva de las ordenes de pagos a comercios de cupones por fecha de pago ")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Alquileres (IVA)     ",{|| menu1pr(60571)},,"Informe del iva de los alquileres")
   oPopUp1:AddItem( oItem)
   /*
   oItem :=MenuItem( "&Cuotas Adelantadas   ",{|| menu1pr(60835)},,"Iva ventas de cuotas adelantadas.")
   oPopUp1:AddItem( oItem)
   */
oItem :=MenuItem( "&Sellados            ",{|| menu1pr(6084) },,"Sellados.")
oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "Tar&jetas Mora       ",oPopUp1,,"Tarjetas en mora.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas Cart.Activa ",{|| menu1pr(60851)},,"Tarjetas en Mora (Cartera Activa).")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas en Legales  ",{|| menu1pr(60852)},,"Tarjetas en Mora (Legales).")
   oPopUp1:AddItem( oItem)
oItem :=MenuItem( "Creditos &Mora       ",{|| menu1pr(6086) },,"Creditos en mora.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Cred.x &Empresas     ",{|| menu1pr(60861) },,"Creditos por empresa sin pagos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Cred.x &Emp.x Per    ",{|| menu1pr(60862) },,"Creditos por empresa x Periodo.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Liq.Cobrador        ",{|| menu1pr(6087) },,"Liquidacion a Cobradores.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Lis.Emp.Publicos    ",{|| menu1pr(6088) },,"Listado de Empleados Publicos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Conf.Pendientes     ",{|| menu1pr(6089) },,"Confirmaciones Pendientes de Otorgamiento del Credito.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Creditos Pendientes ",{|| menu1pr(60891) },,"Confirmaciones Pendientes de Otorgamiento del Credito.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Vto Contr.Trab. ",{|| menu1pr(6090) },,"Listado de Vencimientos de Contratos de Trabajo.")
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Debitos",oPopUp) )
//oItem :=MenuItem( "&Carga de Family  ",{|| menu1pr(702) },,"Carga de los debitos automaticos.")
//oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Liquidacion      ",oPopUp1,,"Liquidacion mensual de los debitos automaticos.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Baja de liquidacion",{|| menu1pr(7022)},,"Baja de Liquidacion mensual de debitos automaticos.")
   oPopUp1:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Otros",oPopUp) )
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Mensajes              ",oPopUp1,,"Menu de Mensajes.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "Abm de: &Mensajes  (F5)",{|| menu1pr(801)},K_F5,"Altas, bajas y modificaciones de mensajes de clientes.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Mensajes para abogados",{|| menu1pr(80111)},,"mensajes de clientes para abogados.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Notas para mensajes",{|| menu1pr(801111)},,"notas para mensajes.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Promesas de Pago (Alt+F5)",{|| menu1pr(8011)},,"Promesas de Pago.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Mensajes   ",{|| menu1pr(802)},,"Listado de Mensajes.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Promesas   ",{|| menu1pr(803)},,"Listado de Promesas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Borrar Mensajes       ",{|| menu1pr(805)},,"Baja de Mensajes.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Entrega de Pagares    ",{|| menu1pr(8051)},,"Entrega de Pagares.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Destruccion de Pagares",{|| menu1pr(8052)},,"Destruccion de Pagares.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anula Destruccion     ",{|| menu1pr(8053)},,"Anula Destruccion de Pagares.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Movimientos de Caja   ",oPopUp1,,"Movimientos de Caja.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Carga de Ingr./Egr.   ",{|| menu1pr(826) },,"Carga de Ingr./Egr. Varios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Canje de Valores      ",{|| menu1pr(8261) },,"Canje de Valores")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Pases entre Cajas     ",{|| menu1pr(8262) },,"Pases entre Cajas")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Carga de Vales        ",{|| menu1pr(8264) },,"Carga de Vales")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Confirmacion de Vales ",{|| menu1pr(8265) },,"Confirmacion de Vales")
   oPopUp1:AddItem( oItem)
//   oItem :=MenuItem( "&Diferencia Moneda Ext.",{|| menu1pr(828) },,"Carga de Diferencia Moneda Extranjera.")
//   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Conf.Ord.Pago         ",{|| menu1pr(832) },,"Conf.Ord.Pago.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Conf.Debitos          ",{|| menu1pr(843) },,"Confirmacion de Debitos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Ord.Pago Gastos       ",{|| menu1pr(831) },,"Carga de Ordenes de Pago de Gastos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Ord.Pago Gastos Jud.  ",{|| menu1pr(834) },,"Carga de Ordenes de Pago de Gastos Judiciales.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Ord.Pago Gastos Jud. de Cheques  ",{|| menu1pr(8341) },,"Carga de Ordenes de Pago de Gastos Judiciales de Cheques.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Ord.Pago Cambio Ch.Pr.",{|| menu1pr(846) },,"Carga de Ordenes de Pago de Cambio de Ch.Prop.")
   oPopUp1:AddItem( oItem)
   oPopUp1:AddItem( MenuItem( MENU_SEPARATOR ) )
   oItem :=MenuItem( "Abm de: &Proveedores       " ,{|| menu1pr(10001) },,"Altas, bajas y modificaciones de Proveedores.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Compras                   " ,{|| menu1pr(10002)  },,"Facturas de Compras." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Pagos en Cta.Cte          " ,{|| menu1pr(10003)  },,"Pagos en Cta.Cte." )
   oPopUp1:AddItem( oItem)
   oPopUp1:AddItem( MenuItem( MENU_SEPARATOR ) )
   oItem :=MenuItem( "&Comisiones Cobro Express  " ,{|| menu1pr(10020)  },,"Comisiones Cobro Express." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cobro Comisiones Cob.Exp. " ,{|| menu1pr(10021)  },,"Cobro de Comisiones Cobro Express." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cta Cte Cob.Exp. " ,{|| menu1pr(10022)  },,"Cta Cte Cobro Express." )
   oPopUp1:AddItem( oItem)
   /*
   oPopUp1:AddItem( MenuItem( MENU_SEPARATOR ) )
   oItem :=MenuItem( "&Cobro de Alquileres       " ,{|| menu1pr(10010)  },,"Cobros de Alquileres." )
   oPopUp1:AddItem( oItem)
   */
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Anulacion y Modificaciones de Caja",oPopUp1,,"Anulacion y Modificaciones de Movimientos de Caja.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Anulacion de O.Pago   ",{|| menu1pr(842) },,"Anulacion de Orden de Pago.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anulacion Mov.Varios  ",{|| menu1pr(853) },,"Anulacion de Movimientos Varios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Modifica Tira O.Pago  ",{|| menu1pr(8531)},,"Modifica tira de Orden de Pago.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Modifica Imputa O.Pago",{|| menu1pr(85311)},,"Modifica Imputacion de Orden de Pago.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anulacion de Compras      " ,{|| menu1pr(10004)  },,"Anulacion de Compras." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Modificacion de NºFactura " ,{|| menu1pr(100041) },,"Modificacion de Numero de Facturas." )
   oPopUp1:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Informes de Caja      ",oPopUp1,,"Informes de Caja.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Movimientos Varios    ",{|| menu1pr(830) },,"Informe de Movimientos Varios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Ingresos/Egresos      ",{|| menu1pr(10009) },,"Informe de Ingresos/Egresos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Detalle de Gastos     ",{|| menu1pr(837) },,"Detalle de Gastos Varios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Detalle de Ingresos   ",{|| menu1pr(838) },,"Detalle de Ingresos Varios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Detalle de Egresos    ",{|| menu1pr(839) },,"Detalle de Egresos Varios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Detalle de Debitos    ",{|| menu1pr(845) },,"Detalle de Debitos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&O.Pago sin confirmar ",{|| menu1pr(844) },,"O.Pago sin confirmar,")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Compras en Cta.Cte.  " ,{|| menu1pr(10005)  },,"Saldos de Compras en Cta.Cte." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cta.Cte. de Proveed. " ,{|| menu1pr(10008)  },,"Cuenta Corriente de Proveedores." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Resumen Cta.Cte. Prov" ,{|| menu1pr(10011)  },,"Cuenta Corriente de Proveedores." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Libro IVA Compras    " ,{|| menu1pr(10006)  },,"Libro IVA Compras" )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Reimpresion de O.P.  " ,{|| menu1pr(10007)  },,"Reimpresion de O.P." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Reimprime Pase        ",{|| menu1pr(8263)},,"Reimprime Pase.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Reimprime Tiras       ",{|| menu1pr(82631)},,"Reimprime Tiras.")
   oPopUp1:AddItem( oItem)
//if file("/mnt/pd/sistema/cheq_ter.dbf")
   oPopUp1:= popup()
   oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
   oItem :=MenuItem( "&Cheques de Terceros ",oPopUp1,,"Cheques de Terceros.")
   oPopUp:AddItem( oItem)
      oItem :=MenuItem( "&Ord.Pago Op.A3        ",{|| menu1pr(829) },,"Carga de Ordenes de Pago de Operaciones A3.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Ord.Pago Dev.Fondo Gar",{|| menu1pr(8291) },,"Carga de Ordenes de Pago de Devoluciones de Fondos de Garantia.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Cheques Devueltos     ",{|| menu1pr(833) },,"Carga de Cheques devueltos.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Egreso Ch.Terceros.   ",{|| menu1pr(835) },,"Carga de Egresos de Cheques de Terceros.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Modif.Egreso Ch.Ter.  ",{|| menu1pr(836) },,"Modificacion de Carga de Egresos de Cheques de Terceros.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Informe de Ch.Terc.   ",{|| menu1pr(841) },,"Informe de Cheques de Terceros.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Informe Plazos Fijos  ",{|| menu1pr(8412) },,"Informe de Plazos Fijos.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Plazos Fijos            ",{|| menu1pr(6065)},,"Informe de Plazos Fijos.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Recibo de Ch.Terc.    ",{|| menu1pr(847) },,"Informe de Cheques de Terceros.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Cambio Estado Ch.Terc.",{|| menu1pr(8471) },,"Cambio Estado de Cheques de Terceros.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Vencimientos          ",{|| menu1pr(848) },,"Cambio de Vencimientos de Cheq.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Consulta Ch.Terceros  ",{|| menu1pr(849) },,"Consulta de Cheques de Terceros")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Auditoria Ch.Terceros ",{|| menu1pr(8492) },,"Auditoria de Cheques de Terceros")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Cuenta Corriente Clientes Ch",{|| menu1pr(8493) },,"Cuenta Corriente Clientes de Cheques de Terceros")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Buscar Facturas       ",{|| menu1pr(82632)},,"Buscar Facturas de Ventas")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Agenda de Cheques de Terceros",{|| menu1pr(84999)},,"Agenda de Cheques de Terceros")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Anulacion Pago A Cta Ch.Terc.",{|| menu1pr(849999)},,"Anulacion de Pagos a Cuenta de Cheques de Terceros")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Actualiza Datos Cliente Ch.T.",{|| menu1pr(8499999)},,"Actualiza Datos de clientes  de Cheques de Terceros")
      oPopUp1:AddItem( oItem)
   oPopUp1:= popup()
   oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
   oItem :=MenuItem( "&Banco ",oPopUp1,,"Bancos.")
   oPopUp:AddItem( oItem)
      oItem :=MenuItem( "&Depos/Extr. Efect. ",{|| menu1pr(827) },,"Carga de Depositos/Extracciones en Efectivo.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Carga Plazo Fijo   ",{|| menu1pr(905) },,"Carga de Plazos Fijos.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Cobranza Plazo Fijo",{|| menu1pr(906) },,"Cobranza de Plazos Fijos.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Cheques por Cred.  ",{|| menu1pr(904) },,"Cheques por Creditos.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Debitos y Creditos ",{|| menu1pr(901) },,"Carga de Debitos y Creditos.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Cta.Cte. Bancaria  ",{|| menu1pr(902) },,"Informe de Cuenta Corriente Bancaria.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Conciliacion Banc. ",{|| menu1pr(903) },,"Conciliacion de Cuenta Corriente Bancaria.")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Consulta Ch.Propios   ",{|| menu1pr(8491) },,"Consulta de Cheques de Propios")
      oPopUp1:AddItem( oItem)
      oPopUp1:AddItem( MenuItem( MENU_SEPARATOR ) )
      oItem :=MenuItem( "&Deposito Cobro Express",{|| menu1pr(84911) },,"Deposito Cobro Express")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Listar Dep.Cob.Express",{|| menu1pr(84912) },,"Listar Deposito Cobro Express")
      oPopUp1:AddItem( oItem)
      oPopUp1:AddItem( MenuItem( MENU_SEPARATOR ) )
      oItem :=MenuItem( "&Anul./Modif Deb/Cred Bco " ,{|| menu1pr(99910) },,"Anulacion Modificacion debitos/creditos banco. Modif. Cuenta Bancaria" )
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Modificacion Ch.Propios",{|| menu1pr(84910) },,"Modificacion de Cheques de Propios. Modif. Cuenta Bancaria")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Modificacion Dep y Extr",{|| menu1pr(849101) },,"Modificacion de Depositos y Extraxiones. Modif. Cuenta Bancaria")
      oPopUp1:AddItem( oItem)
//endif      
oItem :=MenuItem( "&Ver Firma             ",{|| menu1pr(804) },,"Ver firmas.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Ver Fotos             ",{|| menu1pr(8049) },,"Ver fotos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Cambio Tasa BCRA      ",{|| menu1pr(8041) },,"Cambio Tasa BCRA.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Cambio de Venc.Cred.  ",{|| menu1pr(806) },,"Cambio de Vencimientos de creditos")
oPopUp:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Cobrador              ",oPopUp1,,"Menu de Cobrador.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Carga de Cobrador     ",{|| menu1pr(812) },,"Carga de Clientes al Cobrador.")
   oPopUp1:AddItem( oItem)
//   oItem :=MenuItem( "&Carga de Gar.Cob.     ",{|| menu1pr(8121) },,"Carga de Garantias al Cobrador.")
//   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Carga de Info.Cob.    ",{|| menu1pr(8122) },,"Carga de Informes del Cobrador.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado              ",{|| menu1pr(60878)},,"Listado de Clientes en Cobrador")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Imprime Formulario    ",{|| menu1pr(8123) },,"Imprime Formulario Cobrador.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Mantenimiento Cobrador",{|| menu1pr(8124) },,"Mantenimiento de cobrador.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Control de Cobrador",{|| menu1pr(81241) },,"Control de cobrador.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Reloj                 ",oPopUp1,,"Menu de Control del Reloj.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Ctrl. de Reloj        ",{|| menu1pr(814)},,"Ctrl del Reloj.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Horas menusales       ",{|| menu1pr(815)},,"Ctrl de Horas mensuales.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Borrar Reloj          ",{|| menu1pr(8151)},,"Borrar Reloj.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Arregla Reloj         ",{|| menu1pr(8152)},,"Arregla Reloj.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Bases de Datos        ",oPopUp1,,"Bases de Datos.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Base Datos ",{|| menu1pr(816)},,"Listado de base de datos")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Clientes sin Fec.Nac. ",{|| menu1pr(817)},,"Clientes sin fecha de nacimiento")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Cumpleaños ",{|| menu1pr(813)},,"Listado de Cumpleaños.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&ABM Tipos de Listas   ",{|| menu1pr(820)},,"Alta, Baja y Modificaciones de Tipos de Listas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listas de Clientes    ",{|| menu1pr(818)},,"Carga Listas de Clientes.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listados de Listas Cl ",{|| menu1pr(819)},,"Listados y Sobres de Listas de Clientes.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Mujeres Casadas       ",{|| menu1pr(8191)},,"Listados de Mujeres Casadas.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
//oItem :=MenuItem( "&Premios               ",oPopUp1,,"Premios.")
//oPopUp:AddItem( oItem)
//   if myDate()<=FinPuntos
//      oItem :=MenuItem( "&Pedido de Premios ",{|| menu1pr(821)},,"Pedido de Premios.")
//      oPopUp1:AddItem( oItem)
//   endif
//   oItem :=MenuItem( "&Entrega de Premios",{|| menu1pr(8211)},,"Entrega de Premios.")
//   oPopUp1:AddItem( oItem)
//   oItem :=MenuItem( "&Premios sin Entergar",{|| menu1pr(8212)},,"Listado de Premios sin entregar.")
//   oPopUp1:AddItem( oItem)
//oItem :=MenuItem( "&Carga Inicial de Tarj.",{|| menu1pr(822) },,"Carga Inicial de Tarjetas.")
//oPopUp:AddItem( oItem) //deshabilitada por terminar con la carga
if upper(alltrim(lnetname()))$"^:1.0^:10.0^:15.0^"
   oItem :=MenuItem( "&Cambio de clave.",{|| menu1pr(823) },,"Cambio de Clave.")
   oPopUp:AddItem( oItem)
endif
//oItem :=MenuItem( "&Venta de Monopatin.",{|| menu1pr(850) },,"Ventas de MonoPatin CONTADO.")
//oPopUp:AddItem( oItem)
//oItem :=MenuItem( "&Anulacion Vta MP.",{|| menu1pr(851) },,"Anulacion Ventas de MonoPatin CONTADO.")
//oPopUp:AddItem( oItem)
//oItem :=MenuItem( "&Ver Stock de MP.",{|| menu1pr(852) },,"Ver Stock de MonoPatines.")
//oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Seguro de Vida ",oPopUp1,,"Seguro de Vida.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Consulta Seguro de Vida      ",{|| menu1pr(85211) },,"Consulta Seguro de Vida.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cambia Estado Seguro de Vida ",{|| menu1pr(8521) },,"Cambia estado Seguro de Vida.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Seguro de Vida ",{|| menu1pr(85212) },,"Listado de Seguro de Vida.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Carga de Persona Fallecida ",{|| menu1pr(85213) },,"Carga de Persona Fallecida.")
   oPopUp1:AddItem( oItem)
//   oItem :=MenuItem( "&Listado de Seguro de Vida2 ",{|| menu1pr(85214) },,"Listado de Seguro de Vida.")
//   oPopUp1:AddItem( oItem)
   //oItem :=MenuItem( "&Carta Seguro de Vida ",{|| menu1pr(8522) },,"Carta Seguro de Vida.")
   //oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Incentivos            ",oPopUp1,,"Incentivos.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Comisiones                ",{|| menu1pr(9991) },,"Control Comisiones")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Autoriza Cred.            ",{|| menu1pr(9992) },,"Autorizaciones de Creditos")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tabla de Porc.            ",{|| menu1pr(9994) },,"Tabla de Porcentajes")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarj.Entregadas Promotoras",{|| menu1pr(9995) },,"Tarjetas Entregadas por Promotoras")
   oPopUp1:AddItem( oItem)

oItem :=MenuItem( "&Control de Celulares",{|| menu1pr(8888) },,"Control de Celulares.")
oPopUp:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Mantenimiento         ",oPopUp1,,"Mantenimiento.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Puertos de Impresoras ",{|| menu1pr(998) },,"")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Requerimientos.",{|| menu1pr(854) },,"Cargar Requerimientos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Pendientes.    ",{|| menu1pr(855) },,"Consulta de Pendientes.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Confirmacion   ",{|| menu1pr(856) },,"Confirmacion de Trabajos Realizados.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Test boletin   ",{|| menu1pr(990) },,"test de boletin")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Control EJ     ",{|| menu1pr(9990) },,"Control EJ")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&test pt        ",{|| menu1pr(992) },,"")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Enviar SMS ",{|| menu1pr(5006) },,"Enviar SMS")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&pruebas rodrigo no usar ",{|| menu1pr(1) },,"")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&BCRA                  ",oPopUp1,,"Mantenimiento.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Para Regimen de Transparencias ",{|| menu1pr(5001) },,"presentar antes del 5 dia habil del mes")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Financiamiento de tarjetas de credito",{|| menu1pr(5002) },,"presentar antes del 20 por internet")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Sistema de Deudores   ",{|| menu1pr(5003) },,"Para el armado del cd")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cupones > 3000        ",{|| menu1pr(2)},,"Cupones > 3000. para Afip")
   oPopUp1:AddItem( oItem)

oItem :=MenuItem( "&Arqueo de caja parcial ",{|| menu1pr(5004) },,"Arqueo de Caja Parcial")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Listado de procesos    ",{|| menu1pr(5007) },,"Listado de procesos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Carga de Persona Fallecida ",{|| menu1pr(852131) },,"Carga de Persona Fallecida.")
oPopUp:AddItem( oItem)

   return ( oTopBar)

function AMENU_Create()
local oTopBar, oPopUp, oPopUp1, oItem

oTopBar := TopBar( 0, 0, 78)
oTopBar:ColorSpec :="b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"

oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Informes",oPopUp) )

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
if file("/mnt/game/cajaper.dbf")
oItem :=MenuItem( "&Pronosticos     ",oPopUp1,,"Pronosticos de Cobranzas.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "Pronostico &Total   ",{|| menu1pr(6011)},,"Pronosticos de Cobranzas de todos los codigos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Pronostico &Parcial ",{|| menu1pr(6012)},,"Pronosticos de Cobranzas de un codigo.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Flujo de Fondos    ",{|| menu1pr(6014)},,"Flujo de Fondos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Flujo de Fondos Det",{|| menu1pr(6015)},,"Flujo de Fondos Detallado.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Control de Marketing",{|| menu1pr(6016)},,"Control de Marketing.")
   oPopUp1:AddItem( oItem)

oItem :=MenuItem( "&Operaciones     ",{|| menu1pr(6081) },,"Emision de la Planilla de Resumen Diario de Operaciones.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Oper.Tarjetas   ",{|| menu1pr(60811) },,"Emision de la Planilla de Resumen Diario de Operaciones. Tarjetas")
oPopUp:AddItem( oItem)
endif 

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Informes de Caja      ",oPopUp1,,"Informes de Caja.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Control de Caja      ",{|| menu1pr(840) },,"Control de Caja.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Planilla Acumulada   ",{|| menu1pr(6014)},,"Planilla Acumulada.")
   oPopUp1:AddItem( oItem)
oItem :=MenuItem( "&Salida    (F10)   ",{|| .t. },K_F10,"Fin del trabajo.",999)
oPopUp:AddItem( oItem)

   return ( oTopBar)

Function DispKey()
Local aKey:= {{'F2' ,'DNI'     },;
              {'F3' ,'Autoriz.'},;
              {'F4' ,'Presup.' },;
              {'F5' ,'Mensaj.' },;
              {'F6' ,'Cred.'   },;
              {'F7' ,'Cupones' },;
              {'F8' ,'Cobros'  },;
              {'F9' ,'Cob.Tar.'},;
              {'F10' ,'Salir'  }}
Local I

if __sisleg
   aKey:= {{'F2' ,'DNI'     },;
           {'F10' ,'Salir'  }}
endif

SetPos(maxRow()-1,0)
For I:= 1 to Len(aKey)
   @ row(),col() Say aKey[i,1]     Color nGetColor(5)
   @ row(),col() Say '-'+aKey[i,2]+' ' Color nGetColor(6)
EndFor
Return

Function SendMsg()
Local Scr:= SaveScreen()
Local Destino:=  Space(10)
Local Estacion:= 0
Local Mensaje:= Space(60)
Local cmd:= "",xuser:= xSt:= 0
//SetKey(K_ALT_F8,nil)
nRecu(5,5,10,70,"MENSAJES")
@ 8,6 Say "Mensaje:" Get Mensaje Picture "@!"
@ 9,6 Say "Destino:" Get Destino Picture "@!"
@10,6 Say "Estacion:" Get Estacion Picture "999"
Read
if lastkey()!=27
   if Estacion==0
      xSt:= ''
   else
      xSt:= 'STATION '+AllTrim(Str(Estacion))
   endif
   if Empty(Destino)
      xUser:= ''
   else
      xuser:= 'USER '+AllTrim(Destino)
   endif
   cmd:= AllTrim('SEND "'+AllTrim(Mensaje)+'" TO '+xuser+' '+xst)
   Error(cmd)
   SwpRunCmd(cmd,0,"","")
endif
Restore Screen From Scr
//SetKey(K_ALT_F8,{|| SendMsg()})
Return

Function EmpDat(dato)
do case
case Upper(dato)=="EMPRESA"
   Return "FACIL S.A."
case Upper(dato)=="DOMICILIO"
   Return "Olmos 20 2ø SS. - Cba."
case Upper(dato)=="TELEFONO"
   Return "Rotativas 421-8991"
case Upper(dato)=="CUIT"
   Return "30-69429167-4"
case Upper(dato)=="INGBR"
   Return "27003881-6"
case Upper(dato)=="AGTRET"
   Return "30002345-2"
case Upper(dato)=="WWW"
   Return "www.FacilSA.com.ar"
case Upper(dato)=="EMAIL"
   Return "info@FacilSA.com.ar"
case Upper(dato)=="COMPETENCIA"
   Return "CREDIT RAPID"
case Upper(dato)=="FECINIACT"
   Return ctod('19/04/1999')
otherwise
   Return dato
endcase


////LEGALES
function LMENU_Create()
local oTopBar, oPopUp, oPopUp1, oItem

oTopBar := TopBar( 0, 0, 78)
oTopBar:ColorSpec :="b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"

oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&1-Archivos",oPopUp) )
oItem :=MenuItem( "&A-Abm de: Motivos de Gastos   ",{|| menu1pr(116)},,"Altas, bajas y modificaciones de motivos de gastos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&B-Abm de: Abogados            ",{|| menu1pr(114)},,"Altas, bajas y modificaciones de abogados.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&C-Abm de: Accion a Seguir     ",{|| menu1pr(121)},,"Altas, bajas y modificaciones de Accion a Seguir en Legales." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&D-Abm de: Juzgados             ",{|| menu1pr(809)},,"ABM de Juzgados.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&E-Cuadro de Validacion         ",{|| menu1pr(808)},,"Cuadro de Validacion de Informes de abogado.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&F-Renuncia                     ",{|| menu1pr(8081)},,"")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&G-Parametros de Gastos Judici. ",{|| menu1pr(8082)},,"")
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&2-Varios",oPopUp) )

oItem :=MenuItem( "&A-Consultas (F2)                ",{|| menu1pr(503) },K_F2,"Consultas de documentos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&B-Consulta de Ext.Jud.          ",{|| menu1pr(5068)},,"Prep. de Ext.Judiciales")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&C-Pases de Tarjetas             ",{|| menu1pr(50611)},,"Pases de Tarjetas")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&D-Pase de Creditos              ",{|| menu1pr(5063)},,"Pase de Creditos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&E-Carga de Incobrables y Ex.Jud.",{|| menu1pr(5065)},,"Carga de Incobrables y Extrajudicial de Tarjetas")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&F-Informes de Abogado           ",{|| menu1pr(807)},,"Informes de abogado.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&G-Carga de Proy.Cob.            ",{|| menu1pr(60882)},,"Carga de Proyeccion de Cobranza")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&H-Ctas.Dep.Judiciales           ",{|| menu1pr(8111)},,"Ctas.Bancarias Para Depositos Judiciales")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&I-Carga de.Dep.Judic.           ",{|| menu1pr(8114)},,"Carga de Depositos Judiciales")
oPopUp:AddItem( oItem)
//oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&J-Gastos varios Creditos        ",{|| menu1pr(5064 )},,"Carga de Gastos Varios Creditos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&K-Gastos Inic.Juicios Creditos  ",{|| menu1pr(50642)},,"Carga de Gastos Inic.de Juicios Creditos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&L-Gastos Judiciales Creditos    ",{|| menu1pr(50643)},,"Carga de Gastos Juiciales Creditos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&M-Gastos varios Tarjetas        ",{|| menu1pr(50641)},,"Carga de Gastos Varios Tarjetas")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&N-Gastos Inic.Juicios Tarjetas  ",{|| menu1pr(50644)},,"Carga de Gastos Inic.Juicio Tarjetas")
oPopUp:AddItem( oItem)
//oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&O-Resumenes en Legales          ",{|| menu1pr(5066)},,"Impresion de Resumenes")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&P-Reactivar Tarjetas de Ex.Jud. ",{|| menu1pr(50612)},,"Reactivar Tarjetas de Ex.Judiciales")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Q-Cargar Creditos C/Embargo Dil.",{|| menu1pr(50613)},,"Cargar creditos con embargo diligenciados")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&R-Cargar Honorarios de Creditos.",{|| menu1pr(50614)},,"Cargar Honorarios de Creditos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&R-Cargar Honorarios (Eli)",{|| menu1pr(506142)},,"Cargar Honorarios de Creditos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&S-Cobranza de Creditos en Facil.",{|| menu1pr(50615)},,"Cobrar creditos de Abogado Interno en Facil S.A.")
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&3-Informes",oPopUp) )

oItem :=MenuItem( "&A-Creditos en legales  ",{|| menu1pr(60872)},,"Listado de creditos en legales.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&A-Creditos en legales Resumido",{|| menu1pr(608729)},,"Listado de creditos en legales.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&B-Tarjetas en legales  ",{|| menu1pr(60871)},,"Listado de tarjetas en legales.")
oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&C-Tarjetas en Ex.Judic.",oPopUp1,,"Listado de tarjetas en ExtraJudiciales.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&A-Listado 1",{|| menu1pr(608712)},,"Listado de tarjetas en ExtraJudiciales.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&B-Listado 2",{|| menu1pr(6087121)},,"Listado de tarjetas en ExtraJudiciales.")
   oPopUp1:AddItem( oItem)
oItem :=MenuItem( "&D-Creditos Sin gastos  ",{|| menu1pr(60879)},,"Listado de Creditos sin Gastos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&E-Tarjetas Sin gastos  ",{|| menu1pr(608791)},,"Listado de Tarjetas sin Gastos")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&F-Gastos de Creditos   ",{|| menu1pr(6036)},,"Informes de Gastos de Creditos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&G-Gastos de Tarjetas   ",{|| menu1pr(60361)},,"Informes de Gastos de Tarjetas.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&1-Gastos de Cheques    ",{|| menu1pr(60362)},,"Informes de Gastos de cheques.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&H-Listado de moratorias",{|| menu1pr(60873)},,"Listado de moratorias.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&I-Pagos de moratorias  ",{|| menu1pr(60874)},,"Listado de pagos de moratorias.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&J-Envio Cart.Moratoria ",{|| menu1pr(60875)},,"Listado de Envio de Cartas de moratorias.")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&K-Ctrl Ctas.Banc.       ",{|| menu1pr(8113)},,"Ctrl de Carga de Ctas.Banc.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&L-Listado de Prep. de Ext.Judic.",{|| menu1pr(5069)},,"Listado de Prep. de Ext.Judic.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&M-Cart.Ext.Judicial.",{|| menu1pr(608713)},,"Cartera Extrajudicial.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&N-Cart.Incobrables.",{|| menu1pr(608714)},,"Cartas a Incobrables.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&O-Ctas x Abogado  .",{|| menu1pr(608715)},,"Cuentas por abogado.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&P-Ctas x Juzgado  .",{|| menu1pr(608716)},,"Cuentas por juzgado.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Q-Saldo de Honorar.",{|| menu1pr(608717)},,"Saldo de Honorarios.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&R-Incobrables      ",{|| menu1pr(608718)},,"Incobrables")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&S-Sacados de Incob.",{|| menu1pr(608719)},,"Sacados de Incobrables")
oPopUp:AddItem( oItem)
// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&4-Inf.Abogado",oPopUp) )

oItem :=MenuItem( "&A-CARATULA ANEXO UNO    ",{|| menu1pr(861)},,"CARATULA ANEXO UNO.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&B-ANEXO UNO             ",{|| menu1pr(860)},,"ANEXO UNO.")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&C-Lista Sin Informe     ",{|| menu1pr(810)},,"Listado de creditos y/o tarjetas sin informe de Abogado.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&D-Lista de Informes     ",{|| menu1pr(811)},,"Listado de Informes de Abogado x Fecha.")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&E-Dep.Jud. Sin Pagos    ",{|| menu1pr(8112)},,"Depos.Judiciales S/Pagos")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&F-Cred.Judic.S/Pagos.   ",{|| menu1pr(60880)},,"Listado de Creditos Sin Pagos Para Pedido de Informes a Abogado")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&G-Cred.Judic.S/Pag.Mes  ",{|| menu1pr(60881)},,"Listado de Creditos sin pagos mes actual con pago mes anterior")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&H-Saldos de Ctas.Banc.  ",{|| menu1pr(60884)},,"Saldos de Cuentas Bancarias de Juicios")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&I-Comparativa de Proy.  ",{|| menu1pr(60883)},,"Comparativa de Proyeccion de Cobranza")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&J-Ctrl.Gastos Ini.Juicio",{|| menu1pr(60900)},,"Control de Gastos de Iniciacion de Juicios")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&K-Ctrl.Rend.Sal.Cta.Ban.",{|| menu1pr(81131)},,"Ctrl de Rendicion de Saldos de Ctas.Banc. x abog.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&L-Ctrl.Saldos de Abogado",{|| menu1pr(81132)},,"Ctrl de Saldos de Abogado.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&M-Estadisticas Abo.",{|| menu1pr(991) },,"Estadisticas de Abogados")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&N-Cobranzas por abogado.",{|| menu1pr(81133) },,"Cobranzas por abogado")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&O-Adriana Blanco",{|| menu1pr(608720)},,"Adriana Blanco")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&P-Requerimiento de Expedientes",{|| menu1pr(608722)},,"Requerimiento de Expedientes")
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&5-Salida",oPopUp) )

oItem :=MenuItem( "&A-Salida    (F10)   ",{|| .t. },K_F10,"Fin del trabajo.",999)
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&BUSCAR    (ALT_F8)   ",{|| .t. },K_ALT_F8,"Buscar dentro del menu.",1)
oPopUp:AddItem( oItem)

   return ( oTopBar)

