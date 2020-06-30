#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"
#include "button.ch"   // Menu definitions
#include "FiveWin.ch"

static oWnd
//#include "ord.ch"
//#include "set.ch"
//#include "ads.ch"

Procedure main(param1)
Local Op:=0
Local oInfo

local oIco, oBar, oBmp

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

////////////
_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

//browser := '/home/rodrigo/firefox/firefox '
browser := '/usr/bin/firefox '
//_mail	:= alltrim(getenv('HOME'))+'/thunderbird/thunderbird '
//_mail	:= '/usr/bin/thunderbird '
_mail	:= '/usr/local/thunderbird/thunderbird '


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

if "/S"$upper(param1)
   pRecibos:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pRecLeg:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pFacturas:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pLaser:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pContinuos:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pChorroTinta:= __laser //+upper(alltrim(lnetname()))+".PRN"
   prnDef(pLaser)
else
   pLaser:= __laser //+upper(alltrim(lnetname()))+".PRN"
   pFacturas   := GetPrn("FACTURAS") //+upper(alltrim(lnetname()))+".PRN"
   ///////////
   if upper(alltrim(lnetname()))==":10.0"
      pLaser:= "lexmark" //"/datos/sistema/spooler/"
      pFacturas:= "lexmark" //"/datos/sistema/spooler/"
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

if empty(val(getEnv("SUC")))
   Error("Estación no valida para operar","verifique!!!")
   Cls
   Return
endif
__GESUC:= allTrim(GetEnv("SUC"))
if val(__GESUC)==4
   __rpv:= .f.
   __LSUC:= "5"
   __B3:= "B5-"
   __caja:= 2
   __tira:= "/datos/sistema/tkt2.txt"
   __tira2:= "/datos/sistema/tkt.txt"
else
   __rpv:= .f.
   __LSUC:= "3"
   __B3:= "B3-"
   __caja:= 1
   __tira:= "/datos/sistema/tkt.txt"
   __tira2:= "/datos/sistema/tkt2.txt"
endif

If "/I"$Upper(param1)
  nIndices()
Endif
Close Data

   DEFINE ICON oIco FILE "..\icons\fax.ico"

   DEFINE WINDOW oWnd FROM 1, 1 TO 22, 75 ;
      TITLE "FiveWin sample" ;
      MENU  BuildMenu() ;
      COLOR "B/W" ;
      ICON oIco

   DEFINE BUTTONBAR oBar _3D SIZE 26, 27 OF oWnd

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\new.bmp" FLAT ;
      ACTION MsgInfo( "New" ) ;
      TOOLTIP "Creates a new document"

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\open.bmp" FLAT ;
      ACTION MsgInfo( cGetFile( "*.*", "Select a document to open" ) ) ;
      TOOLTIP "Opens a document" WHEN .f.

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\floppy.bmp" FLAT ;
      ACTION MsgInfo( Time() ) TOOLTIP "Saves this document"

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\printer.bmp" FLAT ;
      ACTION MsgInfo( "Prints this document" ) TOOLTIP "Print this document" GROUP

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\prop.bmp" FLAT ;
      ACTION PrinterSetup() TOOLTIP "Setup the printer"

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\HelpInd.bmp" FLAT ;
      ACTION MsgInfo( Version() ) TOOLTIP "A multiple lines" + ;
      Chr( 13 ) + Chr( 10 ) + "tooltip!" GROUP

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\Help.bmp" FLAT ;
      ACTION MsgInfo( "fivewin power!" ) TOOLTIP "fivewin power!"

   DEFINE BUTTON OF oBar FILENAME "..\bitmaps\16x16\Exit.bmp" FLAT ;
      ACTION oWnd:End() TOOLTIP "Exit this app" GROUP

   DEFINE MESSAGE OF oWnd ;
      PROMPT FWVERSION + " " + FWCOPYRIGHT ;
      NOINSET CENTERED KEYBOARD DATE CLOCK

   DEFINE BITMAP oBmp FILENAME "..\bitmaps\fiveback.bmp"

   oWnd:bPainted = { | hDC | BmpTiled( hDC, oWnd, oBmp ) }

   ACTIVATE WINDOW oWnd ;
      VALID MsgYesNo( "Do you want to quit ?" )

return nil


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

//----------------------------------------------------------------------------//

function BuildMenu()

   local oMenu

   return MENU_Create()

   MENU oMenu
      MENUITEM "Information"
      MENU
         MENUITEM "&About..." ;
            ACTION MsgInfo( FWDESCRIPTION ) ;
            FILENAME "..\bitmaps\16x16\info.bmp"
         SEPARATOR
         MENUITEM "&End..."  ;
            ACTION oWnd:End() FILENAME "..\bitmaps\16x16\exit.bmp"

      ENDMENU

      MENUITEM "&Clients"
      MENU
         MENUITEM "&New..." ;
            ACTION ( MsgStop( "New Clients" ),;
                     oWnd:Say( 5, 5, "New Clients...", "GR+/G" ) ) ;
            FILENAME "..\bitmaps\16x16\faces.bmp"

         MENUITEM "&Modify..."  ACTION MsgInfo( "Modif. Clients" ) ;
            FILENAME "..\bitmaps\edit.bmp"

         MENUITEM "&Delete..."  ACTION MsgAlert( "Del Clients" ) ;
            FILENAME "..\bitmaps\16x16\delete.bmp"

         SEPARATOR

         MENUITEM "&Browse..."  ACTION MsgInfo( "Browse Clients" ) ;
            FILENAME "..\bitmaps\16x16\browse.bmp"

      ENDMENU

      MENUITEM "&Utilities"
      MENU
         MENUITEM "&Calculator..." ACTION WinExec( "Calc" ) ;
            FILENAME "..\bitmaps\16x16\calc.bmp"

         MENUITEM "&Internet..." ;
            ACTION WinExec( "start iexplore www.fivetech.com", 0 ) ;
            FILENAME "..\bitmaps\16x16\explorer.bmp"
      ENDMENU
   ENDMENU

return oMenu

function MENU_Create()
local oMenu
MENU oMenu
   MENUITEM "Archivos"
   MENU
      MENUITEM "Abm de: Tarjetas de Credito "
      MENU
         MENUITEM "Solicitud/Renovacion   " ACTION menu1pr(1091)
         MENUITEM "Recepcion de Plasticos " ACTION menu1pr(10914)
         MENUITEM "Anular solicitud       " ACTION menu1pr(10912)
         MENUITEM "Control de  Solicitud  " ACTION menu1pr(10911)
         MENUITEM "Carga de Limites       " ACTION menu1pr(10913)
         MENUITEM "Altas                  " ACTION menu1pr(1083)
         MENUITEM "Altas Provisorias      " ACTION menu1pr(10831)
         MENUITEM "Modificaciones         " ACTION menu1pr(1082)
         MENUITEM "Recibe Resumen de Cta  " ACTION menu1pr(10821)
         MENUITEM "Gtos Emision Resumen   " ACTION menu1pr(10822)
         MENUITEM "Recibo de Tarjeta      " ACTION menu1pr(1094)
         MENUITEM "Consulta               " ACTION menu1pr(1081)
         MENUITEM "Disco Tarjetas         " ACTION menu1pr(1087)
         MENUITEM "Bloquear pedido Tarjetas" ACTION menu1pr(10872)
         MENUITEM "Listado Disco Tarjetas " ACTION menu1pr(10871)
         MENUITEM "Cambio Nº de Solicitud " ACTION menu1pr(1092)
         MENUITEM "Repedido de Plastico   " ACTION menu1pr(1097)
         MENUITEM "Anula Pedido de Plast. " ACTION menu1pr(10971)
         MENUITEM "Autoriza Ped. de Plast." ACTION menu1pr(10972)
         MENUITEM "Listado para Reparto   " ACTION menu1pr(1093)
         MENUITEM "Cartas de Recep.no env." ACTION menu1pr(1095)
         MENUITEM "Listado de Cartas ...  " ACTION menu1pr(1096)
      ENDMENU
      MENUITEM "Controles Tarjetas de Crédito   "
      MENU
         MENUITEM "Sin Limites Cargados   " ACTION menu1pr(1090)
         MENUITEM "Tarjetas sin Activar   " ACTION menu1pr(1098)
         MENUITEM "Soliciutdes sin Activar" ACTION menu1pr(1099)
         MENUITEM "Tarjetas Activadas     " ACTION menu1pr(1100)
         MENUITEM "Control Tarjeta Nuevas " ACTION menu1pr(1088)
         MENUITEM "Cambios                " ACTION menu1pr(1085)
         MENUITEM "Control Mov.Tarjetas   " ACTION menu1pr(1101)
         MENUITEM "Act. de Tarjeta S/Pagos" ACTION menu1pr(1102)
         MENUITEM "Solicitudes Pendientes " ACTION menu1pr(1103)
         MENUITEM "Tarjetas S/Gtos de Res." ACTION menu1pr(1104)
         MENUITEM "Solicitudes            " ACTION menu1pr(1105)
         MENUITEM "Tarjetas en transito   " ACTION menu1pr(10963)
         MENUITEM "Tarjetas sin grabar WAB" ACTION menu1pr(10964)
         MENUITEM "Tarjetas Reactivadas   " ACTION menu1pr(59991)
         MENUITEM "Tarjetas Sin Comp.Fut. " ACTION menu1pr(59992)
         MENUITEM "Control Tarjetas en Trans" ACTION menu1pr(59993)
         MENUITEM "Entrega de Tarjetas    " ACTION menu1pr(10961)
         MENUITEM "Devolucion de Tarjetas " ACTION menu1pr(10962)
      ENDMENU
      MENUITEM "Planes Tarjetas de Crédito   "
      MENU
         MENUITEM "Planes Especiales      " ACTION menu1pr(1089)
         MENUITEM "Plan  General          " ACTION menu1pr(10891)
      ENDMENU
      MENUITEM "Abm de: Varios                "
      MENU
         MENUITEM "Abm de: Cobradores            " ACTION menu1pr(115)
         MENUITEM "Abm de: Motivos Tarjetas      " ACTION menu1pr(109)
         MENUITEM "Abm de: Feriados              " ACTION menu1pr(110)
         MENUITEM "Abm de: Servicios (Deb.Autom.)" ACTION menu1pr(112)
         MENUITEM "Abm de: Cajas                 " ACTION menu1pr(105)
         MENUITEM "Abm de: Estados               " ACTION menu1pr(106)
         MENUITEM "Abm de: Rechazos de Cartas    " ACTION menu1pr(117)
         MENUITEM "Abm de: Tipos de Cartas       " ACTION menu1pr(118)
         MENUITEM "Abm de: Tipos de Gastos       " ACTION menu1pr(119)
         MENUITEM "Abm de: Carpetas              " ACTION menu1pr(1191)
         MENUITEM "Abm de: Clientes"  ACTION menu1pr(101)
         MENUITEM "Abm de: Barrios               " ACTION menu1pr(102)
         MENUITEM "Abm de: Localidades           " ACTION menu1pr(1022)
         MENUITEM "Abm de: Zonas                 " ACTION menu1pr(1021)
         MENUITEM "Abm de: Comercios             " ACTION menu1pr(103)
         MENUITEM "Abm de: Tipos de Comercio     " ACTION menu1pr(1031)
         MENUITEM "Abm de: Códigos de Operación  " ACTION menu1pr(107)
         MENUITEM "Abm de: Empresas              " ACTION menu1pr(104)
         MENUITEM "Abm de: Rubros                " ACTION menu1pr(1041)
         MENUITEM "Abm de: Circulares            " ACTION menu1pr(120)
         MENUITEM "Abm Tipo de Unidades " ACTION menu1pr(9971)
         MENUITEM "Consulta de Comercios BC      " ACTION menu1pr(1032)
      ENDMENU
   ENDMENU
   MENUITEM "Creditos"
   MENU
      MENUITEM "Carga (F6)              " ACTION menu1pr(201)
      MENUITEM "Recibos (F8)            " ACTION menu1pr(202)
      MENUITEM "Cuenta Corriente        " ACTION menu1pr(203)
      MENUITEM "Acta de Cancelacion     " ACTION menu1pr(2032)
      MENUITEM "Recibo de Act.Monetaria " ACTION menu1pr(2033)
      MENUITEM "Recibos Credito en Abog." ACTION menu1pr(2031)
      MENUITEM "Recibos Tarjeta en Abog." ACTION menu1pr(20314)
      MENUITEM "Anulacion de Comprobantes"
      MENU
         MENUITEM "Anula. Recibo Act.Monet." ACTION menu1pr(20331)
         MENUITEM "Anulacion Recibos Hono. " ACTION menu1pr(20312)
         MENUITEM "Anulación Recibos       " ACTION menu1pr(204)
         MENUITEM "Anulación Facturas      " ACTION menu1pr(205)
      ENDMENU
      MENUITEM "Modificación Clientes   " ACTION menu1pr(206)
      MENUITEM "Modificación Creditos   " ACTION menu1pr(207)
      MENUITEM "Modificación Contratos  " ACTION menu1pr(2071)
      MENUITEM "Recibo de Mutuales (Imp)" ACTION menu1pr(208)
      MENUITEM "Recibo de Abogados (Imp)" ACTION menu1pr(209)
      MENUITEM "Modifica Tira           " ACTION menu1pr(210)
      MENUITEM "Créditos Exentos        " ACTION menu1pr(211)
      MENUITEM "Mutuales Ingreso/Egreso " ACTION menu1pr(212)
      MENUITEM "Confirmacion de Datos   " ACTION menu1pr(214)
      MENUITEM "Confirmacion de InfoCome" ACTION menu1pr(2141)
      MENUITEM "Impresion de Informes   " ACTION menu1pr(2143)
      MENUITEM "Informe de Conf.de Datos" ACTION menu1pr(215)
      MENUITEM "Carga Rechazos de Creditos" ACTION menu1pr(217)
      MENUITEM "Consulta BCRA           " ACTION menu1pr(2142)
   ENDMENU
   MENUITEM "Autorizaciones"
   MENU
      MENUITEM "Carga        (F3) " ACTION menu1pr(301)
      MENUITEM "Anulacion Tarjetas" ACTION menu1pr(302)
      MENUITEM "Presupuesto  (F4) " ACTION menu1pr(303)
      MENUITEM "Presup Adelantos  " ACTION menu1pr(3031)
      MENUITEM "Ver Cambio Moneda " ACTION menu1pr(3032)
      MENUITEM "Control de Limites" ACTION menu1pr(304)
      MENUITEM "Ventas p/vendedor " ACTION menu1pr(305)
   ENDMENU
   MENUITEM "Cupones"
   MENU
      MENUITEM "Carga         (F7) " ACTION menu1pr(401)
      MENUITEM "Liquidacion        "
      MENU
         MENUITEM "Sin Limites Cargados   " ACTION menu1pr(1090)
         MENUITEM "Fechas de Cierre      " ACTION menu1pr(111)
         MENUITEM "Total de Cupones " ACTION menu1pr(60821)
         MENUITEM "Totales de Cobranzas    " ACTION menu1pr(60510)
         MENUITEM "Debitos por entrar " ACTION menu1pr(6063)
         MENUITEM "Carga de Debitos " ACTION menu1pr(701)
         MENUITEM "Gen. Liq. de Debitos" ACTION menu1pr(7021)
         MENUITEM "Debitos por Servicios" ACTION menu1pr(6061)
         MENUITEM "Control Difer. Tarjetas         " ACTION menu1pr(510)
         MENUITEM "Gastos de Resumen" ACTION menu1pr(40211)
         MENUITEM "Generación de Liquidacion" ACTION menu1pr(4021)
         MENUITEM "Total de Cupones x Cierres" ACTION menu1pr(6082)
         MENUITEM "Resúmen de Liquidacion " ACTION menu1pr(4023)
         MENUITEM "Resúmen Detallado" ACTION menu1pr(40231)
      ENDMENU
      MENUITEM "Resumenes        "
      MENU
         MENUITEM "Impresión  " ACTION menu1pr(4022)
         MENUITEM "Impres.Ind." ACTION menu1pr(4024)
         MENUITEM "Resúmen II " ACTION menu1pr(4025)
         MENUITEM "Pie Resumen" ACTION menu1pr(4026)
         MENUITEM "Sobres Res." ACTION menu1pr(4028)
         MENUITEM "Ctrl.Envios" ACTION menu1pr(4027)
         MENUITEM "Sob.Sin Res" ACTION menu1pr(4029)
         MENUITEM "Vencimientos" ACTION menu1pr(40291)
         MENUITEM "Cobros        (F9) " ACTION menu1pr(403)
      ENDMENU
      MENUITEM "Cuenta Corriente   " ACTION menu1pr(404)
   ENDMENU
   MENUITEM "Comercios          "
   MENU
      MENUITEM "Orden de Pago      " ACTION menu1pr(4051)
      MENUITEM "Orden de Pago Cred." ACTION menu1pr(40511)
      MENUITEM "Anulación de Orden " ACTION menu1pr(4052)
      MENUITEM "Pagos a Comercios  " ACTION menu1pr(4053)
      MENUITEM "Resma de Cheques   " ACTION menu1pr(40533)
      MENUITEM "Cheques a Comercios" ACTION menu1pr(40531)
      MENUITEM "Cheques x Comercio " ACTION menu1pr(405313)
      MENUITEM "Reimpresion Cheques" ACTION menu1pr(405312)
      MENUITEM "Anulacion Ch. Com. " ACTION menu1pr(40532)
      MENUITEM "Cuenta Corriente   " ACTION menu1pr(4054)
      MENUITEM "Cons.Cup.x Ord.Pag." ACTION menu1pr(4055)
      MENUITEM "Reimpresión Or.Pag." ACTION menu1pr(4056)
      MENUITEM "Modif.Forma Pago   " ACTION menu1pr(4057)
      MENUITEM "Listado de Comerc. " ACTION menu1pr(4058)
      MENUITEM "diskette de Comerc." ACTION menu1pr(4059)
      MENUITEM "Creditos x Comercio" ACTION menu1pr(4060)
      MENUITEM "Modif. Cupones     " ACTION menu1pr(406)
      MENUITEM "Consulta de Cupones" ACTION menu1pr(407)
      MENUITEM "Compras sin liquidar." ACTION menu1pr(408)
      MENUITEM "Ver Fechas de Pago.  " ACTION menu1pr(4081)
   ENDMENU
   MENUITEM "Varios"
   MENU
      MENUITEM "SEVEN COMPLETO    " ACTION menu1pr(50712)
      MENUITEM "SEVEN PARCIAL            "
      MENU
         MENUITEM "Cartas de Seven Proceso  " ACTION menu1pr(50711)
         MENUITEM "Altas al seven CREDITOS  " ACTION menu1pr(5071)
         MENUITEM "Altas al seven FACIL CARD " ACTION menu1pr(5072)
         MENUITEM "Altas al seven A.J.CREDI." ACTION menu1pr(5073)
         MENUITEM "Altas al seven A.J.TARJ. " ACTION menu1pr(5074)
         MENUITEM "Listado de Altas         " ACTION menu1pr(5075)
         MENUITEM "Bajas al seven CREDITOS  " ACTION menu1pr(5076)
         MENUITEM "Bajas al seven FACIL CARD " ACTION menu1pr(5077)
         MENUITEM "Bajas al seven A.J. CRED " ACTION menu1pr(5078)
         MENUITEM "Bajas al seven A.J. FACIL " ACTION menu1pr(5079)
         MENUITEM "Listado de Bajas         " ACTION menu1pr(5080)
         MENUITEM "Disco de SEVEN           " ACTION menu1pr(5081)
         MENUITEM "Mantenimiento Altas      " ACTION menu1pr(5084)
         MENUITEM "Mantenimiento Bajas      " ACTION menu1pr(5085)
         MENUITEM "Mantenimiento Nuevo      " ACTION menu1pr(5086)
         MENUITEM "Cambios de Estado         " ACTION menu1pr(5087)
         MENUITEM "Actualizacion Base de Dato" ACTION menu1pr(50871)
         MENUITEM "Control de Archivos ......" ACTION menu1pr(50872)
         MENUITEM "Mail                      " ACTION menu1pr(50873)
      ENDMENU
      MENUITEM "Cartas de mora           "
      MENU
         MENUITEM "Impresion de Cartas Tarj/Cred  " ACTION menu1pr(5050)
         MENUITEM "Listado de Cartas Tarj/Cred    " ACTION menu1pr(50501)
         MENUITEM "Carga de Mora 1, 2 y 3         " ACTION menu1pr(5051)
         MENUITEM "Carga Morosos de FACIL          " ACTION menu1pr(5053)
         MENUITEM "Cartas de FACIL Individual      " ACTION menu1pr(5055)
         MENUITEM "Anular cartas de mora 1, 2 y 3 " ACTION menu1pr(5056)
         MENUITEM "Anular cartas de FACIL Card     " ACTION menu1pr(5057)
         MENUITEM "Carga Carta Indep. Crédito     " ACTION menu1pr(5059)
         MENUITEM "Anular cartas de Creditos Indi." ACTION menu1pr(5067)
         MENUITEM "Cartas a Empresas              " ACTION menu1pr(50671)
         MENUITEM "Estadisticas de Cartas         " ACTION menu1pr(50672)
      ENDMENU
      MENUITEM "Llamados por teleprom   "
      MENU
         MENUITEM "LLamados por creditos  " ACTION menu1pr(50901)
         MENUITEM "Grabar LLamados        " ACTION menu1pr(50902)
         MENUITEM "Listado de LLamados    " ACTION menu1pr(50903)
      ENDMENU
      MENUITEM "Cartas Varios            "
      MENU
         MENUITEM "Listado de Cartas No Recibidas " ACTION menu1pr(8242)
         MENUITEM "Listado de Cartas              " ACTION menu1pr(8249)
         MENUITEM "Listado de Cartas Efrain       " ACTION menu1pr(82493)
         MENUITEM "Listado de Cartas SerCor       " ACTION menu1pr(82492)
         MENUITEM "Curso de Cartas                " ACTION menu1pr(82491)
         MENUITEM "Cartas Devueltas.              " ACTION menu1pr(824)
         MENUITEM "Reactivar envio de Cartas.     " ACTION menu1pr(825)
         MENUITEM "Promocion dia de la madre      " ACTION menu1pr(82411)
      ENDMENU
      MENUITEM "Cambio de Moneda (F1)    " ACTION menu1pr(5030)
      MENUITEM "Indexación               " ACTION menu1pr(501)
      MENUITEM "Consultas (F2)           " ACTION menu1pr(503)
      MENUITEM "Acción Judicial          "
      MENU
         MENUITEM "Consulta de Ext.Jud.          " ACTION menu1pr(5068)
         MENUITEM "Listado de Prep. de Ext.Judic." ACTION menu1pr(5069)
      ENDMENU
      MENUITEM "Tabla de cuotas          " ACTION menu1pr(504)
      MENUITEM "Consulta Detallada" ACTION menu1pr(509)
      MENUITEM "Listado Canc.A.J.  SEVEN " ACTION menu1pr(5082)
      MENUITEM "Listado Incobr. no SEVEN " ACTION menu1pr(5083)
      MENUITEM "Control Tarjetas II      " ACTION menu1pr(511)
      MENUITEM "Créditos        "
      MENU
         MENUITEM "Cartas Invitacion a Creditos   " ACTION menu1pr(50502)
         MENUITEM "Listado de Cartas de Invitacion" ACTION menu1pr(50503)
         MENUITEM "Cartas creditos en dolares     " ACTION menu1pr(8243)
         MENUITEM "Cartas creditos hipotecarios   " ACTION menu1pr(8245)
         MENUITEM "Vivienda Unica                 " ACTION menu1pr(82451)
         MENUITEM "Listado Cartas Creditos en Dol." ACTION menu1pr(8244)
         MENUITEM "Listado Cartas Creditos Hipotecarios." ACTION menu1pr(82441)
      ENDMENU
      MENUITEM "Salida    (F10)   " ACTION .t.
      MENUITEM "BUSCAR    (ALT_F8)   " ACTION .t.
      MENUITEM "Gestion de Archivo  " ACTION menu1pr(997)
   ENDMENU
   MENUITEM "Informes"
   MENU
      MENUITEM "Pronósticos     "
      MENU
         MENUITEM "Ctas.Decl.Impagas  " ACTION menu1pr(6013)
      ENDMENU
      MENUITEM "Subdiarios     "
      MENU
         MENUITEM "Altas Créditos        " ACTION menu1pr(6031)
         MENUITEM "Recibos               " ACTION menu1pr(6033)
         MENUITEM "Cupones por Comercio    " ACTION menu1pr(6052)
         MENUITEM "Cupones Cargados        " ACTION menu1pr(6054)
         MENUITEM "Pagos a Comercios       " ACTION menu1pr(6055)
         MENUITEM "Cambios de Domicilio    " ACTION menu1pr(6060)
         MENUITEM "Plazos Fijos            " ACTION menu1pr(6065)
         MENUITEM "Saldos Créditos       " ACTION menu1pr(6032)
         MENUITEM "Saldo de Tarjetas     " ACTION menu1pr(6035)
         MENUITEM "Saldo de Tarjetas Leg." ACTION menu1pr(60355)
         MENUITEM "Saldo de MUTUOS       " ACTION menu1pr(60357)
      ENDMENU
      MENUITEM "Créditos        "
      MENU
         MENUITEM "Cancelados            " ACTION menu1pr(6034)
         MENUITEM "Actas Canceladas      " ACTION menu1pr(60341)
         MENUITEM "Actas Sin Firmar      " ACTION menu1pr(60342)
         MENUITEM "Actas Vencidas        " ACTION menu1pr(60343)
         MENUITEM "Planilla de Mutuales  " ACTION menu1pr(6037)
         MENUITEM "Recibos Anulados      " ACTION menu1pr(6038)
         MENUITEM "Creditos no Cancelados" ACTION menu1pr(6039)
         MENUITEM "Informe de Legales    " ACTION menu1pr(6040)
         MENUITEM "Dist.Capital Interes  " ACTION menu1pr(216)
         MENUITEM "Sellados de Pagares   " ACTION menu1pr(216999)
         MENUITEM "Creditos en Incobrab. " ACTION menu1pr(100002)
         MENUITEM "Creditos que no operan" ACTION menu1pr(100003)
         MENUITEM "Creditos RM           " ACTION menu1pr(100004)
         MENUITEM "Control de Ant Clientes " ACTION menu1pr(100005)
      ENDMENU
      MENUITEM "Tarjetas/Cup.   "
      MENU
         MENUITEM "Proyeccion de Deuda     " ACTION menu1pr(6051)
         MENUITEM "Cupones por liquidación " ACTION menu1pr(6053)
         MENUITEM "Retenciones a Comercios " ACTION menu1pr(60551)
         MENUITEM "Ordenes de Pagos a Com. " ACTION menu1pr(6056)
         MENUITEM "Ordenes de Pagos a Pagar" ACTION menu1pr(6058)
         MENUITEM "Ordenes de Pagos(Carga) " ACTION menu1pr(60581)
         MENUITEM "Ord.Sin Abonar S/Cheques" ACTION menu1pr(60582)
         MENUITEM "Tarjetas Vencidas       " ACTION menu1pr(6059)
         MENUITEM "Resumen Cupones x liq   " ACTION menu1pr(60511)
         MENUITEM "Listado de Tarjetas     " ACTION menu1pr(60512)
         MENUITEM "Inven.de Tarjetas Leg." ACTION menu1pr(60356)
         MENUITEM "Tarjetas que no operan" ACTION menu1pr(100001)
      ENDMENU
      MENUITEM "Autorizaciones  "
      MENU
         MENUITEM "Créditos  " ACTION menu1pr(6041)
         MENUITEM "Tarjetas  " ACTION menu1pr(6042)
      ENDMENU
      MENUITEM "Débitos         "
      MENU
         MENUITEM "por Titular        " ACTION menu1pr(6062)
         MENUITEM "Bajas de Debitos   " ACTION menu1pr(6064)
      ENDMENU
      MENUITEM "Boletín         "
      MENU
         MENUITEM "Alta/Baja/Consulta   (ALT+F2) " ACTION menu1pr(5068)
         MENUITEM "Abm de: Boletín               " ACTION menu1pr(113)
         MENUITEM "Control de Cambios    " ACTION menu1pr(6071)
         MENUITEM "Impresión             " ACTION menu1pr(6072)
         MENUITEM "Listado por motivo    " ACTION menu1pr(6073)
         MENUITEM "Pagina Web            " ACTION menu1pr(6074)
         MENUITEM "Posibles Altas y Bajas" ACTION menu1pr(6075)
      ENDMENU
      MENUITEM "Legales         "
      MENU
         MENUITEM "Tarjetas en legal dgi" ACTION menu1pr(608711)
         MENUITEM "Créditos en legal dgi" ACTION menu1pr(608721)
         MENUITEM "Cup.en Juicio   " ACTION menu1pr(60822)
      ENDMENU
      MENUITEM "IVA Ventas      "
      MENU
         MENUITEM "Creditos Cart.Activa " ACTION menu1pr(60831)
         MENUITEM "Creditos C.Act.Deta. " ACTION menu1pr(60331)
         MENUITEM "Legales (Cred.y F.C.)" ACTION menu1pr(60832)
         MENUITEM "Legales (Detallado)  " ACTION menu1pr(60833)
         MENUITEM "Cupones Financiacion " ACTION menu1pr(60834)
         MENUITEM "Resumenes Facil Card " ACTION menu1pr(60841)
         MENUITEM "Ord. de Pagos (IVA)  " ACTION menu1pr(6057)
         MENUITEM "Sellados            " ACTION menu1pr(6084)
      ENDMENU
      MENUITEM "Tarjetas Mora       "
      MENU
         MENUITEM "Tarjetas Cart.Activa " ACTION menu1pr(60851)
         MENUITEM "Tarjetas en Legales  " ACTION menu1pr(60852)
      ENDMENU
      MENUITEM "Créditos Mora       " ACTION menu1pr(6086)
      MENUITEM "Cred.x Empresas     " ACTION menu1pr(60861)
      MENUITEM "Cred.x Emp.x Per    " ACTION menu1pr(60862)
      MENUITEM "Liq.Cobrador        " ACTION menu1pr(6087)
      MENUITEM "Lis.Emp.Publicos    " ACTION menu1pr(6088)
      MENUITEM "Conf.Pendientes     " ACTION menu1pr(6089)
      MENUITEM "Creditos Pendientes " ACTION menu1pr(60891)
      MENUITEM "Vto Contr.Trab. " ACTION menu1pr(6090)
   ENDMENU
   MENUITEM "Debitos"
   MENU
      MENUITEM "Liquidación      "
      MENU
      MENUITEM "Baja de liquidación" ACTION menu1pr(7022)
      ENDMENU
   ENDMENU
   MENUITEM "Otros"
   MENU
      MENUITEM "Mensajes              "
      MENU
         MENUITEM "Abm de: Mensajes  (F5)" ACTION menu1pr(801)
         MENUITEM "Promesas de Pago (Alt+F5)" ACTION menu1pr(8011)
         MENUITEM "Listado de Mensajes   " ACTION menu1pr(802)
         MENUITEM "Listado de Promesas   " ACTION menu1pr(803)
         MENUITEM "Baja de Mensajes II   " ACTION menu1pr(805)
      ENDMENU
      MENUITEM "Movimientos de Caja   "
      MENU
         MENUITEM "Carga de Ingr./Egr.   " ACTION menu1pr(826)
         MENUITEM "Canje de Valores      " ACTION menu1pr(8261)
         MENUITEM "Pases entre Cajas     " ACTION menu1pr(8262)
         MENUITEM "Carga de Vales        " ACTION menu1pr(8264)
         MENUITEM "Confirmacion de Vales " ACTION menu1pr(8265)
         MENUITEM "Conf.Ord.Pago         " ACTION menu1pr(832)
         MENUITEM "Conf.Debitos          " ACTION menu1pr(843)
         MENUITEM "Ord.Pago Gastos       " ACTION menu1pr(831)
         MENUITEM "Ord.Pago Gastos Jud.  " ACTION menu1pr(834)
         MENUITEM "Ord.Pago Cambio Ch.Pr." ACTION menu1pr(846)
         MENUITEM "Abm de: Proveedores       "  ACTION menu1pr(10001)
         MENUITEM "Compras                   "  ACTION menu1pr(10002)
         MENUITEM "Pagos en Cta.Cte          "  ACTION menu1pr(10003)
         MENUITEM "Comisiones Cobro Express  "  ACTION menu1pr(10020)
         MENUITEM "Cobro Comisiones Cob.Exp. "  ACTION menu1pr(10021)
      ENDMENU
      MENUITEM "Anulacion y Modificaciones de Caja"
      MENU
         MENUITEM "Anulacion de O.Pago   " ACTION menu1pr(842)
         MENUITEM "Anulacion Mov.Varios  " ACTION menu1pr(853)
         MENUITEM "Modifica Tira O.Pago  " ACTION menu1pr(8531)
         MENUITEM "Modifica Imputa O.Pago" ACTION menu1pr(85311)
         MENUITEM "Anulacion de Compras      "  ACTION menu1pr(10004)
         MENUITEM "Modificacion de NºFactura "  ACTION menu1pr(100041)
      ENDMENU
      MENUITEM "Informes de Caja      "
      MENU
         MENUITEM "Movimientos Varios    " ACTION menu1pr(830)
         MENUITEM "Ingresos/Egresos      " ACTION menu1pr(10009)
         MENUITEM "Detalle de Gastos     " ACTION menu1pr(837)
         MENUITEM "Detalle de Ingresos   " ACTION menu1pr(838)
         MENUITEM "Detalle de Egresos    " ACTION menu1pr(839)
         MENUITEM "Detalle de Debitos    " ACTION menu1pr(845)
         MENUITEM "O.Pago sin confirmar " ACTION menu1pr(844)
         MENUITEM "Compras en Cta.Cte.  "  ACTION menu1pr(10005)
         MENUITEM "Cta.Cte. de Proveed. "  ACTION menu1pr(10008)
         MENUITEM "Resumen Cta.Cte. Prov"  ACTION menu1pr(10011)
         MENUITEM "Libro IVA Compras    "  ACTION menu1pr(10006)
         MENUITEM "Reimpresion de O.P.  "  ACTION menu1pr(10007)
         MENUITEM "Reimprime Pase        " ACTION menu1pr(8263)
         MENUITEM "Reimprime Tiras       " ACTION menu1pr(82631)
      ENDMENU
      MENUITEM "Cheques de Terceros "
      MENU
         MENUITEM "Ord.Pago Op.A3        " ACTION menu1pr(829)
         MENUITEM "Ord.Pago Dev.Fondo Gar" ACTION menu1pr(8291)
         MENUITEM "Cheques Devueltos     " ACTION menu1pr(833)
         MENUITEM "Egreso Ch.Terceros.   " ACTION menu1pr(835)
         MENUITEM "Modif.Egreso Ch.Ter.  " ACTION menu1pr(836)
         MENUITEM "Informe de Ch.Terc.   " ACTION menu1pr(841)
         MENUITEM "Informe Plazos Fijos  " ACTION menu1pr(8412)
         MENUITEM "Recibo de Ch.Terc.    " ACTION menu1pr(847)
         MENUITEM "Cambio Estado Ch.Terc." ACTION menu1pr(8471)
         MENUITEM "Vencimientos          " ACTION menu1pr(848)
         MENUITEM "Consulta Ch.Terceros  " ACTION menu1pr(849)
         MENUITEM "Auditoria Ch.Terceros " ACTION menu1pr(8492)
      ENDMENU
      MENUITEM "Banco "
      MENU
         MENUITEM "Depos/Extr. Efect. " ACTION menu1pr(827)
         MENUITEM "Carga Plazo Fijo   " ACTION menu1pr(905)
         MENUITEM "Cobranza Plazo Fijo" ACTION menu1pr(906)
         MENUITEM "Cheques por Cred.  " ACTION menu1pr(904)
         MENUITEM "Debitos y Creditos " ACTION menu1pr(901)
         MENUITEM "Cta.Cte. Bancaria  " ACTION menu1pr(902)
         MENUITEM "Conciliacion Banc. " ACTION menu1pr(903)
         MENUITEM "Consulta Ch.Propios   " ACTION menu1pr(8491)
         MENUITEM "Deposito Cobro Express" ACTION menu1pr(84911)
         MENUITEM "Listar Dep.Cob.Express" ACTION menu1pr(84912)
         MENUITEM "Ver Firma             " ACTION menu1pr(804)
         MENUITEM "Cambio Tasa BCRA      " ACTION menu1pr(8041)
         MENUITEM "Cambio de Venc.Cred.  " ACTION menu1pr(806)
      ENDMENU
      MENUITEM "Cobrador              "
      MENU
         MENUITEM "Carga de Cobrador     " ACTION menu1pr(812)
         MENUITEM "Carga de Info.Cob.    " ACTION menu1pr(8122)
         MENUITEM "Listado              " ACTION menu1pr(60878)
         MENUITEM "Imprime Formulario    " ACTION menu1pr(8123)
         MENUITEM "Mantenimiento Cobrador" ACTION menu1pr(8124)
      ENDMENU
      MENUITEM "Reloj                 "
      MENU
         MENUITEM "Ctrl. de Reloj        " ACTION menu1pr(814)
         MENUITEM "Horas menusales       " ACTION menu1pr(815)
         MENUITEM "Borrar Reloj          " ACTION menu1pr(8151)
         MENUITEM "Arregla Reloj         " ACTION menu1pr(8152)
      ENDMENU
      MENUITEM "Bases de Datos        "
      MENU
         MENUITEM "Listado de Base Datos " ACTION menu1pr(816)
         MENUITEM "Clientes sin Fec.Nac. " ACTION menu1pr(817)
         MENUITEM "Listado de Cumpleaños " ACTION menu1pr(813)
         MENUITEM "ABM Tipos de Listas   " ACTION menu1pr(820)
         MENUITEM "Listas de Clientes    " ACTION menu1pr(818)
         MENUITEM "Listados de Listas Cl " ACTION menu1pr(819)
         MENUITEM "Mujeres Casadas       " ACTION menu1pr(8191)
if upper(alltrim(lnetname()))$"^:1.0^:10.0^"
         MENUITEM "Cambio de clave." ACTION menu1pr(823)
endif
      ENDMENU
      MENUITEM "Seguro de Vida "
      MENU
         MENUITEM "Consulta Seguro de Vida      " ACTION menu1pr(85211)
         MENUITEM "Cambia Estado Seguro de Vida " ACTION menu1pr(8521)
         MENUITEM "Listado de Seguro de Vida " ACTION menu1pr(85212)
         MENUITEM "Carga de Persona Fallecida " ACTION menu1pr(85213)
      ENDMENU
      MENUITEM "Incentivos            "
      MENU
         MENUITEM "Comisiones                " ACTION menu1pr(9991)
         MENUITEM "Autoriza Cred.            " ACTION menu1pr(9992)
         MENUITEM "Tabla de Porc.            " ACTION menu1pr(9994)
         MENUITEM "Tarj.Entregadas Promotoras" ACTION menu1pr(9995)
         MENUITEM "Control de Celulares" ACTION menu1pr(8888)
      ENDMENU
      MENUITEM "Mantenimiento         "
      MENU
         MENUITEM "Puertos de Impresoras " ACTION menu1pr(998)
         MENUITEM "Requerimientos." ACTION menu1pr(854)
         MENUITEM "Pendientes.    " ACTION menu1pr(855)
         MENUITEM "Confirmacion   " ACTION menu1pr(856)
         MENUITEM "Test boletin   " ACTION menu1pr(990)
         MENUITEM "Control EJ     " ACTION menu1pr(9990)
         MENUITEM "test pt        " ACTION menu1pr(992)
         MENUITEM "SMS " ACTION menu1pr(1)
      ENDMENU
   ENDMENU
ENDMENU

return omenu

//----------------------------------------------------------------------------//

STATIC FUNCTION BmpTiled( hDC, oWnd, oBmp )

   local nWidth := oWnd:nWidth(), nHeight := oWnd:nHeight()
   local nRow := 0, nCol := 0, n
   local nBmpWidth  := oBmp:nWidth(),  nBmpHeight := oBmp:nHeight()

   if oBmp:hBitmap == 0
      return nil
   endif

   while nRow < nHeight
      nCol = 0
      while nCol < nWidth
         PalBmpDraw( hDC, nRow, nCol, oBmp:hBitmap )
         nCol += nBmpWidth
      end
      nRow += nBmpHeight
   end

return nil

//----------------------------------------------------------------------------//

procedure AppSys  // Alaska XBase++ requirement

return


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

function vieMENU_Create()
local oTopBar, oPopUp, oPopUp1, oItem

oTopBar := TopBar( 0, 0, 78)
oTopBar:ColorSpec :="b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"

oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Archivos",oPopUp) )
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "Abm de: &Tarjetas de Credito ",oPopUp1,,"Altas, bajas y modificaciones de Tarjetas de Crédito." )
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
   oItem :=MenuItem( "&Altas                  ",{|| menu1pr(1083)},,"Agregar Tarjetas de Crédito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Altas Provisorias      ",{|| menu1pr(10831)},,"Agregar Tarjetas de Crédito Provisoria.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Modificaciones         ",{|| menu1pr(1082)},,"Modificaciones de Tarjetas de Crédito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Recibe Resumen de Cta  ",{|| menu1pr(10821)},,"Recibe Resumen de Cuenta.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Gtos Emision Resumen   ",{|| menu1pr(10822)},,"Gastos de Emision de Resumen.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Recibo de Tarjeta      ",{|| menu1pr(1094)},,"Recibo de Tarjeta.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Consulta               ",{|| menu1pr(1081) },,"Consulta de Tarjetas de Crédito.")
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
oItem :=MenuItem( "Controles Tar&jetas de Crédito   ",oPopUp1,,"Controles de Tarjetas de Crédito." )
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
   oItem :=MenuItem( "Ca&mbios                ",{|| menu1pr(1085)},,"Control de Cambios de Tarjetas de Crédito.")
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
oItem :=MenuItem( "&Planes Tarjetas de Crédito   ",oPopUp1,,"Planes de tarjetas de Creditos." )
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
   oItem :=MenuItem( "Abm de: Mot&ivos Tarjetas      ",{|| menu1pr(109)},,"Altas, bajas y modificaciones de Motivos de Cambio de Tarjetas de Crédito." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: &Feriados              ",{|| menu1pr(110)},,"Altas, bajas y modificaciones de feriados.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: S&ervicios (Deb.Autom.)",{|| menu1pr(112)},,"Altas, bajas y modificaciones de servicios con débito automático.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: C&ajas                 ",{|| menu1pr(105)},,"Altas, bajas y modificaciones de Cajas de Jubilación." )
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: E&stados               ",{|| menu1pr(106)},,"Altas, bajas y modificaciones de Estados de Crédito." )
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
oItem :=MenuItem( "Abm de: Có&digos de Operación  ",{|| menu1pr(107) },,"Altas, bajas y modificaciones de Códigos de Operación." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: E&mpresas              ",{|| menu1pr(104) },,"Altas, bajas y modificaciones de Empresas." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: &Rubros                ",{|| menu1pr(1041) },,"Altas, bajas y modificaciones de Rubros." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: &Circulares            ",{|| menu1pr(120) },,"Altas, bajas y modificaciones de Circular." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Abm Tipo de Unidades ",{|| menu1pr(9971) },,"Tipo de Unidades")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "Consulta de Co&mercios BC      ",{|| menu1pr(1032) },,"Consultas de Comercios BLUE Card." )
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Créditos",oPopUp) )

oItem :=MenuItem( "&Carga (F6)              ",{|| menu1pr(201) },K_F6,"Carga de Créditos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Recibos (F8)            ",{|| menu1pr(202) },K_F8,"Consulta de Créditos y Emisión de recibos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "C&uenta Corriente        ",{|| menu1pr(203) },,"Estado de la Cuenta Corriente de un crédito.")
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
   oItem :=MenuItem( "&Anulación Recibos       ",{|| menu1pr(204) },,"Anulación de Recibos de Créditos y FACIL Card.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "A&nulación Facturas      ",{|| menu1pr(205) },,"Anulación de Facturas (Créditos).")
   oPopUp1:AddItem( oItem)
oItem :=MenuItem( "M&odificación Clientes   ",{|| menu1pr(206) },,"Modificacion de Datos de Clientes.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Modificación Creditos   ",{|| menu1pr(207) },,"Modificacion de Datos de Creditos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Modificación Contratos  ",{|| menu1pr(2071) },,"Modificacion de Datos de Creditos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Recibo de Mutuales (Imp)",{|| menu1pr(208) },,"Impresión de recibos de mutuales.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Recibo de Abogados (Imp)",{|| menu1pr(209) },,"Impresión de recibos de abogados.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Modifica Tira           ",{|| menu1pr(210) },,"Modificación de Tira.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Créditos Exentos        ",{|| menu1pr(211) },,"Créditos Exentos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Mutuales Ingreso/Egreso ",{|| menu1pr(212) },,"Créditos en mutuales Ingreso/Egreso.")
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
oItem :=MenuItem( "&Consulta BCRA           ",{|| menu1pr(2142) },,"Consulta BCRA.")
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Autorizaciones",oPopUp) )

oItem :=MenuItem( "&Carga        (F3) ",{|| menu1pr(301) },K_F3,"Carga de Autorizaciones de Créditos a Comercios y Tarjetas de Crédito.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Anulacion Tarjetas",{|| menu1pr(302) },,"Anulacion de Autorizaciones Tarjetas de Crédito.")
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

oItem :=MenuItem( "&Carga         (F7) ",{|| menu1pr(401) },K_F7,"Carga de Cupones de Tarjetas de Créditos.")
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
   oItem :=MenuItem( "T&otales de Cobranzas    ",{|| menu1pr(60510)},,"Totales de Cobranzas de Tarjetas por período ")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Debitos por entrar ",{|| menu1pr(6063)},,"Débitos automáticos por entrar en proxima liquidación.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "C&arga de Debitos ",{|| menu1pr(701) },,"Carga de los debitos automáticos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Gen. Liq. de Debitos",{|| menu1pr(7021)},,"Generación Liquidación mensual de débitos automáticos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Debitos por &Servicios",{|| menu1pr(6061)},,"Informe de los débitos agrupados por Servicio.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Co&ntrol Difer. Tarjetas         ",{|| menu1pr(510) },,"Diferencias entre saldo resumen+proy.compras y saldo cta.cte.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "G&astos de Resumen",{|| menu1pr(40211)},,"Gastos de Emision de Resumen.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "G&eneración de Liquidacion",{|| menu1pr(4021)},,"Generación de Resúmenes de Tarjetas de Crédito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Total de Cu&pones x Cierres",{|| menu1pr(6082) },,"Total de Cupones Por Cierres.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Resúmen de Liquidacion ",{|| menu1pr(4023)},,"Informe de Resúmenes de Tarjetas de Crédito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Resú&men Detallado",{|| menu1pr(40231)},,"Informe Detallado de Resúmenes de Tarjetas de Crédito.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Resumenes        ",oPopUp1,,"Resumenes de Tarjeta de Credito.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Impresión  ",{|| menu1pr(4022)},,"Impresión de Resúmenes de Tarjetas de Crédito.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "I&mpres.Ind.",{|| menu1pr(4024)},,"Impresión de Resúmenes de Tarjetas de Crédito (Individual).")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "R&esúmen II ",{|| menu1pr(4025)},,"Impresión de Resúmenes con saldo menor a 5 sin compras futuras.")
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
oItem :=MenuItem( "C&obros        (F9) ",{|| menu1pr(403) },K_F9,"Cobros de Tarjetas de Crédito.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "C&uenta Corriente   ",{|| menu1pr(404) },,"Informe de Cuentas Corrientes de Tarjetas de Créditos.")
oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "Co&mercios          ",oPopUp1,,"Emisión Orden de Pago de Cupones a Comercios.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Orden de Pago      ",{|| menu1pr(4051)},,"Emisión Orden de Pago de Cupones a Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Orden de Pago Cred.",{|| menu1pr(40511)},,"Emisión Orden de Pago de Creditos a Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anulación de Orden ",{|| menu1pr(4052)},,"Anulación de Orden de Pago de Cupones a Comercios.")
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
   oItem :=MenuItem( "&Reimpresión Or.Pag.",{|| menu1pr(4056)},,"Reimpresion de Orden de Pago.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Modif.Forma Pago   ",{|| menu1pr(4057)},,"Modificación de Forma de Pago.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Comerc. ",{|| menu1pr(4058)},,"Listado de Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&diskette de Comerc.",{|| menu1pr(4059)},,"Disquette de Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Creditos x Comercio",{|| menu1pr(4060)},,"Listado de Creditos por Comercios.")
   oPopUp1:AddItem( oItem)
oItem :=MenuItem( "&Modif. Cupones     ",{|| menu1pr(406) },,"Modificación y Bajas de Cupones.")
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

   oItem :=MenuItem( "&Cartas de Seven Proceso  ",{|| menu1pr(50711)},,"Proceso de Cartas al SEVEN")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Altas al seven CREDITOS  ",{|| menu1pr(5071)},,"Altas al SEVEN Créditos")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "A&ltas al seven FACIL CARD ",{|| menu1pr(5072)},,"Altas al SEVEN Tarjetas")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Al&tas al seven A.J.CREDI.",{|| menu1pr(5073)},,"Altas al SEVEN Créditos en A.Judicial")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Alta&s al seven A.J.TARJ. ",{|| menu1pr(5074)},,"Altas al SEVEN Tarjetas en A.Judicial")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "L&istado de Altas         ",{|| menu1pr(5075)},,"Listado de Altas al SEVEN")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Bajas al seven CREDITOS  ",{|| menu1pr(5076)},,"Bajas al SEVEN Créditos")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "B&ajas al seven FACIL CARD ",{|| menu1pr(5077)},,"Bajas al SEVEN Tarjetas")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "B&ajas al seven A.J. CRED ",{|| menu1pr(5078)},,"Bajas al SEVEN A.Judicial de Créditos")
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

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "C&artas de mora           ",oPopUp1,,"Emisión de Cartas de Mora.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Impresion de Cartas Tarj/Cred  ",{|| menu1pr(5050)},,"Impresion de Cartas de Tarjeta y Credito")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Cartas Tarj/Cred    ",{|| menu1pr(50501)},,"Listado de Cartas de Tarjeta y Credito")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Carga de Mora 1, 2 y 3         ",{|| menu1pr(5051)},,"Carga de Cartas de Mora 1, 2 y 3")
   oPopUp1:AddItem( oItem)
   //oItem :=MenuItem( "&Impresión de Mora 1, 2 y 3     ",{|| menu1pr(5052)},,"Impresión de Cartas de Mora 1, 2 y 3")
   //oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Ca&rga Morosos de FACIL          ",{|| menu1pr(5053)},,"Emisión de Cartas de Mora 1 FACIL Card")
   oPopUp1:AddItem( oItem)
   //oItem :=MenuItem( "Impr&esión Morosos de FACIL      ",{|| menu1pr(5054)},,"Impresión de Cartas de Mora 1 FACIL Card")
   //oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Car&tas de FACIL Individual      ",{|| menu1pr(5055)},,"Carga e Impresión de Cartas de Mora 1 FACIL Card INDIVIDUAL")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anular cartas de mora 1, 2 y 3 ",{|| menu1pr(5056)},,"Anular Cartas de Mora 1, 2 y 3")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Anular cartas de FACIL Card     ",{|| menu1pr(5057)},,"Anular Cartas de FACIL Card")
   oPopUp1:AddItem( oItem)
   //oItem :=MenuItem( "&Listar cartas de FACIL Card     ",{|| menu1pr(5058)},,"Listar Cartas de FACIL Card")
   //oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Carga Carta Indep. Crédito     ",{|| menu1pr(5059)},,"Carga Independiente Cartas de Créditos")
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
oItem :=MenuItem( "&Indexación               ",{|| menu1pr(501) },,"Reorganización de Indices.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Consultas (F2)           ",{|| menu1pr(503) },K_F2,"Consultas de documentos.")
oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "Acción &Judicial          ",oPopUp1,,"Creditos en Acción Judicial.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Consulta de Ext.Jud.          ",{|| menu1pr(5068)},,"Prep. de Ext.Judiciales")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Prep. de Ext.Judic.",{|| menu1pr(5069)},,"Listado de Prep. de Ext.Judic.")
   oPopUp1:AddItem( oItem)

oItem :=MenuItem( "&Tabla de cuotas          ",{|| menu1pr(504) },,"Tabla de Monto de Cuota según Capital.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Consulta &Detallada",{|| menu1pr(509) },,"Consulta de Cliente.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Listado &Canc.A.J.  SEVEN ",{|| menu1pr(5082) },,"Listado de Cancelados de Acción judicial en Seven")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Listado Incobr. &no SEVEN ",{|| menu1pr(5083) },,"Listado de Incobrables que no figuren en SEVEN")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Control Tarjetas II      ",{|| menu1pr(511) },,"Importes no liquidados en el periodo xx.")
oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Créditos        ",oPopUp1,,"Varios sobre Créditos.")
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



// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Informes",oPopUp) )

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Pronósticos     ",oPopUp1,,"Pronósticos de Cobranzas.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Ctas.Decl.Impagas  ",{|| menu1pr(6013)},,"Deudores en Gestion. Cuotas Declaradas en IVA y no cobradas.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Subdiarios     ",oPopUp1,,"Subdiarios.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Altas Créditos        ",{|| menu1pr(6031)},,"Informes de créditos otorgados en un período.")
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
   oItem :=MenuItem( "&Plazos Fijos            ",{|| menu1pr(6065)},,"Informe de Plazos Fijos.")
   oPopUp1:AddItem( oItem)
   oPopUp1:AddItem( MenuItem( MENU_SEPARATOR ) )
   oItem :=MenuItem( "&Saldos Créditos       ",{|| menu1pr(6032)},,"Informe resumen de las Cuentas Corrientes.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Saldo de Tarjetas     ",{|| menu1pr(6035)},,"Informes de Saldos de Tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Saldo de Tarjetas Leg.",{|| menu1pr(60355)},,"Informes de Saldos de Tarjetas en legales.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Saldo de MUTUOS       ",{|| menu1pr(60357)},,"Informes de Saldos de Mutuos.")
   oPopUp1:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Créditos        ",oPopUp1,,"Informes sobre Créditos.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Cancelados            ",{|| menu1pr(6034)},,"Informe de Créditos Cancelados.")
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
oItem :=MenuItem( "&Tarjetas/Cup.   ",oPopUp1,,"Informe de Tarjetas de Créditos y Cupones.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Proyeccion de Deuda     ",{|| menu1pr(6051)},,"Proyección de Deudas de Tarjetas de Créditos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Cupones por liquidación ",{|| menu1pr(6053)},,"Informe de los Cupones procesados en una liquidación.")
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
   oItem :=MenuItem( "&Tarjetas Vencidas       ",{|| menu1pr(6059)},,"Informe de Tarjetas vencidas en un determinado período ")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Resumen Cupones x liq   ",{|| menu1pr(60511)},,"Resumen Informe de los Cupones procesados en una liquidación.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Tarjetas     ",{|| menu1pr(60512)},,"Listado de Tarjetas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Inven.de Tarjetas Leg.",{|| menu1pr(60356)},,"Informes de Inventario de Tarjetas en legales.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas que no operan",{|| menu1pr(100001)},,"Tarjetas que no opera.")
   oPopUp1:AddItem( oItem)

oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Autorizaciones  ",oPopUp1,,"Informes sobre Autorizaciones.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Créditos  ",{|| menu1pr(6041)},,"Informe de Autorizaciones de Créditos a Comercios.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas  ",{|| menu1pr(6042)},,"Informe de Autorizaciones de Tarjetas de Crédito.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Débitos         ",oPopUp1,,"Informes de los débitos automáticos.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "por &Titular        ",{|| menu1pr(6062)},,"Informe de los débitos servidos a un Titular.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Bajas de Debitos   ",{|| menu1pr(6064)},,"Baja de Debitos Automaticos.")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Boletín         ",oPopUp1,,"Boletín Protectivo.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Alta/Baja/Consulta   (ALT+F2) ",{|| menu1pr(5068)},K_ALT_F2,"Alta/Bajas/Consultas para boletin")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Abm de: Bo&letín               ",{|| menu1pr(113) },,"Altas, bajas y modificaciones de boletín protectivo.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Control de Cambios    ",{|| menu1pr(6071)},,"Informe de cambios efectuados al Boletín Protectivo.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Impresión             ",{|| menu1pr(6072)},,"Impresión del Boletín Protectivo.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado por motivo    ",{|| menu1pr(6073)},,"Listado de tarjetas en Bol.Protectivo.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Pagina Web            ",{|| menu1pr(6074)},,"Impresión del Boletín Protectivo en Pagina Web.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Posibles Altas y Bajas",{|| menu1pr(6075)},,"Posibles Altas y Bajas")
   oPopUp1:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Legales         ",oPopUp1,,"Listado de legales.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Tarjetas en legal dgi",{|| menu1pr(608711)},,"Listado de tarjetas en legales.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Créditos en legal dgi",{|| menu1pr(608721)},,"Listado de créditos en legales.")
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
oItem :=MenuItem( "Créditos &Mora       ",{|| menu1pr(6086) },,"Créditos en mora.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Cred.x &Empresas     ",{|| menu1pr(60861) },,"Créditos por empresa sin pagos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Cred.x &Emp.x Per    ",{|| menu1pr(60862) },,"Créditos por empresa x Periodo.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Liq.Cobrador        ",{|| menu1pr(6087) },,"Liquidación a Cobradores.")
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
//oItem :=MenuItem( "&Carga de Family  ",{|| menu1pr(702) },,"Carga de los debitos automáticos.")
//oPopUp:AddItem( oItem)
oPopUp1:= popup()
oPopUp1 :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oItem :=MenuItem( "&Liquidación      ",oPopUp1,,"Liquidación mensual de los débitos automáticos.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "&Baja de liquidación",{|| menu1pr(7022)},,"Baja de Liquidación mensual de débitos automáticos.")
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
   oItem :=MenuItem( "&Promesas de Pago (Alt+F5)",{|| menu1pr(8011)},,"Promesas de Pago.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Mensajes   ",{|| menu1pr(802)},,"Listado de Mensajes.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Listado de Promesas   ",{|| menu1pr(803)},,"Listado de Promesas.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Baja de Mensajes II   ",{|| menu1pr(805)},,"Baja de Mensajes sin promesas de pago.")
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
if file("/mnt/pd/sistema/cheq_ter.dbf")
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
      oItem :=MenuItem( "&Deposito Cobro Express",{|| menu1pr(84911) },,"Deposito Cobro Express")
      oPopUp1:AddItem( oItem)
      oItem :=MenuItem( "&Listar Dep.Cob.Express",{|| menu1pr(84912) },,"Listar Deposito Cobro Express")
      oPopUp1:AddItem( oItem)
endif      
oItem :=MenuItem( "&Ver Firma             ",{|| menu1pr(804) },,"Ver firmas.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Cambio Tasa BCRA      ",{|| menu1pr(8041) },,"Cambio Tasa BCRA.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Cambio de Venc.Cred.  ",{|| menu1pr(806) },,"Cambio de Vencimientos de créditos")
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
if upper(alltrim(lnetname()))$"^:1.0^:10.0^"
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
   oItem :=MenuItem( "&SMS ",{|| menu1pr(1) },,"")
   oPopUp1:AddItem( oItem)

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
oItem :=MenuItem( "&Pronósticos     ",oPopUp1,,"Pronósticos de Cobranzas.")
oPopUp:AddItem( oItem)
   oItem :=MenuItem( "Pronóstico &Total   ",{|| menu1pr(6011)},,"Pronósticos de Cobranzas de todos los códigos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "Pronóstico &Parcial ",{|| menu1pr(6012)},,"Pronósticos de Cobranzas de un código.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Flujo de Fondos    ",{|| menu1pr(6014)},,"Flujo de Fondos.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Flujo de Fondos Det",{|| menu1pr(6015)},,"Flujo de Fondos Detallado.")
   oPopUp1:AddItem( oItem)
   oItem :=MenuItem( "&Control de Marketing",{|| menu1pr(6016)},,"Control de Marketing.")
   oPopUp1:AddItem( oItem)

oItem :=MenuItem( "&Operaciones     ",{|| menu1pr(6081) },,"Emisión de la Planilla de Resumen Diario de Operaciones.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&Oper.Tarjetas   ",{|| menu1pr(60811) },,"Emisión de la Planilla de Resumen Diario de Operaciones. Tarjetas")
oPopUp:AddItem( oItem)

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
              {'F6' ,'Créd.'   },;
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
oItem :=MenuItem( "&E-Cuadro de Validación         ",{|| menu1pr(808)},,"Cuadro de Validacion de Informes de abogado.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&F-Renuncia                     ",{|| menu1pr(8081)},,"")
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
oItem :=MenuItem( "&D-Pase de Créditos              ",{|| menu1pr(5063)},,"Pase de Créditos")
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
oItem :=MenuItem( "&J-Gastos varios Créditos        ",{|| menu1pr(5064 )},,"Carga de Gastos Varios Créditos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&K-Gastos Inic.Juicios Créditos  ",{|| menu1pr(50642)},,"Carga de Gastos Inic.de Juicios Créditos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&L-Gastos Judiciales Créditos    ",{|| menu1pr(50643)},,"Carga de Gastos Juiciales Créditos")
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

oItem :=MenuItem( "&A-Créditos en legales  ",{|| menu1pr(60872)},,"Listado de créditos en legales.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&A-Créditos en legales Resumido",{|| menu1pr(608729)},,"Listado de créditos en legales.")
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
oItem :=MenuItem( "&F-Gastos de Créditos   ",{|| menu1pr(6036)},,"Informes de Gastos de Créditos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&G-Gastos de Tarjetas   ",{|| menu1pr(60361)},,"Informes de Gastos de Tarjetas.")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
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
oItem :=MenuItem( "&C-Lista Sin Informe     ",{|| menu1pr(810)},,"Listado de créditos y/o tarjetas sin informe de Abogado.")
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

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&5-Salida",oPopUp) )

oItem :=MenuItem( "&A-Salida    (F10)   ",{|| .t. },K_F10,"Fin del trabajo.",999)
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&BUSCAR    (ALT_F8)   ",{|| .t. },K_ALT_F8,"Buscar dentro del menu.",1)
oPopUp:AddItem( oItem)

   return ( oTopBar)

