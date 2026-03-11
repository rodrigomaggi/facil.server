#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"
#include "button.ch"   // Menu definitions


Procedure Legales(param1)
Local Op:=0
Local oInfo

_ivains:= 21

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

Private Gstation:=Right(Netname(),8)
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

FinPuntos:= ctod('30/11/2000')


if upper(param1)=="S"
   pRecibos:= "LPT1"
   pRecLeg:= "LPT1"
   pFacturas:= "LPT1"
   pLaser:= "LPT1"
   pContinuos:= "LPT1"
   pChorroTinta:= "LPT1"
   prnDef("LPT1")
else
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
      pContinuos:= "\\WS2\LEXMARK\"+upper(alltrim(netname()))+".PRN" //"LPT8"
   endif
   if upper(alltrim(netname()))=="WS10"
      prnDef("LPT1")
   else
      prnDef(pLaser)
   endif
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
StrFec :=Str(Day(Date()),2)+' de '+AllTrim(tMes(Month(date())))+' de '+Str(year(date()),4)+'.'
Colores()
BorraAux()
Setfec()
Setcal()
*SetBlankScr()
Set Confirm ON
@ 0,0,maxrow(),maxcol() Box Replicate('≤',9) Color nGetColor(8)
@ 5,0 Say "≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤€€€€€≤€€€€€≤€€€€€≤€≤€≤≤≤≤≤≤€€€€€≤€€€€€≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤"  Color nGetColor(8)
@ 6,0 Say "≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤€≤≤≤≤≤€≤≤≤€≤€≤≤≤≤≤€≤€≤≤≤≤≤≤€≤≤≤≤≤€≤≤≤€≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤"  Color nGetColor(8)
@ 7,0 Say "≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤€≤≤≤≤≤€≤≤≤€≤€≤≤≤≤≤€≤€≤≤≤≤≤≤€≤≤≤≤≤€≤≤≤€≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤"  Color nGetColor(8)
@ 8,0 Say "≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤€€€€≤≤€€€€€≤€≤≤≤≤≤€≤€≤≤≤≤≤≤€€€€€≤€€€€€≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤"  Color nGetColor(8)
@ 9,0 Say "≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤€≤≤≤≤≤€≤≤≤€≤€≤≤≤≤≤€≤€≤≤≤≤≤≤≤≤≤≤€≤€≤≤≤€≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤"  Color nGetColor(8)
@10,0 Say "≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤€≤≤≤≤≤€≤≤≤€≤€≤≤≤≤≤€≤€≤≤≤≤≤≤≤≤≤≤€≤€≤≤≤€≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤"  Color nGetColor(8)
@11,0 Say "≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤€≤≤≤≤≤€≤≤≤€≤€€€€€≤€≤€€€€€≤≤€€€€€≤€≤≤≤€≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤"  Color nGetColor(8)
@12,0 Say "≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤"  Color nGetColor(8)
@13,0 Say "≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤€€€€€€€€€€€€€€€€€€€€€€€€€€€€€€€€€€€€€€≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤≤"  Color nGetColor(8)
if empty(val(getEnv("SUC")))
   Error("Estaci¢n no valida para operar","verifique!!!")
   Cls
   Return
endif
If "/I"$Upper(param1)
  nIndices()
Endif
Close Data
// Create the menu
oInfo=MENU_Create()


DO WHILE MenuModal(oInfo,1,24,1,79,"r/w") <> 999
ENDDO

//menuPrin(@op)

MenDesde()
Close Data
MenHasta()
Cls
Return

function MENU_Create()
local oTopBar, oPopUp, oPopUp1, oItem

oTopBar := TopBar( 0, 0, 78)
oTopBar:ColorSpec :="b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"

oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&1-Archivos",oPopUp) )
oItem :=MenuItem( "&A-Abm de: Motivos de Gastos   ",{|| MenuPrin(116)},,"Altas, bajas y modificaciones de motivos de gastos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&B-Abm de: Abogados            ",{|| MenuPrin(114)},,"Altas, bajas y modificaciones de abogados.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&C-Abm de: Accion a Seguir     ",{|| MenuPrin(121)},,"Altas, bajas y modificaciones de Accion a Seguir en Legales." )
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&D-Abm de: Juzgados             ",{|| MenuPrin(809)},,"ABM de Juzgados.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&E-Cuadro de Validaci¢n         ",{|| MenuPrin(808)},,"Cuadro de Validacion de Informes de abogado.")
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&2-Varios",oPopUp) )

oItem :=MenuItem( "&A-Consultas (F2)                ",{|| menuprin(503) },K_F2,"Consultas de documentos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&B-Consulta de Ext.Jud.          ",{|| MenuPrin(5068)},,"Prep. de Ext.Judiciales")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&C-Pases de Tarjetas             ",{|| MenuPrin(50611)},,"Pases de Tarjetas")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&D-Pase de CrÇditos              ",{|| MenuPrin(5063)},,"Pase de CrÇditos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&E-Carga de Incobrables y Ex.Jud.",{|| MenuPrin(5065)},,"Carga de Incobrables y Extrajudicial de Tarjetas")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&F-Volver tarjetas desde abogado.",{|| MenuPrin(9501)},,"Volver tarjetas desde abogado.")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&G-Informes de Abogado           ",{|| MenuPrin(807)},,"Informes de abogado.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&H-Carga de Proy.Cob.            ",{|| MenuPrin(60882)},,"Carga de Proyeccion de Cobranza")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&I-Ctas.Dep.Judiciales           ",{|| MenuPrin(8111)},,"Ctas.Bancarias Para Depositos Judiciales")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&J-Carga de.Dep.Judic.           ",{|| MenuPrin(8114)},,"Carga de Depositos Judiciales")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&K-Gastos varios CrÇditos        ",{|| MenuPrin(5064 )},,"Carga de Gastos Varios CrÇditos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&L-Gastos Inic.Juicios CrÇditos  ",{|| MenuPrin(50642)},,"Carga de Gastos Inic.de Juicios CrÇditos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&M-Gastos Judiciales CrÇditos    ",{|| MenuPrin(50643)},,"Carga de Gastos Juiciales CrÇditos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&N-Gastos varios Tarjetas        ",{|| MenuPrin(50641)},,"Carga de Gastos Varios Tarjetas")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&O-Gastos Inic.Juicios Tarjetas  ",{|| MenuPrin(50644)},,"Carga de Gastos Inic.Juicio Tarjetas")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&P-Resumenes en Legales          ",{|| MenuPrin(5066)},,"Impresion de Resumenes")
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&3-Informes",oPopUp) )

oItem :=MenuItem( "&A-CrÇditos en legales  ",{|| MenuPrin(60872)},,"Listado de crÇditos en legales.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&B-Tarjetas en legales  ",{|| MenuPrin(60871)},,"Listado de tarjetas en legales.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&C-Tarjetas en Ex.Judic.",{|| MenuPrin(608712)},,"Listado de tarjetas en ExtraJudiciales.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&D-Creditos Sin gastos  ",{|| MenuPrin(60879)},,"Listado de Creditos sin Gastos")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&E-Tarjetas Sin gastos  ",{|| MenuPrin(608791)},,"Listado de Tarjetas sin Gastos")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&F-Gastos de CrÇditos   ",{|| MenuPrin(6036)},,"Informes de Gastos de CrÇditos.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&G-Gastos de Tarjetas   ",{|| MenuPrin(60361)},,"Informes de Gastos de Tarjetas.")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&H-Listado de moratorias",{|| MenuPrin(60873)},,"Listado de moratorias.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&I-Pagos de moratorias  ",{|| MenuPrin(60874)},,"Listado de pagos de moratorias.")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&J-Ctrl Ctas.Banc.       ",{|| MenuPrin(8113)},,"Ctrl de Carga de Ctas.Banc.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&K-Listado de Prep. de Ext.Judic.",{|| MenuPrin(5069)},,"Listado de Prep. de Ext.Judic.")
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&4-Inf.Abogado",oPopUp) )

oItem :=MenuItem( "&A-CARATULA ANEXO UNO    ",{|| MenuPrin(861)},,"CARATULA ANEXO UNO.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&B-ANEXO UNO             ",{|| MenuPrin(860)},,"ANEXO UNO.")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&C-Lista Sin Informe     ",{|| MenuPrin(810)},,"Listado de crÇditos y/o tarjetas sin informe de Abogado.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&D-Lista de Informes     ",{|| MenuPrin(811)},,"Listado de Informes de Abogado x Fecha.")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&E-Dep.Jud. Sin Pagos    ",{|| MenuPrin(8112)},,"Depos.Judiciales S/Pagos")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&F-Cred.Judic.S/Pagos.   ",{|| MenuPrin(60880)},,"Listado de Creditos Sin Pagos Para Pedido de Informes a Abogado")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&G-Cred.Judic.S/Pag.Mes  ",{|| MenuPrin(60881)},,"Listado de Creditos sin pagos mes actual con pago mes anterior")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&H-Saldos de Ctas.Banc.  ",{|| MenuPrin(60884)},,"Saldos de Cuentas Bancarias de Juicios")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&I-Comparativa de Proy.  ",{|| MenuPrin(60883)},,"Comparativa de Proyeccion de Cobranza")
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&J-Ctrl.Gastos Ini.Juicio",{|| MenuPrin(60900)},,"Control de Gastos de Iniciacion de Juicios")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "&K-Ctrl.Rend.Sal.Cta.Ban.",{|| MenuPrin(81131)},,"Ctrl de Rendicion de Saldos de Ctas.Banc. x abog.")
oPopUp:AddItem( oItem)

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&5-Salida",oPopUp) )

oItem :=MenuItem( "&A-Salida    (F10)   ",{|| .t. },K_F10,"Fin del trabajo.",999)
oPopUp:AddItem( oItem)

   return ( oTopBar)




Function DispKey()
Local aKey:= {{'F2' ,'DNI'     },;
              {'F10' ,'Salir'  }}
Local I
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
SetKey(K_ALT_F8,nil)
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
SetKey(K_ALT_F8,{|| SendMsg()})
Return

Function EmpDat(dato)
do case
case Upper(dato)=="EMPRESA"
   Return "FACIL S.A."
case Upper(dato)=="DOMICILIO"
   Return "Olmos 20 2ß SS. - Cba."
case Upper(dato)=="TELEFONO"
   Return "Rotativas 351-5551330"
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

