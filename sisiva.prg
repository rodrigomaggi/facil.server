#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"
#include "button.ch"   // Menu definitions


Procedure sisiva(param1)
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
Carred(.f.)

prnDef("LPT1")

// Allow mouse actions to take place
SET( _SET_EVENTMASK, INKEY_ALL )

// Make the mouse cursor visible
msetcursor(.T.)

empresa   := EmpDat("EMPRESA")
Telef     := EmpDat("TELEFONO")
Direcc    := EmpDat("DOMICILIO")
mcuit     := EmpDat("CUIT")
mingbru   := EmpDat("INGBR")
StrFec :=Str(Day(Date()),2)+' de '+AllTrim(tMes(Month(date())))+' de '+Str(year(date()),4)+'.'
Colores()
BorraAux()
Setfec()
Setcal()
Set Confirm ON
@ 0,0,maxrow(),maxcol() Box Replicate('²',9) Color nGetColor(8)
If "/I"$Upper(param1)
  nIndices()
Endif
Close Data
// Create the menu
oInfo=MENU_Create()

// Wait for a menu event and do not exit until File/Exit is chosen
DO WHILE MenuModal(oInfo,1,24,1,79,"r/w") <> 999
ENDDO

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
oTopBar:AddItem( MenuItem ( "&Archivos",oPopUp) )

oItem :=MenuItem( "Abm de: &Personas/Entidades" ,{|| abm_entidad() },,"Altas, bajas y modificaciones de Personas/Entidades.")
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Abm de: &Compras           " ,{|| cargacompras()  },,"Altas, bajas y modificaciones de Compras." )
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&Salir del Sistema (ALT F4) " ,{|| .t. },K_ALT_F4,"Salida del Sistema.",999)
oPopUp:AddItem( oItem)

oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Listados",oPopUp) )

oItem :=MenuItem( "&Iva Compras" ,{|| lst_ivacompras() },,"Listado de Iva Compras.")
oPopUp:AddItem( oItem)

   return ( oTopBar)



Function EmpDat(dato)
do case
case Upper(dato)=="EMPRESA"
   Return "ESTUDIO CONTABLE I.MAWAS"
case Upper(dato)=="DOMICILIO"
   Return "Olmos 20 2§ SS. - Cba."
case Upper(dato)=="TELEFONO"
   Return "Rotativas 351-5551330"
case Upper(dato)=="CUIT"
   Return "30-69429167-4"
case Upper(dato)=="INGBR"
   Return "27003881-6"
otherwise
   Return dato
endcase
