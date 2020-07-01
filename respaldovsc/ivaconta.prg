#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"
#include "button.ch"   // Menu definitions

Procedure main()
_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

CondicionIva:={"RESP. INSC.",;
               "MONOTRIBUTO",;
               "EXENTO",;
               "CONS.FINAL"}

aCIva:={"R.I.",;
        "MONO",;
        "EXE.",;
        "C.F."}


tirap:= {}
_lstVal:= 0
_strVal:= ""
_curVal:= 0
_lstOper:= " "
_Deci:= 2
NOPROPIO  := "NF"
Carred(.f.)

_ivains:= nII()*100

__laser:= GetPrn("LASER")

pLaser:= GetPrn("CONTADOR") //"/datos/sistema/spooler/"
pFacturas:= GetPrn("CONTADOR")  //"/datos/sistema/spooler/"
pCreditos:= GetPrn("CONTADOR")  //"/datos/sistema/spooler/"
pSubdiarios:= GetPrn("CONTADOR")       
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

Close Data

// Create the menu
oInfo=MENU_Create()

DO WHILE .t.
   nSele:= MenuModal(oInfo,1,maxrow(),1,maxcol()-1,"r/w")
   if nSele == 999
      exit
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
   rta:= alltrim(puertos->queue) //+alltrim(w)+".prn"
endif
return alltrim(rta)

function MENU_Create()
local oTopBar, oPopUp, oPopUp1, oItem

oTopBar := TopBar( 0, 0, 78)
oTopBar:ColorSpec :="b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"

oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Menu General",oPopUp) )
oItem :=MenuItem( "Carga &Comprobantes" ,{|| menupr("comprobantes") }, ,"Altas, bajas y modificaciones de Clientes.", 101)
oPopUp:AddItem( oItem)
oItem :=MenuItem( "Libro &IVA Ventas  ",{|| menupr("libroivaventas") },,"Altas, bajas y modificaciones de Barrios." )
oPopUp:AddItem( oItem)
oPopUp:AddItem( MenuItem( MENU_SEPARATOR ) )
oItem :=MenuItem( "&Salida    (F10)   ",{|| .t. },K_F10,"Fin del trabajo.",999)
oPopUp:AddItem( oItem)

   return ( oTopBar)

Function menuPr(op)
local Scr
local ok1:= SetKey(K_F1)
local ok2:= SetKey(K_F2)
local ok3:= SetKey(K_F3)
local ok4:= SetKey(K_F4)
local ok5:= SetKey(K_F5)
local ok6:= SetKey(K_F6)
local ok7:= SetKey(K_F7)
local ok8:= SetKey(K_F8)
local ok9:= SetKey(K_F9)
local ok10:= SetKey(K_F10)
local ok11:= SetKey(K_F11)
local ok12:= SetKey(K_F12)
Scr:= SaveScreen()
MenuTit("Menu General")
While .T.
  // MODIFICAR PARA QUE NO SE CIERREN LAS BASES MAS USADAS
  dbCommitAll()
  dbUnLockAll()
  Close Data
  StrFec :=Str(Day(myDate()),2)+' de '+AllTrim(tMes(Month(myDate())))+' de '+Str(year(myDate()),4)+'.'
  Do Case
  Case op=="comprobantes"
    MenuTit("Carga Comprobantes")
    comprobantes()
  Case op=="libroivaventas"
    MenuTit("Libro IVA Ventas")
    libroivaventas()
  EndCase
  exit
EndDo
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

FUNCTION menuTit(Str)
nRecu(00,00,3,maxCol())
Say(PadC("´"+Str+"Ã",maxCol()-2,"Ä"),00,01,nGetColor(1))
@ 01,01 Say "ISAAC MAWAS"             color nGetColor(6)
@ 01,40 Say lnetname()                color nGetColor(6)
@ 0,63 SAY DTOC(myDate())+" "+TIME() COLOR "I"
Return

function libroivaventas()
local xperiodo:= "  /    "
local xhoja:= 0
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Periodo:" Get xPeriodo Picture "99/9999" valid !empty(ctod("01/"+xperiodo))
   @ 7,6 Say "Hoja desde:" Get xHoja Picture "99999"  valid xhoja>0
   read
   if lastkey()==27
      exit
   endif
   ximporte:= 0
   xfec1:= ctod("01/"+xperiodo)
   xfec2:= lstday(xfec1)
   startprn(,1)
   h:= 1
   xnext:= 0
   ivaconta->(dbsetorder(4))
   ivaconta->(dbseek(dtos(xfec1),.t.))
   while ivaconta->(!eof() .and. fecha<=xfec2)
      if h==1 .or. prow()>60
         if h>1
	    eject
	 endif
	 h++
	 ? "LIBRO IVA VENTAS - PERIODO:",xfec1,xfec2,"  HOJA NRO:",str(xhoja++,5)
	 ? "ISAAC MAWAS - CUIT: 23-18767650-9 - Av. Olmos 20 Subsuelo"
	 setcomp(.t.)
	 ? "----------------------------------------------------------------------------------------------"
	 ? "COMPROBANTE       FECHA  CUIT        T.C. CLIENTE                              NETO      TOTAL"
	 ? "----------------------------------------------------------------------------------------------"
	  //C-1234-12341234 12/12/12 12345678901 1234 123456789012345678901234567890 1234567890 1234567890
	  setcomp(.f.)
      endif
      setcomp(.t.)
      if xnext==0
         xnext:= val(substr(ivaconta->comp,8))+1
      else
         if xnext<>val(substr(ivaconta->comp,8))
	    if xnext==val(substr(ivaconta->comp,8))-1
   	       ? "Error de numeracion:","C-0001-"+strzero(xnext,8)
	    else
   	       ? "Error de numeracion:","C-0001-"+strzero(xnext,8),"a","C-0001-"+strzero(val(substr(ivaconta->comp,8))-1,8)
	    endif
	 endif
         xnext:= val(substr(ivaconta->comp,8))+1
      endif
      ? ivaconta->comp,;
        ivaconta->fecha,;
	ivaconta->cuit,;
        aCIva[max(ivaconta->tipo,1)],;
        ivaconta->nombre,;
	ivaconta->importe,;
	ivaconta->importe
      setcomp(.f.)
      ximporte+= ivaconta->importe
      ivaconta->(dbskip())
   enddo
   setcomp(.t.)
   ? "----------------------------------------------------------------------------------------------"
   ? "                                                                   TOTAL GENERAL:",str(ximporte,12,2)
   ? "----------------------------------------------------------------------------------------------"
   setcomp(.f.)
   eject
   endprn()
enddo
return

Function comprobantes()
xnro:= 0
xcuit:= 0
xnombre:= space(30)
xtipo:= 1
xImporte:= 0
xFec:= date()
while .t.
   ivaconta->(dbsetorder(1))
   ivaconta->(dbgobottom())
   xNro:= val(substr(ivaconta->comp,8))+1
   xfec:= date()
   xcuit:= 0
   xnombre:= space(30)
   xtipo:= 1
   xImporte:= 0
   nRecu(5,5,15,70)
   @  6,6 Say "Comprobante: C-0001-" Get xNro Picture "99999999" valid validcomp(xNro,@xfec,@xcuit,@xnombre,@xtipo,@ximporte)
   @  7,6 Say "Fecha:" Get xFec valid validfecha(xNro,xFec)
   @  8,6 Say "Cliente:" Get xCuit Picture "99-99999999-9" valid valicuit(xcuit,@xnombre)
   @  9,6 Say "Nombre:" Get xNombre Picture "@!" valid valinombre(xcuit,@xnombre)
   @ 10,26,13,50 Get xtipo   LISTBOX CondicionIVA  CAPTION "Tipo Contribuyente:" 
   @ 14,6 Say "Importe:" Get xImporte Picture "9999999.99" Valid xImporte > 0
   read
   if lastkey()==27
      exit
   endif
   xcomp:= "C-0001-"+strzero(xNro,8)
   if ivaconta->(dbseek(xcomp,.f.))
      ivaconta->(nrlock())
   else
      ivaconta->(ndbappend())
      ivaconta->comp := xcomp
   endif
   ivaconta->fecha:= xfec
   ivaconta->cuit:= xcuit
   ivaconta->nombre := xnombre
   ivaconta->tipo := xtipo
   ivaconta->importe:= ximporte
   ivaconta->(dbunlock())
   ivaconta->(dbcommit())
enddo
return

function validfecha(xNro,xFec)
local rta:= .f.
if !empty(xFec)
   xcomp:= "C-0001-"+strzero(xNro,8)
   if ivaconta->(dbseek(xcomp,.t.))
      if ivaconta->comp==xcomp
         xfecmin:= ivaconta->fecha
	 xfecmax:= ivaconta->fecha
	 rr:= ivaconta->(recno())
         ivaconta->(dbskip(-1))
	 if ivaconta->(!bof())
	    xfecmin:= ivaconta->fecha
	 else
	    xfecmin:= ctod("")
	 endif
	 ivaconta->(dbgoto(rr))
	 ivaconta->(dbskip())
	 if ivaconta->(!eof())
	    xfecmax:= min(ivaconta->fecha,date())
	 else
	    xfecmax:= date()
	 endif
	 ivaconta->(dbgoto(rr))
	 rta:= xfec>=xfecmin .and. xfec<=xfecmax
	 if !rta
	    Error("La fecha deberia estar entre",dtoc(xfecmin)+" - "+dtoc(xfecmax))
	 endif
      else
         //comprobante no encontrado y fui al siguiente
         xfecmin:= ivaconta->fecha
	 xfecmax:= min(ivaconta->fecha,date())
	 rr:= ivaconta->(recno())
         ivaconta->(dbskip(-1))
	 if ivaconta->(!bof())
	    xfecmin:= ivaconta->fecha
	 else
	    xfecmin:= ctod("")
	 endif
	 ivaconta->(dbgoto(rn))
	 rta:= xfec>=xfecmin .and. xfec<=xfecmax
	 if !rta
	    Error("La fecha deberia estar entre",dtoc(xfecmin)+" - "+dtoc(xfecmax))
	 endif
      endif
   else
      //no se encontro
      //busco el ultimo
      //ivaconta->(dbgobottom())
      if ivaconta->(eof())
         xfecmax:= date()
	 ivaconta->(dbskip(-1))
	 if ivaconta->(!bof())
	    xfecmin:= ivaconta->fecha
	 else
	    xfecmin:= ctod("")
	 endif
      else
         xfecmax:= min(ivaconta->fecha,date())
	 ivaconta->(dbskip(-1))
	 if ivaconta->(!bof())
	    xfecmin:= ivaconta->fecha
	 else
	    xfecmin:= ctod("")
	 endif
      endif
      rta:= xfec>=xfecmin .and. xfec<=xfecmax
      if !rta
         Error("La fecha deberia estar entre",dtoc(xfecmin)+" - "+dtoc(xfecmax))
      endif
   endif
endif
return rta

function validcomp(xNro,xfec,xcuit,xnombre,xtipo,ximporte)
   local rta:= .f.
   if xnro>0
      rta:= .t.
      xcomp:= "C-0001-"+strzero(xNro,8)
      if ivaconta->(dbseek(xcomp,.f.))
         xfec:= ivaconta->fecha
         xcuit:= ivaconta->cuit
         xnombre:= ivaconta->nombre 
         xtipo:= ivaconta->tipo 
         ximporte:= ivaconta->importe
	 Error("Comprobante ya registrado","a continuacion se puede modificar","Con ESC cancela modificacion")
      else
         xcuit:= 0
         xnombre:= space(30)
         xtipo:= 1
         xImporte:= 0
         xFec:= date()
      endif
   endif
return rta

function valicuit(xcuit,xnombre)
local or
local rn
local rta:= .f.
if xcuit>0
   or:= ivaconta->(indexord())
   rn:= ivaconta->(recno())
   ivaconta->(dbsetorder(2))
   if ivaconta->(dbseek(xcuit,.f.,.t.))
      xnombre:= ivaconta->nombre
   endif
   ivaconta->(dbsetorder(or))
   ivaconta->(dbgoto(rn))
   rta:= .t.
else
   rta:= .t.
endif
return rta

Function valinombre(xcuit,xnombre)
local or
local rn
local rta:= .f.
local xop
local anombres:= {}
if xcuit==0 
   if len(alltrim(xnombre))>3
      aAdd(aNombres,xnombre)
      or:= ivaconta->(indexord())
      rn:= ivaconta->(recno())
      ivaconta->(dbsetorder(3))
      ivaconta->(dbgotop())
      while ivaconta->(!eof())
         xn:= ivaconta->nombre
         if alltrim(xnombre)$xn .and. xnombre<>xn
            aAdd(aNombres,xn)
         endif
         ivaconta->(dbseek(xn,.f.,.t.))
         ivaconta->(dbskip())
      enddo
      ivaconta->(dbsetorder(or))
      ivaconta->(dbgoto(rn))
      rta:= .t.
      if len(aNombres)>0
         xop:= confirm("Seleccione",aNombres,1,45,"M")
	 if xop>0
	    xnombre:= aNombres[xop]
	 else
	    rta:= .f.
	 endif
      endif
   else
      rta:= .f.
   endif
else
   rta:= len(alltrim(xnombre))>3
endif
return rta