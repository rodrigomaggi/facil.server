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

cls

tirap:= {}
_lstVal:= 0
_strVal:= ""
_curVal:= 0
_lstOper:= " "
_Deci:= 2

Carred(.f.)
// Allow mouse actions to take place
SET( _SET_EVENTMASK, INKEY_ALL )
// Make the mouse cursor visible
msetcursor(.T.)

StrFec :=Str(Day(Date()),2)+' de '+AllTrim(tMes(Month(Date())))+' de '+Str(year(Date()),4)+'.'
Colores()
BorraAux()
Setfec()
Setcal()
Set Confirm ON
_scrap:= ""
oInfo=MENU_Create()


WHILE .t.
   nSele:= MenuModal(oInfo,1,maxrow(),1,79,"r/w")
   if nSele == 999
      exit
   endif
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

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Archivos",oPopUp) )

oItem :=MenuItem( "&Carga Arqueo",{|| iniap(),cargaarqueo(),finap()},,"Carga de Arqueos.")
oPopUp:AddItem( oItem)

oItem :=MenuItem( "&Planilla",{|| iniap(),planilla(),finap()},,"Planilla.")
oPopUp:AddItem( oItem)

oItem :=MenuItem( "&Salida    (F10)   ",{|| .t. },K_F10,"Fin del trabajo.",999)
oPopUp:AddItem( oItem)

return ( oTopBar)

Function iniap()
close data
_scrap:= savescreen()
return

Function finap()
dbunlockall()
dbcommitall()
close data
restore screen from _scrap
return

Procedure cargaarqueo()
local xcuenta:= space(10)
local IP:= ID:= IE:= EP:= ED:= EE:= 0
local xObs:= space(40)
local xDetalle:= space(40)
while .t.
   xcuenta:= space(10)
   xPesos:= 0
   xDolares:= 0
   xEuros:= 0
   xFecArq:= date()
   nRecu(5,5,22,78)
   @ 6,6 Say " Cuenta:" Get xCuenta  Picture "@!" valid {|| rta:= ayucuenta(@xcuenta),if(rta,verultarq(xcuenta),NIL), rta}
   @ 7,6 Say "  Pesos:" Get xPesos   Picture "99999999999.99" valid xPesos>=0
   @ 8,6 Say "Dolares:" Get xDolares Picture "99999999999.99" valid xDolares>=0
   @ 9,6 Say "  Euros:" Get xEuros   Picture "99999999999.99" valid xEuros>=0
   @10,6 Say "Fecha Arqueo:" Get xFecArq valid !empty(xFecArq) .and. xFecArq<=date()
   Read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma Datos",{"Si","No"})==1
      arqctas->(ndbappend())
      arqctas->carga:= date()
      arqctas->hora:= time()
      arqctas->cuenta:= xcuenta
      arqctas->fecha:= xFecArq
      arqctas->pesos:= xPesos
      arqctas->dolares:= xDolares
      arqctas->euros:= xEuros
      dbunlockall()
      dbcommitall()
      @ 20,20 Say "Arqueo Registrado"
   endif
enddo
Return

Function verultarq(xcuenta)
local fr:= 6
@ fr-1,35 Say " Fecha  ³       Pesos³   Dolares³     Euros"
xcta:= left(xcuenta,9)+chr(asc(right(xcuenta,1))+1)
arqctas->(dbseek(xcta,.t.))
arqctas->(dbskip(-1))
while arqctas->(!bof() .and. cuenta==xcuenta)
   if fr==22
      exit
   endif
   @ fr,35 Say arqctas->(dtoc(fecha)+"³"+str(pesos,12,2)+"³"+str(dolares,10,2)+"³"+str(euros,10,2))
   fr++
   arqctas->(dbskip(-1))
enddo
for ff:= fr to 21
   @ ff,35 say space(43)
endfor
return

Function ayucuenta(x)
local rta:= .f.
local arrctas:= {}
local xcta
local xop
if empty(x)
   //buscar todas las cuentas
   //y armar un array
   arqctas->(dbGotop())
   while arqctas->(!eof())
      xcta:= arqctas->cuenta
      if !empty(xcta)
         aAdd(arrctas,xcta)
      endif
      xcta:= left(xcta,9)+chr(asc(right(xcta,1))+1)
      arqctas->(dbseek(xcta,.t.))
   enddo
   xop:= confirm("Cuenta:",arrctas,2,65,"M")
   if xop>0
      x:= arrctas[xop]
      rta:= .t.
   endif
else
   rta:= arqctas->(cmpReturn(x,,1,.f.))
   if !rta
      if confirm("Desea registrar "+x+" como una nueva cuenta",{"No","Si"})==2
         rta:= .t.
      endif
   endif
endif
Return rta

Function Planilla()
xFec1:= xFec2:= date()
xCD:= 0
xCE:= 0
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Desde:" Get xFec1
   @ 7,6 Say "Hasta:" Get xFec2
   @ 8,6 Say "Cotizacion Dolar:" Get xCD Picture "99999.9999"
   @ 9,6 Say " Cotizacion Euro:" Get xCE Picture "99999.9999"
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   aCol:= {}
   aRow:= {}
   aGrilla:= {}
   arqctas->(dbgotop())
   while arqctas->(!eof())
      xcta:= arqctas->cuenta
      xfec:= arqctas->fecha
      xpesos:= 0
      xdolares:= 0
      xeuros:= 0
      while arqctas->(!eof() .and. cuenta==xcta .and. fecha==xfec)
         xpesos:= arqctas->pesos
         xdolares:= arqctas->dolares
         xeuros:= arqctas->euros
         arqctas->(dbskip())
      enddo
      if xfec>=xFec1 .and. xFec<=xFec2
         aAdd(aGrilla,{xcta,xfec,xpesos,xdolares,xeuros})
         if aScan(aCol,xfec)==0
            aadd(aCol,xfec)
         endif
         if aScan(aRow,xcta)==0
            aadd(arow,xcta)
         endif
      endif
   enddo
   xtotalp:= 0
   acol:= asort(acol,,,{|x,y| x>y})
   arow:= asort(arow)
   ? "    CUENTA³ MONEDA³ULT Y PESIF.³"
   for c:= 1 to len(aCol)
      ?? padc(dtoc(aCol[c]),12)+"³"
   endfor
   xreng:= "ÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄ"+replicate("ÅÄÄÄÄÄÄÄÄÄÄÄÄ",len(aCol))+"´"
   for r:= 1 to len(aRow)
      //ver si hay algun mov de pesos en esa cuenta
      xultval:= 0
      xok:= .f.
      for c:= 1 to len(aCol)
         xpos:= aScan(aGrilla,{|x| x[1]==aRow[r] .and. x[2]==aCol[c]})
         if xpos<>0
            if aGrilla[xpos,3]<>0
               xultval:= aGrilla[xpos,3]
               xok:= .t.
               exit
            endif
         endif
      endfor
      if xok
         xtotalp+= xultval
         ? xreng
         ? aRow[r]+"³  PESOS³"+str(xultval,12,2)+"³"
         for c:= 1 to len(aCol)
            xpos:= aScan(aGrilla,{|x| x[1]==aRow[r] .and. x[2]==aCol[c]})
            if xpos==0
               ?? space(12)+"³"
            else
               ?? str(aGrilla[xpos,3],12,2)+"³"
            endif
         endfor
      endif
      xultval:= 0
      xok:= .f.
      for c:= 1 to len(aCol)
         xpos:= aScan(aGrilla,{|x| x[1]==aRow[r] .and. x[2]==aCol[c]})
         if xpos<>0
            if aGrilla[xpos,4]<>0
               xultval:= aGrilla[xpos,4]*xCD
               xok:= .t.
               exit
            endif
         endif
      endfor
      if xok
         xtotalp+= xultval
         ? xreng
         ? aRow[r]+"³DOLARES³"+str(xultval,12,2)+"³"
         for c:= 1 to len(aCol)
            xpos:= aScan(aGrilla,{|x| x[1]==aRow[r] .and. x[2]==aCol[c]})
            if xpos==0
               ?? space(12)+"³"
            else
               ?? str(aGrilla[xpos,4],12,2)+"³"
            endif
         endfor
      endif
      xultval:= 0
      xok:= .f.
      for c:= 1 to len(aCol)
         xpos:= aScan(aGrilla,{|x| x[1]==aRow[r] .and. x[2]==aCol[c]})
         if xpos<>0
            if aGrilla[xpos,5]<>0
               xultval:= aGrilla[xpos,5]*xCE
               xok:= .t.
               exit
            endif
         endif
      endfor
      if xok
         xtotalp+= xultval
         ? xreng
         ? aRow[r]+"³  EUROS³"+str(xultval,12,2)+"³"
         for c:= 1 to len(aCol)
            xpos:= aScan(aGrilla,{|x| x[1]==aRow[r] .and. x[2]==aCol[c]})
            if xpos==0
               ?? space(12)+"³"
            else
               ?? str(aGrilla[xpos,5],12,2)+"³"
            endif
         endfor
      endif
   endfor
   ? "ÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÅ"+replicate("ÄÄÄÄÄÄÄÄÄÄÄÄÁ",len(aCol)-1)+"ÄÄÄÄÄÄÄÄÄÄÄÄÙ"
   ? "  TOTAL PESIFICADO³"+str(xtotalp,12,2)+"³"
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÙ"
   eject
   endprn()
enddo
Return

Function ActRecurso(x)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),Field->NUMERO:= Field->NUMERO+1,dbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta

Function GetRecurso(x)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| Field->NUMERO},1,.f.)))
Return Rta
