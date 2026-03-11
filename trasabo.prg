#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"

Procedure Main(param1)
Local Op:=0


Private Gstation:=Right(lnetname(),8)
tirap:= {}
_lstVal:= 0
_strVal:= ""
_curVal:= 0
_lstOper:= " "
_Deci:= 2
If Param1==NIL
   Param1:=""
endif
Telef     :='Rotativas 351-5551330'
Direcc    :='Olmos 20 2§ Sub - Cba.'
empresa   :='FACIL S.A.'
mcuit     :='30-69429167-4'
mingbru   :='27003881-6'
StrFec :=Str(Day(myDate()),2)+' de '+AllTrim(tMes(Month(mydate())))+' de '+Str(year(mydate()),4)+'.'

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif


Carred(.f.)

plaser:= GetPRN("LASER")
prndef(plaser)

Colores()
BorraAux()
Setfec()
Setcal()
SetBlankScr()
Set Confirm ON
@ 0,0,maxrow(),maxcol() Box Replicate('²',9) Color nGetColor(8)
if empty(val(getEnv("SUC")))
   Error("Estaci¢n no valida para operar","verifique!!!")
   Cls
   Return
endif
if !n_Login()
   Cls
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Cls
   Return
endif
If "/I"$Upper(param1)
  nIndices()
Endif
Close Data
cls
xAbog:= 0
nRecu(5,5,10,70)
@ 6,6 Say "Abogado N§" Get xAbog valid AyuAbogado(@xAbog) Picture "99"
read
if lastkey()==27 .or. xAbog==0
   Close Data
   Cls
   Return
endif
cabog:= abogado->nombre
mailabo:= abogado->mail
ccmailabo:= abogado->ccmail
@ 8,6 Say cabog
addmenubar("Cr‚ditos")
addmenuitem(">/Traspaso de Cr‚ditos ",101,"Traspaso de Cr‚ditos.")
addmenuitem(">/Listado de Control   ",102,"Listado de Traspaso de Cr‚ditos.")
addmenuitem(">/Anula Traspaso       ",103,"Anula Traspaso de Cr‚ditos.")
addmenuitem(">/Modificaci¢n Traspaso",104,"Modificaci¢n Traspaso de Cr‚ditos.")
addmenuitem(">/Salida    (F10)      ",511,"Fin del trabajo.",K_F10)

addmenubar("Tarjetas")
addmenuitem(">/Traspaso de Tarjetas ",201,"Traspaso de Tarjetas.")
addmenuitem(">/Listado de Control   ",202,"Listado de Traspaso de Tarjetas.")
addmenuitem(">/Anula Traspaso       ",203,"Anula Traspaso de Tarjetas.")
addmenuitem(">/Modificaci¢n Traspaso",204,"Modificaci¢n Traspaso de Tarjetas.")

addmenubar("Disco")
addmenuitem(">/Traspaso a Disco    ",301,"Traspaso de Tarjetas y Creditos.")
addmenuitem(">/Entrega de Docum.   ",302,"Entrega de Documentacion Tarjetas y Creditos.")
addmenuitem(">/Archivo de Demandas ",303,"Archivo de Demandas.")
addmenuitem(">/Enviar fotos x dni  ",305,"Enviar fotos x dni.")
addmenuitem(">/Ctrl de Cuentas     ",304,"Control de cuentas.")

menuPrin(@op)

MenDesde()
Close Data
MenHasta()
Cls
Return

**********
Function menuPrin(op)
local Scr:= SaveScreen()
MenuTit("Menu General")
While .T.
  // MODIFICAR PARA QUE NO SE CIERREN LAS BASES MAS USADAS
  *Close Data
  for i:= 1 to 255
     vDB:= upper(allTrim(alias(i)))
     if !empty(vDB) .and. vDB!="BASES"
        if bases->(dbSeek(vDB,.f.))
           if bases->cerrar
              (i)->(nUse())
            endif
        else
           (i)->(nUse())
        endif
     endif
  endfor
  DispKey()
  ActiveMenuBar(4,.t.)
  If Lastkey()==K_ESC
    Op:=0
  Else
    Op:=GetCurValue()
  EndIf
  Do Case

  // Creditos       ÛÛÛ traspCre.prg
  Case op==101
    MenuTit("Traspaso de Cr‚ditos")
    TCred()
  Case op==102
    MenuTit("Listados de Cr‚ditos")
    LstCred()
  Case op==103
    MenuTit("Anulacion de Cr‚ditos")
    AnulaCre()
  Case op==104
    MenuTit("Modificaci¢n de Cr‚ditos")
    ModiCre()

  // Tarjetas       ÛÛÛ traspTar.prg
  Case op==201
    MenuTit("Traspaso de Tarjetas")
    TTarj()
  Case op==202
    MenuTit("Listados de Tarjetas")
    LstTarj()
  Case op==203
    MenuTit("Anulacion de Tarjetas")
    AnulaTar()
  Case op==204
    MenuTit("Modificaci¢n de Tarjetas")
    ModiTar()
  Case op==301
    MenuTit("Traspaso a Disco")
    DiscoCreTar()
  Case op==302
    MenuTit("Entrega de Documentacion")
    LstDocum()
  Case op==303
    MenuTit("Archivo de Demandas")
    DemEJ()
  Case op==304
    MenuTit("Control de cuentas")
    ctrlctas()
  Case op==305
    MenuTit("Enviar fotos x dni")
    enviarfotos()
  Case op==511
    Exit
  EndCase
EndDo
Restore Screen From scr
Return

Function DispKey()
Local aKey:= {{'F10' ,'Salir'  }}
Local I
SetPos(maxRow()-1,0)
For I:= 1 to Len(aKey)
   @ row(),col() Say aKey[i,1]     Color nGetColor(5)
   @ row(),col() Say '-'+aKey[i,2]+' ' Color nGetColor(6)
EndFor
Return

FUNCTION menuTit(Str)
nRecu(00,00,3,maxCol())
Say(PadC("´"+Str+"Ã",maxCol()-2,"Ä"),00,01,nGetColor(1))
@ 01,01 Say empresa                    color nGetColor(6)
@ 01,65 Say 'SUCURSAL:'                color nGetColor(6)
@ 01,75 Say ' '+GetEnv('Suc')+' '      color nGetColor(12)
@ 02,01 Say direcc+' '+telef           color nGetColor(6)
@ 0,63 SAY DTOC(myDATE())+" "+TIME() COLOR "I"
Return

Function AyuAbogado(x)
if Empty(x)
   if Ayuda2("CODIGO    NOMBRE","STR(CODIGO)+'³'+NOMBRE",,"ABOGADO",{{"NOMBRE:",2},{"CODIGO:",1}})
      x:= ABOGADO->CODIGO
      return .t.
   else
      return .f.
   endif
endif
Return ABOGADO->(cmpReturn(x,,1,.f.))
