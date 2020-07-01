#include "error.ch"
#INCLUDE "INKEY.CH"

Procedure mac(xbat)

While .t.
   begin sequence
      SetKey(K_F10,{|| Reinicia()})
      SetKey(K_CTRL_F,{|| Fin()})
      SET SCORE OFF
      SET WRAP ON
      SET DATE FRENCH
      SET DELETE ON
      SET CONFIRM ON
      SET EXCLUSIVE OFF
      SET CURSOR ON
      Ini(xbat)
      recover using obj
         Loop
   endsequence
enddo
return

Function Reinicia()
break
return

Function Fin()
Cls
Quit
Return

Procedure Ini(xbat)
local scr:= saveScreen()
local xdni,getlist:= {}
while .t.
ProtScr()
@ 0,0 Say "            >>> PRESIONE LA TECLA VERDE PARA INICIAR DE CERO <<<" Color "W+*/N"
text
ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿
³               ÛÛÛÛÛ ÛÛÛÛÛ ÛÛÛÛÛ Û Û      ÛÛÛÛÛ ÛÛÛÛÛ                      ³
³               Û     Û   Û Û     Û Û      Û     Û   Û                      ³²²
³               Û     Û   Û Û     Û Û      Û     Û   Û                      ³²²
³               ÛÜÜÜÜ ÛÜÜÜÛ Û     Û Û      ÛÛÛÛÛ ÛÛÛÛÛ                      ³²²
³               Û     Û   Û Û     Û Û          Û Û   Û                      ³²²
³               Û     Û   Û Û     Û Û          Û Û   Û                      ³²²
³               Û     Û   Û ÛÛÛÛÛ Û ÛÛÛÛÛ  ÛÛÛÛÛ Û   Û                      ³²²
³                                                                           ³²²
³               ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ                      ³²²
³                                                                           ³²²
³                                                                           ³²²
³   ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ    ³²²
³   Û                                                                  Û    ³²²
³   Û   INGRESE SU NUMERO DE DOCUMENTO:                                Û    ³²²
³   Û                                                                  Û    ³²²
³   ÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛÛ    ³²²
³                                                                           ³²²
³                                                                           ³²²
³                   PRESIONE LA TECLA ROJA PARA CONTINUAR                   ³²²
³                                                                           ³²²
³                                                                           ³²²
ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ²²
   ²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²²
endtext
xdni:= 0
@ 15,50 Get xdni picture "99999999" valid xdni>0
read
if lastkey()==K_ENTER
   Set Console Off
   Set Print On
   Set Print to (xbat+".BAT")
   Set Device To Printer
   ? "Echo off"
   ? "pac "+str(xdni)
   Set Device To Screen
   Set Print to
   Set Print Off
   Set Console On
   ErrorLevel(10)
   Quit
endif
endDo
Restore Screen From Scr
Return


Function ProtScr()
Local I,J,ok
Cls
While .t.
   For I:= 0 To MaxCol()
      For J:= 0 To MaxRow()
         @ J,I Say "*" Color "W+/N"
         @ MaxRow()-J,MaxCol()-I Say " " Color "W+/N"
         @ MaxRow()/2,27 Say "[ PRESIONE LA TECLA ROJA ]" Color "W+*/N"
         ok:= Inkey()
         if ok==K_ENTER
            Return
         endif
      EndFor
   EndFor
EndDo
Return
