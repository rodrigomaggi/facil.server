#include "print.ch"
#include "inkey.ch"

carred(.f.)

CLS
@ 5,5 prompt "CAJAS"
@ 6,5 prompt "CAPITAL"
@ 7,5 prompt "CAPITAL MENS"
menu to xop
do case
case xop==1
   grcaja()
case xop==2
   grCapital()
case xop==3
   grCapMens()
endcase
return

Procedure grCaja()
xfec1:= xfec2:= date()
while .t.
   nRecu(5,5,20,70)
   @ 6,6 Say "Fecha desde:" get xfec1
   @ 7,6 Say "      hasta:" get xfec2
   read
   if lastkey()==27
      exit
   endif
   startprint("graph.dat")
   ?? "CAJAS "+str(day(XFEC1),2)+" al "+str(day(XFEC2),2)+" "+left(tmes(xfec1),3)+" (en miles)#"
   salCaj->(dbSetOrder(1))
   salCaj->(dbSeek(dtos(xfec1),.t.))
   while salcaj->(!Eof() .and. fecha<=xfec2)
      ? str(day(salcaj->fecha),2)+"~"+alltrim(str(salcaj->saldo/1000,12,2))+"~"
      salcaj->(dbSkip())
   enddo
   endprint()
   run("barchart.exe")
enddo
Return

Procedure grCapital()
xfec1:= xfec2:= date()
while .t.
   nRecu(5,5,20,70)
   @ 6,6 Say "Fecha desde:" get xfec1
   @ 7,6 Say "      hasta:" get xfec2
   read
   if lastkey()==27
      exit
   endif
   startprint("graph.dat")
   ?? "CAPITAL "+str(day(XFEC1),2)+" al "+str(day(XFEC2),2)+" "+left(tmes(xfec1),3)+" (en miles)#"
   mae_Cred->(dbSetOrder(4))
   mae_cred->(dbSeek(dtos(xfec1),.t.))
   while mae_cred->(!Eof() .and. fecalta<=xfec2)
      xtotcap:= 0
      xdia:= mae_cred->fecalta
      while mae_cred->(!Eof() .and. fecalta==xdia)
         xtotcap+= mae_Cred->capital
         mae_Cred->(dbSkip())
      enddo
      ? str(day(xdia),2)+"~"+alltrim(str(xtotcap/1000,12,2))+"~"
   enddo
   endprint()
   run("barchart.exe")
enddo
Return

Procedure grCapMens()
xfec1:= xfec2:= date()
while .t.
   nRecu(5,5,20,70)
   @ 6,6 Say "Fecha desde:" get xfec1
   @ 7,6 Say "      hasta:" get xfec2
   read
   if lastkey()==27
      exit
   endif
   startprint("graph.dat")
   ?? "CAPITAL "+dtoc(xfec1)+" "+dtoc(xfec2)+" (en miles)#"
   mae_Cred->(dbSetOrder(4))
   mae_cred->(dbSeek(dtos(xfec1),.t.))
   while mae_cred->(!Eof() .and. fecalta<=xfec2)
      xtotcap:= 0
      xdia:= mae_cred->fecalta
      while mae_cred->(!Eof() .and. fecalta<=lstday(xdia))
         xtotcap+= mae_Cred->capital
         mae_Cred->(dbSkip())
      enddo
      ? left(tmes(xdia),3)+"~"+alltrim(str(xtotcap/1000,12,2))+"~"
   enddo
   endprint()
   run("barchart.exe")
enddo
Return

