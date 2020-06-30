#include "inkey.ch"
#include "print.ch"

Procedure Anuladia10()
use pp
dbGoTop()
While !Eof()
   puntos->(dbSeek(str(pp->dni),.f.))
   while puntos->(!eof() .and. dni==pp->dni)
      if puntos->fecha==ctod("10/11/2003")
         puntos->(nrlock())
         puntos->(dbDelete())
      else
         puntos->(nrlock())
         puntos->acumulado:= puntos->acumulado - pp->puntos
      endif
      puntos->(dbSkip())
   enddo
   dbSkip()
enddo
Return

Procedure grabapuntos()
fecini:= ctod("10/11/2003") //135377
aRec:= {}
select cta_tarj
dbsetorder(4)
dbSeek(dtos(fecini),.f.)
While !eof()
   if codint==2 .or. codint==10
      if left(nrorec,2)=="B2"
         xpago:= Haber-Debe
         xpos:= aScan(arec,{|x| x[1]==2 .and. x[2]==titular .and. x[4]==alltrim(nrorec)})
         if xpos==0
            aAdd(aRec,{2,titular,xpago,alltrim(nrorec)})
         else
            aRec[xpos,3]+= xpago
         endif
      endif
   endif
   dbSkip()
enddo
select cta_cte
dbsetorder(2)
dbSeek(dtos(fecini),.f.)
While !eof()
   if codint==2 .and. !(left(codop,2)=="PP")
      if left(recibo,2)=="B2"
         xpago:= Haber-Debe
         xpos:= aScan(arec,{|x| x[1]==1 .and. x[2]==codigo .and. x[4]==alltrim(recibo)})
         if xpos==0
            aAdd(aRec,{1,codigo,xpago,alltrim(recibo)})
         else
            aRec[xpos,3]+= xpago
         endif
      endif
   endif
   dbSkip()
enddo

aRec:= aSort(aRec,,,{|x,y| x[4]<y[4] })

for xpos:= 1 to len(aRec)
   SavePuntos(aRec[xpos,1],aRec[xpos,2],aRec[xpos,3],aRec[xpos,4])
endfor

return


Function Premio()
local scr:= saveScreen()
local xdni:= 0
local xpremio:= space(40)
local npuntos:= 0
local pacum:= 0
local numrec:= 0
local lrec
local xerror
GetCAnt()
if cierres->(!bof())
   dCierreAct:= cierres->feccierre
   dCierreAnt:= nCierre(dCierreAct,-1)
   dCierreNext:= nCierre(dCierreAct,1)
else
   Error("Error en archivo de cierres")
   Return
endif
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "DNI:" Get xdni Picture "99999999" Valid xdni<>0 .and. mae_cli->(cmpreturn(xdni,,1,.f.)) .and. CtrlDni(xdni,.f.)
   read
   if lastkey()==27
      exit
   endif
   mae_cli->(cmpreturn(xdni,,1,.f.))
   @ 6,30 Say Mae_cli->nombre
   //controlar que tenga todo al dia.
   //control de creditos
   xErrorC:= .f.
   xErrorG:= .f.
   xErrorT:= .f.
   mae_Cred->(dbSetOrder(1))
   mae_Cred->(dbSeek(xdni,.f.))
   while mae_cred->(!Eof() .and. codsolic==xdni)
      if !mae_cred->propio$NOPROPIO
         if getmora()>0
            xErrorC:= .t.
            Error("Credito no esta al dia")
            exit
         endif
      endif
      mae_cred->(dbSkip())
   enddo
   mae_Cred->(dbSetOrder(2))
   mae_Cred->(dbSeek(xdni,.f.))
   while mae_cred->(!Eof() .and. codgara==xdni)
      if !mae_cred->propio$NOPROPIO
         if getmora()>0
            xErrorG:= .t.
            Error("Garante de Credito que no esta al dia")
            exit
         endif
      endif
      mae_cred->(dbSkip())
   enddo
   if tarjetas->(cmpReturn(xdni,,2,.f.))
      if GetMoraTarj(xdni,dCierreNext,dCierreAct)>0
         xErrorT:= .t.
         Error("Tarjeta no esta al dia")
      endif
   endif
   if xErrorC .or. xErrorG .or. xErrorT
      if !n_Login()
         Loop
      endif
      if !Autorizado("EXTRASUP")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Loop
      endif
   endif
   pacum:= SavePuntos(0,xdni,0,"")
   if pacum<=0
      error("NO TIENE PUNTAJE ACUMULADO")
      exit
   endif
   @ 7,6 Say "ACUM..: "+Str(pacum,10,2)
   @ 8,6 Say "PUNTOS:" Get npuntos Picture "999999.99" valid npuntos > 0 .and. npuntos <= round(pacum,2)
   @ 9,6 Say "PREMIO:" Get xpremio Picture "@!" valid !empty(xpremio)
   read
   if lastkey()==K_ENTER
      if npuntos==200
         //controlar que no se haya entregado otro premio por 200 puntos
         xxok:= .t.
         puntos->(dbSetOrder(1))
         if puntos->(dbSeek(str(xdni,8),.f.))
            while puntos->(!Eof() .and. dni==xdni)
               if puntos->codint==9
                  xxok:= .f.
                  exit
               endif
               puntos->(dbSkip())
               work()
            enddo
         endif
         if !xxok
            error("Premio ya retirado")
            Loop
         endif
      endif
      if confirm("confirma entrega de premio",{"Si","No"})==1
         numrec:= ActRecurso(38)
         lrec:= "PR"+strtran(STR(numrec,8)," ","0")
         if npuntos==200
            pacum:= SavePuntos(9,xdni,-npuntos,lrec,xpremio)
         else
            pacum:= SavePuntos(5,xdni,-npuntos,lrec,xpremio)
         endif
         startprint(,1)
         ? nExpande(empresa)
         ?
         ?
         ? "                          RECIBO Nº",lrec
         ? "                              FECHA",myDate()
         ?
         ?
         ? "   RECIBI DE",empresa,"UN/A:",xpremio
         ? "   POR EL USO DE PREMIOS Y PUNTAJES FACIL, EQUIVALENTE A",AllTrim(Str(npuntos,10,2))
         ?
         ?
         if npuntos==200
            ? "   PUNTAJE ANTERIOR.:",Str(pacum,10,2)
            ? "   PUNTAJE UTILIZADO:",Str(npuntos,10,2),"  NO RESTA PUNTAJE ACUMULADO"
            ? "   PUNTAJE ACTUAL...:",Str(pacum,10,2)
         else
            ? "   PUNTAJE ANTERIOR.:",Str(pacum+npuntos,10,2)
            ? "   PUNTAJE UTILIZADO:",Str(npuntos,10,2)
            ? "   PUNTAJE ACTUAL...:",Str(pacum,10,2)
         endif
         ?
         ? "                      ",str(xdni,8),mae_Cli->nombre
         ?
         ?
         ? "                      -------------------------"
         ? "                         Firma y Aclaración    "
         eject
         endprint()
      endif
   endif
enddo
restore Screen From Scr
Return

Procedure LstPremSE()

h:= 1
startprn(,1)
select puntos
dbSetorder(2)
dbGoTop()
While !Eof()
   if left(recibo,2)=="PR" .and. empty(fecent)
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? "Premios sin entregar                Hoja Nº",str(h++,3)
         ? "Fecha:",myDate()
         ? "-------------------------------------------------------------------------"
         ? "Fecha    Recibo            DNI    PUNTOS  PREMIO"
         ? "-------------------------------------------------------------------------"
      endif
      ? fecha,recibo,dni,str(puntos,8,2),premio
   endif
   dbSkip()
   work()
enddo
eject
endprn()


Return

Function EntregaPremio()
local scr:= saveScreen()
local xdni:= 0
local xpremio:= space(40)
local npuntos:= 0
local pacum:= 0
local numrec:= 0
local lrec
local xerror
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
GetCAnt()
if cierres->(!bof())
   dCierreAct:= cierres->feccierre
   dCierreAnt:= nCierre(dCierreAct,-1)
   dCierreNext:= nCierre(dCierreAct,1)
else
   Error("Error en archivo de cierres")
   Return
endif
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "DNI:" Get xdni Picture "99999999" Valid xdni<>0 .and. mae_cli->(cmpreturn(xdni,,1,.f.)) .and. CtrlDni(xdni,.f.)
   read
   if lastkey()==27
      exit
   endif
   mae_cli->(cmpreturn(xdni,,1,.f.))
   @ 6,30 Say Mae_cli->nombre
   //controlar que tenga todo al dia.
   //control de creditos
   xErrorC:= .f.
   xErrorG:= .f.
   xErrorT:= .f.
   mae_Cred->(dbSetOrder(1))
   mae_Cred->(dbSeek(xdni,.f.))
   while mae_cred->(!Eof() .and. codsolic==xdni)
      if !mae_cred->propio$NOPROPIO
         if getmora()>0
            xErrorC:= .t.
            Error("Credito no esta al dia")
            exit
         endif
      endif
      mae_cred->(dbSkip())
   enddo
   mae_Cred->(dbSetOrder(2))
   mae_Cred->(dbSeek(xdni,.f.))
   while mae_cred->(!Eof() .and. codgara==xdni)
      if !mae_cred->propio$NOPROPIO
         if getmora()>0
            xErrorG:= .t.
            Error("Garante de Credito que no esta al dia")
            exit
         endif
      endif
      mae_cred->(dbSkip())
   enddo
   if tarjetas->(cmpReturn(xdni,,2,.f.))
      if GetMoraTarj(xdni,dCierreNext,dCierreAct)>0
         xErrorT:= .t.
         Error("Tarjeta no esta al dia")
      endif
   endif
   xreci:= 0
   @ 8,6 Say "RECIBO:" get xreci Picture "9999999999" valid !Empty(xReci)
   read
   if lastkey()==K_ESC
      Loop
   endif
   lrec:= "PR"+strtran(STR(xReci,8)," ","0")
   xxok:= .f.
   puntos->(dbSetOrder(1))
   if puntos->(dbSeek(str(xdni,8),.f.))
      while puntos->(!Eof() .and. dni==xdni)
         if alltrim(puntos->recibo)==lrec
            xxok:= .t.
            exit
         endif
         puntos->(dbSkip())
         work()
      enddo
   endif
   if !xxok
      error("Recibo no registrado")
      Loop
   endif
   if !empty(puntos->fecent)
      error("Premio ya entregado el "+dtoc(puntos->fecent))
      Loop
   endif
   if confirm("confirma entrega de premio",{"Si","No"})==1
      puntos->(nrlock())
      puntos->fecent:= myDate()
      puntos->ent_userid:= n_userid()
      puntos->(dbunlock())
      puntos->(dbCommit())
   endif
enddo
restore Screen From Scr
Return


Function SavePuntos(xcodint,xdni,xmonto,xreci,xpremio)
local xpuntos:= 0,xacum:= 0
do case
case xcodint==1
   // cada $ 2 --- 1 p > credito
   xpuntos:= round(int(xmonto/2),2)
case xcodint==2
   // cada $ 3 --- 2 p > tarjeta
   xpuntos:= round(int(xmonto/3)*2,2)
otherwise
   xpuntos:= xmonto*1
endcase
if xpremio==nil
   xpremio:= ""
endif
if xcodint<>9
   xacum:= xpuntos
endif
puntos->(dbSetOrder(1))
if puntos->(dbSeek(str(xdni,8),.f.))
   while puntos->(!Eof() .and. dni==xdni)
      if puntos->codint<>9
         xacum+= puntos->puntos
      endif
      puntos->(dbSkip())
      work()
   enddo
endif
if xcodint>0
   puntos->(ndbappend())
   puntos->codint:= xcodint
   puntos->dni:= xdni
   puntos->puntos:= xpuntos
   puntos->fecha:= myDate()
   puntos->recibo:= xreci
   puntos->pesos:= xmonto
   puntos->acumulado:= xacum
   puntos->premio:= xpremio
   puntos->(dbunlock())
   puntos->(dbCommit())
endif
Return xacum

Function anulapuntos(xdni)
local xpuntos:= 0,xacum:= 0
puntos->(dbSetOrder(1))
if puntos->(dbSeek(str(xdni,8),.f.))
   while puntos->(!Eof() .and. dni==xdni)
      if puntos->codint<>9
         xacum+= puntos->puntos
      endif
      puntos->(dbSkip())
      work()
   enddo
endif
if xacum<>0
   puntos->(ndbappend())
   puntos->codint:= 8
   puntos->dni:= xdni
   puntos->puntos:= -xacum
   puntos->fecha:= myDate()
   puntos->recibo:= "PL"+dtos(myDate())
   puntos->pesos:= -xacum
   puntos->acumulado:= 0
   puntos->(dbunlock())
   puntos->(dbCommit())
endif
Return 0

