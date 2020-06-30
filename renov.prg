#INCLUDE "PRINT.CH"

NOPROPIO  := "NF"
pLaser:= "\\SERVER\LASER\"+upper(alltrim(netname()))+".PRN" //"LPT7"
if upper(alltrim(netname()))=="WS3"
   pChorroTinta:= "LPT1"
else
   pChorrotinta:= "\\WS3\HP640C\"+upper(alltrim(netname()))+".PRN" //"LPT9"
endif
prnDef(pLaser)

op:= 1
carred(.f.)
select mae_cred
dbsetorder(3)
dbGoTop()
while !Eof()
   if propio$"S " .and. cuotadeu>0 .and. cuotadeu<=(cuotas/2)
      xok:= .f.
      while .t.
         if cartaren->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
            exit
         endif
         xdni := codsolic
         rdni := rdni(xdni)
         xseven := moroso->(cmpreturn(rdni,,1,.f.))
         if xseven
            xseven:= .f.
            while moroso->(!eof() .and. doc==rdni)
               if moroso->adh<>"1813"
                  xseven:= .t.
                  exit
               endif
               moroso->(dbSkip())
            enddo
         endif
         //no seven
         if xseven
            exit
         endif
         //ver si tiene tarjeta
         xtarjs:= tarjetas->(cmpreturn(xdni,,1,.f.))
         if xtarjs
            exit
         endif
         xej:= caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
         if xej
            exit
         endif
         xmora:= GetMora()
         if xmora > 2
            exit
         endif
         xok:= .t.
         exit
      enddo
      if xok
         grabacarta()
         prnCarta()
      endif
   endif
   skip
enddo
return

Procedure GrabaCarta()
CartaRen->(ndbAppend())
CartaRen->codop   := mae_cred->codop
CartaRen->nrocred := mae_cred->nrocred
CartaRen->fecha   := date()
Return

Procedure PrnCarta()
StartPrint(pLaser,1)
Mae_Cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
?
?
? nExpande("Facil S.A."),nComprime("                                       Av. Olmos 20 2§ Subsuelo Local A,B y C - Cordoba - Argentina")
? Space(30),                                                nComprime("          Tel.: (0351)4218991 - Email: facil@arnet.com.ar")
? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
? nNegrita("Pr‚stamos personales")
?
?
?
? "                                           CORDOBA, NOVIEMBRE DE 2001"
?
? "  ESTIMADO:",mae_cli->nombre
?
? "  DOMICILIO:",mae_cli->Domicilio
? "  BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
? "  LOCALIDAD:",mae_cli->localidad
? "  COD.POST.:",mae_cli->codpost
?
? "  ASUNTO CREDITO:",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
setlpi(4)
setTimes(.t.,18)
? chr(27)+"(s1S"
?
?
? "    De nuestra consideraci¢n:"
?
?
? "                                Nos dirigimos a Usted a los efectos de informar-"
? "    le que su cr‚dito de referencia le queda  unicamente "+str(cuotadeu,2)+" cuotas  para"
? "    ser cancelado."
?
? "                                El motivo  de  la presente  es  manifestarle  que"
? "    para nosotros ha sido un verdadero placer poder contar  con  Usted"
? "    como cliente."
?
? "                                Por ello le ofrecemos YA, un cr‚dito a su medi-"
? "    da y hasta el monto de su sueldo neto, descontando  las  cuotas que"
? "    tengan pendientes de su credito actual con un importante  bonifica-"
? "    ci¢n por PRONTO PAGO"
?
? "                                Acerquese por nuestras oficinas  con  su £ltimo"
? "    recibo de sueldo y DNI, y obtendr  su pr‚stamo en el acto  ASI DE"
? "    FACIL!!!"
?
? "                                Reclame sin costo alguno su tarjeta FACIL CARD"
?
?
? "                                                  MATILDE BEJAR"
? "                                                    DIRECTORA"
? chr(27)+"(s0S"
setlpi(6)
setTimes(.f.)
Eject
EndPrint()
Return

Function GetMora(f)
local rta:= 0
if mae_cred->propio$NOPROPIO
   ifnil(@f,FecIniAct)
else
   ifnil(@f,date())
endif
if CuotaAdeu(mae_Cred->Cuotas) .and. VencimCuot(PrimCuotAdeu())<f
   rta:= (year(f)-year(VencimCuot(PrimCuotAdeu())))*12+(month(f)-month(VencimCuot(PrimCuotAdeu())))
   if day(VencimCuot(1))<day(f)
      rta++
   endif
endif
Return int(rta)

****************
/*Function VencimCuot(x)
Return incmonth(Mae_Cred->fecvto,x-1)*/

****************
Function VencimCuot(x)
//local rta:= incmonth(fstday(Mae_Cred->fecvto)+9,x-1) //siempre se saca sobre el dia 10
local rta:= incmonth(Mae_Cred->fecvto,x-1)
if vtocred->(cmpreturn(date(),,2,.f.))
   if rta==vtocred->vtocred
      rta:= vtocred->nuevto
   endif
endif
Return rta


****************
Function PrimCuotAdeu()
Return int(Mae_Cred->(cuotas-cuotAdeu+1))

****************
Function nPrimCuotAdeu()
Rta:= PrimCuotAdeu()
if Rta>Mae_Cred->Cuotas
   Return Mae_Cred->Cuotas
endif
Return Rta


****************
Function CuotaAdeu(x)
Return PrimCuotAdeu()<=x

Function rdni(x)
local rdni
rdni := val(mae_cli->(cmpreturn(x,{|| DNI},1,.f.,.t.)))
if empty(rdni)
   rdni:= x
endif
return strzero(rdni,8)
