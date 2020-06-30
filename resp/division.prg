#include "print.ch"
/*
Regla para division
Armar Grupos por
   1 - Pesos (F2 AP BP F J K VC A B L L2 VP)
   2 - Dolares (VD C D 0D)
   3 - Mutuales (G G2 M M2 MT MTC SM)
   4 - Comercio (0 0C 0P)
   5 - Hipotecarios y Prendarios (H H1 I)
Luego por Cantidad de Cuotas Adeudadas (vencidas y a vencer) y Monto de
   Cuotas (Rango de 50 pesos)

********************************************************************
Estructura de la base de datos: DIVCRED.DBF

CODOP           C          3          0
NROCREDITO      N         10          0
GRUPO           N          2          0
CTASVENC        N          2          0
CTASFUT         N          2          0
CTASREDON       N         10          2
MONTOCUOTA      N         10          2
ANTICIPO        N         10          2
SALDOCTA        N         10          2
********************************************************************
*/
Procedure Division()
Carred(.f.)
armaDivision()
redocred()
ListaDiv()
Return

Procedure ListaDiv()
Select DivCred
Index on str(grupo)+str(CtasFut+CtasVenc,2)+str(CtasVenc)+Str(CtasRedon) to divCred for grupo<5
tcan1:= tcan2:= 0
tsal1:= tsal2:= 0
StartPrn(,1)
h:= 1
psen:= .t.
While !Eof()
   xclave:= str(grupo)+str(CtasFut+CtasVenc,2)+str(CtasVenc)+Str(CtasRedon)
   can1:= can2:= 0
   sal1:= sal2:= 0
   pvez:= .t.
   While !Eof() .and. xclave == str(grupo)+str(CtasFut+CtasVenc,2)+str(CtasVenc)+Str(CtasRedon)
      if psen .or. pvez
         if h==1 .or. prow()>60
            if h>1
               eject
            endif
            ? "Division de cartera ACTIVOS",date(),"     Hoja:",Str(h++,4)
            ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
         endif
      endif
      if psen
         ?
         can1++
         sal1+= saldocta
      else
         if pvez
            ? "   ","   ","          ","  ","  ","          "
         endif
         can2++
         sal2+= saldocta
      endif
      ?? "  |",codop,nrocredito,ctasvenc,ctasfut,saldocta
      pvez:= .f.
      psen:= !psen
      dbSkip()
   EndDo
   ?
   ? "Totales:",Str(can1,5),Str(sal1,10,2),"             ",Str(can2,5),Str(sal2,10,2)
   ?
   tcan1+= can1
   tcan2+= can2
   tsal1+= sal1
   tsal2+= sal2
EndDo
?
? "Totales:",Str(tcan1,5),Str(tsal1,10,2),"             ",Str(tcan2,5),Str(tsal2,10,2)
?
eject
EndPrn()

Return

Procedure ArmaDivision()


Select Mae_Cred
Set Order To 3
Go Top
While !Eof()
   if !CAJ_Cred->(dbSeek(mae_Cred->codop+str(mae_Cred->nrocred),.f.))
      if Mae_Cred->CuotAdeu>0
         xg:= GetGrupo(mae_cred->codop)
         xred:= GetRedondeo(Mae_Cred->ImpCuota)
         aDat:= GetDatCred(mae_cred->codop,mae_cred->nrocred)
         divCred->(ndbAppend())
         divCred->CODOP      := mae_cred->codop
         divCred->NROCREDITO := mae_cred->nrocred
         divCred->GRUPO      := xg
         divCred->CTASVENC   := aDat[1]
         divCred->CTASFUT    := aDat[2]
         divCred->CTASREDON  := xred
         divCred->MONTOCUOTA := Mae_Cred->ImpCuota
         divCred->SALDOCTA   := aDat[3]
      endif
   endIf
   dbSkip()
   Say(mae_cred->(codop+str(nrocred)),24,5)
EndDo
Return

Function redocred()
select divcred
go top
while !Eof()
   xred:= GetRedondeo(divcred->montoCuota)
   divcred->(nrlock())
   divCred->CTASREDON  := xred
   dbSkip()
enddo
return


Function GetRedondeo(x)
Local xx,xxx
xx:= Str(x,10,2)
xxx:= Val(SubStr(xx,6,2))
do case
case xxx<10
   x:= Val(SubStr(xx,1,5)+"10")
case xxx<20
   x:= Val(SubStr(xx,1,5)+"20")
case xxx<30
   x:= Val(SubStr(xx,1,5)+"30")
case xxx<40
   x:= Val(SubStr(xx,1,5)+"40")
case xxx<50
   x:= Val(SubStr(xx,1,5)+"50")
case xxx<60
   x:= Val(SubStr(xx,1,5)+"60")
case xxx<70
   x:= Val(SubStr(xx,1,5)+"70")
case xxx<80
   x:= Val(SubStr(xx,1,5)+"80")
case xxx<90
   x:= Val(SubStr(xx,1,5)+"90")
otherwise
   x:= Val(SubStr(xx,1,5)+"99")+1
endcase
Return x

/*
Function GetRedondeo(x)
Local xx
xx:= Str(x,10,2)
if Val(SubStr(xx,6,2))<50
   x:= Val(SubStr(xx,1,5)+"50")
else
   x:= Val(SubStr(xx,1,5)+"99")+1
endif
Return x
*/

Function GetDatCred(vcodop,vnrocred)
Local aDat:= {0,0,0}
Local I
Local vVto
   if Mae_cred->CuotAdeu==Mae_cred->Cuotas
      vVto:= Mae_Cred->FecVto
   else
      vVto:= IncMonth(Mae_Cred->FecVto,Mae_Cred->(Cuotas-CuotAdeu))
   EndIf
   For I:= Mae_Cred->(Cuotas-CuotAdeu+1) to Mae_Cred->Cuotas
      if vVto < Date()
         aDat[1]++
      else
         aDat[2]+= Mae_Cred->Cuotas-I+1
         Exit
      EndIf
      vVto:= IncMonth(vVto,1)
   EndFor
   cta_cte->(dbSeek(mae_Cred->codop+str(mae_Cred->nrocred),.f.))
   While cta_cte->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred)
      aDat[3]+= cta_cte->(Debe-Haber)
      cta_cte->(dbSkip())
   EndDo
Return aDat

Function GetGrupo(xcod)
Local rta:= 0
/*
   1 - Pesos (F2 AP BP F J K VC A B L L2 VP)
   2 - Dolares (VD C D 0D)
   3 - Mutuales (G G2 M M2 MT MTC SM)
   4 - Comercio (0 0C 0P)
   5 - Hipotecarios y Prendarios (H H1 I)
*/
do Case
Case xcod$"^F2 ^AP ^BP ^F  ^J  ^K  ^VC ^A  ^B  ^L  ^L2 ^VP ^"
   rta:= 1
Case xCod$"^VD ^C  ^D  ^0D ^"
   rta:= 2
Case xCod$"^G  ^G2 ^M  ^M2 ^MT ^MTC^SM ^"
   rta:= 3
Case xCod$"^0  ^0C ^0P ^"
   rta:= 4
Case xCod$"^H  ^H1 ^I  ^"
   rta:= 5
OtherWise
   rta:= 6
EndCase
Return rta

