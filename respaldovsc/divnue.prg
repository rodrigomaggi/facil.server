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
MORA            N          5          0
ULTIMOPAGO      F          8          0
********************************************************************

*/
Procedure Division()
Carred(.f.)
*armaDivision()
ListaDiv()
Return

Procedure ListaDiv()
Select DivCred
Index on if(antiredon==0,"A","B")+str(grupo)+str(mora)+str(CtasFut+CtasVenc,2)+str(CtasVenc)+Str(CtasRedon)+str(antiredon)+dtos(upagredon) to divCred
tcan1:= tcan2:= 0
tsal1:= tsal2:= 0
tant1:= tant2:= 0
StartPrn(,1)
h:= 1
psen:= .t.
While !Eof()
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "Division de cartera ACTIVA",date(),"     Hoja:",Str(h++,4)
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   endif
   xclave1:= if(antiredon==0,"A","B")
   if antiredon==0
      ? "**************** Creditos Sin Anticipo a Cuenta ***************"
   else
      ? "**************** Creditos Con Anticipo a Cuenta ***************"
   endif
   setcomp(.t.)
   ?  "   ³G³Credito       ³CA³M.Ctas.Ad.³CV³Mor³Anticipo  ³F.U.P.  "
   ?? "   ³G³Credito       ³CA³M.Ctas.Ad.³CV³Mor³Anticipo  ³F.U.P.  "
   setcomp(.f.)
   pvez:= .t.
   stcan1:= stcan2:= 0
   stsal1:= stsal2:= 0
   stant1:= stant2:= 0
   While !eof() .and. xClave1==if(antiredon==0,"A","B")
      xclave2:= if(antiredon==0,"A","B")+str(grupo)+str(mora)
      While !Eof() .and. xclave2 == if(antiredon==0,"A","B")+str(grupo)+str(mora)
         xclave3:= if(antiredon==0,"A","B")+str(grupo)+str(mora)+str(CtasFut+CtasVenc,2)+str(CtasVenc)
         While !Eof() .and. xclave3 == if(antiredon==0,"A","B")+str(grupo)+str(mora)+str(CtasFut+CtasVenc,2)+str(CtasVenc)
            xclave4:= if(antiredon==0,"A","B")+str(grupo)+str(mora)+str(CtasFut+CtasVenc,2)+str(CtasVenc)+Str(CtasRedon)
            While !Eof() .and. xclave4 == if(antiredon==0,"A","B")+str(grupo)+str(mora)+str(CtasFut+CtasVenc,2)+str(CtasVenc)+Str(CtasRedon)
               xclave5:= if(antiredon==0,"A","B")+str(grupo)+str(mora)+str(CtasFut+CtasVenc,2)+str(CtasVenc)+Str(CtasRedon)+str(antiredon)+dtos(upagredon)
               //pvez:= .t.
               While !Eof() .and. xclave5 == if(antiredon==0,"A","B")+str(grupo)+str(mora)+str(CtasFut+CtasVenc,2)+str(CtasVenc)+Str(CtasRedon)+str(antiredon)+dtos(upagredon)
                  if psen //.or. pvez
                     if h==1 .or. prow()>60
                        if h>1
                           eject
                        endif
                        ? "Division de cartera ACTIVA",date(),"     Hoja:",Str(h++,4)
                        ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
                        ?  "   ³G³Credito       ³CA³M.Ctas.Ad.³CV³Mor³Anticipo  ³F.U.P.  "
                        ?? "   ³G³Credito       ³CA³M.Ctas.Ad.³CV³Mor³Anticipo  ³F.U.P.  "
                        pvez:= .t.
                     endif
                  endif
                  SetComp(.t.)
                  if psen
                     divcred->(nrlock())
                     divcred->empresa:= 1
                     ?
                     tcan1++
                     tsal1+= montocuota*(ctasvenc+ctasfut)
                     tant1+= anticipo
                     stcan1++
                     stsal1+= montocuota*(ctasvenc+ctasfut)
                     stant1+= anticipo
                  else
                     if pvez
                        ? "   ³ ³              ³  ³          ³  ³   ³          ³        "
                     endif
                     divcred->(nrlock())
                     divcred->empresa:= 2
                     tcan2++
                     tsal2+= montocuota*(ctasvenc+ctasfut)
                     tant2+= anticipo
                     stcan2++
                     stsal2+= montocuota*(ctasvenc+ctasfut)
                     stant2+= anticipo
                  endif
                  ?? "   ³"+str(grupo,1)+"³"+codop,str(nrocredito)+"³"+str(ctasvenc+ctasfut,2)+"³"+str(montocuota*(ctasvenc+ctasfut),10,2)+"³"+str(CtasVenc)+"³"+Str(mora,3)+"³"+str(anticipo)+"³"+dtoc(ultimopago)
                  SetComp(.f.)
                  pvez:= .f.
                  psen:= !psen
                  dbSkip()
               EndDo
            EndDo
         EndDo
      EndDo
   EndDo
   //fin de creditos con anticipo o sin anticipo
   SetComp(.t.)
   ?
   ? "Totales:",Str(stcan1,5),Str(stsal1,10,2),Str(stant1,10,2),"                ",Str(stcan2,5),Str(stsal2,10,2),Str(stant2,10,2)
   ?
   SetComp(.f.)
   eject
   h:= 1
   psen:= .t.
EndDo
SetComp(.t.)
?
? "Totales:",Str(tcan1,5),Str(tsal1,10,2),Str(tant1,10,2),"                ",Str(tcan2,5),Str(tsal2,10,2),Str(tant2,10,2)
?
SetComp(.f.)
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
         if xg <> 5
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
            divCred->MORA       := aDat[5]
            if aDat[7]>0
               divCred->ANTICIPO   := aDat[7]
               divCred->ULTIMOPAGO := aDat[6]
               xredanti:= GetRedondeo(divcred->anticipo)
               xredultpago:= GetRedFecha(divcred->ULTIMOPAGO)
               divCred->ANTIREDON  := xredanti
               divcred->UPAGREDON  := xredultpago
            endif
         endif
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
   xredanti:= GetRedondeo(divcred->anticipo)
   xredultpago:= GetRedFecha(divcred->ULTIMOPAGO)
   divcred->(nrlock())
   divCred->CTASREDON  := xred
   divCred->ANTIREDON  := xredanti
   divcred->UPAGREDON  := xredultpago
   dbSkip()
enddo
return

Function GetRedFecha(FUP)
IF EMPTY(FUP)
   Return fup
else
   Return fup-dow(fup)+1  //para que ponga el primer dia de la semana
endif
Return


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

Function GetDatCred(vcodop,vnrocred)
Local aDat:= {0,0,0,ctod(''),0,ctod(''),0}
Local I
Local vVto
Local tPagoAnti:= 0
Local fUltPago:= ctod('')
   if Mae_cred->CuotAdeu==Mae_cred->Cuotas
      vVto:= Mae_Cred->FecVto
   else
      vVto:= IncMonth(Mae_Cred->FecVto,Mae_Cred->(Cuotas-CuotAdeu))
   EndIf
   aDat[4]:= vVto
   aDat[5]:= GetMora(Date())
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
      if cta_cte->codint==2 .and. cta_cte->cuota == Mae_Cred->(Cuotas-CuotAdeu+1)
         //es la ultima cuota impaga
         if cta_cte->fecAlt > fUltPago
            fUltPago:= cta_cte->fecAlt
         endif
         tPagoAnti+= cta_cte->(Haber-Debe)
      endif
      cta_cte->(dbSkip())
   EndDo
   aDat[6]:= fUltPago
   aDat[7]:= tPagoAnti
Return aDat

******************
Function GetMora(f)
local rta:= 0
ifnil(@f,date())
if CuotaAdeu(mae_Cred->Cuotas) .and. VencimCuot(PrimCuotAdeu())<f
   rta:= (year(f)-year(VencimCuot(PrimCuotAdeu())))*12+(month(f)-month(VencimCuot(PrimCuotAdeu())))
   if day(VencimCuot(1))<day(f)
      rta++
   endif
endif
Return int(rta)

****************
Function CuotaAdeu(x)
Return PrimCuotAdeu()<=x

****************
Function PrimCuotAdeu()
Return int(Mae_Cred->(cuotas-cuotAdeu+1))

****************************
Function VencimCuot(x)
//local rta:= incmonth(fstday(Mae_Cred->fecvto)+9,x-1) //siempre se saca sobre el dia 10
local rta:= incmonth(Mae_Cred->fecvto,x-1)
if vtocred->(cmpreturn(date(),,2,.f.))
   if fstday(rta)==fstday(vtocred->vtocred)
      rta:= vtocred->nuevto
   endif
endif
Return rta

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

