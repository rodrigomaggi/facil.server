#include "print.ch"

carred(.f.)

listsaldcre()

return

*
*
********************************
* Listado de Saldos de Cr‚ditos
********************************
Procedure listsaldcre()
local xModo
private pan1,conhoj,acudebe,acuhabe,cod,saldo,saldotot,desc,cant,i,enc
enc=0
desc=" "
cod=0
d=0
h=0
xModo:= " "
saldotot=0
totdia=0
xsaldotot=0
xtotdia=0
private tabla:={}
private amontodoc:= 0
private lmontodoc:= 0
private tamontodoc:= 0
private tlmontodoc:= 0
private lotros:= aotros:= 0
private lpagos:= apagos:= 0
private lpunit:= apunit:= 0
private ldescu:= adescu:= 0
private lgasto:= agasto:= 0
private itablaf:= {0,0,0,0,0,0}
private itablal:= {0,0,0,0,0,0}
private tablaf:= {0,0,0,0,0,0}
private tablal:= {0,0,0,0,0,0}
save screen to pan1
if dow(date())==2 //esto es para que el lunes aparezca el sabado y no el domingo
   fec:= date()-2
else
   fec:= date()-1
endif
fec:=  atod({28,2,98})
xfec1:= atod({28,2,98})
if lastkey()<>27
   saldoven:= 0
   saldoave:= 0
   saldotot:= 0
   lsaldoven:= 0
   lsaldoave:= 0
   lsaldotot:= 0
   startprn(,1)
   tit_salcre()
   lsuma:= .f.
   mae_cred->(dbSetOrder(3))
   mae_cli->(dbSetOrder(1))
   impupago->(dbSetOrder(1))
   sele cta_cte
   set order to 1
   CANTREC:= cta_cte->(LASTREC())
   CONTREC:= 0
   go top
   conhoj=0
   do while !eof()
      saldopar:= 0
      xcod:= cta_cte->codop
      xnro:= cta_cte->nrocred
      //importe vencido antes de febrero
      //importe a vencer en febrero y despues
      //cuotas venc
      //cuotas a vencer
      mae_cred->(dbSeek(cta_cte->(codop+Str(nroCred)),.f.))
      mae_cli->(dbSeek(mae_cred->codsolic,.f.))
      enajc:= En_ajc(cta_cte->codop,cta_cte->nrocred)
      ctamin:= 0
      aDatos:= {0,0,0,0}
      For i:= 1 to mae_cred->cuotas
         if VencimCuot(i) < xfec1
            aDatos[1]+= mae_cred->impcuota
            aDatos[2]++
            ctamin++
         else
            aDatos[3]+= mae_cred->impcuota
            aDatos[4]++
         endif
      endFor
      while !eof() .and. cta_cte->codop == xcod .and. cta_cte->nrocred == xnro
         xcta:= cta_cte->cuota
         xsaldcta:= mae_cred->impcuota
         while !eof() .and. cta_cte->codop == xcod .and. cta_cte->nrocred == xnro .and. xcta == cta_cte->cuota
            if cta_cte->fecmov<=fec
               if cta_Cte->cuota>0
                  if cta_cte->cuota>=ctamin
                     aDatos[1]-= cta_cte->(haber-debe)
                  else
                     aDatos[3]-= cta_cte->(haber-debe)
                  endif
               endif
               xsaldcta+= cta_cte->(debe-haber)
               saldopar+= cta_cte->(debe-haber)
               if enajc
                  lsaldotot+= cta_cte->(debe-haber)
               else
                  saldotot+= cta_cte->(debe-haber)
               endif
            endif
            skip
            contrec++
            if contrec%100=0
               say(Str(contrec/cantrec*100,10,2)+"%",maxrow(),0)
            endif
         enddo
         if xcta>0
            if abs(xsaldcta)<0.01
               if xcta>=ctamin
                  aDatos[2]--
               else
                  aDatos[4]--
               endif
            endif
         endif
      enddo
      if abs(saldopar)>=0.01
         tit_salcre()
         SetComp(.t.)
         ? xcod,str(xnro,6),mae_cli->nombre,mae_cred->impcuota,str(aDatos[1],10,2),str(aDatos[2],2),str(aDatos[3],10,2),str(aDatos[4],2)
         if enajc
            ?? "  LEGAL"
         endif
         SetComp(.f.)
         if enajc
            lsaldoven+= aDatos[1]
            lsaldoave+= aDatos[3]
         else
            saldoven+= aDatos[1]
            saldoave+= aDatos[3]
         endif
      endif
   enddo
   tit_salcre()
   ? "CARTERA ACTIVA:"
   ? "SALDO VENCIDO.:",str(saldoven,12,2)
   ? "SALDO A VENCER:",str(saldoave,12,2)
   ? "SALDO TOTAL...:",str(saldotot,12,2)
   tit_salcre()
   ? "CARTERA EN LEGALES:"
   ? "SALDO VENCIDO.:",str(lsaldoven,12,2)
   ? "SALDO A VENCER:",str(lsaldoave,12,2)
   ? "SALDO TOTAL...:",str(lsaldotot,12,2)
   tit_salcre()
   ? "TOTAL GENERAL:"
   ? "SALDO VENCIDO.:",str(saldoven+Lsaldoven,12,2)
   ? "SALDO A VENCER:",str(saldoave+Lsaldoave,12,2)
   ? "SALDO TOTAL...:",str(saldotot+Lsaldotot,12,2)
   eject
   endprn()
endif
restore screen from pan1
Return

procedure tit_salcre()
conhoj=conhoj+1
if conhoj>1
   eject
endif
? nexpande(" PADRON DE CREDITOS AL 28 DE FEBRERO DE 1998")
? nnegrita(empresa)+"                                                     HOJA: "+str(conhoj,3)
? Replicate('Ä',80)
SetComp(.t.)
? " C¢digo             Nombre              CUOTAS VENCIDAS   CUOTAS A VENCER LEGALES"
SetComp(.f.)
? Replicate('Ä',80)
return

Function en_AJC(cod,cre)
Return CAJ_Cred->(cmpReturn(COD+STR(CRE,10),,1,.f.))

****************
Function VencimCuot(x)
Return incmonth(Mae_Cred->fecvto,x-1)
