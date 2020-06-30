#include "inkey.ch"
#include "print.ch"

REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")

carred(.f.)

xfec1:= xfec2:= date()

While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "mes pase a mora ..:" Get xfec1 valid {|| xfec1:= fstday(xfec1),.t.}
   @ 7,6 Say "emision iva ventas:" Get xfec2 valid rangos(xfec2,xfec1,lstday(xfec1))
   Read
   if lastkey()==K_ESC
      exit
   endif
   StartPrn(,1)
   h:= 1
   capi:= inte:= 0
   xfec3:= fstday(fstday(xfec2)-1)
   xper1:= fstday(xfec1)
   xper2:= lstday(xfec1)
   CAJ_Cred->(dbGoTop())
   While Caj_Cred->(!Eof())
      xfec:= Caj_Cred->Fecha
      if rangos(xfec,xper1,xper2)
         credi:= caj_cred->(CODOP+STR(NROCRED))
         mae_cred->(cmpreturn(credi,,3,.f.))
         ncuotas:= mae_Cred->cuotas
         nvto:= fstday(mae_cred->fecvto)
         ndecla:= 0
         for cta:= 1 to ncuotas
            if nvto<=xfec3
               if nvto<xfec3
                  //declaradas
                  ndecla++
               else
                  //ver si paso a extrafama antes de la emision del libro iva del mes
                  if xfec>xfec2
                     //paso despues del libro
                     //declarada
                     ndecla++
                  else
                     //no declarada
                     exit
                  endif
               endif
            else
               //no declaradas
               exit
            endif
            nvto+=35
            nvto:= fstday(nvto)
         endfor
         ntope:= ndecla
         for ncta:= 1 to ntope
            Cta_Cte->(dbSeek(credi+Str(ncta,2),.f.))
            xsal:= mae_cred->impcuota
            While Cta_Cte->(!Eof() .and. CODOP+STR(NROCRED,10)==credi .and. CUOTA==ncta)
               if Cta_Cte->FecAlt<=xfec
                  xsal+= Cta_Cte->(debe-haber)
               endif
               Cta_Cte->(dbSkip())
            EndDo
            if xsal<=0.01
               //cuota paga
               ndecla--
            endif
         endFor
         if ndecla>0
            TITU(@H)
            ?
            ? mae_cred->codop,mae_Cred->nrocred,mae_cred->codsolic,mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre },1,.f.))
            pcapi:= 0
            pinte:= 0
            for i:= ntope-ndecla+1 to ntope
               TITU(@H)
               ? "ÃÄ> "
               ?? PadL(AllTrim(Str(i,3))+"§ Vto.",10),Str(mae_cred->(Capital/ncuotas),12,2),Str(mae_cred->(impcuota-(Capital/ncuotas)),12,2),Str(mae_cred->impcuota,12,2)
               capi+= mae_cred->(Capital/ncuotas)
               inte+= mae_cred->(impcuota-(Capital/ncuotas))
               pcapi+= mae_cred->(Capital/ncuotas)
               pinte+= mae_cred->(impcuota-(Capital/ncuotas))
            endfor
            ? "ÀÄ> "
            ?? " Subtotal:",Str(pcapi,12,2),Str(pinte,12,2),Str(pcapi+pinte,12,2)
         endif
      endif
      Caj_Cred->(dbSkip())
   EndDo
   TITU(@H)
   ? "Total Capital:",Str(capi,12,2)
   ? "Total Interes:",Str(inte,12,2)
   eject
   EndPrn()
Enddo
Return

Function Titu(h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? "FAMA S.R.L."
   ? "LISTADO DE DEUDORES EN MORA CON CUOTAS DECLARADAS EN IVA"
   ? "Periodo:",xper1,xper2,"EMISION LIBRO:",xfec2,"     HOJA:",Str(h++,3)
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "   CREDITO        DNI   APELLIDO Y NOMBRE(S)     "
   ? "  CUOTA         CAPITAL      INTERES        TOTAL"
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
endif
return


