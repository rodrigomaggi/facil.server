#INCLUDE "PRINT.CH"

op:= 1
carred(.f.)
xfec:= date()
fultcierre:= ctod('16/04/99')
ffecini:= ctod('31/03/99')
cls
bajascd()
return


Function BajasCD()
   select param
   if bajascdf<date()
      mendesde("Procesando bajas del Club CD","Ultimo proceso de Baja: "+dtoc(param->bajascdf))
      nrlock()
      param->bajascdf:= date()
      param->bajascdh:= time()
      dbunlock()
      dbCommit()
      contbaja:= 0
      Select clubpref
      dbgoTop()
      While !Eof()
         //controlar que no este atrazado por mas de 15 dias
         //que no haya pasado a legales
         //que no este en seven
         xdni:= clubpref->dni
         xtl:= caj_tarj->(cmpreturn(clubpref->dni,,1,.f.))
         xcls:= .f.
         xclg:= .f.
         xseven := moroso->(cmpreturn(rdni(clubpref->dni),,1,.f.))
         //ver tarjeta
         xats:= .f.
         xtarjs:= tarjetas->(cmpreturn(xdni,,1,.f.))
         if xtarjs
            //tarjeta solicitante
            operomal:= .f.
            tarjetas->(cmpreturn(xdni,,1,.f.))
            tarjetas->(dbSetOrder(1))
            while tarjetas->(!Eof() .and. dni==xdni)
                liquida->(dbSetOrder(2))
                liquida->(dbSeek(str(tarjetas->titular),.f.))
                while liquida->(!Eof() .and. titular==tarjetas->titular)
                                                                   //dia 25/06/01 antes era de 0 pesos
                   if liquida->fecvenc<date() .and. liquida->(sald_ant+dsald_ant)>5 .and. liquida->pagos<=liquida->(sald_ant+dsald_ant)*0.30
                      //el resumen tenia saldo y el pago no fue mayor al 30
                      operomal:= .t.
                      exit
                   endif
                   liquida->(dbSkip())
                enddo
                tarjetas->(dbSkip())
                work()
            enddo
            xats:= operomal
         endif
         xatg:= .f.
         xtarjg:= tarjetas->(cmpreturn(xdni,,4,.f.))
         if xtarjg
            //tarjeta solicitante
            operomal:= .f.
            tarjetas->(cmpreturn(xdni,,4,.f.))
            tarjetas->(dbSetOrder(4))
            while tarjetas->(!Eof() .and. garante==xdni)
                liquida->(dbSetOrder(2))
                liquida->(dbSeek(str(tarjetas->titular),.f.))
                while liquida->(!Eof() .and. titular==tarjetas->titular)
                   if liquida->fecvenc<date() .and. liquida->(sald_ant+dsald_ant)>5 .and. liquida->pagos<=liquida->(sald_ant+dsald_ant)*0.30
                      //el resumen tenia saldo y el pago no fue mayor al 30
                      operomal:= .t.
                      exit
                   endif
                   liquida->(dbSkip())
                enddo
                tarjetas->(dbSkip())
                work()
            enddo
            xatg:= operomal
         endif
         xacs:= .f.
         //ver si tiene credito solic
         xcres:= mae_Cred->(cmpreturn(xdni,,1,.f.))
         if xcres
            mae_Cred->(cmpreturn(xdni,,1,.f.))
            while mae_Cred->(!eof() .and. CODSOLIC==xdni)
               if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                  xcls:= .t.
               endif
               if mae_cred->propio$"S "
                  //ver si no esta atrazado por mas de 15 dias
                  xsaldo:= 0
                  For xcta:= 1 to mae_cred->cuotas
                     xsaldocta:= mae_cred->ImpCuota
                     cta_cte->(dbSetOrder(1))
                     cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+str(xcta,2),.f.))
                     while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                        xsaldocta+= cta_cte->(debe-haber)
                        cta_cte->(dbskip())
                     enddo
                     //25/06/01 antes era de 0.01 pesos
                     if xsaldocta>=5 .and. incmonth(Mae_Cred->FecVto,xcta-1)+15 < date()
                        //tiene una cuota sin cancelar y es una cuota vencida por mas de 15 dias
                        xacs:= .t.
                        exit
                     endif
                  endfor
               endif
               mae_cred->(dbskip())
            enddo
         endif

         xacg:= .f.
         //ver si tiene credito garante
         xcreg:= mae_Cred->(cmpreturn(xdni,,2,.f.))
         if xcreg
            mae_Cred->(cmpreturn(xdni,,2,.f.))
            while mae_Cred->(!eof() .and. CODGARA==xdni)
               if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                  xclg:= .t.
               endif
               if mae_cred->propio$"S "
                  //ver si no esta atrazado por mas de 15 dias
                  xsaldo:= 0
                  For xcta:= 1 to mae_cred->cuotas
                     xsaldocta:= mae_cred->ImpCuota
                     cta_cte->(dbSetOrder(1))
                     cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+str(xcta,2),.f.))
                     while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                        xsaldocta+= cta_cte->(debe-haber)
                        cta_cte->(dbskip())
                     enddo
                     if xsaldocta>=5 .and. incmonth(Mae_Cred->FecVto,xcta-1)+15 < date()
                        //tiene una cuota sin cancelar y es una cuota vencida por mas de 15 dias
                        xacg:= .t.
                        exit
                     endif
                  endfor
               endif
               mae_cred->(dbskip())
            enddo
         endif
         if xtl .or. xcls .or. xclg .or. xseven .or. xats .or. xatg .or. xacs .or. xacg
            //borrar del club cd
            //y agregar en los motivos de baja
            contbaja++
            clubpref->(nrlock())
            BajasCD->(ndbAppend())
            BajasCD->dni := clubpref->dni
            BajasCD->fecha:= date()
            BajasCD->hora:= time()
            BajasCD->TL:= xtl
            BajasCD->CLS:= xcls
            BajasCD->CLG:= xclg
            BajasCD->SEVEN:= xseven
            BajasCD->ATS:= xATS
            BajasCD->ATG:= xATG
            BajasCD->ACS:= xACS
            BajasCD->ACG:= xACG
            clubpref->(dbDelete())
            clubpref->(dbunlock())
            clubpref->(dbcommit())
         endif
         dbSkip()
         work()
      EndDo
      menhasta()
      if contbaja==0
         Error("No se registraron bajas del club CD")
      else
         Error("Se registraron "+str(contbaja,5)+" bajas","del Club CD","Busque el listado en la LASER!!!")
      endif
   else
      error("Procesando ya realizado","Ultimo proceso de Baja: "+dtoc(param->bajascdf))
   endif
Return

Function rdni(x)
local rdni
rdni := val(mae_cli->(cmpreturn(x,{|| DNI},1,.f.,.t.)))
if empty(rdni)
   rdni:= x
endif
return strzero(rdni,8)
