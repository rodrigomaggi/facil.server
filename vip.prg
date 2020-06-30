#INCLUDE "PRINT.CH"

op:= 1
carred(.f.)
xfec:= date()
fultcierre:= ctod('16/04/99')
ffecini:= ctod('31/03/99')
cls
selec1()
return

Function selec1()
totA:= 0
totB:= 0
totC:= 0
if confirm("Proceso de altas al Clientes VIP",{"Continuar","Cancelar"})==1
   select mae_cli
   dbsetorder(1)
   while !Eof()
      xdni := codigo
      xcantcred:= 0
      //ver si ya tuvo mail
      um:= ctod('')
      //ver si tiene tarjeta
      xcredcanc:= .f.
      xcredact:= .f.
      operomal70:= .f.
      boperomal70:= .f.
      goperomal70:= .f.
      bgoperomal70:= .f.
      canResuS:= 0
      canResuG:= 0
      bcanResuS:= 0
      bcanResuG:= 0
      xtarjs:= tarjetas->(cmpreturn(xdni,,1,.f.))
      xtarjg:= tarjetas->(cmpreturn(xdni,,4,.f.))
      btarjs:= btarjeta->(cmpreturn(xdni,,1,.f.))
      btarjg:= btarjeta->(cmpreturn(xdni,,4,.f.))
      //ver si tiene credito solic
      xcres:= mae_Cred->(cmpreturn(xdni,,1,.f.))
      //ver si tiene credito garante
      xcreg:= mae_Cred->(cmpreturn(xdni,,2,.f.))
      ok:= .f.
      while .t.
         //tener tarjeta solic o garante o credito solic o garante
         tarjvie:= .f.
         operotcs:= .f.
         operotcg:= .f.
         boperotcs:= .f.
         boperotcg:= .f.
         operocrs:= .f.
         operocrg:= .f.
         if xtarjs .or. xtarjg .or. xcres .or. xcreg .or. btarjs .or. btarjg
            //ver seven
            xseven := moroso->(cmpreturn(rdni(xdni),,1,.f.))
            //no seven
            if xseven
               exit
            endif
            //ver legales tarjeta. si esta o estuvo no sale
            xtarjleg:= caj_tarj->(cmpreturn(xdni,,1,.f.))
            if xtarjleg
               exit
            endif
            if xcres
               xsen:= .f.
               mae_Cred->(cmpreturn(xdni,,1,.f.))
               operocrs:= .t.
               while mae_Cred->(!eof() .and. CODSOLIC==xdni)
                  if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                     xsen:= .t.
                     exit
                     // si esta o estuvo en legales no sale
                  endif
                  if mae_cred->propio$"S "
                     if Empty(mae_Cred->cancelado)
                        xcc:= .t.
                        //ver si esta cancelado y si pago dentro del mes
                        For xcta:= 1 to mae_cred->cuotas
                           xsaldocta:= mae_cred->ImpCuota
                           cta_cte->(dbSetOrder(1))
                           cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+str(xcta,2),.f.))
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                           while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                              xsaldocta+= cta_cte->(debe-haber)
                              if cta_cte->fecalt>xvtocta .and. xcta>0
                                 //si la cuota fue pagada mas tarde del mes en curso
                                 //no sale
                                 xsen:= .t.
                                 exit
                              endif
                              cta_cte->(dbskip())
                           enddo
                           if xsen
                              //pago fuera de termino
                              exit
                           endif
                           if xsaldocta>=0.01
                              xcc:= .f.
                              xcredact:= .t.
                              if incmonth(Mae_Cred->FecVto,xcta-1) < date()
                                 //tiene una cuota sin cancelar y es una cuota vencida
                                 xsen:= .t.
                                 exit
                              endif
                           endif
                        endfor
                        if xcc
                           xcredcanc:= .t.
                        endif
                        if xsen
                           //no pago en termino
                           exit
                        endif
                     else
                        //ver si pago dentro del mes de vencim.
                        xcredcanc:= .t.
                        For xcta:= 1 to mae_cred->cuotas
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                           if CUltPago(xcta)>xvtocta
                              //si la cuota fue pagada mas tarde del mes en curso
                              //no sale
                              xsen:= .t.
                              exit
                           endif
                        endfor
                        if xsen
                           //no pago en termino
                           exit
                        endif
                     endif
                  else
                     //es un credito de credi rap o fama
                     if Empty(mae_Cred->cancelado)
                        //ver si esta cancelado y si pago dentro del mes
                        xsaldo:= 0
                        xcta:= 0
                        xsaldocta:= 0
                        cta_cte->(dbSetOrder(1))
                        cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                        while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                           xsaldocta:= mae_cred->ImpCuota
                           xcta:= cta_Cte->cuota
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                           if (xcta>0 .and. xvtocta<=ffecini) .or. xcta==0
                              while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                                 xsaldo+= cta_cte->(debe-haber)
                                 xsaldocta+= cta_cte->(debe-haber)
                                 if cta_cte->fecalt>xvtocta .and. xcta>0
                                    //si la cuota fue pagada mas tarde del mes en curso
                                    //no sale
                                    xsen:= .t.
                                    exit
                                 endif
                                 cta_cte->(dbskip())
                              enddo
                              if xcta>0
                                 if xsaldocta>=0.01 .or. xsen
                                    //tiene una cuota sin cancelar o pago fuera de
                                    //termino
                                    xsen:= .t.
                                    exit
                                 endif
                              endif
                           else
                              //tiene cuotas a vencer que no puedo saber si las pago mal
                              xsaldo:= 0
                              exit
                           endif
                        enddo
                        if xsaldo>=0.01 .or. xsen
                           //tiene saldo o no pago en termino
                           xsen:= .t.
                           exit
                        else
                           xcredcanc:= .t.
                        endif
                     else
                        xcredcanc:= .t.
                        //ver si pago dentro del mes de vencim.
                        For xcta:= 1 to mae_cred->cuotas
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                           if CUltPago(xcta)>xvtocta
                              //si la cuota fue pagada mas tarde del mes en curso
                              //no sale
                              xsen:= .t.
                              exit
                           endif
                        endfor
                        if xsen
                           //tiene saldo o no pago en termino
                           exit
                        endif
                     endif
                  endif
                  xcantcred++
                  mae_cred->(dbskip())
               enddo
               if xsen
                  exit
               endif
            endif
            if xcreg
               xsen:= .f.
               mae_Cred->(cmpreturn(xdni,,2,.f.))
               operocrg:= .t.
               while mae_Cred->(!eof() .and. CODGARA==xdni)
                  if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                     xsen:= .t.
                     exit
                  endif
                  if mae_cred->propio$"S "
                     if Empty(mae_Cred->cancelado)
                        xcc:= .t.
                        //ver si esta cancelado y si pago dentro del mes
                        For xcta:= 1 to mae_cred->cuotas
                           xsaldocta:= mae_cred->ImpCuota
                           cta_cte->(dbSetOrder(1))
                           cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+str(xcta,2),.f.))
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                           while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                              xsaldocta+= cta_cte->(debe-haber)
                              if cta_cte->fecalt>xvtocta .and. xcta>0
                                 //si la cuota fue pagada mas tarde del mes en curso
                                 //no sale
                                 xsen:= .t.
                                 exit
                              endif
                              cta_cte->(dbskip())
                           enddo
                           if xsen
                              //pago fuera de termino
                              exit
                           endif
                           if xsaldocta>=0.01
                              xcc:= .f.
                              xcredact:= .t.
                              if incmonth(Mae_Cred->FecVto,xcta-1) < date()
                                 //tiene una cuota sin cancelar y es una cuota vencida
                                 xsen:= .t.
                                 exit
                              endif
                           endif
                        endfor
                        if xcc
                           xcredcanc:= .t.
                        endif
                        if xsen
                           //no pago en termino
                           exit
                        endif
                     else
                        //ver si pago dentro del mes de vencim.
                        xcredcanc:= .t.
                        For xcta:= 1 to mae_cred->cuotas
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                           if CUltPago(xcta)>xvtocta
                              //si la cuota fue pagada mas tarde del mes en curso
                              //no sale
                              xsen:= .t.
                              exit
                           endif
                        endfor
                        if xsen
                           //tiene saldo o no pago en termino
                           exit
                        endif
                     endif
                  else
                     //es un credito de credi rap o fama
                     if Empty(mae_Cred->cancelado)
                        //ver si esta cancelado y si pago dentro del mes
                        xsaldo:= 0
                        xcta:= 0
                        xsaldocta:= 0
                        cta_cte->(dbSetOrder(1))
                        cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                        while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                           xsaldocta:= mae_cred->ImpCuota
                           xcta:= cta_Cte->cuota
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                           if (xcta>0 .and. xvtocta<=ffecini) .or. xcta==0
                              while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                                 xsaldo+= cta_cte->(debe-haber)
                                 xsaldocta+= cta_cte->(debe-haber)
                                 if cta_cte->fecalt>xvtocta .and. xcta>0
                                    //si la cuota fue pagada mas tarde del mes en curso
                                    //no sale
                                    xsen:= .t.
                                    exit
                                 endif
                                 cta_cte->(dbskip())
                              enddo
                              if xcta>0
                                 if xsaldocta>=0.01 .or. xsen
                                    //tiene una cuota sin cancelar o pago fuera de
                                    //termino
                                    xsen:= .t.
                                    exit
                                 endif
                              endif
                           else
                              //tiene cuotas a vencer que no puedo saber si las pago mal
                              xsaldo:= 0
                              exit
                           endif
                        enddo
                        if xsaldo>=0.01 .or. xsen
                           //tiene saldo o no pago en termino
                           xsen:= .t.
                           exit
                        else
                           xcredcanc:= .t.
                        endif
                     else
                        //ver si pago dentro del mes de vencim.
                        xcredcanc:= .t.
                        For xcta:= 1 to mae_cred->cuotas
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                           if CUltPago(xcta)>xvtocta
                              //si la cuota fue pagada mas tarde del mes en curso
                              //no sale
                              xsen:= .t.
                              exit
                           endif
                        endfor
                        if xsen
                           //tiene saldo o no pago en termino
                           exit
                        endif
                     endif
                  endif
                  xcantcred++
                  mae_cred->(dbskip())
               enddo
               if xsen
                  exit
               endif
            endif
            //si los creditos estan ok o no tuvo creditos verifico tarjetas
            if xtarjs
               //tarjeta solicitante
               //ver si opero es decir si tuvo algun pago
               //si no tuvo ningun pago tiene que tener por lo menos un credito
               //solic o garante ok
               operomal:= .f.
               operomal70:= .f.
               canResuS:= 0
               pagostcs:= .f.
               operotcs:= .f.
               xtarjleg:= .f.
               tarjetas->(cmpreturn(xdni,,1,.f.))
               tarjetas->(dbSetOrder(1))
               while tarjetas->(!Eof() .and. dni==xdni)
                   if tarjetas->titular==tarjetas->dni
                      xtarjleg:= caj_tarj->(cmpreturn(tarjetas->titular,,1,.f.))
                      if xtarjleg
                         //tarjeta en legales
                         operomal:= .t.
                         operomal70:= .t.
                         exit
                      endif
                      if cta_Tarj->(dbSeek(str(tarjetas->titular,8),.f.))
                         operotcs:= .t.
                         while cta_tarj->(!Eof() .and. titular==tarjetas->titular)
                            if cta_tarj->codint==2
                               //tuvo por lo menos un pago
                               pagostcs:= .t.
                               exit
                            endif
                            cta_tarj->(dbSkip())
                         enddo
                      endif
                      if operotcs
                         if pagostcs
                            //opero y tuvo pagos
                            //ver como opero esa tarjeta
                            canResuS:= 0
                            liquida->(dbSetOrder(2))
                            liquida->(dbSeek(str(tarjetas->titular),.f.))
                            while liquida->(!Eof() .and. titular==tarjetas->titular)
                               if liquida->sald_ant>0 .and. liquida->pagos<=liquida->sald_ant*0.70
                                  //el resumen tenia saldo y el pago no fue mayor al 70% del mismo
                                  operomal70:= .t.
                               endif
                               canResuS++
                               liquida->(dbSkip())
                            enddo
                         else
                            operomal70:= .t.
                            //porque opero y no tuvo pagos
                         endif
                         if operomal70
                            exit
                         endif
                      endif
                   endif
                   tarjetas->(dbSkip())
               enddo
               if xtarjleg .or. operomal70
                  exit
               endif
            endif
            if xtarjg
               //tarjeta garante
               //ver si opero es decir si tuvo algun pago
               //si no tuvo ningun pago tiene que tener por lo menos un credito
               //solic o garante ok
               operomal:= .f.
               goperomal70:= .f.
               canResuG:= 0
               pagostcg:= .f.
               operotcg:= .f.
               xtarjleg:= .f.
               tarjetas->(cmpreturn(xdni,,4,.f.))
               tarjetas->(dbSetOrder(4))
               while tarjetas->(!Eof() .and. garante==xdni)
                   if tarjetas->titular==tarjetas->dni
                      xtarjleg:= caj_tarj->(cmpreturn(tarjetas->titular,,1,.f.))
                      if xtarjleg
                         //tarjeta en legales
                         operomal:= .t.
                         goperomal70:= .t.
                         exit
                      endif
                      if cta_Tarj->(dbSeek(str(tarjetas->titular,8),.f.))
                         operotcg:= .t.
                         while cta_tarj->(!Eof() .and. titular==tarjetas->titular)
                            if cta_tarj->codint==2
                               //tuvo por lo menos un pago
                               pagostcg:= .t.
                               exit
                            endif
                            cta_tarj->(dbSkip())
                         enddo
                      endif
                      if operotcg
                         if pagostcg
                            //opero y tuvo pagos
                            //ver como opero esa tarjeta
                            canResuG:= 0
                            liquida->(dbSetOrder(2))
                            liquida->(dbSeek(str(tarjetas->titular),.f.))
                            while liquida->(!Eof() .and. titular==tarjetas->titular)
                               if liquida->sald_ant>0 .and. liquida->pagos<=liquida->sald_ant*0.70
                                  //el resumen tenia saldo y el pago no fue mayor al 70% del mismo
                                  goperomal70:= .t.
                               endif
                               canResuG++
                               liquida->(dbSkip())
                            enddo
                         else
                            operomal:= .t.
                            goperomal70:= .t.
                         endif
                         if goperomal70
                            exit
                         endif
                      endif
                   endif
                   tarjetas->(dbSkip())
               enddo
               if xtarjleg .or. goperomal70
                  exit
               endif
            endif
            //blue card
            if btarjs
               //tarjeta solicitante
               //ver si opero es decir si tuvo algun pago
               //si no tuvo ningun pago tiene que tener por lo menos un credito
               //solic o garante ok
               bcanResuS:= 0
               boperomal70:= .f.
               boperomal:= .f.
               bpagostcs:= .f.
               boperotcs:= .f.
               btarjleg:= .f.
               btarjeta->(cmpreturn(xdni,,1,.f.))
               btarjeta->(dbSetOrder(1))
               while btarjeta->(!Eof() .and. dni==xdni)
                   if btarjeta->titular==btarjeta->dni
                      btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                      if btarjleg
                         //tarjeta en legales
                         boperomal:= .t.
                         boperomal70:= .t.
                         exit
                      endif
                      if bcta_tar->(dbSeek(str(btarjeta->titular,8),.f.))
                         boperotcs:= .t.
                         while bcta_tar->(!Eof() .and. titular==btarjeta->titular)
                            if bcta_tar->codint==2
                               //tuvo por lo menos un pago
                               bpagostcs:= .t.
                               exit
                            endif
                            bcta_tar->(dbSkip())
                         enddo
                      endif
                      if boperotcs
                         if bpagostcs
                            //opero y tuvo pagos
                            //ver como opero esa tarjeta
                            bcanResuS:= 0
                            bliquida->(dbSetOrder(2))
                            bliquida->(dbSeek(str(btarjeta->titular),.f.))
                            while bliquida->(!Eof() .and. titular==btarjeta->titular)
                               if bliquida->feccierre<fultcierre .and. bliquida->sald_ant>0 .and. bliquida->pagos<=bliquida->sald_ant*0.70
                                  //el resumen tenia saldo y el pago no fue mayor al 70% del mismo
                                  boperomal70:= .t.
                               endif
                               bcanResuS++
                               bliquida->(dbSkip())
                            enddo
                         else
                            boperomal:= .t.
                            boperomal70:= .t.
                            //porque opero y no tuvo pagos
                         endif
                         if boperomal70
                            exit
                         endif
                      endif
                   endif
                   btarjeta->(dbSkip())
               enddo
               if btarjleg .or. boperomal70
                  exit
               endif
            endif
            if btarjg
               //tarjeta garante
               //ver si opero es decir si tuvo algun pago
               //si no tuvo ningun pago tiene que tener por lo menos un credito
               //solic o garante ok
               bcanResuG:= 0
               bgoperomal70:= .f.
               boperomal:= .f.
               bpagostcg:= .f.
               boperotcg:= .f.
               btarjleg:= .f.
               btarjeta->(cmpreturn(xdni,,4,.f.))
               btarjeta->(dbSetOrder(4))
               while btarjeta->(!Eof() .and. garante==xdni)
                   if btarjeta->titular==btarjeta->dni
                      btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                      if btarjleg
                         //tarjeta en legales
                         boperomal:= .t.
                         bgoperomal70:= .t.
                         exit
                      endif
                      if bcta_tar->(dbSeek(str(btarjeta->titular,8),.f.))
                         boperotcg:= .t.
                         while bcta_tar->(!Eof() .and. titular==btarjeta->titular)
                            if bcta_tar->codint==2
                               //tuvo por lo menos un pago
                               bpagostcg:= .t.
                               exit
                            endif
                            bcta_tar->(dbSkip())
                         enddo
                      endif
                      if boperotcg
                         if bpagostcg
                            //opero y tuvo pagos
                            //ver como opero esa tarjeta
                            bcanResuG:= 0
                            bliquida->(dbSetOrder(2))
                            bliquida->(dbSeek(str(btarjeta->titular),.f.))
                            while bliquida->(!Eof() .and. titular==btarjeta->titular)
                               if bliquida->feccierre<fultcierre .and. bliquida->sald_ant>0 .and. bliquida->pagos<=bliquida->sald_ant*0.70
                                  //el resumen tenia saldo y el pago no fue mayor al 70% del mismo
                                  bgoperomal70:= .t.
                               endif
                               bcanResuG++
                               bliquida->(dbSkip())
                            enddo
                         else
                            boperomal:= .t.
                            bgoperomal70:= .t.
                         endif
                         if bgoperomal70
                            exit
                         endif
                      endif
                   endif
                   btarjeta->(dbSkip())
               enddo
               if btarjleg .or. boperomal70
                  exit
               endif
            endif
            //fin blue card
            //la persona no esta incorrecta en tarjetas y/o creditos
            //pues sino hubiese salido antes.
            //falta ver que si no opero con algo

            if !xcredcanc
               //no puedo evaluar los creditos
               //opero bien con tarjeta ?
               //sino salgo y continuo con el que sigue
               if operomal70 .or. boperomal70 .or. goperomal70 .or. bgoperomal70
                  xsen:= .t.
                  exit
               endif
               if !(operotcs .or. operotcg .or. boperotcs .or. boperotcg)
                  xsen:= .t.
                  exit
               endif
               if !(canResuS>=5 .or. canResuG>=5 .or. bCanResuS>=5 .or. bCanResuG>=5)
                  xsen:= .t.
                  exit
               endif
            endif

            if operotcs .or. operotcg .or. operocrs .or. operocrg .or. boperotcs .or. boperotcg
               ok:= .t.
            endif
         endif
         exit
      enddo
      if ok
         //calcular la categoria
         //opero con tarjeta blue o facil
         xgrupo:= "C"
         if !(boperotcs .or. boperotcg .or. operotcs .or. operotcg)
            xgrupo:= "C"
         else
            if xcantcred>=3
               xgrupo:= "A"
            else
               if xcantcred>=1
                  xgrupo:= "B"
               endif
            endif
         endif
         if xgrupo=="A"
            //sumar el total de pagos del ultimo a¤o
            //guardo mail
            vip->(ndbappend())
            vip->dni  := xdni
            vip->fecha:= xfec
            vip->grupo:= xgrupo
            vip->codint:= 1
            xtotpago:= 0
            cta_cte->(dbSetOrder(1))
            mae_cred->(dbSetOrder(1))
            mae_cred->(dbSeek(xdni,.f.))
            While mae_cred->(!Eof() .and. codsolic==xdni)
                cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                While cta_cte->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                   if cta_cte->codint==2 .and. cta_cte->fecalt>=date()-365
                      xtotpago+= cta_cte->(haber-debe)
                   endif
                   cta_cte->(dbSkip())
                enddo
                mae_cred->(dbskip())
            enddo
            cta_tarj->(dbsetorder(1)) // STR(TITULAR)+DTOS(FECMOV)
            cta_tarj->(dbSeek(str(xdni,8)+dtos(date()-365),.t.))
            while cta_tarj->(!Eof() .and. titular==xdni)
               if cta_tarj->codint==2 .or. cta_tarj->codint==10
                  xtotpago+= cta_tarj->(haber-debe)
               endif
               cta_tarj->(dbSkip())
            enddo
            vip->totpago:= xtotpago
         endif
      endif
      skip
   enddo
endif
return
Function CUltPago(x)
local fecult:=ctod('')
histpago->(ordSetFocus(1))
histpago->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.f.))
While histpago->(!eof()) .and. histpago->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. histpago->cuota==x
   if fecult<histpago->fecha
      fecult:= histpago->fecha
   endif
   histpago->(dbSkip())
EndDo
Return fecult

Function rdni(x)
local rdni
rdni := val(mae_cli->(cmpreturn(x,{|| DNI},1,.f.,.t.)))
if empty(rdni)
   rdni:= x
endif
return strzero(rdni,8)
