#INCLUDE "PRINT.CH"

op:= 1
carred(.f.)
pLaser:= "\\SERVER\LASER\"+upper(alltrim(netname()))+".PRN" //"LPT7"
if upper(alltrim(netname()))=="WS3"
   pChorroTinta:= "LPT1"
else
   pChorrotinta:= "\\WS3\HP640C\"+upper(alltrim(netname()))+".PRN" //"LPT9"
endif
prnDef(pLaser)
xfec:= date()
fultcierre:= ctod('16/04/99')
ffecini:= ctod('31/03/99')
cls
//startprn(,1)
selec1()
//eject
//endprn()
return

Function selec1()
local xok
totA:= 0
totB:= 0
totC:= 0
fectope:= date()-365
if confirm("Proceso Listado",{"Continuar","Cancelar"})==1
   clubcd2->(dbSetOrder(2))
   select mae_cli
   dbsetorder(1)
   while !Eof()
      xdni := codigo
      if clubcd2->(dbSeek(str(xdni,8),.f.,.t.))
         if clubcd2->fecha<=fectope
            //es una carta antigua
            xok:= .t.
         else
            xok:= .f.
         endif
      else
         xok:= .t.
      endif
      if xok
         xcantcred:= 0
         //ver si tiene tarjeta
         xcredcanc:= .f.
         xcredact:= .f.
         canResuS:= 0
         canResuG:= 0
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
            operocrs:= .f.
            operocrg:= .f.
            if xtarjs .or. xtarjg .or. xcres .or. xcreg
               //ver legales tarjeta. si esta o estuvo no sale
               xtarjleg:= caj_tarj->(cmpreturn(xdni,,1,.f.))
               if xtarjleg
                  exit
               endif
               btarjleg:= bcaj_tar->(cmpreturn(xdni,,1,.f.))
               if btarjleg
                  exit
               endif
               if xcres
                  xsen:= .f.
                  mae_Cred->(cmpreturn(xdni,,1,.f.))
                  while mae_Cred->(!eof() .and. CODSOLIC==xdni)
                     if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        xsen:= .t.
                        exit
                        // si esta o estuvo en legales no sale
                     endif
                     if mae_cred->propio$"S "
                        operocrs:= .t.
                        if mae_cred->CUOTADEU>0
                           //debe cuotas
                           xsen:= .t.
                           exit
                        endif
                        xcc:= .t.
                        //ver si esta cancelado y si pago dentro del mes
                        For xcta:= 1 to mae_cred->cuotas
                           xsaldocta:= mae_cred->ImpCuota
                           cta_cte->(dbSetOrder(1))
                           cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+str(xcta,2),.f.))
                           xvtocta:= incmonth(Mae_Cred->FecVto+7,xcta-1)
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
                              //tiene una cuota sin cancelar y es una cuota vencida
                              xsen:= .t.
                              exit
                           endif
                        endfor
                        if xcc
                           xcredcanc:= .t.
                        endif
                        if xsen
                           //no pago en termino
                           exit
                        endif
                        xcantcred++
                     endif
                     mae_cred->(dbskip())
                  enddo
                  if xsen
                     exit
                  endif
               endif
               if xcreg
                  xsen:= .f.
                  mae_Cred->(cmpreturn(xdni,,2,.f.))
                  while mae_Cred->(!eof() .and. CODGARA==xdni)
                     if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        xsen:= .t.
                        exit
                     endif
                     if mae_cred->propio$"S "
                        operocrg:= .t.
                        if mae_cred->CUOTADEU>0
                           //debe mas de 2 cuotas
                           xsen:= .t.
                           exit
                        endif
                        xcc:= .t.
                        //ver si esta cancelado y si pago dentro del mes
                        For xcta:= 1 to mae_cred->cuotas
                           xsaldocta:= mae_cred->ImpCuota
                           cta_cte->(dbSetOrder(1))
                           cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+str(xcta,2),.f.))
                           xvtocta:= incmonth(Mae_Cred->FecVto+7,xcta-1)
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
                              //tiene una cuota sin cancelar y es una cuota vencida
                              xsen:= .t.
                              exit
                           endif
                        endfor
                        if xcc
                           xcredcanc:= .t.
                        endif
                        if xsen
                           //no pago en termino
                           exit
                        endif
                        xcantcred++
                     endif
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
                                  if liquida->(sald_ant+dsald_ant)>5 .and. liquida->(pagos+dpagos)<=liquida->(sald_ant+dsald_ant)*0.50
                                     operomal:= .t.
                                     exit
                                  endif
                                  canResuS++
                                  liquida->(dbSkip())
                               enddo
                            else
                               operomal:= .t.
                               //porque opero y no tuvo pagos
                            endif
                            if operomal
                               exit
                            endif
                         endif
                      endif
                      tarjetas->(dbSkip())
                  enddo
                  if xtarjleg .or. operomal
                     exit
                  endif
               endif
               if xtarjg
                  //tarjeta garante
                  //ver si opero es decir si tuvo algun pago
                  //si no tuvo ningun pago tiene que tener por lo menos un credito
                  //solic o garante ok
                  operomal:= .f.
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
                                  if liquida->(sald_ant+dsald_ant)>5 .and. liquida->(pagos+dpagos)<=liquida->(sald_ant+dsald_ant)*0.50
                                     //el resumen tenia saldo y el pago no fue mayor al 30 *50% del mismo
                                     operomal:= .t.
                                     exit
                                  endif
                                  canResuG++
                                  liquida->(dbSkip())
                               enddo
                            else
                               operomal:= .t.
                            endif
                            if operomal
                               exit
                            endif
                         endif
                      endif
                      tarjetas->(dbSkip())
                  enddo
                  if xtarjleg .or. operomal
                     exit
                  endif
               endif
               //blue card
               if btarjs
                  //tarjeta solicitante
                  //ver si opero es decir si tuvo algun pago
                  //si no tuvo ningun pago tiene que tener por lo menos un credito
                  //solic o garante ok
                  boperomal:= .f.
                  btarjleg:= .f.
                  btarjeta->(cmpreturn(xdni,,1,.f.))
                  btarjeta->(dbSetOrder(1))
                  while btarjeta->(!Eof() .and. dni==xdni)
                      if btarjeta->titular==btarjeta->dni
                         btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                         if btarjleg
                            //tarjeta en legales
                            boperomal:= .t.
                            exit
                         endif
                      endif
                      btarjeta->(dbSkip())
                  enddo
                  if btarjleg .or. boperomal
                     exit
                  endif
               endif
               if btarjg
                  //tarjeta garante
                  //ver si opero es decir si tuvo algun pago
                  //si no tuvo ningun pago tiene que tener por lo menos un credito
                  //solic o garante ok
                  boperomal:= .f.
                  bpagostcg:= .f.
                  btarjleg:= .f.
                  btarjeta->(cmpreturn(xdni,,4,.f.))
                  btarjeta->(dbSetOrder(4))
                  while btarjeta->(!Eof() .and. garante==xdni)
                      if btarjeta->titular==btarjeta->dni
                         btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                         if btarjleg
                            //tarjeta en legales
                            boperomal:= .t.
                            exit
                         endif
                      endif
                      btarjeta->(dbSkip())
                  enddo
                  if btarjleg .or. boperomal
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
                  if !(operotcs .or. operotcg)
                     xsen:= .t.
                     exit
                  endif
                  if !(canResuS>=5 .or. canResuG>=5)
                     xsen:= .t.
                     exit
                  endif
               endif

               if operotcs .or. operotcg .or. operocrs .or. operocrg
                  cantseven:= iSeven(val(rdni(xdni)),if(mae_cli->sexo$"MF",mae_cli->sexo,nil),,.t.)
                  if cantseven[1]<0 .or. cantseven[1]+cantseven[2]>0
                     exit
                  endif
                  ok:= .t.
               endif
            endif
            exit
         enddo
         if ok
            //calcular la categoria
            //opero con tarjeta blue o facil
            if !mae_cli->nomandardo
               getbarrio(mae_cli->barrio)
               clubcd2->(ndbappend())
               clubcd2->dni:= xdni
               clubcd2->barrio:= mae_cli->barrio
               clubcd2->zona:= barrios->zona
               clubcd2->fecha:= date()
            endif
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

Function GetBarrio(x)
return barrios->(cmpReturn(x,{|| descrip },1,.f.))
