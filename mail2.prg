#INCLUDE "PRINT.CH"
REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")

carred(.f.)
xfec:= atod({20,8,97})
select mail
set filter to fecha==xfec .and. seleccion==2
go top
dni1:= 0
dni2:= 0
cls
nrecu(5,5,10,70)
@ 6,6 Say "DNI DESDE:" GET DNI1 PICTURE "99999999" VALID DNI1>0
@ 7,6 Say "    HASTA:" GET DNI2 PICTURE "99999999" VALID DNI2>=DNI1
READ
IF LASTKEY()<>27
   mail->(dbSeek(DNI1,.T.))
   while mail->(!Eof() .and. dni<=DNI2)
       printmail(mail->dni)
       mail->(dbskip())
   enddo
ENDIF
/*
Selec2()
select mail
set filter to fecha==date() .and. seleccion==2
go top
listamail()
*/
Return


Function selec2()
select mae_cli
dbsetorder(1)
while !Eof()
   xdni := codigo
   //ver si ya tuvo mail
   if !mail->(cmpreturn(xdni,,1,.f.))
      //ver si tiene tarjeta
      xtarjs:= tarjetas->(cmpreturn(xdni,,1,.f.))
      xtarjg:= tarjetas->(cmpreturn(xdni,,4,.f.))
      //ver si tiene credito solic
      xcres:= mae_Cred->(cmpreturn(xdni,,1,.f.))
      //ver si tiene credito garante
      xcreg:= mae_Cred->(cmpreturn(xdni,,2,.f.))
      ok:= .f.
      while .t.
         //tener tarjeta solic o garante o credito solic o garante
         operotcs:= .f.
         operotcg:= .f.
         operocrs:= .f.
         operocrg:= .f.
         if xtarjs .or. xtarjg .or. xcres .or. xcreg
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
                        xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)+14
                        while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                           xsaldo+= cta_cte->(debe-haber)
                           xsaldocta+= cta_cte->(debe-haber)
                           if cta_cte->fecalt>xvtocta .and. xcta>0
                              //si la cuota fue pagada mas tarde del mes en curso y 15 dias mas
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
                     enddo
                     if xsaldo>=0.01 .or. xsen
                        //tiene saldo o no pago en termino
                        xsen:= .t.
                        exit
                     endif
                  else
                     //ver si pago dentro del mes de vencim.
                     For xcta:= 1 to mae_cred->cuotas
                        xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)+14
                        if CUltPago(xcta)>xvtocta
                           //si la cuota fue pagada mas tarde del mes en curso y 15 dias mas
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
                  if Empty(mae_Cred->cancelado)
                     xsaldo:= 0
                     xcta:= 0
                     xsaldocta:= 0
                     cta_cte->(dbSetOrder(1))
                     cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                     while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                        xsaldocta:= mae_cred->ImpCuota
                        xcta:= cta_Cte->cuota
                        xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)+14
                        while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                           xsaldo+= cta_cte->(debe-haber)
                           xsaldocta+= cta_cte->(debe-haber)
                           if cta_cte->fecalt>xvtocta .and. xcta>0
                              //si la cuota fue pagada mas tarde del mes en curso y 15 dias mas
                              xsen:= .t.
                              exit
                           endif
                           cta_cte->(dbskip())
                        enddo
                        if xcta>0
                           if xsaldocta>=0.01 .or. xsen
                              xsen:= .t.
                              exit
                           endif
                        endif
                     enddo
                     if xsaldo>=0.01 .or. xsen
                        xsen:= .t.
                        exit
                     endif
                  else
                     //ver si pago dentro del mes de vencim.
                     //ver si pago dentro del mes de vencim.
                     For xcta:= 1 to mae_cred->cuotas
                        xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)+14
                        if CUltPago(xcta)>xvtocta
                           //si la cuota fue pagada mas tarde del mes en curso y 15 dias mas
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
               pagostcs:= .f.
               operotcs:= .f.
               xtarjleg:= .f.
               tarjetas->(cmpreturn(xdni,,1,.f.))
               tarjetas->(dbSetOrder(1))
               while tarjetas->(!Eof() .and. dni==xdni)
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
                         liquida->(dbSetOrder(2))
                         liquida->(dbSeek(str(tarjetas->titular),.f.))
                         while liquida->(!Eof() .and. titular==tarjetas->titular)
                            if liquida->sald_ant>0 .and. liquida->pagos<=liquida->sald_ant/2
                               //el resumen tenia saldo y el pago no fue mayor al 50% del mismo
                               operomal:= .t.
                               exit
                            endif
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
               pagostcg:= .f.
               operotcg:= .f.
               xtarjleg:= .f.
               tarjetas->(cmpreturn(xdni,,4,.f.))
               tarjetas->(dbSetOrder(4))
               while tarjetas->(!Eof() .and. garante==xdni)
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
                         liquida->(dbSetOrder(2))
                         liquida->(dbSeek(str(tarjetas->titular),.f.))
                         while liquida->(!Eof() .and. titular==tarjetas->titular)
                            if liquida->sald_ant>0 .and. liquida->pagos<=liquida->sald_ant/2
                               //el resumen tenia saldo y el pago no fue mayor al 50% del mismo
                               operomal:= .t.
                               exit
                            endif
                            liquida->(dbSkip())
                         enddo
                      else
                         operomal:= .t.
                      endif
                      if operomal
                         exit
                      endif
                   endif
                   tarjetas->(dbSkip())
               enddo
               if xtarjleg .or. operomal
                  exit
               endif
            endif
            //la persona no esta incorrecta en tarjetas y/o creditos
            //pues sino hubiese salido antes.
            //falta ver que si no opero con algo
            if operotcs .or. operotcg .or. operocrs .or. operocrg
               ok:= .t.
            endif
         endif
         exit
      enddo
      if ok
         //guardo mail
         mail->(ndbappend())
         mail->dni  := xdni
         mail->fecha:= date()
         mail->tcs := operotcs
         mail->tcg := operotcg
         mail->crs := operocrs
         mail->crg := operocrg
         mail->seleccion:= 2
      endif
   endif
   skip
enddo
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

Function ListaMail()
startprn(,1)
setcomp(.t.)
select mail
dbGoTop()
h:= 1
while !Eof()
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "Fecha :",date(),"SELECCION 2"
      ? "DNI    NOMBRE                 DOMICILIO"
      ?
      h++
   endif
   ? dni,mae_cli->(cmpreturn(mail->dni,{|| nombre},1,.f.)),mae_cli->domicilio,mae_cli->codpost,mae_cli->localidad,barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
   skip
enddo
setcomp(.f.)
eject
endprn()
Return

function printmail(xdni)
if mail->(cmpreturn(xdni,,1,.f.))
   startprint(,1)
   setAntique(.t.,14)
   ?
   ?
   ? "             ",mae_cli->(cmpreturn(mail->dni,{|| nombre},1,.f.)),"            **"
   ?
   ?
   ? "             ",mae_cli->domicilio
   ?
   ?
   ? "             ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.)),mae_cli->localidad
   ?
   ?
   ? "                                                  ",if(mae_cli->codpost!=5000,mae_cli->codpost,"")
   setAntique(.f.)
   eject
   endprint()
endif
return

Function rdni(x)
local rdni
rdni := mae_cli->(cmpreturn(x,{|| DNI},1,.f.,.t.))
if empty(rdni)
   rdni:= x
endif
return strzero(rdni,8)
