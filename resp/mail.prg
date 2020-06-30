#INCLUDE "PRINT.CH"

pLaser:= "\\SERVER\LASER\"+upper(alltrim(netname()))+".PRN" //"LPT7"
if upper(alltrim(netname()))=="WS3"
   pChorroTinta:= "LPT1"
else
   pChorrotinta:= "\\WS3\HP640C\"+upper(alltrim(netname()))+".PRN" //"LPT9"
endif
prnDef(pLaser)

op:= 1
carred(.f.)
xfec:= date()
ftope:= ctod('01/01/80')
fultcierre:= ctod('16/04/99')
ffecini:= ctod('31/03/99')
cls
nRecu(2,2,5,45)
@ 3,3 say "Fecha de proceso de seleccion:" get xfec
@ 4,3 say "Mails antiguos hasta el ...:" get ftope
read
if lastkey()==27
   return
endif
while .t.
   close data
   @ 7,0 say ""
   text
INSTRUCCIONES:

-1) Sirve para la seleccion 1
-2) Sirve para listar la seleccion 1
-3) Sirve para imprimir la seleccion 1
    desde un dni hasta otro dni
-4) Sirve para la seleccion 2
-5) Sirve para listar la seleccion 2
-6) Sirve para imprimir la seleccion 2
    desde un dni hasta otro dni
   endtext
   nRecu(5,40,23,71,"SELECCION 1 Y 2")
   @ 9,41 prompt "     1-   PROCESAR 1          "
   @11,41 prompt "     2-   LISTAR 1            "
   @13,41 prompt "     3-   IMPRIMIR 1          "
   @15,41 prompt "     4-   PROCESAR 2          "
   @17,41 prompt "     5-   LISTAR 2            "
   @19,41 prompt "     6-   IMPRIMIR 2          "
   @20,41 prompt "     7-   PROCESAR MUNICIP    "
   @21,41 prompt "     8-   LISTAR MUNICIP      "
   @22,41 prompt "     9-   IMPRIMIR MUNICIP    "
   menu to op
   scrxxx:= saveScreen()
   do case
   case op==1
      if getclave("1234")
         procesa(1)
      endif
   case op==2
      lista(1)
   case op==3
      imprime(1)
   case op==4
      if getclave("1234")
         procesa(2)
      endif
   case op==5
      lista(2)
   case op==6
      imprime(2)
   case op==7
      procesa(3)
   case op==8
      lista(3)
   case op==9
      imprime(3)
   otherwise
      exit
   endcase
   restore Screen from scrxxx
enddo
close data
return


Function procesa(modo)
do case
case modo==1
   selec1()
   //selecEst()
case modo==2
   selec2()
case modo==3
   selecMuni()
endcase
Return

Function Lista(modo)
do case
case modo==1
   select mail
   set filter to fecha==xfec .and. seleccion==1
   go top
   listamail("SELECCION 1",1)
   close data
case modo==2
   select mail
   set filter to fecha==xfec .and. seleccion==2
   go top
   listamail("SELECCION 2",2)
   close data
case modo==3
   select mail
   set filter to fecha==xfec .and. seleccion==3
   go top
   listamail("SELECCION 3",3)
   close data
endcase
Return

Function imprime(modo)
select mail
set filter to fecha==xfec .and. seleccion==modo
go top
dni1:= 0
dni2:= 0
nrecu(5,5,10,70)
@ 6,6 Say "DNI DESDE:" GET DNI1 PICTURE "99999999" VALID DNI1>0
@ 7,6 Say "    HASTA:" GET DNI2 PICTURE "99999999" VALID DNI2>=DNI1
READ
IF LASTKEY()<>27
   if modo==3
      aCli:= {}
      mail->(dbSeek(DNI1,.T.))
      while mail->(!Eof() .and. dni<=DNI2)
          if muni->(cmpreturn(mail->dni,,1,.f.))
             aAdd(aCli,muni->(recno()))
          endif
          mail->(dbskip())
      enddo
      PrintEti(aCli)
   else
      mail->(dbSeek(DNI1,.T.))
      while mail->(!Eof() .and. dni<=DNI2)
          if mae_cli->(cmpreturn(mail->dni,,1,.f.))
             if !mae_cli->nomandardo
                printmail(mail->dni,modo)
             endif
          endif
          mail->(dbskip())
      enddo
   endif
ENDIF
close data
Return


Function selecEST()
select mae_cli
dbsetorder(1)
while !Eof()
   xdni := codigo
   //ver si ya tuvo mail
   //ver si tiene tarjeta
   xtarjs:= tarjetas->(cmpreturn(xdni,,1,.f.))
   xtarjg:= tarjetas->(cmpreturn(xdni,,4,.f.))
   //ver si tiene credito solic
   xcres:= mae_Cred->(cmpreturn(xdni,,1,.f.))
   //ver si tiene credito garante
   xcreg:= mae_Cred->(cmpreturn(xdni,,2,.f.))
   ok:= .f.
   while .t.
      //tiene que tener si o si tarjeta facil card
      operotcs:= .f.
      operotcg:= .f.
      operocrs:= .f.
      operocrg:= .f.
      if xtarjs //.or. xtarjg .or. xcres .or. xcreg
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
            xcrecan:= .f.
            xsen:= .f.
            mae_cred->(dbSetOrder(1))
            mae_Cred->(cmpreturn(xdni,,1,.f.))
            while mae_Cred->(!eof() .and. CODSOLIC==xdni)
               if mae_cred->propio$"S "
                  operocrs:= .t.
                  if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                     xsen:= .t.
                     exit
                     // si esta o estuvo en legales no sale
                  endif
                  //ver si esta cancelado y si pago dentro del mes
                  xsaldo:= 0
                  xcta:= 0
                  xsaldocta:= 0
                  cta_cte->(dbSetOrder(1))
                  cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                  while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                     xsaldocta:= mae_cred->ImpCuota
                     xcta:= cta_Cte->cuota
                     if xcta>0
                        if Day(Mae_cred->FecVto)<=10
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta-1)+15
                        else
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta-1)+25
                        endif
                        while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                           xsaldo+= cta_cte->(debe-haber)
                           xsaldocta+= cta_cte->(debe-haber)
                           if cta_cte->fecalt>xvtocta
                              //si la cuota fue pagada mas tarde del 15 o del 25
                              //no sale
                              xsen:= .t.
                              exit
                           endif
                           cta_cte->(dbskip())
                        enddo
                        if xsen
                           //pago fuera de termino
                           exit
                        else
                           if xsaldocta>=0.01 .and. xvtocta<=date()
                              //tiene una cuota sin cancelar vencida
                              xsen:= .t.
                              exit
                           endif
                        endif
                     else
                        xsaldo+= cta_cte->(debe-haber)
                        cta_cte->(dbskip())
                     endif
                  enddo
                  /*if xsaldo>=0.01 .or. xsen //esto era para creditos no cancelados
                     //tiene saldo o no pago en termino
                     xsen:= .t.
                     exit
                  endif */
                  if xsen
                     //no pago en termino
                     exit
                  endif
                  if xsaldo<=0.01
                     xcrecan:= .t.
                  endif
               endif
               mae_cred->(dbskip())
            enddo
            if xsen
               exit
            endif
            if operocrs .and. !xcrecan
               xsen:= .t.
               exit
            endif
         endif
         if xcreg
            xcrecan:= .f.
            xsen:= .f.
            mae_cred->(dbSetOrder(2))
            mae_Cred->(cmpreturn(xdni,,2,.f.))
            while mae_Cred->(!eof() .and. CODGARA==xdni)
               if mae_cred->propio$"S "
                  operocrg:= .t.
                  if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                     xsen:= .t.
                     exit
                     // si esta o estuvo en legales no sale
                  endif
                  //ver si esta cancelado y si pago dentro del mes
                  xsaldo:= 0
                  xcta:= 0
                  xsaldocta:= 0
                  cta_cte->(dbSetOrder(1))
                  cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                  while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                     xsaldocta:= mae_cred->ImpCuota
                     xcta:= cta_Cte->cuota
                     if xcta>0
                        if Day(Mae_cred->FecVto)<=10
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta-1)+15
                        else
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta-1)+25
                        endif
                        while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                           xsaldo+= cta_cte->(debe-haber)
                           xsaldocta+= cta_cte->(debe-haber)
                           if cta_cte->fecalt>xvtocta
                              //si la cuota fue pagada mas tarde del 15 o del 25
                              //no sale
                              xsen:= .t.
                              exit
                           endif
                           cta_cte->(dbskip())
                        enddo
                        if xsen
                           //pago fuera de termino
                           exit
                        else
                           if xsaldocta>=0.01 .and. xvtocta<=date()
                              //tiene una cuota sin cancelar vencida
                              xsen:= .t.
                              exit
                           endif
                        endif
                     else
                        xsaldo+= cta_cte->(debe-haber)
                        cta_cte->(dbskip())
                     endif
                  enddo
                  /*if xsaldo>=0.01 .or. xsen //esto era para creditos no cancelados
                     //tiene saldo o no pago en termino
                     xsen:= .t.
                     exit
                  endif */
                  if xsen
                     //no pago en termino
                     exit
                  endif
                  if xsaldo<=0.01
                     xcrecan:= .t.
                  endif
               endif
               mae_cred->(dbskip())
            enddo
            if xsen
               exit
            endif
            if operocrg .and. !xcrecan
               xsen:= .t.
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
                         if (liquida->sald_ant>5 .and. liquida->pagos<=liquida->sald_ant*0.50) .and. (liquida->dsald_ant>5 .and. liquida->dpagos<=liquida->dsald_ant*0.50)
                            //el resumen tenia saldo y el pago no fue mayor al 30 *50% del mismo
                            operomal:= .t.
                            exit
                         endif
                         liquida->(dbSkip())
                      enddo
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
                         if (liquida->sald_ant>5 .and. liquida->pagos<=liquida->sald_ant*0.50) .and. (liquida->dsald_ant>5 .and. liquida->dpagos<=liquida->dsald_ant*0.50)
                            //el resumen tenia saldo y el pago no fue mayor al 30 *50% del mismo
                            operomal:= .t.
                            exit
                         endif
                         liquida->(dbSkip())
                      enddo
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
      mail->fecha:= xfec
      mail->tcs := operotcs
      mail->tcg := operotcg
      mail->crs := operocrs
      mail->crg := operocrg
      mail->seleccion:= 9
   endif
   skip
enddo
return


Function selec1()
select mae_cli
dbsetorder(1)
while !Eof()
   xdni := codigo
   //ver si ya tuvo mail
   um:= ctod('')
   if mail->(cmpreturn(xdni,,1,.f.))
      While mail->(!Eof() .and. dni==xdni)
         if mail->fecha > um
            um:= mail->fecha
         endif
         mail->(dbSkip())
         work()
      EndDo
   endif
   if um<ftope    //!mail->(cmpreturn(xdni,,1,.f.))
      //ver si tiene tarjeta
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
                        enddo
                        if xsaldo>=0.01 .or. xsen
                           //tiene saldo o no pago en termino
                           xsen:= .t.
                           exit
                        endif
                     else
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
                        endif
                     else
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
                        xsaldo:= 0
                        xcta:= 0
                        xsaldocta:= 0
                        cta_cte->(dbSetOrder(1))
                        cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                        while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                           xsaldocta:= mae_cred->ImpCuota
                           xcta:= cta_Cte->cuota
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)-1
                           while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred .and. cuota==xcta)
                              xsaldo+= cta_cte->(debe-haber)
                              xsaldocta+= cta_cte->(debe-haber)
                              if cta_cte->fecalt>xvtocta .and. xcta>0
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
                        endif
                     else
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
                            if liquida->sald_ant>0 .and. liquida->pagos<=liquida->sald_ant*0.30
                               //el resumen tenia saldo y el pago no fue mayor al 30 *50% del mismo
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
                            if liquida->sald_ant>0 .and. liquida->pagos<=liquida->sald_ant*0.30
                               //el resumen tenia saldo y el pago no fue mayor al 30 *50% del mismo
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
            //blue card
            if btarjs
               //tarjeta solicitante
               //ver si opero es decir si tuvo algun pago
               //si no tuvo ningun pago tiene que tener por lo menos un credito
               //solic o garante ok
               boperomal:= .f.
               bpagostcs:= .f.
               boperotcs:= .f.
               btarjleg:= .f.
               btarjeta->(cmpreturn(xdni,,1,.f.))
               btarjeta->(dbSetOrder(1))
               while btarjeta->(!Eof() .and. dni==xdni)
                   btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                   if btarjleg
                      //tarjeta en legales
                      boperomal:= .t.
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
                         bliquida->(dbSetOrder(2))
                         bliquida->(dbSeek(str(btarjeta->titular),.f.))
                         while bliquida->(!Eof() .and. titular==btarjeta->titular)
                            if bliquida->feccierre<fultcierre .and. bliquida->sald_ant>0 .and. bliquida->pagos<=bliquida->sald_ant*0.30
                               //el resumen tenia saldo y el pago no fue mayor al 30% del mismo
                               boperomal:= .t.
                               exit
                            endif
                            bliquida->(dbSkip())
                         enddo
                      else
                         boperomal:= .t.
                         //porque opero y no tuvo pagos
                      endif
                      if boperomal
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
               boperotcg:= .f.
               btarjleg:= .f.
               btarjeta->(cmpreturn(xdni,,4,.f.))
               btarjeta->(dbSetOrder(4))
               while btarjeta->(!Eof() .and. garante==xdni)
                   btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                   if btarjleg
                      //tarjeta en legales
                      boperomal:= .t.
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
                         bliquida->(dbSetOrder(2))
                         bliquida->(dbSeek(str(btarjeta->titular),.f.))
                         while bliquida->(!Eof() .and. titular==btarjeta->titular)
                            if bliquida->feccierre<fultcierre .and. bliquida->sald_ant>0 .and. bliquida->pagos<=bliquida->sald_ant*0.30
                               //el resumen tenia saldo y el pago no fue mayor al 30% del mismo
                               boperomal:= .t.
                               exit
                            endif
                            bliquida->(dbSkip())
                         enddo
                      else
                         boperomal:= .t.
                      endif
                      if boperomal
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
            if operotcs .or. operotcg .or. operocrs .or. operocrg .or. boperotcs .or. boperotcg
               ok:= .t.
            endif
         endif
         exit
      enddo
      if ok
         //guardo mail
         mail->(ndbappend())
         mail->dni  := xdni
         mail->fecha:= xfec
         mail->tcs := operotcs
         mail->tcg := operotcg
         mail->crs := operocrs
         mail->crg := operocrg
         mail->btcs := boperotcs
         mail->btcg := boperotcg
         mail->seleccion:= 1
      endif
   endif
   skip
enddo
return

Function selec2()
select mae_cli
dbsetorder(1)
while !Eof()
   xdni := codigo
   //ver si ya tuvo mail
   um:= ctod('')
   if mail->(cmpreturn(xdni,,1,.f.))
      While mail->(!Eof() .and. dni==xdni)
         if mail->fecha > um
            um:= mail->fecha
         endif
         mail->(dbSkip())
         work()
      EndDo
   endif
   if um<ftope    //!mail->(cmpreturn(xdni,,1,.f.))
      //ver si tiene tarjeta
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
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)+14
                           if (xcta>0 .and. xvtocta<=ffecini) .or. xcta==0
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
                  if mae_cred->propio$"S "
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
                           xvtocta:= incmonth(fstday(Mae_Cred->FecVto),xcta)+14
                           if (xcta>0 .and. xvtocta<=ffecini) .or. xcta==0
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
                            if liquida->sald_ant>0 .and. liquida->pagos<=liquida->sald_ant*0.30
                               //el resumen tenia saldo y el pago no fue mayor al 30% del mismo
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
                            if liquida->sald_ant>0 .and. liquida->pagos<=liquida->sald_ant*0.30
                               //el resumen tenia saldo y el pago no fue mayor al 30% del mismo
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
            //blue card
            if btarjs
               //tarjeta solicitante
               //ver si opero es decir si tuvo algun pago
               //si no tuvo ningun pago tiene que tener por lo menos un credito
               //solic o garante ok
               boperomal:= .f.
               bpagostcs:= .f.
               boperotcs:= .f.
               btarjleg:= .f.
               btarjeta->(cmpreturn(xdni,,1,.f.))
               btarjeta->(dbSetOrder(1))
               while btarjeta->(!Eof() .and. dni==xdni)
                   btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                   if btarjleg
                      //tarjeta en legales
                      boperomal:= .t.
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
                         bliquida->(dbSetOrder(2))
                         bliquida->(dbSeek(str(btarjeta->titular),.f.))
                         while bliquida->(!Eof() .and. titular==btarjeta->titular)
                            if bliquida->sald_ant>0 .and. bliquida->pagos<=bliquida->sald_ant*0.30
                               //el resumen tenia saldo y el pago no fue mayor al 30 50% del mismo
                               boperomal:= .t.
                               exit
                            endif
                            bliquida->(dbSkip())
                         enddo
                      else
                         boperomal:= .t.
                         //porque opero y no tuvo pagos
                      endif
                      if boperomal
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
               boperotcg:= .f.
               btarjleg:= .f.
               btarjeta->(cmpreturn(xdni,,4,.f.))
               btarjeta->(dbSetOrder(4))
               while btarjeta->(!Eof() .and. garante==xdni)
                   btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                   if btarjleg
                      //tarjeta en legales
                      boperomal:= .t.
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
                         bliquida->(dbSetOrder(2))
                         bliquida->(dbSeek(str(btarjeta->titular),.f.))
                         while bliquida->(!Eof() .and. titular==btarjeta->titular)
                            if bliquida->sald_ant>0 .and. bliquida->pagos<=bliquida->sald_ant*0.30
                               //el resumen tenia saldo y el pago no fue mayor al 30 50% del mismo
                               boperomal:= .t.
                               exit
                            endif
                            bliquida->(dbSkip())
                         enddo
                      else
                         boperomal:= .t.
                      endif
                      if boperomal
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
            if operotcs .or. operotcg .or. operocrs .or. operocrg .or. boperotcs .or. boperotcg
               ok:= .t.
            endif
         endif
         exit
      enddo
      if ok
         //guardo mail
         mail->(ndbappend())
         mail->dni  := xdni
         mail->fecha:= xfec
         mail->tcs := operotcs
         mail->tcg := operotcg
         mail->crs := operocrs
         mail->crg := operocrg
         mail->btcs := boperotcs
         mail->btcg := boperotcg
         mail->seleccion:= 2
      endif
   endif
   skip
enddo
return

Function selecMuni()
fxx:= ctod('26/07/2001')
select clubpref
index on dni to xxx for facti==fxx
select mae_cli
dbsetorder(1)
Select Muni
dbGoTop()
while !Eof()
   xdni := muni->documento
   if !clubpref->(dbSeek(muni->documento,.f.))
      select mae_cli
      if mae_cli->(dbSeek(muni->documento,.f.))
         xdni := codigo
         //ver si tiene tarjeta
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
                  xtarjleg:= .f.
                  if tarjetas->(cmpreturn(xdni,,1,.f.))
                     xtarjleg:= caj_tarj->(cmpreturn(tarjetas->titular,,1,.f.))
                     if xtarjleg
                        exit
                     endif
                     //ver si tuvo resumen con saldo
                     liquida->(dbSetOrder(2))
                     if liquida->(dbSeek(str(tarjetas->titular)+Str(2001,4)+Str(8,2),.f.))
                        if liquida->(sald_act+dsald_act)>0
                           exit
                        endif
                     endif
                  endif
               endif
               if xtarjg
                  //tarjeta garante
                  //ver si opero es decir si tuvo algun pago
                  //si no tuvo ningun pago tiene que tener por lo menos un credito
                  //solic o garante ok
                  xtarjleg:= .f.
                  if tarjetas->(cmpreturn(xdni,,4,.f.))
                     xtarjleg:= caj_tarj->(cmpreturn(tarjetas->titular,,1,.f.))
                     if xtarjleg
                        exit
                     endif
                     //ver si tuvo resumen con saldo
                     liquida->(dbSetOrder(2))
                     if liquida->(dbSeek(str(tarjetas->titular)+Str(2001,4)+Str(8,2),.f.))
                        if liquida->(sald_act+dsald_act)>0
                           exit
                        endif
                     endif
                  endif
               endif
               //blue card
               if btarjs
                  //tarjeta solicitante
                  //ver si opero es decir si tuvo algun pago
                  //si no tuvo ningun pago tiene que tener por lo menos un credito
                  //solic o garante ok
                  btarjleg:= .f.
                  if btarjeta->(cmpreturn(xdni,,1,.f.))
                     btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                     if btarjleg
                        //tarjeta en legales
                        exit
                     endif
                  endif
               endif
               if btarjg
                  //tarjeta garante
                  //ver si opero es decir si tuvo algun pago
                  //si no tuvo ningun pago tiene que tener por lo menos un credito
                  //solic o garante ok
                  btarjleg:= .f.
                  if btarjeta->(cmpreturn(xdni,,4,.f.))
                      btarjleg:= bcaj_tar->(cmpreturn(btarjeta->titular,,1,.f.))
                      if btarjleg
                         exit
                      endif
                  endif
               endif
               ok:= .t.
            else
               //no opero con nada
               //ver seven
               xseven := moroso->(cmpreturn(rdni(xdni),,1,.f.))
               ok:= !xseven
            endif
            exit
         enddo
      else
         //no es cliente
         //ver seven
         //ver seven
         operotcs:= .f.
         operotcg:= .f.
         boperotcs:= .f.
         boperotcg:= .f.
         operocrs:= .f.
         operocrg:= .f.
         xseven := moroso->(cmpreturn(rdni(xdni),,1,.f.))
         ok:= !xseven
      endif
      if ok
         //guardo mail
         mail->(ndbappend())
         mail->dni  := xdni
         mail->fecha:= xfec
         mail->seleccion:= 3
      endif
   endif
   select muni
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

Function ListaMail(titu,modo)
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
      ? "Fecha :",xfec,titu
      ? "DNI    NOMBRE                 DOMICILIO"
      ?
      h++
   endif
   if modo==3
      ? dni,muni->(cmpreturn(mail->dni,{|| nombres},1,.f.))
      ?? "",muni->(alltrim(calle)+" "+alltrim(nro)+" "+alltrim(piso)+" "+alltrim(dpto)+" - "+alltrim(locali)+" - "+alltrim(reparti))
   else
      ? dni,mae_cli->(cmpreturn(mail->dni,{|| nombre},1,.f.))
      if mae_cli->nomandardo
         ?? " NO MANDAR AL DOM."
      endif
      ?? "",mae_cli->domicilio,mae_cli->codpost,mae_cli->localidad,barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
   endif
   skip
enddo
setcomp(.f.)
eject
endprn()
Return

Procedure printEti(aCli)
   xcol:= 1
   xFila:= 1
   aHoja:= {}
   For i:= 1 to len(acli)
      muni->(dbGoto(aCli[i]))
      if xcol>3
         xcol:= 1
         xFila++
      endif
      if xFila>8
         Error("INSERTE ETIQUETAS EN HP 640")
         startprint(pchorrotinta,1)
         xFila:= 1
         For j:= 1 to min(len(aHoja),63)
            if right(str((j+5)/8,10,2),2)=="00"
               setComp(.t.)
               SetNegrita(.t.)
            endif
            for co:= 1 to 3
               ?? aHoja[j,co]," "
            endfor
            ?
            if j==40
               ?
            endif
            if right(str((j+5)/8,10,2),2)=="00"
               SetNegrita(.f.)
               setComp(.f.)
            endif
         EndFor
         endPrint()
         aHoja:= {}
      endif
      if xCol==1
         aAdd(aHoja,{"","",""})
         xPos:= len(aHoja)
         aAdd(aHoja,{"","",""})
         aAdd(aHoja,{"","",""})
         aAdd(aHoja,{"","",""})
         aAdd(aHoja,{"","",""})
         aAdd(aHoja,{"","",""})
         aAdd(aHoja,{"","",""})
         aAdd(aHoja,{"","",""})
      endif
      xStr:= padr(muni->nombres,25)
      aHoja[xpos,xCol]:= xstr
      xStr:= padr(muni->(alltrim(calle)+" "+alltrim(nro)+" "+alltrim(piso)+" "+alltrim(dpto)),53)
      aHoja[xpos+2,xCol]:= xstr
      xStr:= padr(muni->barrio,25)
      aHoja[xpos+3,xCol]:= xstr
      xStr:= padr(muni->locali,25)
      aHoja[xpos+4,xcol]:= xstr
      xCol++
   endFor
   if len(aHoja)>=1
      Error("INSERTE ETIQUETAS EN HP 640")
      startprint(pchorrotinta,1)
      For j:= 1 to min(len(aHoja),63)
         if right(str((j+5)/8,10,2),2)=="00"
            setComp(.t.)
            SetNegrita(.t.)
         endif
         ?
         for co:= 1 to 3
            ?? aHoja[j,co]," "
         endfor
         ?
         if j==40
            ?
         endif
         if right(str((j+5)/8,10,2),2)=="00"
            SetNegrita(.f.)
            setComp(.f.)
         endif
      EndFor
      EndPrint()
   Endif
Return

function printmail(xdni,modo)
//if mail->(cmpreturn(xdni,,1,.f.))
   startprint(,1)
   setAntique(.t.,14)
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ? "                       ",mae_cli->(cmpreturn(mail->dni,{|| nombre},1,.f.))
   ?
   ?
   ? "                       ",mae_cli->domicilio
   ?
   ? "                       ",barrios->(cmpReturn(mae_cli->barrio,{|| alltrim(descrip) },1,.f.)),AllTrim(mae_cli->localidad),if(mae_cli->codpost!=5000,"  CP: "+str(mae_cli->codpost),"")
   setAntique(.f.)
   eject
   endprint()
//endif
return

Function rdni(x)
local rdni
rdni := val(mae_cli->(cmpreturn(x,{|| DNI},1,.f.,.t.)))
if empty(rdni)
   rdni:= x
endif
return strzero(rdni,8)
