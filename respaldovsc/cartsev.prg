#include "print.ch"

/*
proceso de cartas de seven
ver por dni uno por uno
si ya tiene carta de seven no sale carta
si esta en mora 1 no sale carta
si esta en mora 2 si tiene promesa o si pago algo no sale carta
si esta en mora 3 no importa la carta sale.
uno para jubilados y otro para no jubilados.

proceso de seven.
si la carta esta emitida
   y la persona esta en mora 2 o mas va al seven
   sino no.
si la persona se pone en mora 0 sale del seven excepto que este en abogado.
se manda al seven como baja y estado R (de regularizado) campo cerc
cuando cancela se manda como baja y estado C (de cancelado).
debo buscar en base de datos que si una persona cancela tengo que informar
al seven su cancelacion si esta estuviera de alta o bien si estuviera en
estado de regularizacion.

control de pagos desde el 1 del mes anterior si es la carta de dia 11
desde el 20 del mes anterior si es la carta del dia 25
*/

Function TotAnti(cod,cre)
local xanti:= 0
/*
rec_dol->(dbSetOrder(2))
if rec_dol->(dbSeek(cod+str(cre,10),.f.))
   while rec_dol->(!Eof() .and. codop==cod .and. nrocred==cre)
      xanti+= rec_dol->total-rec_dol->tomado
      rec_dol->(dbSkip())
   enddo
endif
*/
return round(xanti,2)

Procedure CartasSeven(auto)
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      return
   endif

   if confirm("procesar cartas de seven",{"No","Si"})<>2
      return
   endif
endif
rec_dol->(dbSetOrder(2))

if day(myDate())>=21
   limfec:= fstday(fstday(myDate())-1)+19
else
   limfec:= fstday(fstday(myDate())-1)
endif

GetCAnt()
if cierres->(!bof())
   dCierreAct:= cierres->feccierre
   dCierreAnt:= nCierre(dCierreAct,-1)
   dCierreNext:= nCierre(dCierreAct,1)
else
   Error("Error en archivo de cierres")
   Return
endif

Select mae_cli
dbSetOrder(1)
dbGotop()
While mae_cli->(!eof())
   //1) ver si tiene creditos o tarjeta en mora
   //2) ver si estos estan en seven.
   //3) controlar si tiene carta emitida para dichos creditos
   //4)luego emitir la carta segun la mora
   //  es decir si es mora 3 o mas va carta, si es mora 2 fijarse si prometio
   //  venir o si pago algo. y si es mora 1 no va carta.
   //  si esta en abogado va carta cualquiera sea la mora.
   xdni:= mae_cli->codigo
   xnumcarta:= 0

   xpagoacuenta:= .f.

   moratarj:= 0
   gxpagotarj:= .f.
   xpagotarj:= .f.
   xpagocred:= .f.
   xgpagocred:= .f.

   tarjetas->(dbSetOrder(1))
   tienetarj:= tarjetas->(dbSeek(xdni,.f.)) .and. tarjetas->titular==tarjetas->dni
   if tienetarj

      moratarj:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct,.t.,0.10)

      //veo si pago la tarjeta
      xpagotarj:= .f.
      cta_tarj->(dbSetOrder(1))
      cta_tarj->(dbSeek(str(tarjetas->titular,8)+dtos(limfec),.t.))
      While cta_tarj->(!Eof() .and. cta_tarj->titular == tarjetas->titular)
        if cta_tarj->codint == 2
           xpagotarj:= .t.
           exit
        endif
        cta_tarj->(dbSkip())
      Enddo
      if !xpagotarj
         xpagos:= 0
         aj_tarj->(dbSetOrder(1))
         aj_tarj->(dbSeek(str(tarjetas->titular)+dtos(limfec),.t.))
         while aj_tarj->(!Eof() .and. titular==tarjetas->titular)
            if aj_tarj->codint==2
               //sumo los pagos
               xpagotarj:= .t.
               exit
            endif
            aj_tarj->(dbSkip())
         enddo
      endif

   endif

   tarjetas->(dbSetOrder(4))
   gtienetarj:= tarjetas->(dbSeek(xdni,.f.))
   if gtienetarj

      gmoratarj:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct,.t.,0.10)

      //veo si pago la tarjeta
      gxpagotarj:= .f.
      cta_tarj->(dbSetOrder(1))
      cta_tarj->(dbSeek(str(tarjetas->titular,8)+dtos(limfec),.t.))
      While cta_tarj->(!Eof() .and. cta_tarj->titular == tarjetas->titular)
        if cta_tarj->codint == 2
           gxpagotarj:= .t.
           exit
        endif
        cta_tarj->(dbSkip())
      Enddo
      if !gxpagotarj
         xpagos:= 0
         aj_tarj->(dbSetOrder(1))
         aj_tarj->(dbSeek(str(tarjetas->titular)+dtos(limfec),.t.))
         while aj_tarj->(!Eof() .and. titular==tarjetas->titular)
            if aj_tarj->codint==2
               //sumo los pagos
               gxpagotarj:= .t.
               exit
            endif
            aj_tarj->(dbSkip())
         enddo
      endif

   endif

   select mae_cred
   dbSetOrder(1)
   tienecred:= dbSeek(xdni,.f.)
   if tienecred
      while mae_cred->(!eof() .and. codsolic==xdni)
         if mae_cred->propio$"S " .and. mae_cred->ctrlseve<>"N"
            xpagoacuenta:= totAnti(mae_cred->codop,mae_cred->nrocred)>=(mae_cred->impcuota*.90)
            //veo si esta en seven
            vacarta:= .f.
            enseven:= estaEnSeven(mae_cred->codsolic,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
            if !enseven
               //veo si tiene carta
               carseven->(dbSetOrder(1))
               tienecarta:= carseven->(dbSeek(mae_cred->(codop+str(nrocred))+"C ",.f.))
               if !tienecarta
                  //veo si esta en mora
                  if en_ajc(mae_cred->codop,mae_cred->nrocred)
                     if str(caj_cred->abogado,1)$"045"
                        if empty(caj_cred->cancela)
                           mora:= getmora()
                           if mora >= 2
                              if totAnti(mae_cred->codop,mae_cred->nrocred)<(mae_cred->impcuota*.90)
                                 vacarta:= .t.
                                 cargocarta("C ",mae_cred->codop,mae_cred->nrocred,0,mora,0)
                              endif
                           else
                              //veo si tiene acta
                              stacta:= statusacta()
                              if str(stacta,1)$"12" //acta sin firmar o acta sin cancelar
                                 if stacta==2
                                    cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                                    xdeuda := cardolar->deuda
                                    xcuotas:= cardolar->cuotas
                                    xvto   := cardolar->vto
                                    xsaldo := cardolar->deuda
                                    xtotpago:= 0
                                    cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                                    while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                                       xtotpago+= cobdolar->total
                                       cobdolar->(dbSkip())
                                    enddo
                                    auxpago:= xtotpago
                                    xpvto:= ctod('')
                                    xsaldovenc:= 0
                                    For i:= 1 to xcuotas
                                       xsalcta:= round(xdeuda/xcuotas,2)
                                       if auxpago>xsalcta
                                          auxpago-=xsalcta
                                          xsalcta:= 0
                                       else
                                          xsalcta-= auxpago
                                          auxpago:= 0
                                       endif
                                       xsalcta:= round(xsalcta,2)
                                       if xsalcta>0 .and. xvto<=myDate()-30
                                          if empty(xpvto)
                                             xpvto:= xvto
                                          endif
                                          xsaldovenc+= xsalcta
                                       endif
                                       xvto:= incmonth(xvto,1)
                                    EndFor
                                    if !empty(xpvto)
                                       //acta vencida
                                       cargocarta("C ",mae_cred->codop,mae_cred->nrocred,0,-1,0)
                                    endif
                                 else
                                    cargocarta("C ",mae_cred->codop,mae_cred->nrocred,0,-1,0)
                                 endif
                              endif
                           endif
                        endif
                     else
                        if empty(caj_cred->cancela)
                           mora:= getmora()
                           if totAnti(mae_cred->codop,mae_cred->nrocred)<(mae_cred->impcuota*.90)
                              vacarta:= .t.
                              cargocarta("C ",mae_cred->codop,mae_cred->nrocred,0,mora,0)
                           endif
                        endif
                     endif
                  else
                     mora:= getmora()
                     if mora >= 3
                        if totAnti(mae_cred->codop,mae_cred->nrocred)<(mae_cred->impcuota*.90)
                           vacarta:= .t.
                           cargocarta("C ",mae_cred->codop,mae_cred->nrocred,0,mora,0)
                        else
                           //veo si tiene acta
                           stacta:= statusacta()
                           if str(stacta,1)$"12" //acta sin firmar o acta sin cancelar
                              if stacta==2
                                 cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                                 xdeuda := cardolar->deuda
                                 xcuotas:= cardolar->cuotas
                                 xvto   := cardolar->vto
                                 xsaldo := cardolar->deuda
                                 xtotpago:= 0
                                 cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                                 while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                                    xtotpago+= cobdolar->total
                                    cobdolar->(dbSkip())
                                 enddo
                                 auxpago:= xtotpago
                                 xpvto:= ctod('')
                                 xsaldovenc:= 0
                                 For i:= 1 to xcuotas
                                    xsalcta:= round(xdeuda/xcuotas,2)
                                    if auxpago>xsalcta
                                       auxpago-=xsalcta
                                       xsalcta:= 0
                                    else
                                       xsalcta-= auxpago
                                       auxpago:= 0
                                    endif
                                    xsalcta:= round(xsalcta,2)
                                    if xsalcta>0 .and. xvto<=myDate()-30
                                       if empty(xpvto)
                                          xpvto:= xvto
                                       endif
                                       xsaldovenc+= xsalcta
                                    endif
                                    xvto:= incmonth(xvto,1)
                                 EndFor
                                 if !empty(xpvto)
                                    //acta vencida
                                    cargocarta("C ",mae_cred->codop,mae_cred->nrocred,0,-1,0)
                                 endif
                              else
                                 cargocarta("C ",mae_cred->codop,mae_cred->nrocred,0,-1,0)
                              endif
                           endif
                        endif
                     else
                        if mora == 2
                           if !(xpagotarj .or. promesa(xdni))
                              //veo si pago algo del credito
                              xpagocred:= .f.
                              cta_cte->(ordSetFocus(1))
                              if cta_cte->(dbSeek(mae_cred->(CODOP+STR(NROCRED,10)),.f.))
                                 while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
                                    if cta_cte->codint==2 .and. cta_cte->fecmov>=limfec
                                       xpagocred:= .t.
                                       exit
                                    endif
                                    cta_cte->(dbSkip())
                                 enddo
                              endif
                              if !xpagocred
                                 if totAnti(mae_cred->codop,mae_cred->nrocred)<(mae_cred->impcuota*.90)
                                    vacarta:= .t.
                                    cargocarta("C ",mae_cred->codop,mae_cred->nrocred,0,mora,0)
                                 else
                                    //veo si tiene acta
                                    stacta:= statusacta()
                                    if str(stacta,1)$"12" //acta sin firmar o acta sin cancelar
                                       if stacta==2
                                          cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                                          xdeuda := cardolar->deuda
                                          xcuotas:= cardolar->cuotas
                                          xvto   := cardolar->vto
                                          xsaldo := cardolar->deuda
                                          xtotpago:= 0
                                          cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                                          while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                                             xtotpago+= cobdolar->total
                                             cobdolar->(dbSkip())
                                          enddo
                                          auxpago:= xtotpago
                                          xpvto:= ctod('')
                                          xsaldovenc:= 0
                                          For i:= 1 to xcuotas
                                             xsalcta:= round(xdeuda/xcuotas,2)
                                             if auxpago>xsalcta
                                                auxpago-=xsalcta
                                                xsalcta:= 0
                                             else
                                                xsalcta-= auxpago
                                                auxpago:= 0
                                             endif
                                             xsalcta:= round(xsalcta,2)
                                             if xsalcta>0 .and. xvto<=myDate()-30
                                                if empty(xpvto)
                                                   xpvto:= xvto
                                                endif
                                                xsaldovenc+= xsalcta
                                             endif
                                             xvto:= incmonth(xvto,1)
                                          EndFor
                                          if !empty(xpvto)
                                             //acta vencida
                                             cargocarta("C ",mae_cred->codop,mae_cred->nrocred,0,-1,0)
                                          endif
                                       else
                                          cargocarta("C ",mae_cred->codop,mae_cred->nrocred,0,-1,0)
                                       endif
                                    endif
                                 endif
                              endif
                           endif
                        else
                           //veo si tiene acta
                           stacta:= statusacta()
                           if str(stacta,1)$"12" //acta sin firmar o acta sin cancelar
                              if stacta==2
                                 cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                                 xdeuda := cardolar->deuda
                                 xcuotas:= cardolar->cuotas
                                 xvto   := cardolar->vto
                                 xsaldo := cardolar->deuda
                                 xtotpago:= 0
                                 cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                                 while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                                    xtotpago+= cobdolar->total
                                    cobdolar->(dbSkip())
                                 enddo
                                 auxpago:= xtotpago
                                 xpvto:= ctod('')
                                 xsaldovenc:= 0
                                 For i:= 1 to xcuotas
                                    xsalcta:= round(xdeuda/xcuotas,2)
                                    if auxpago>xsalcta
                                       auxpago-=xsalcta
                                       xsalcta:= 0
                                    else
                                       xsalcta-= auxpago
                                       auxpago:= 0
                                    endif
                                    xsalcta:= round(xsalcta,2)
                                    if xsalcta>0 .and. xvto<=myDate()-30
                                       if empty(xpvto)
                                          xpvto:= xvto
                                       endif
                                       xsaldovenc+= xsalcta
                                    endif
                                    xvto:= incmonth(xvto,1)
                                 EndFor
                                 if !empty(xpvto)
                                    //acta vencida
                                    cargocarta("C ",mae_cred->codop,mae_cred->nrocred,0,-1,0)
                                 endif
                              else
                                 cargocarta("C ",mae_cred->codop,mae_cred->nrocred,0,-1,0)
                              endif
                           endif
                        endif
                     endif
                  endif
               endif
            endif
         endif
         mae_cred->(dbskip())
      enddo
   endif

   select mae_cred
   dbSetOrder(2)
   garancred:= dbSeek(xdni,.f.)
   if garancred
      while mae_cred->(!eof() .and. codgara==xdni)
         if mae_cred->propio$"S " .and. mae_cred->ctrlseve<>"N"
            //veo si esta en seven
            xpagoacuenta:= totAnti(mae_cred->codop,mae_cred->nrocred)>=(mae_cred->impcuota*.90)
            vacarta:= .f.
            enseven:= estaEnSeven(mae_cred->codgara,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
            if !enseven
               //veo si tiene carta
               carseven->(dbSetOrder(1))
               tienecarta:= carseven->(dbSeek(mae_cred->(codop+str(nrocred))+"GC",.f.))
               if !tienecarta
                  if en_ajc(mae_cred->codop,mae_cred->nrocred)
                     if str(caj_cred->abogado,1)$"045"
                        if empty(caj_cred->cancela)
                           mora:= getmora()
                           if mora>=2
                              if totAnti(mae_cred->codop,mae_cred->nrocred)<(mae_cred->impcuota*.90)
                                 vacarta:= .t.
                                 cargocarta("GC",mae_cred->codop,mae_cred->nrocred,0,mora,xdni)
                              endif
                           endif
                        endif
                     else
                        if empty(caj_cred->cancela)
                           mora:= getmora()
                           if totAnti(mae_cred->codop,mae_cred->nrocred)<(mae_cred->impcuota*.90)
                              vacarta:= .t.
                              cargocarta("GC",mae_cred->codop,mae_cred->nrocred,0,mora,xdni)
                           endif
                        endif
                     endif
                  else
                     //veo si esta en mora
                     mora:= getmora()
                     if mora >= 3
                        if totAnti(mae_cred->codop,mae_cred->nrocred)<(mae_cred->impcuota*.90)
                           vacarta:= .t.
                           cargocarta("GC",mae_cred->codop,mae_cred->nrocred,0,mora,xdni)
                        endif
                     else
                        if mora == 2
                           if !(xpagotarj .or. promesa(xdni))
                              //veo si pago algo del credito
                              xgpagocred:= .f.
                              cta_cte->(ordSetFocus(1))
                              if cta_cte->(dbSeek(mae_cred->(CODOP+STR(NROCRED,10)),.f.))
                                 while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
                                    if cta_cte->codint==2 .and. cta_cte->fecmov>=limfec
                                       xgpagocred:= .t.
                                       exit
                                    endif
                                    cta_cte->(dbSkip())
                                 enddo
                              endif
                              if !xgpagocred
                                 if totAnti(mae_cred->codop,mae_cred->nrocred)<(mae_cred->impcuota*.90)
                                    vacarta:= .t.
                                    cargocarta("GC",mae_cred->codop,mae_cred->nrocred,0,mora,xdni)
                                 endif
                              endif
                           endif
                        endif
                     endif
                  endif
               endif
            endif
         endif
         mae_cred->(dbskip())
      enddo
   endif
   if tienetarj
      tarjetas->(dbSetOrder(1))
      tarjetas->(dbSeek(xdni,.f.))
      //mando carta por tarjeta
      //si mora 3 o mas
      vacarta:= .f.
      enseven:= estaEnSeven(xdni,strtran(str(tarjetas->titular,8),' ','0'))
      if !enseven .and. tarjetas->ctrlseve!="N"
         //veo si tiene carta
         carseven->(dbSetOrder(2))
         tienecarta:= carseven->(dbSeek(str(tarjetas->titular)+"T ",.f.))
         if !tienecarta
            if en_ajt(tarjetas->titular)
               if str(caj_tarj->abogado,1)$"045"
                  if empty(caj_tarj->cancela)
                     if moratarj>=2
                        vacarta:= .t.
                        cargocarta("T ","",0,tarjetas->titular,moratarj,0)
                     endif
                  endif
               else
                  if empty(caj_tarj->cancela)
                     vacarta:= .t.
                     cargocarta("T ","",0,tarjetas->titular,moratarj,0)
                  endif
               endif
            else
               if moratarj >= 3
                  vacarta:= .t.
                  cargocarta("T ","",0,tarjetas->titular,moratarj,0)
               else
                  if moratarj==2
                     if !(xpagotarj .or. xpagocred .or. xpagoacuenta .or. promesa(xdni))
                        vacarta:= .t.
                        cargocarta("T ","",0,tarjetas->titular,moratarj,0)
                     endif
                  endif
               endif
            endif
         endif
      endif
   endif
   if gtienetarj
      tarjetas->(dbSetOrder(4))
      tarjetas->(dbSeek(xdni,.f.))
      //mando carta por tarjeta
      //si mora 3 o mas
      vacarta:= .f.
      enseven:= estaEnSeven(xdni,strtran(str(tarjetas->titular,8),' ','0'))
      if !enseven .and. tarjetas->ctrlseve!="N"
         //veo si tiene carta
         carseven->(dbSetOrder(2))
         tienecarta:= carseven->(dbSeek(str(tarjetas->titular)+"GT",.f.))
         if !tienecarta
            if en_ajt(tarjetas->titular)
               if str(caj_tarj->abogado,1)$"045"
                  if empty(caj_tarj->cancela)
                     if moratarj>=2
                        vacarta:= .t.
                        cargocarta("GT","",0,tarjetas->titular,moratarj,0)
                     endif
                  endif
               else
                  if empty(caj_tarj->cancela)
                     vacarta:= .t.
                     cargocarta("GT","",0,tarjetas->titular,moratarj,0)
                  endif
               endif
            else
               if gmoratarj >= 3
                  vacarta:= .t.
                  cargocarta("GT","",0,tarjetas->titular,gmoratarj,xdni)
               else
                  if gmoratarj==2
                     if !(gxpagotarj .or. promesa(xdni))
                        vacarta:= .t.
                        cargocarta("GT","",0,tarjetas->titular,gmoratarj,xdni)
                     endif
                  endif
               endif
            endif
         endif
      endif
   endif
   mae_cli->(dbSkip())
enddo
Return

Procedure CargoCarta(xmodo,xcod,xcre,xtit,xmora,xgar)
if xnumcarta==0
   param->(nrlock())
   xnumcarta:= param->numcarta+1
   param->numcarta:= xnumcarta
   param->(dbunlock())
   param->(dbCommit())
endif
carseven->(ndbAppend())
carseven->NUMCARTA   := xnumcarta
carseven->FECHA      := myDate()
carseven->CODOP      := xcod
carseven->NROCRED    := xcre
carseven->TITULAR    := xtit
carseven->GARANTE    := xgar
carseven->MODO       := xmodo
carseven->MORA       := xmora
/*
//cargo carta de mora
   do case
   case xmodo=="C "
      mae_cred->(cmpreturn(carseven->(codop+str(nrocred)),,3,.f.))
      Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.))
      mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
      Cartas->(ndbAppend())
      Replace Cartas->nroCred  with mae_cred->nroCred
      Replace Cartas->codop    with mae_cred->codop
      Replace Cartas->mora     with carseven->Mora
      Replace Cartas->saldocta with 0
      Replace Cartas->fecha    with myDate()
      Replace Cartas->numCarta with carseven->numcarta
      Replace Cartas->nmds     with mae_cli->nomandardo
      Replace Cartas->nmts     with mae_cli->nomandartr
      Cartas->(ndbunlock())
      mae_cred->(nRLock())
      Replace mae_cred->Gastos with mae_cred->Gastos+(mae_oper->impCarta)
      mae_cred->(ndbunlock())
   case xmodo=="GC"
      mae_cred->(cmpreturn(carseven->(codop+str(nrocred)),,3,.f.))
      Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.))
      mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))
      Cartas->(ndbAppend())
      Replace Cartas->nroCred  with mae_cred->nroCred
      Replace Cartas->codop    with mae_cred->codop
      Replace Cartas->mora     with carseven->Mora
      Replace Cartas->saldocta with 0
      Replace Cartas->fecha    with myDate()
      Replace Cartas->numCarta with carseven->numcarta
      Replace Cartas->nmdg     with mae_cli->nomandardo
      Replace Cartas->nmtg     with mae_cli->nomandartr
      Replace Cartas->garante  with mae_cred->codgara
      Cartas->(ndbunlock())
      mae_cred->(nRLock())
      Replace mae_cred->Gastos with mae_cred->Gastos+(mae_oper->impCarta)
      mae_cred->(ndbunlock())
   case xmodo=="T "
      mae_cli->(cmpreturn(carseven->titular,,1,.f.))
      tarjetas->(cmpreturn(carseven->titular,,1,.f.))
      CarBlue->(ndbAppend())
      Replace CarBlue->titular with carseven->titular
      Replace CarBlue->mora    with carseven->mora
      Replace CarBlue->fecha   with myDate()
      Replace CarBlue->nrocarta with carseven->numcarta
      Replace CarBlue->nmds     with mae_cli->nomandardo
      Replace CarBlue->nmts     with mae_cli->nomandartr
      CarBlue->(ndbunlock())
      CarBlue->(dbCommit())
      liquida->(ordSetFocus(2))
      liquida->(cmpReturn(str(tarjetas->titular+1,8),,2,.t.))
      liquida->(dbSkip(-1))
      if liquida->(!bof() .and. titular==carseven->titular)
         liquida->(nRLock())
         replace liquida->Cartas with liquida->Cartas+1
         liquida->(ndbunlock())
         liquida->(dbCommit())
         cta_Tarj->(ndbAppend())
         replace cta_Tarj->USERID  with n_UserId()
         replace cta_Tarj->TITULAR with tarjetas->titular
         replace cta_Tarj->DNI     with tarjetas->titular
         replace cta_Tarj->NTARJ   with tarjetas->nTarj
         replace cta_Tarj->FECALT  with myDate()
         replace cta_Tarj->FECMOV  with myDate()
         replace cta_Tarj->CODINT  with 8
         replace cta_Tarj->DEBE    with Param->CartaTarj
         replace cta_Tarj->HABER   with 0
         replace cta_Tarj->NROLIQ  with Liquida->nroLiq
         imputarj->(ndbappend())
         imputarj->titular := tarjetas->titular
         imputarj->ntarj := tarjetas->ntarj
         imputarj->codint:= 8
         imputarj->fecha:= myDate()
         imputarj->Liq:= liquida->nroliq
         imputarj->venc:= myDate()
         imputarj->gastos:= Param->CartaTarj
         dbUnLockAll()
         dbCommitall()
      EndIf
      liquida->(ordSetFocus(1))
   case xmodo=="GT"
      mae_cli->(cmpreturn(carseven->garante,,1,.f.))
      tarjetas->(cmpreturn(carseven->titular,,1,.f.))
      CarBlue->(ndbAppend())
      Replace CarBlue->titular with carseven->titular
      Replace CarBlue->mora    with carseven->mora
      Replace CarBlue->fecha   with myDate()
      Replace CarBlue->nrocarta with carseven->numcarta
      Replace CarBlue->nmdg     with mae_cli->nomandardo
      Replace CarBlue->nmtg     with mae_cli->nomandartr
      Replace CarBlue->garante  with carseven->garante
      CarBlue->(ndbunlock())
      CarBlue->(dbCommit())
      liquida->(ordSetFocus(2))
      liquida->(cmpReturn(str(tarjetas->titular+1,8),,2,.t.))
      liquida->(dbSkip(-1))
      if liquida->(!bof() .and. titular==tarjetas->titular)
         liquida->(nRLock())
         replace liquida->Cartas with liquida->Cartas+1
         liquida->(ndbunlock())
         liquida->(dbCommit())
         cta_Tarj->(ndbAppend())
         replace cta_Tarj->USERID  with n_UserId()
         replace cta_Tarj->TITULAR with tarjetas->titular
         replace cta_Tarj->DNI     with tarjetas->titular
         replace cta_Tarj->NTARJ   with tarjetas->nTarj
         replace cta_Tarj->FECALT  with myDate()
         replace cta_Tarj->FECMOV  with myDate()
         replace cta_Tarj->CODINT  with 8
         replace cta_Tarj->DEBE    with Param->CartaTarj
         replace cta_Tarj->HABER   with 0
         replace cta_Tarj->NROLIQ  with Liquida->nroLiq
         imputarj->(ndbappend())
         imputarj->titular := tarjetas->titular
         imputarj->ntarj := tarjetas->ntarj
         imputarj->codint:= 8
         imputarj->fecha:= myDate()
         imputarj->Liq:= liquida->nroliq
         imputarj->venc:= myDate()
         imputarj->gastos:= Param->CartaTarj
         dbUnLockAll()
         dbCommitall()
      EndIf
      liquida->(ordSetFocus(1))
   endcase
//fin cargo carta de mora
*/
Return

Procedure AnuCarta()
select cs
go Top
while !Eof()
   xnumcarta:= cs->NUMCARTA
   xFec:= cs->FECHA
   xcod:= cs->CODOP
   xcre:= cs->NROCRED
   xtit:= cs->TITULAR
   xgar := cs->GARANTE
   xmodo:= cs->MODO
   xmora:= cs->MORA
   do case
   case xmodo=="C "
      mae_cred->(cmpreturn(cs->(codop+str(nrocred)),,3,.f.))
      Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.))
      mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
      if mae_cred->gastos<0
         mae_cred->(nrlock())
         mae_cred->gastos:= 0
      endif
   case xmodo=="GC"
      mae_cred->(cmpreturn(cs->(codop+str(nrocred)),,3,.f.))
      Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.))
      mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))
      if mae_cred->gastos<0
         mae_cred->(nrlock())
         mae_cred->gastos:= 0
      endif
   case xmodo=="T "
      mae_cli->(cmpreturn(cs->titular,,1,.f.))
      tarjetas->(cmpreturn(cs->titular,,1,.f.))
      liquida->(ordSetFocus(2))
      liquida->(cmpReturn(str(tarjetas->titular+1,8),,2,.t.))
      liquida->(dbSkip(-1))
      if liquida->(!bof() .and. titular==cs->titular)
         if liquida->cartas<0
            error("error")
         endif
      EndIf
      liquida->(ordSetFocus(1))
   case xmodo=="GT"
      mae_cli->(cmpreturn(cs->garante,,1,.f.))
      tarjetas->(cmpreturn(cs->titular,,1,.f.))
      liquida->(ordSetFocus(2))
      liquida->(cmpReturn(str(tarjetas->titular+1,8),,2,.t.))
      liquida->(dbSkip(-1))
      if liquida->(!bof() .and. titular==tarjetas->titular)
         if liquida->cartas<0
            error("error")
         endif
      EndIf
      liquida->(ordSetFocus(1))
   endcase
   select cs
   dbSkip()
enddo
Return
