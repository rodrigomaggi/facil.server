#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"
#include "button.ch"   // Menu definitions


Procedure teleprom()
local xid
local xdni
local xdispmens:= 0
local xdisptotal:= 0

NOPROPIO  := "NF"

Carred(.f.)
cls
Select teleprom
dbsetorder(2) //id
dbgobottom()
xid:= id+1
xr:= row()
xc:= col()
While .t.
   ninkey(.2)
   ol_yield()
   select teleprom
   dbsetorder(2) //id
   dbGotop()
   if id==0
      //es un nuevo cliente
      nrlock()
      teleprom->id:= xid
      teleprom->fecha:= date()
      teleprom->hora:= time()
      xdni:= val(substr(ntarj,5,8))

      if xr>25
         cls
      endif
      setpos(xr,xc)

      ? date(),time(),ntarj,comercio

      xr:= row()+1
      xc:= col()

      __tarj:= substr(ntarj,1,2)+"-"+substr(ntarj,3,2)+"-"+substr(ntarj,5,8)+"-"+substr(ntarj,13,2)+"  "

      if tarjetas->(cmpreturn(__tarj,,3,.f.))

         if tarjetas->venc<date()
            //tarjeta vencida
            teleprom->enbole:= "V"
            teleprom->error:= "TARJETA VENCIDA"
            teleprom->nroerror:= 10
            teleprom->limcre:= 0
            teleprom->limcom:= 0
         else
            xcod:= ""
            enb:= .f.
            xdispmens:= 0
            xdisptotal:= 0
            xerror:= chkboletin(xdni,tarjetas->titular,tarjetas->ntarj,@xcod,@enb,@xdispmens,@xdisptotal)
            select teleprom
            teleprom->enbole:= if(enb,"S","N")
            teleprom->error:= xcod
            teleprom->nroerror:= xerror
            teleprom->limcre:= xdispmens
            teleprom->limcom:= xdisptotal
         endif

      else

         teleprom->error:= "CLIENTE NO ENCONTRADO"

      endif
      teleprom->visto:= "V"
      ?? teleprom->error
      rtatp->(dbSetOrder(1))
      if rtatp->(dbSeek(teleprom->ntarj,.f.))
         rtatp->(nrlock())
      else
         rtatp->(ndbappend())
         rtatp->ntarj:= teleprom->ntarj
      endi
      rtatp->id:= teleprom->id
      rtatp->comercio:= teleprom->comercio
      rtatp->limcre:= teleprom->limcre
      rtatp->limcom:= teleprom->limcom
      rtatp->error:= teleprom->error
      rtatp->nroerror:= teleprom->nroerror
      rtatp->enbole:= teleprom->enbole
      rtatp->fecha:= teleprom->fecha
      rtatp->hora:= teleprom->hora
      rtatp->visto:= teleprom->visto
      rtatp->errorplan:= "N"
      rtatp->(dbunlock())
      rtatp->(dbcommit())
      teleprom->(dbunlock())
      teleprom->(dbcommit())
      xid++
   endif
   //aca controlo si hay es valido el plan para el comercio
   select rtatp
   rtatp->(dbSetOrder(2))
   while .t.
      dbgotop()
      if empty(errorplan)
         //verifico si el plan esta ok
         //con el comercio con los limites y con la cantidad de cuotas
         xdni:= val(substr(ntarj,5,8))
         tarjetas->(cmpreturn(xdni,,1,.f.))
         xerror:= " "
         numautor:= 0
         if importe > limcom
            xerror:= "E"
         else
            if round(importe / cuotas,2) > limcre
               xerror:= "M"
            endif
         endif
         if empty(xerror)
            //veo las cuotas en el plan de comercio
            dcuotas:= cuotas
            comerc:= val(comercio)
            if dcuotas>0
               if !ptgral(COMERC,DCUOTAS)
                  xerror:= "C"
               else
                  xerror:= "O"
                  //si esta todo ok
                  //doy la autorizacion
                  numautor:= ActRecurso(3) // tomo numerador de autorizaciones de cupones
                  auto_cup->(ndbAppend())
                  replace auto_cup->USERID    with "TELEPROM"
                  replace auto_cup->NAUTOR    with numautor
                  replace auto_cup->CODIGO    with tarjetas->titular
                  replace auto_cup->FECHA     with date()
                  replace auto_cup->HORA      with TToN(Time())
                  replace auto_cup->COMERCIO  with COMERC
                  replace auto_cup->CUOTAS    with DCUOTAS
                  replace auto_cup->IMPCUOTA  with rtatp->(round(importe / cuotas,2))
                  replace auto_cup->TOTAL     with rtatp->importe
                  replace auto_cup->MONTOBASE with rtatp->importe
                  replace auto_cup->nTarj     with tarjetas->NTarj
                  replace auto_cup->MONEDA    with "P"
                  auto_cup->(ndbunlock())
                  auto_cup->(dbCommit())
               endif
            else
               xerror:= "C"
            endif
            setpos(xr,xc)
            ? date(),time(),ntarj,comercio,xerror,numautor,importe,cuotas
            xr:= row()+1
            xc:= col()
         endif
         nrlock()
         rtatp->errorplan:= xerror
         rtatp->numauto:= numautor
         dbunlock()
         dbcommit()
      else
         exit
      endif
      work()
   enddo
   rtatp->(dbSetOrder(1))
   work()
   if file("f:\senres")
      cls
      dbunlockall()
      dbcommitall()
      close data
      use rtatp index rtatp1,rtatp2 exclusive new
      zap
      close data
      while file("f:\senres")
         @ 1,1 Say "Esperando que termine el respaldo"
         work()
      enddo
      cls
      xr:= row()
      xc:= col()
   endif
enddo

Return

Function ptgral(dcomercio,dcuotas)
   local xok
   local rta
   xok:= .f.
   rta:= .f.
   if planTarj->(cmpReturn(Str(DCOMERCIO,5)+Str(DCUOTAS,2),,1,.f.))
      while plantarj->(!eof() .and. comercio==dcomercio .and. cuotas==dcuotas)
         if plantarj->Habilitado
            xok:= .t.
         endif
         plantarj->(dbSkip())
      enddo
      if xok
         rta:= .t.
      endif
   endif
   if !xok
      if planGral->(cmpReturn(Str(DCUOTAS,2),,1,.f.))
         while planGral->(!eof() .and. cuotas==dcuotas)
            if planGral->Habilitado
               rta:= .t.
            endif
            plangral->(dbSkip())
         enddo
      endif
   endif
   return rta

*************************************************
Function chkboletin(xdni,xtitular,xntarj,xcod,enboletin,xdispmens,xdisptotal)
local i,lgar:= {},lcom:= 0,lcre:= 0
local esjub
local rta:= 0
cierres->(dbsetorder(2))
cierres->(dbseek(fstday(date()),.t.)) //aca 30/03/04
xdiacierre:= day(cierres->feccierre)
cierres->(dbsetorder(1))
if day(date())<=xdiacierre
   xper:= GetCAct()
   jxxfec2:= cierres->feccierre
   jxxfec:= Atod({1,cierres->mes,cierres->ano})
   cierres->(dbSkip(-1))
   jxfec2:= cierres->feccierre
   jxfec:= Atod({1,cierres->mes,cierres->ano})
   jxxfec1:= cierres->feccierre+1
   cierres->(dbSkip(-1))
   jxfec1:= cierres->feccierre+1
endif
xper:= GetCAct()
if day(date())<=10
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})
   cierres->(dbSkip(-1))
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   xxfec1:= cierres->feccierre+1
   cierres->(dbSkip(-1))
   xfec1:= cierres->feccierre+1
endif
if day(date())>10 .and. day(date())<=xdiacierre
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   cierres->(dbSkip(-1))
   xxfec1:= cierres->feccierre+1
   xfec1:= cierres->feccierre+1
endif
if day(date())>xdiacierre
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})
   cierres->(dbSkip(-1))
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   xxfec1:= cierres->feccierre+1
   cierres->(dbSkip(-1))
   xfec1:= cierres->feccierre+1
endif
enboletin:= boletin->(cmpreturn(xntarj,,1,.f.))
if enboletin
   xcod+= "EN BOLETIN"
   return 1
endif
if verJub(xtitular)
   esjub:= .t.
   if !jverpagos(xtitular)
      xcod+= "PAGOS "+str(xtitular,8)
      return 2
   endif
else
   esjub:= .f.
endif
lgar:= listagar(xdni,@lcom,@lcre)
aDisponible:= CredDispo(xtitular)
xdispmens:= aDisponible[1]+50
xdisptotal:= aDisponible[2]
if aDisponible[1]<0 .or. aDisponible[2]<0
   xcod+= "EXCESO "
   return 3
endif
for i:= 1 to len(lgar)
   if verlegal(lgar[i],xtitular)
      xcod+= "LEGAL "+str(lgar[i],8)
      return 4
   endif
   if !esjub
      if !verpagos(lgar[i])
         xcod+= "PAGOS "+str(lgar[i],8)
         return 5
      endif
   endif
   if vercred(lgar[i])
      xcod+= "CREDITO "+str(lgar[i],8)
      return 6
   endif
   /*
   if verseven(lgar[i])
      xcod+= "SEVEN "+str(lgar[i],8)
      return 7
   endif
   */
endfor
Return 0

Function verCred(xDni)
local lcred,crta1,crta2
local rta:= .f.
local creditoactivo:= .f.
local creditolegcan:= .f.
local fultop1:= ctod('')
local fultop2:= ctod('')
local fultop3:= ctod('')
local fultop4:= ctod('')
local fuc:= ctod('')
local actacanc:= ctod("")
local ultcred:= ctod("")
cupones->(dbSetOrder(1))
if cupones->(dbSeek(str(xdni,8),.f.,.t.))
   fuc:= cupones->fecalt
endif
//ver creditos
lcred:= ""
crta1:= mae_Cred->(cmpReturn(xDni,,1,.f.))
// me fijo por garante
crta2:= mae_Cred->(cmpReturn(xDni,,2,.f.))
if crta1 .or. crta2
   //existen credito personales
   if crta1
      mae_Cred->(cmpReturn(xDni,,1,.f.))
      mae_cred->(ordSetFocus(1))
      While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
         if mae_cred->propio$"S "
            if ultcred<mae_cred->fecalta
               ultcred:= mae_cred->fecalta
            endif
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if !empty(caj_cred->cancela)
                  if caj_cred->abogado==4 .or. caj_cred->abogado==5 .or. caj_cred->abogado==0
                     //cancelado en abogado
                     creditolegcan:= .t.
                     if fultop1<caj_cred->cancela
                        fultop1:= caj_cred->cancela
                     endif
                     //ver acta
                     if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        actacanc:= mae_cred->fecalta
                     endif
                  else
                     rta:= .t.
                     exit
                  endif
               else
                  //sin cancelar
                  rta:= .t.
                  exit
               endif
            else
               //voy guardando la fecha del ultimo credito
               //otorgado que no esta en legales
               if fultop2<mae_cred->fecalta
                  fultop2:= mae_cred->fecalta
               endif
               if mae_cred->cuotAdeu>0
                  if GetMora() > 0
                     rta:= .t.
                     exit
                  else
                     creditoactivo:= .t.
                     //ver acta
                     if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        if cardolar->deuda>0
                           //acta firmada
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
                              if xsalcta>0 .and. xvto<=date()-30
                                 if empty(xpvto)
                                    xpvto:= xvto
                                 endif
                                 xsaldovenc+= xsalcta
                              endif
                              xvto:= incmonth(xvto,1)
                           EndFor
                           if !empty(xpvto)
                              //acta vencida
                              rta:= .t.
                              exit
                           endif
                        else
                           //acta sin firmar
                           rta:= .t.
                           exit
                        endif
                     endif
                  endif
               else
                  //ver acta
                  if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                     if cardolar->deuda>0
                        //acta firmada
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
                           if xsalcta>0 .and. xvto<=date()-30
                              if empty(xpvto)
                                 xpvto:= xvto
                              endif
                              xsaldovenc+= xsalcta
                           endif
                           xvto:= incmonth(xvto,1)
                        EndFor
                        if !empty(xpvto)
                           //acta vencida
                           rta:= .t.
                           exit
                        endif
                     else
                        //acta sin firmar
                        rta:= .t.
                        exit
                     endif
                  endif
               endif
            endif
         endif
         mae_Cred->(dbSkip())
      EndDo
      if rta
         return .t.
      endif
   endif
   if crta2
      mae_Cred->(cmpReturn(xDni,,2,.f.))
      mae_cred->(ordSetFocus(2))
      While mae_cred->(!Eof()) .and. mae_Cred->codGara==xDni
         if mae_cred->propio$"S "
            if ultcred<mae_cred->fecalta
               ultcred:= mae_cred->fecalta
            endif
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if !empty(caj_cred->cancela)
                  //credito cancelado
                  if caj_cred->abogado==4 .or. caj_cred->abogado==5 .or. caj_cred->abogado==0
                     //cancelado en abogado
                     creditolegcan:= .t.
                     if fultop3<caj_cred->cancela
                        fultop3:= caj_cred->cancela
                     endif
                     //ver acta
                     if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        actacanc:= mae_cred->fecalta
                     endif
                  else
                     rta:= .t.
                     exit
                  endif
               else
                  //sin cancelar
                  rta:= .t.
                  exit
               endif
            else
               //ultimo credito que no esta en legales
               if fultop4<mae_cred->fecalta
                  fultop4:= mae_cred->fecalta
               endif
               if mae_cred->cuotAdeu>0
                  if GetMora() > 0
                     rta:= .t.
                     exit
                  else
                     creditoactivo:= .t.
                     //ver acta
                     if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        if cardolar->deuda>0
                           //acta firmada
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
                              if xsalcta>0 .and. xvto<=date()-30
                                 if empty(xpvto)
                                    xpvto:= xvto
                                 endif
                                 xsaldovenc+= xsalcta
                              endif
                              xvto:= incmonth(xvto,1)
                           EndFor
                           if !empty(xpvto)
                              //acta vencida
                              rta:= .t.
                              exit
                           endif
                        else
                           //acta sin firmar
                           rta:= .t.
                           exit
                        endif
                     endif
                  endif
               else
                  //ver acta
                  if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                     if cardolar->deuda>0
                        //acta firmada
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
                           if xsalcta>0 .and. xvto<=date()-30
                              if empty(xpvto)
                                 xpvto:= xvto
                              endif
                              xsaldovenc+= xsalcta
                           endif
                           xvto:= incmonth(xvto,1)
                        EndFor
                        if !empty(xpvto)
                           //acta vencida
                           rta:= .t.
                           exit
                        endif
                     else
                        //acta sin firmar
                        rta:= .t.
                        exit
                     endif
                  endif
               endif
            endif
         endif
         mae_Cred->(dbSkip())
      EndDo
   endif
endif
if !rta
   if creditolegcan //tiene credito en abogado 4 cancelado
      if !creditoactivo //(no tiene credito activo (sin mora))
         if !empty(max(max(fultop2,fultop4),fuc))
            if max(fultop1,fultop3) >= max(max(fultop2,fultop4),fuc)
               //si la cancelacion fue posterior o igual a la fecha del
               //ultimo credito otorgado
               rta:= .t. //no dar baja
               //ojo si el ultimo credito fue con acta de cancelacion
               if !empty(actacanc) .and. ultcred==actacanc
                  rta:= .f. // dar baja
               endif
            else
               //dar baja
               rta:= .f.
            endif
         else
            rta:= .t.  //no dar baja
         endif
      else
         //dar baja
         rta:= .f.
      endif
   else
      //dar baja
      rta:= .f.
   endif
endif
Return rta

Function verJub(xDni)
local ultcred:= 0
local credjub:= .f.
//ver creditos
if day(date())<=21
   if mae_Cred->(cmpReturn(xDni,,1,.f.))
      mae_cred->(ordSetFocus(1))
      While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
         if mae_cred->propio$"S "
            if mae_cred->(recno()) > ultcred
               ultcred:= mae_cred->(recno())
               credjub:= .f.
               if mae_cred->codop=="V  "
                  if !en_ajc(mae_cred->codop,mae_cred->nrocred)
                     if mae_cred->cuotAdeu>0
                        //no esta cancelado
                        if mae_cred->cuotAdeu < mae_cred->cuotas
                           //ya pago alguna cuota.
                           if GetMora() == 0
                              //y esta en mora 0
                              credjub:= .t.
                           endif
                        endif
                     else
                        //esta cancelado y no paso a legales
                        credjub:= .t.
                     endif
                  endif
               endif
            endif
         endif
         mae_Cred->(dbSkip())
      EndDo
   endif
endif
Return credjub

Function verlegal(xdni,xtitular)
local rta := caj_tarj->(dbSeek(xdni,.f.))
return rta

/*
Function verseven(xDni)
local mdni,xsexo,rta:= .f.,xx:= 0
mDni:= rdni(xDni,@xsexo)

cantseven:= iSeven(val(mdni),xsexo,,.f.,,,.t.)
if cantseven[1]<0
   rta:= .f.
else
   if cantseven[1]+cantseven[2]>0
      rta:= .t.
   endif
endif
Return rta
*/


Function verPagos(xdni)
local rta
rta:= verPag(xdni,xxfec,xxfec1,xxfec2)
if !rta
   rta:= verPag(xdni,xfec,xfec1,xfec2)
endif
Return rta

Function jverPagos(xdni)
local rta
rta:= verPag(xdni,jxxfec,jxxfec1,jxxfec2)
if !rta
   rta:= verPag(xdni,jxfec,jxfec1,jxfec2)
endif
Return rta


//verifica si la persona abono la mitad del saldo
Function verPag(xdni,xfec,xfec1,xfec2)
local rta:= .t.,totpago:= 0
liquida->(dbSetOrder(2))
if liquida->(dbSeek(str(xdni,8)+str(year(xfec),4)+str(month(xfec),2),.f.))
   if liquida->SALD_ACT+liquida->DSALD_ACT > 10
      cta_tarj->(dbSetOrder(1))
      cta_tarj->(dbSeek(str(xdni,8)+dtos(xfec1),.t.))
      While cta_tarj->(!Eof() .and. titular==xdni .and. fecmov<=xfec2)
         if cta_Tarj->codint==2 .or. cta_Tarj->codint==10 .or. cta_Tarj->codint==13
            totpago+= cta_Tarj->(haber-debe)
         endif
         cta_tarj->(dbSkip())
      EndDo
      if round(liquida->((SALD_ACT+DSALD_ACT)/2) - totpago,2) > 0
         rta:= .f.
      endif
   endif
endif
Return Rta

Function verExceso(xdni,lcom,lcre)
local rta:= .f.,xsaldo:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
cta_tarj->(dbSetOrder(1))
cta_tarj->(dbSeek(str(xdni,8),.f.))
while cta_tarj->(!eof() .and. titular==xdni)
   xsaldo+= cta_tarj->(debe-haber)
   cta_tarj->(dbSkip())
EndDo
if auto_cup->(cmpReturn(xdni,,2,.f.,,btarj))
   auto_cup->(ordSetFocus(2))
   while auto_cup->(!eof() .and. codigo==xdni)
      if !auto_cup->anulado .and. empty(auto_cup->nrocupon) .and. auto_cup->fecha>=date()-30 ;
         .and. auto_cup->(Eval(btarj))
         xsaldo+= auto_cup->total
      endif
      auto_cup->(dbSkip())
   endDo
endif
if xsaldo > max(lcre,lcom)
   rta:= .t.
endif
Return Rta

Function listagar(xdni,lcom,lcre)
local lgar:= {xdni}
local tr:= tarjetas->(recno())
local or:= tarjetas->(indexord())
local xtitu,pos
lcom:= 0
lcre:= 0
tarjetas->(dbSetOrder(1))
tarjetas->(dbSeek(xdni,.f.))
if tarjetas->titular==tarjetas->dni
   //soy un titular
   //y mis garantes son la lista de adicionales
   lcom:= tarjetas->limcom
   lcre:= tarjetas->limcre
   xtitu:= xdni
   tarjetas->(dbSetOrder(2))
   tarjetas->(dbSeek(xtitu,.f.))
   while tarjetas->(!Eof() .and. titular==xtitu)
      if tarjetas->dni <> 0
         pos:= aScan(lgar,tarjetas->dni)
         if pos==0
            aAdd(lgar,tarjetas->dni)
         endif
      endif
      if tarjetas->garante <> 0
         pos:= aScan(lgar,tarjetas->garante)
         if pos==0
            aAdd(lgar,tarjetas->garante)
         endif
      endif
      tarjetas->(dbSkip())
   endDo
else
   //soy un garante o adicional de ..
   if tarjetas->titular <> 0
      pos:= aScan(lgar,tarjetas->titular)
      if pos==0
         aAdd(lgar,tarjetas->titular)
      endif
   endif
   if tarjetas->garante <> 0
      pos:= aScan(lgar,tarjetas->garante)
      if pos==0
         aAdd(lgar,tarjetas->garante)
      endif
   endif
   tarjetas->(cmpreturn(tarjetas->titular,,1,.f.))
   lcom:= tarjetas->limcom
   lcre:= tarjetas->limcre
endif
tarjetas->(dbSetOrder(or))
tarjetas->(dbGoto(tr))
Return lgar

************************************
Function GetCAct()
Local rta:= {}
Cierres->(dBSetOrderTo(1))
Cierres->(dBGoBottom())
While cierres->(!Bof() .and. !cierres->cerrado)
   Cierres->(dBSkip(-1))
EndDo
if cierres->(!Bof())
   Cierres->(dBSkip())
Else
   Cierres->(DBGoTop())
endif
rta:= {cierres->ano,cierres->mes}
Return rta

************************************
Function GetCAnt()
Local rta:= {}
Cierres->(dBSetOrderTo(1))
Cierres->(dBGoBottom())
While cierres->(!Bof() .and. !cierres->cerrado)
   Cierres->(dBSkip(-1))
EndDo
if cierres->(!Bof())
   rta:= {cierres->ano,cierres->mes}
Else
   Cierres->(DBGoTop())
endif
Return rta

Function en_AJC(cod,cre)
Return CAJ_Cred->(cmpReturn(COD+STR(CRE,10),,1,.f.))

******************
Function GetMora(f)
local rta:= 0
if mae_cred->propio$NOPROPIO
   ifnil(@f,FecIniAct)
else
   ifnil(@f,date())
endif
if CuotaAdeu(mae_Cred->Cuotas) .and. VencimCuot(PrimCuotAdeu())<f
   rta:= (year(f)-year(VencimCuot(PrimCuotAdeu())))*12+(month(f)-month(VencimCuot(PrimCuotAdeu())))
   if day(VencimCuot(1))<day(f)
      rta++
   endif
endif
Return int(rta)

****************
Function PrimCuotAdeu()
Return int(Mae_Cred->(cuotas-cuotAdeu+1))

****************
Function CuotaAdeu(x)
Return PrimCuotAdeu()<=x

****************
Function nCalcCred(x,f)
* calcula el saldo de las cuotas a la fecha del dia
* con recargos a la fecha del dia f, si f es empty calcula saldo total
local rta:= {0,0,0,0}
local btarj:= {|| !PROPIO$NOPROPIO }
if Mae_cred->(cmpReturn(x,,1,.f.,,btarj))
   mae_cred->(ordSetFocus(1))
   while mae_cred->(!eof() .and. codsolic==x)
      if mae_cred->(Eval(btarj))
         mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
         if Empty(mae_cred->cancelado)
            for i:= 1 to mae_Cred->cuotas
               xvto:= vencimCuot(i)
               if xvto<date() .or. fstDay(xvto)==f
                  punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                  saldoCuot:= SaldoCuota(I)
                  rta[1]+= Round(SaldoCuot*(1+punitAux),2)
                  rta[3]+= Round(SaldoCuot*(1+punitAux),2)
               else
                  rta[3]+= SaldoCuota(I)
               endif
            endFor
         endif
      endif
      mae_cred->(dbskip())
   enddo
endif
if Mae_cred->(cmpReturn(x,,2,.f.,,btarj))
   mae_cred->(ordSetFocus(2))
   while mae_cred->(!eof() .and. codgara==x)
      if mae_cred->(Eval(btarj))
         if Empty(mae_cred->cancelado)
            if mae_Cred->codsolic!=x //para los casos en que el garante es el solic.
               mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
               for i:= 1 to mae_Cred->cuotas
                  xvto:= vencimCuot(i)
                  if xvto<date() .or. fstDay(xvto)==f
                     punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                     saldoCuot:= SaldoCuota(I)
                     rta[2]+= Round(SaldoCuot*(1+punitAux),2)
                     rta[4]+= Round(SaldoCuot*(1+punitAux),2)
                  else
                     rta[4]+= SaldoCuota(I)
                  endif
               endFor
            endif
         endif
      endif
      mae_cred->(dbskip())
   enddo
   mae_cred->(ordSetFocus(1))
endif
return rta

******************
Function Punitorios(x,t,fj)
if !Empty(mae_Cred->cancelado)
   return 0
endif
Return diasPunit(x)*t

******************
Function DiasPunit(x,_codop)
// nota esta forma de calcular los dias de atrazo es una politica de la empresa
local fecUlt,fecven
local f
if mae_cred->propio$NOPROPIO
   f:= feciniact
else
   f:= date()
endif
if _codop==nil
   _codop:= mae_oper->CODOP
endif
if CuotaAdeu(x) .and. VencimCuot(x)<f
   fecult:=UltPago(x)
   fecven:= VencimCuot(x)
   if fecult<fecven
      mae_oper->(cmpreturn(_codop,,1,.f.))
      fecult:= fstDay(fecven)
      if fecult==fstDay(f) .or. alltrim(_codop)$'^J^K^' .or. mae_oper->diavenc2==17
         fecult:= fecult+mae_oper->diavenc2 // el dia 7 del mes en curso
      endif
      Return f-fecult+1
   else
      Return f-fecult
   endif
endif
return 0

****************
Function VencimCuot(x)
//local rta:= incmonth(fstday(Mae_Cred->fecvto)+9,x-1) //siempre se saca sobre el dia 10
local rta:= incmonth(Mae_Cred->fecvto,x-1)
if mae_cred->codop=="PP " .or. mae_cred->codop=="PPS" .or. mae_cred->codop=="PPC"
   //para que no lo afecten los cambios de vencimientos
   return rta
endif
if vtocred->(cmpreturn(date(),,2,.f.))
   if rta==vtocred->vtocred
      rta:= vtocred->nuevto
   endif
endif
Return rta

******************
Function SaldoCuota(x,f,r,inc)
local xdebe:= 0
local xhaber:= 0
local xsen:= .f.
if !empty(mae_cred->cancelado)
   return 0
endif
if r==nil
   r:= replicate("z",14) // para que tome todos los recibos
   inc:= .t.
endif
if inc==nil
   inc:= .f.
endif
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->codop+str(mae_cred->nrocred)+Str(x,2),.f.))
While cta_cte->(!eof()) .and. cta_cte->codop+str(cta_cte->nrocred)==mae_cred->codop+str(mae_cred->nrocred) .and. cta_cte->cuota==x
   if f==nil .or. cta_cte->fecmov<=f
      if cta_cte->recibo==r
         if !inc
            exit
         endif
         xsen:= .t.
      else
         if xsen
            exit
         endif
      endif
      xdebe+=  cta_cte->debe
      xhaber+= cta_cte->haber
   endif
   cta_cte->(dbSkip())
EndDo
Return Round(Mae_cred->impCuota+(xDebe-xHaber),2)

******************
Function UltPago(x)
local fecult:=ctod('')
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->codop+str(mae_cred->nrocred)+Str(x,2),.f.))
While cta_cte->(!eof()) .and. cta_cte->codop+str(cta_cte->nrocred)==mae_cred->codop+str(mae_cred->nrocred) .and. cta_cte->cuota==x
   if fecult<cta_cte->fecmov
      fecult:= cta_Cte->fecmov
   endif
   cta_cte->(dbSkip())
EndDo
Return fecult

*********************
Function ActRecurso(x)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta
