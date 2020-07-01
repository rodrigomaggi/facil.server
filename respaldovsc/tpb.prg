#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"

Procedure Main(xxd)

NOPROPIO  := "NF"
carred(.f.)
_tem:= param->tem //2.5 
_rr:= 10
_cc:= 1
_p:= nil

auxidni:= val(xxd)

plaser:= GetPRN("LASER")
prndef(plaser)

/*
cierres->(dbsetorder(2))
if cierres->(dbseek(date(),.f.))
   return
endif
cierres->(dbsetorder(1))
*/
cortado:= .f.
select param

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
startprn(,1)
nlpb:= 0 //actRecurso(58)
select boletin
set filter to ((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13) .and. imprime$" S"
dbgotop()
sele tarjetas
set order to 2
go top
setcomp(.t.)
h:= 1
? "TEST LISTADO DE POSIBLES BAJAS",str(auxidni,8)
? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
if dbseek(auxidni,.f.)
   ? "paso1"   
   xobs:= ""
   if (dni<>0 .and. titular<>0) .and. (posiblebaja(titular,dni,garante,ntarj,venc,@xobs))
      if nolistado(nlpb,dni,titular,ntarj,garante,alltrim(xobs))
         ? dni,titular,ntarj,garante,mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.)),xobs
         tarj_PB->(ndbAppend())
         tarj_PB->NroLst:= nlpb
         tarj_PB->Fecha:= Date()
         tarj_PB->dni:= dni
         tarj_PB->titular:= titular
         tarj_PB->ntarj:= ntarj
         tarj_PB->garante:= garante
         tarj_PB->observ := alltrim(xobs)
         tarj_PB->repet := 0
         tarj_PB->LstPA := 0
         tarj_PB->(dbunlock())
         tarj_PB->(dbcommit())
      endif
   endif
   //say(str(tarjetas->titular),maxrow(),1)
   select tarjetas
endif
setcomp(.f.)
eject
endprn(1,.f.)
Return


Function TituBole(h,forzado)
if forzado .or. prow()>60
   if prow()>60
      eject
      h++
   endif
   ? nNegrita("INFORME DE MODIFICACIONES AL BOLETIN PROTECTIVO")
   ? "Fecha:",nNegrita(dtoc(fec1)),"                         Hoja",Str(H,4)
   ? Replicate('-',80)
   SetComp(.t.)
   ? " Fecha    Hora Op.     Usuario        Fec.Ant. Fec.Nue. Mot.An. Mot.Nu. *Mot.An. *Mot.Nu. Operador"
   SetComp(.t.)
   ? Replicate('-',80)
endif
Return




function posiblebaja(xtitular,xdni,xgarante,xntarj,xvenc,xobs)
local rta:= .f.,i,lgar:= {},lcom:= 0,lcre:= 0
local xsen
? "paso 1.1",xntarj
if boletin->(cmpreturn(xntarj,,1,.f.))
   ? "paso 2"
   //la tarjeta esta en boletin
   xobs+= str(boletin->codigo)+" "+mot_bole->(cmpreturn(boletin->codigo,{|| alltrim(descrip) },1,.f.))+" - "
   if xvenc<fstday(date()-190)
      xobs+= "VENC-"
      rta:= .t.
      ? "paso 3"
   endif
   if .t. //boletin->(codigo>=1 .and. codigo<=3) .or. boletin->codigo==13
      //verificar seven (2 o mas lugares / o en fama)
      xsen:= .f.
      lgar:= listagar(xdni,@lcre,@lcom)
      if !verpagos(xtitular)
         ? "paso 4"
         xobs+= "ATRASO - "
         xsen:= .t.
      endif
      aDisponible:= CredDispo(xtitular)
      if aDisponible[1]<0 .or. aDisponible[2]<0
         ? "paso 5"
         xobs+= "EXCESO - "
         xsen:= .t.
      endif
      xvco:= getVencCont(xtitular)
      if !empty(xvco) .and. date()>xvco-30
         ? "paso 6"
         xobs+= "CONT-"
         xsen:= .t.
      endif
      for i:= 1 to len(lgar)
         ? lgar[i]
         if verlegal(lgar[i],xtitular)
	    ? "paso 7"
            xobs+= "LEGALES - "
            xsen:= .t.
         endif
         if vercred(lgar[i])
	    ? "paso 8"
            xobs+= "CREDITO - "
            xsen:= .t.
         endif
      endfor
      ? "paso 9"
      if !xsen
         ? "paso 10"
         error:= .f.
         if verseven(xTitular,@error)
            if error
	       ? "paso 11"
               xobs+= "ERROR SEVEN - "
            else
	       ? "paso 12"
               xobs+= "SEVEN - "
            endif
            xsen:= .t.
         endif
      endif
      if !xsen
         ? "paso 13"
         rta:= .t.
      endif
   endif
endif
Return rta

Function nolistado(_nlpb,_dni,_titular,_ntarj,_garante,_xobs)
local rta:= .t.
_xobs:= left(_xobs+space(30),30)
tarj_PB->(dbsetOrder(1))
if tarj_PB->(dbSeek(str(_titular,8)+str(_dni,8)+str(_garante,8)+_ntarj+_xobs,.f.))
   while tarj_PB->(!eof() .and. titular==_titular .and. dni==_dni .and. garante==_garante .and. ntarj==_ntarj .and. observ==_xobs)
      if tarj_PB->Fecha < date()-7
         if tarj_PB->LstPA == 0
            tarj_PB->(nrlock())
            tarj_PB->LstPA := -2
            tarj_PB->(dbunlock())
            tarj_PB->(dbcommit())
         endif
      else
         if tarj_PB->LstPA == 0
            rta:= .f.
            tarj_PB->(nrlock())
            tarj_PB->repet := tarj_PB->repet + 1
            tarj_PB->(dbunlock())
            tarj_PB->(dbcommit())
         endif
      endif
      tarj_PB->(dbSkip())
   enddo
endif
if rta
   //anular listado de altas
   if tarj_PA->(dbSeek(str(_titular,8)+str(_dni,8)+str(_garante,8)+_ntarj,.f.))
      while tarj_PA->(!eof() .and. titular==_titular .and. dni==_dni .and. garante==_garante .and. ntarj==_ntarj)
         if tarj_PA->LstPB == 0
            tarj_PA->(nrlock())
            tarj_PA->LstPB := _nlpb
            tarj_PA->(dbunlock())
            tarj_PA->(dbcommit())
         endif
         tarj_PA->(dbSkip())
      enddo
   endif
endif
Return rta

Function verlegal(xdni,xtitular)
local rta := caj_tarj->(dbSeek(xdni,.f.))
return rta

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

Function verseven(xDni,error)
local mDni,xSexo:= " ",rta:= .f.,xx:= 0
mDni:= rdni(xDni,@xsexo)
error:= .f.

cantseven:= iSeven(val(mdni),xsexo,,.t.,,,.t.)
if cantseven[1]<0 .or. (cantseven[1]+cantseven[2])-(cantseven[3]+cantseven[4])>0
   rta:= .t.
   if cantseven[1]<0
      error:= .t.
   endif
endif
Return rta


Function verPagos(xdni)
local rta
rta:= verPag(xdni,xxfec,xxfec1,xxfec2)
if !rta
   rta:= verPag(xdni,xfec,xfec1,xfec2)
endif
Return rta

//verifica si la persona abono la mitad del saldo
Function verPag(xdni,xfec,xfec1,xfec2)
local rta:= .t.,totpago:= 0
liquida->(dbSetOrder(2))
if liquida->(dbSeek(str(xdni,8)+str(year(xfec),4)+str(month(xfec),2),.f.))
   if liquida->(SALD_ACT+DSALD_ACT) > 0
      cta_tarj->(dbSetOrder(1))
      cta_tarj->(dbSeek(str(xdni,8)+dtos(xfec1),.t.))
      While cta_tarj->(!Eof() .and. titular==xdni .and. fecmov<=xfec2)
         if cta_Tarj->codint==2 .or. cta_Tarj->codint==10 .or. cta_tarj->codint==13 .or. cta_tarj->codint==12
            totpago+= cta_Tarj->(haber-debe)
         endif
         cta_tarj->(dbSkip())
      EndDo
      if round(liquida->((SALD_ACT+DSALD_ACT)*0.45) - totpago,2) > 0
         rta:= .f.
      endif
   endif
endif
Return Rta

Function verCred(xDni)
local lcred,crta1,crta2
local rta:= .f.
local creditoactivo:= .f.
local creditolegcan:= .f.
local fultop1:= ctod('')
local fultop2:= ctod('')
local fultop3:= ctod('')
local fultop4:= ctod('')
local fcanc:= ctod('')
local credant:= 0
local credact:= 0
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
                  //credito cancelado
                  if fcanc < caj_cred->cancela
                     fcanc := caj_cred->cancela
                     credant:= mae_cred->(recno())
                  endif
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
                     //ver si el credito fue una renovacion (credito cancelado el mismo dia en que se renueva el credito)
                     if mae_cred->fecalta == fcanc
                        //el credito nuevo debe tener mas de la mitad de las cuotas abonadas
                        if mae_cred->cuotAdeu > mae_cred->cuotas/2
                           //y el credito anterior tiene que haber estado en mora 4
                           credact:= mae_cred->(recno())
                           auxcta:= 0
                           mae_cred->(dbgoto(credant))
                           cta_cte->(dbsetorder(1))
                           if cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                              while cta_cte->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                                 if cta_cte->fecalt==fcanc
                                    auxcta:= cta_cte->cuota
                                    exit
                                 endif
                                 cta_cte->(dbSkip())
                              enddo
                              if auxcta > 0
                                 xvtocta:= incmonth(fstday(Mae_Cred->FecVto),auxcta)-1
                                    //fecha de 4 meses vencida
                                 if incmonth(xvtocta,3) < fcanc
                                    //entonces cancelo en mas de mora 4
                                    rta:= .t.
                                    exit
                                 endif
                              endif
                           endif
                           mae_cred->(dbgoto(credact))
                        endif
                     endif
                     //fin de ver si fue una renovacion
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
                     //credito cancelado
                     cta_cte->(dbsetorder(1))
                     if cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)+str(cuotas)),.f.,.t.))
                        if fcanc < cta_cte->fecalt
                           fcanc := cta_cte->fecalt
                           credant:= mae_cred->(recno())
                        endif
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

/* dejado de usar el 23/01/2003
Function verExceso(xdni,lcom,lcre)
local rta:= .f.,totcomp:= 0,mescomp:= 0
cup_item->(dbSetOrder(3))
if cup_item->(dbSeek(str(xdni,8)+str(year(xxfec),4)+str(month(xxfec),2),.f.))
   cupones->(dbSetOrder(2))
   while cup_item->(!Eof() .and. titular==xdni)
      cupones->(dbSeek(cup_item->nrocupon,.f.))
      if atod({1,cup_item->mes,cup_item->ano}) > xxfec
         totcomp+= cupones->impcuota
      endif
      cup_item->(dbSkip())
   enddo
endif
if liquida->(dbSeek(str(xdni,8)+str(year(xxfec),4)+str(month(xxfec),2),.f.))
   mescomp := liquida->(SALD_ACT+DSALD_ACT)
endif
cta_tarj->(dbSetOrder(1))
cta_tarj->(dbSeek(str(xdni,8)+dtos(xxfec1),.t.))
While cta_tarj->(!Eof() .and. titular==xdni .and. fecmov<=xxfec2)
   if cta_Tarj->codint<>1
      mescomp+= cta_Tarj->(debe-haber)
   endif
   cta_tarj->(dbSkip())
EndDo
if totcomp+mescomp > max(lcre,lcom) .or. mescomp > min(lcre,lcom)
   rta:= .t.
endif
Return Rta
*/

************************************
Function GetCAct()
Local rta:= {}
Cierres->(dBSetOrder(1))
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
Cierres->(dBSetOrder(1))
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

Function rdni(x,xsexo)
local rdni
rdni := val(mae_cli->(cmpreturn(x,{|| xsexo:=Sexo, DNI},1,.f.,.t.)))
if empty(rdni)
   rdni:= x
endif
if !xsexo$"MF"
   xsexo:= nil
endif
return strzero(rdni,8)

Function getVencCont(sdni)
local rta:= ctod('')
local v:= 0
perscont->(dbSetOrder(3)) //str(dni)+str(empresa)
if perscont->(dbSeek(str(sdni,8),.f.))
   while perscont->(!eof() .and. dni==sdni)
      xempre:= perscont->empresa
      while perscont->(!eof() .and. dni==sdni .and. empresa==xempre)
         v:= perscont->venc
         perscont->(dbskip())
      enddo
      if !empty(v)
         if rta>v
	    rta:= v // tomo el primer vencimiento de contratos
	 endif
      endif
   enddo
endif
Return rta

Function viegetVencCont(sdni)
local rta:= ctod('')
local anu:= 0
perscont->(dbSetOrder(1))
if perscont->(dbSeek(str(sdni,8),.f.))
   while perscont->(!eof() .and. dni==sdni .and. empty(venc))
      if perscont->(recno())>anu
         anu:= perscont->(recno())
      endif
      perscont->(dbskip())
   enddo
   while perscont->(!eof() .and. dni==sdni)
      if perscont->(recno())>anu
         rta:= perscont->venc
      endif
      perscont->(dbskip())
   enddo
endif
Return rta
