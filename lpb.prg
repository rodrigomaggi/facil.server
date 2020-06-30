#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"

Procedure Main( __dni )

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif


NOPROPIO  := "NF"
carred(.f.)
_tem:= param->tem //2.5 
_rr:= 10
_cc:= 1
_p:= nil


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
if __dni==nil
 if flpb<lpb
   //el ultimo listado no se termino correctamente
   //imprimir el listado y empezar otra ves de cero
   cortado:= .t.
   //? "Ultimo listado no termino correctamente"
   //? "Reimprimiendo el listado"

   select tarj_pb
   set order to 0
   dbgobottom()
   if fecha == param->lpb
      nlpb:= nrolst
      while !bof() .and. nrolst==nlpb
         dbskip(-1)
      enddo
      dbskip()

      startprn(.f.,1)
      setcomp(.t.)
      h:= 1
      ? "LISTADO DE POSIBLES BAJAS N§",Str(nlpb,6),"LISTADO CORTADO DEL DIA",param->lpb
      ? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
      ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
      while !Eof()
         if prow() > 60
            eject
            ? "LISTADO DE POSIBLES BAJAS N§",Str(nlpb,6),"LISTADO CORTADO DEL DIA",param->lpb
            ? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
            ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
         endif
         ? dni,titular,ntarj,garante,mae_cli->(cmpreturn(tarj_pb->dni,{|| nombre},1,.f.)),tarj_Pb->observ
         skip
      enddo
      setcomp(.f.)
      eject
      endprn(1,.f.)
      if param->lpb<date()
         param->(nrlock())
         param->flpb:= param->lpb
         param->(dbunlock())
         param->(dbCommit())
      endif
   endif
 endif
 select param
 if lpb<date() .or. cortado
    //mendesde("Procesando Posibles Bajas Boletin","Ultimo proceso: "+dtoc(param->lpb))
    nrlock()
    param->lpb:= date()
    dbunlock()
    dbCommit()
 else
    //? "Procesando ya realizado"
    //? "Ultimo proceso de P.Bajas: "+dtoc(param->lpb)
    return
 endif
if ctrlproc->(dbseek("LPB            ",.f.))
    ctrlproc->(nrlock())
    ctrlproc->fecha:= date()
    ctrlproc->hora:= time()
    ctrlproc->iniciado:= "S"
    ctrlproc->(dbunlock())
    ctrlproc->(dbcommit())
endif

endif 

cierres->(dbsetorder(2))
cierres->(dbseek(fstday(date()),.t.)) //aca 30/03/04
xdiacierre:= day(cierres->feccierre)
cierres->(dbskip(-1))
xdiavto:= day(cierres->fecvenc)
cierres->(dbskip(1))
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
if day(date())<=xdiavto
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})
   cierres->(dbSkip(-1))
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   xxfec1:= cierres->feccierre+1
   cierres->(dbSkip(-1))
   xfec1:= cierres->feccierre+1
endif
if day(date())>xdiavto .and. day(date())<=xdiacierre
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
if __dni<>nil
   startprn(,1)
   nlpb:= 0
else
   startprn(.f.,1)
   nlpb:= actRecurso(58)
endif
select boletin
if __dni<>nil
   set filter to __dni$ntarj .and. (((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13)) // .and. imprime$" S") 
   __showerror:= .t.   
else   
   set filter to ((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13) //.and. imprime$" S"
   __showerror:= .f.
endif   

if !file('log/lt'+substr(dtos(date()),3)+'.dbf')
   copy file ('logtarj.dbf') to ('log/lt'+substr(dtos(date()),3)+'.dbf')
endif
nuse('log/lt'+substr(dtos(date()),3),{},.t.,.t.,,"logtarj")


sele tarjetas
set order to 2
go top
if __dni<>nil
   dbseek(val(__dni),.f.)
endif
setcomp(.t.)
h:= 1
? "LISTADO DE POSIBLES BAJAS N§",Str(nlpb,6)
? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
while !Eof()
   xobs:= ""
   xbaja:= 0
   _noimprime:= .f.
   logtarj->(ndbappend())
   logtarj->AB:= "B"
   logtarj->nrolst := nlpb
   logtarj->fecha  := date()
   logtarj->hora   := time()
   logtarj->dni    := tarjetas->dni
   logtarj->titular:= tarjetas->titular
   logtarj->ntarj  := tarjetas->ntarj
   logtarj->garante:= tarjetas->garante
   logtarj->completo:= .f.
   logtarj->vencim:= tarjetas->venc
   if (dni<>0 .and. titular<>0) .and. (posiblebaja(titular,dni,garante,ntarj,venc,@xobs))
      if __dni<>nil .or. nolistado(nlpb,dni,titular,ntarj,garante,alltrim(xobs),xbaja)
         if prow() > 60
            eject
            ? "LISTADO DE POSIBLES BAJAS N§",Str(nlpb,6)
            ? "FECHA:",DATE(),TIME(),"   N§",Str(h++,4)
            ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
         endif
         ? dni,titular,ntarj,garante,mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.)),xobs
	 if xbaja==1
	    ?? "???"
	 endif 
         if __dni==nil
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
	    /*
            if xbaja==1
               bajaAutom(tarjetas->dni)
            endif
	    */
	 endif
      else
         logtarj->OBS:= "*"+logtarj->OBS
      endif
   endif
   if _noimprime
      /*
      boletin->(nrlock())
      boletin->imprime:= "N"
      boletin->(dbunlock())
      boletin->(dbcommit())
      logtarj->imprime:= "N"
       */
   endif
   //say(str(tarjetas->titular),maxrow(),1)
   logtarj->fin:= .t.
   select tarjetas
   skip
   if __dni<>nil
      if titular<>val(__dni)
         exit
      endif
   endif     
enddo
setcomp(.f.)
//////
      //////////////
if __dni==nil
      pv:= .t.
      fec1:= fec2:= myDate()-1
      aux:= "modibole->Operacion=='B'"
      if modibole->(cmpReturn(fec1,,1,.f.)) .and. modibole->fecmod<=fec2
         while modibole->(!eof() .and. fecmod<=fec2)
            if &aux
               tituBole(@h,pv)
	       pv:= .f.
               SetComp(.t.)
               ? modibole->fecmod,;
                 modibole->horamod,;
                 modibole->(operacion+' '),;
                 modibole->ntarj,;
                 modibole->viefec,;
                 modibole->nuefec,;
                 modibole->viemotiv,;
                 modibole->nuemotiv,;
                 mot_bole->(cmpreturn(modibole->vienmotiv,{|| descrip},1,.f.)),;
                 mot_bole->(cmpreturn(modibole->nuenmotiv,{|| descrip},1,.f.)),;
                 if(alltrim(modibole->userid)="autom","autom",n_whoami(modibole->UserId))
               SetComp(.f.)
            endif
            modibole->(dbSkip())
         enddo
      endif
      /////////////
endif
//////
eject
endprn(1,.f.)
if __dni==nil
   param->(nrlock())
   param->flpb:= param->lpb
   param->(dbunlock())
   param->(dbCommit())
if ctrlproc->(dbseek("LPB            ",.f.))
    ctrlproc->(nrlock())
    ctrlproc->terminado:= "S"
    ctrlproc->(dbunlock())
    ctrlproc->(dbcommit())
endif

endif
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
local esvencida:= .f.
local eslegales:= .f.
local creditomal:= .f.
_noimprime:= .f.
if boletin->(cmpreturn(xntarj,,1,.f.))
    //la tarjeta esta en boletin
    xobs+= str(boletin->codigo)+" "+mot_bole->(cmpreturn(boletin->codigo,{|| alltrim(descrip) },1,.f.))+" - "
    logtarj->OBS:= xobs

    if xvenc<fstday(date()-190)
        xobs+= "VENC-"
        rta:= .t.
        esvencida:= .t.
    endif

    if .t. 
        //verificar seven (2 o mas lugares / o en fama)
        xsen:= .f.
        lgar:= listagar(xdni,@lcre,@lcom)

        if !verpagos(xtitular)
            xobs+= "ATRASO - "
            xsen:= .t.
	    if __showerror
		? "ATRASO"
	    endif
            logtarj->PAGOS:= "A"
        else
            logtarj->PAGOS:= "N"
        endif

        aDisponible:= CredDispo(xtitular)
        if aDisponible[1]<0 .or. aDisponible[2]<0
            xobs+= "EXCESO - "
            xsen:= .t.
	    if __showerror
		? "EXCESO"
	    endif
            logtarj->EXCESO:= "E"
        else
            logtarj->EXCESO:= "N"
        endif

        xvco:= getVencCont(xtitular)
        if !empty(xvco) .and. date()>xvco-30
            xobs+= "CONT-"
            xsen:= .t.
	    if __showerror
		? "CONTRATO"
	    endif
        endif

	if _verbcra(xtitular)   
	    xobs+= "BCRA - "
            logtarj->BCRA:= "S"
            xsen:= .t.
 	    if __showerror
	       ? "BCRA"
	    endif
	else
            logtarj->BCRA:= "N"
        endif      

        for i:= 1 to len(lgar)
            if verlegal(lgar[i],xtitular)
        	xobs+= "LEGALES - "
        	xsen:= .t.
        	if __showerror
            	    ? "LEGALES",str(lgar[i])
        	endif
		logtarj->LEGALES:= alltrim(logtarj->LEGALES) + "A"
		eslegales:= .t.
            else
		logtarj->LEGALES:= alltrim(logtarj->LEGALES) + "N"
            endif

            credmal:= ""
            if vercred(lgar[i],@credmal)
        	xobs+= "CREDITO - "
        	xsen:= .t.
        	if __showerror
            	    ? "CREDITO",str(lgar[i]),credmal
        	endif
		logtarj->CREDITO:= alltrim(logtarj->CREDITO) + alltrim(credmal)
		creditomal:= .t.
            endif

        endfor

	if !xsen
	    //solo chequeo el seven si esta todo ok para la baja
    	    for i:= 1 to len(lgar)
		error:= .f.
        	if verseven(lgar[i],@error)
        	    if error
            		xobs+= "ERROR SEVEN - "
 	    		logtarj->SEVEN:= alltrim(logtarj->SEVEN) + "E"
        	    else
            		xobs+= "SEVEN - "
 	    		logtarj->SEVEN:= alltrim(logtarj->SEVEN) + "S"
        	    endif
        	    xsen:= .t.
        	else
		    logtarj->SEVEN:= alltrim(logtarj->SEVEN) + "N"
        	endif
    	    endfor
	endif

        if !xsen
            rta:= .t.
        endif

    endif
else
    logtarj->obs:= "NO ESTA EN BOLETIN"
endif
if esvencida
    //si esta vencida
    if eslegales .or. creditomal
        //si el credito esta mal.
        //o si la tarjeta esta mal
        //poner en no imprime
        xbaja:= 0
        rta:= .f.
    endif
endif
Return rta

Function nolistado(_nlpb,_dni,_titular,_ntarj,_garante,_xobs,xbaja)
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
if xbaja==1
   //si es baja automatica... lo considero no listado
   //13/11/2013
   rta:= .t.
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
/* quitado por matilde 14/05/2014
if rta
   if str(caj_tarj->abogado,1)$"045" .and. !empty(caj_tarj->cancela)
      //esta cancelado en legales. en extrajudicial
      //buscar si tiene creditos posteriores a la cancelacion de extrajudicial
      mae_cred->(ordSetFocus(1))
      mae_Cred->(cmpReturn(xDni,,1,.f.))
      While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
         if mae_cred->fecalta>=caj_tarj->cancela
	    rta:= .f.
	    exit
	 endif
         mae_cred->(dbskip())
      enddo      
      if rta
         mae_cred->(ordSetFocus(2))
         mae_Cred->(cmpReturn(xDni,,1,.f.))
         While mae_cred->(!Eof()) .and. mae_Cred->codGara==xDni
            if mae_cred->fecalta>=caj_tarj->cancela
	       rta:= .f.
	       exit
   	    endif
            mae_cred->(dbskip())
         enddo      
         mae_cred->(ordSetFocus(1))
      endif
   endif
endif
*/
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
if cantseven[1]<0 .or. (cantseven[1]+cantseven[2])-(cantseven[3]+cantseven[4])>1 //cambiado el 28/11/2007 por matilde antes 0
   rta:= .t.
   if cantseven[1]<0
      error:= .t.
   endif
endif
if cantseven[1]>=0 
    if (cantseven[1]+cantseven[2])-(cantseven[3]+cantseven[4])>0
	xbaja:= -1
    else
	if xbaja==0
    	    xbaja:= 1
	endif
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
      if round(liquida->((SALD_ACT+DSALD_ACT)*((pagomin-5)/100)) - totpago,2) > 0
         rta:= .f.
      endif
   endif
endif
Return Rta

Function verCred(xDni,credmal)
local lcred,crta1,crta2
local rta:= .f.
local creditoactivo:= .f.
local _cuotaspagas:= 0
local _credmal:= ""
local creditolegcan:= .f.
local fultop1:= ctod('')
local fultop2:= ctod('')
local fultop3:= ctod('')
local fultop4:= ctod('')
local fcanc:= ctod('')
local fuc:= ctod('')
local fra:= ctod('')
local actacanc:= ctod("")
local ultcred:= ctod("")
local ultcredcan:= ctod("")
//buscar como ultima operacion si hubo una reactivacion
if haj_tarj->(dbseek(xdni,.f.))
   fra:= haj_tarj->fecpase
endif
cupones->(dbSetOrder(1))
if cupones->(dbSeek(str(xdni,8),.f.,.t.))
   fuc:= cupones->fecalt
endif
if empty(fuc)
   //si no hay cupon tomar la fecha de alta de la tarjeta.
   //agregado el 26/12/2011
   fuc:= tarjetas->fecalta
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
                     credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
                     rta:= .t.
                     exit
                  endif
               else
                  //sin cancelar
                  credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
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
                     credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
                     rta:= .t.
                     exit
                  else
                     creditoactivo:= .t.
		     _cuotaspagas:= mae_cred->(cuotas-cuotadeu)
		     /*
		     if _cuotaspagas<2
                        _credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
		     endif		     
		     */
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
                    	      credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
                              rta:= .t.
                              exit
                           endif
                        else
                           //acta sin firmar
                    	   credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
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
                                 if cta_cte->fecalt==fcanc .and. alltrim(cta_cte->userid)<>"SEG"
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
                    		    credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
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
                    	   credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
                           rta:= .t.
                           exit
                        endif
                     else
                        //acta sin firmar
                        credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
                        rta:= .t.
                        exit
                     endif
                  else
                     if ultcred > ultcredcan
                        ultcredcan:= ultcred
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
                     credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
                     rta:= .t.
                     exit
                  endif
               else
                  //sin cancelar
                  credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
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
                     credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
                     rta:= .t.
                     exit
                  else
                     creditoactivo:= .t.
		     _cuotaspagas:= mae_cred->(cuotas-cuotadeu)
		     /*
		     if _cuotaspagas<2
                        _credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
		     endif		     
		     */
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
                              credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
                              rta:= .t.
                              exit
                           endif
                        else
                           //acta sin firmar
                           credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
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
                           credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
                           rta:= .t.
                           exit
                        endif
                     else
                        //acta sin firmar
                        credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
                        rta:= .t.
                        exit
                     endif
                  else
                     if ultcred > ultcredcan
                        ultcredcan:= ultcred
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
         if !empty(max(max(fultop2,fultop4),max(fuc,fra)))
            if max(fultop1,fultop3) >= max(max(fultop2,fultop4),max(fuc,fra))
               //si la cancelacion fue posterior o igual a la fecha del
               //ultimo credito otorgado
               rta:= .t. //no dar baja
               //ojo si el ultimo credito fue con acta de cancelacion
               if !empty(actacanc) .and. ultcred==actacanc
                  rta:= .f. // dar baja
               endif
               if ultcred == ultcredcan
                  rta:= .f. //dar de baja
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
	 if _cuotaspagas>=2
            //dar baja
            rta:= .f.
	 else
	    //no dar baja
	    credmal+= _credmal
	    rta:= .t.
	 endif
      endif
   else
      //dar baja
      rta:= .f.
   endif
endif
Return rta

Function vieverCred(xDni) //diciembre 2007
local lcred,crta1,crta2
local rta:= .f.
local creditoactivo:= .f.
local creditolegcan:= .f.
local creditolegscan:= .f.
local fultop1:= ctod('')
local fultop2:= ctod('')
local fultop3:= ctod('')
local fultop4:= ctod('')
local fcanc:= ctod('')
local credant:= 0
local credact:= 0
local fuc:= ctod('')
local fra:= ctod('')
local actacanc:= ctod("")
local ultcred:= ctod("")
local acred:= {}
//buscar como ultima operacion si hubo una reactivacion
if haj_tarj->(dbseek(xdni,.f.))
   fra:= haj_tarj->fecpase
endif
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
            aAdd(aCred,mae_cred->(recno()))
            if ultcred<mae_cred->fecalta
               ultcred:= mae_cred->fecalta
            endif
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               //credito en legales o extrajud
               if empty(caj_cred->cancela)
                  //credito en legales sin cancelar --- no dar baja
                  creditolegscan:= .t.
                  rta:= .t.
                  if __showerror
                     ? mae_cred->codop,mae_cred->nrocred,"1"
                  endif
                  exit
               endif
               if !str(caj_Cred->abogado,1)$'045'
                  rta:= .t.
                  if __showerror
                     ? mae_cred->codop,mae_cred->nrocred,"en abogado"
                  endif
                  exit
               endif
            else
               //voy guardando la fecha del ultimo credito
               //otorgado que no esta en legales
               if fultop2<mae_cred->fecalta
                  fultop2:= mae_cred->fecalta
               endif
               if mae_cred->cuotAdeu>0
                  creditoactivo:= .t.
                  if GetMora() > 0
                     //credito en mora ---- no dar baja
                     rta:= .t.
                     if __showerror
                        ? mae_cred->codop,mae_cred->nrocred,"2"
                     endif
                     exit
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
                              //acta vencida no dar baja
                              rta:= .t.
                              if __showerror
                                 ? mae_cred->codop,mae_cred->nrocred,"3"
                              endif
                              exit
                           endif
                        else
                           //acta sin firmar no dar baja
                           if __showerror
                              ? mae_cred->codop,mae_cred->nrocred,"4"
                           endif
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
                           //acta vencida no dar baja
                           rta:= .t.
                           if __showerror
                              ? mae_cred->codop,mae_cred->nrocred,"5"
               			   endif
                           exit
                        endif
                     else
                        //acta sin firmar no dar baja
                        rta:= .t.
                        if __showerror
                           ? mae_cred->codop,mae_cred->nrocred,"6"
                  		endif
                        exit
                     endif
                  endif
               endif
            endif
         endif
         mae_Cred->(dbSkip())
      EndDo
      if rta
         //hay credito con problemas..... no dar baja
         return .t.
      endif
   endif
   if crta2
      mae_Cred->(cmpReturn(xDni,,2,.f.))
      mae_cred->(ordSetFocus(2))
      While mae_cred->(!Eof()) .and. mae_Cred->codGara==xDni
         if mae_cred->propio$"S "
            aAdd(aCred,mae_Cred->(recno()))
            if ultcred<mae_cred->fecalta
               ultcred:= mae_cred->fecalta
            endif
            if en_ajc(mae_cred->codop,mae_cred->nrocred) .and. !str(caj_Cred->abogado,1)$'04'
               if empty(caj_cred->cancela)
                  //credito sin cancelar en legales no dar baja
                  creditolegscan:= .t.
                  rta:= .t.
                  if __showerror
                     ? mae_cred->codop,mae_cred->nrocred,"8"
                  endif
                  exit
               endif
            else
               //aca entran los creditos en extrajud tambien
               //voy guardando la fecha del ultimo credito
               //otorgado que no esta en legales
               if fultop2<mae_cred->fecalta
                  fultop2:= mae_cred->fecalta
               endif
               if mae_cred->cuotAdeu>0
                  creditoactivo:= .t.
                  if GetMora() > 0
                     //credito en mora no darbaja
                     rta:= .t.
                     if __showerror
                        ? mae_cred->codop,mae_cred->nrocred,"9"
                     endif
                     exit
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
                              //acta vencida no dar baja
                              rta:= .t.
  	                      if __showerror
                                 ? mae_cred->codop,mae_cred->nrocred,"10"
			      endif	 
                              exit
                           endif
                        else
                           //acta sin firmar no dar baja
                           rta:= .t.
                           if __showerror
                              ? mae_cred->codop,mae_cred->nrocred,"11"
			   endif      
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
                           //acta vencida no dar baja
                           if __showerror
                              ? mae_cred->codop,mae_cred->nrocred,"12"
			   endif      
                           rta:= .t.
                           exit
                        endif
                     else
                        //acta sin firmar no dar baja
                        if __showerror
                           ? mae_cred->codop,mae_cred->nrocred,"13"
			endif   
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
         //garantia con problemas no dar baja
         return .t.
      endif
   endif
endif

//si llego hasta aqui quiere decir que no hay creditos con problemas
//entonces pedir la baja
//solo falta ver si es una renovacion en cuyo caso
//si esta fue sobre un credito cancelado en mora 4 en extrajud...
//entonces demorar la baja hasta que haya pagado la mitad del credito


if len(aCred)>1
   //ver si el credito fue una renovacion (credito cancelado el mismo dia en que se renueva el credito)
   aCred:= aSort(aCred)
   credact:= aCred[len(aCred)]
   credant:= aCred[len(aCred)-1]
   mae_cred->(dbgoto(credant)) //ir al credito anterior

   fcanc:= ctod("")

   if en_ajc(mae_cred->codop,mae_cred->nrocred)
      fcanc := caj_cred->cancela
   else
      if mae_cred->cuotAdeu==0
         //credito cancelado
         cta_cte->(dbsetorder(1))
         if cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)+str(cuotas)),.f.,.t.))
            fcanc := cta_cte->fecalt
         endif
      endif
   endif


   if empty(fcanc)
      rta:= .t.
      //no dar baja
      if __showerror
         ? mae_cred->codop,mae_cred->nrocred,"15"
      endif	 
   else
      if mae_cred->fecalta == fcanc
         //posible renovacion

         //y el credito anterior tiene que haber estado en mora 4
         xm4:= .f.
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
                  xm4:= .t.
               endif
            endif
         endif
         mae_cred->(dbgoto(credact))

         //el credito nuevo debe tener mas de la mitad de las cuotas abonadas
         if xm4
            if mae_cred->cuotAdeu > mae_cred->cuotas/2
               //dar de baja
               rta:= .f.
            else
               //no dar baja
               if __showerror
                  ? mae_cred->codop,mae_cred->nrocred,"16"
	       endif	  
               rta:= .t.
            endif
         else
            //dar de baja
            rta:= .f.
            if __showerror
               ? mae_cred->codop,mae_cred->nrocred,"17"
	    endif   
         endif
      endif
   endif
   //fin de ver si fue una renovacion
endif


if len(aCred)>0
   aCred:= aSort(aCred)
   credact:= aCred[len(aCred)]
   mae_cred->(dbgoto(credact)) //ir al ultimo credito

   if en_ajc(mae_cred->codop,mae_cred->nrocred)
      fcanc := caj_cred->cancela
   else
      if mae_cred->cuotAdeu==0
         //credito cancelado
         cta_cte->(dbsetorder(1))
         if cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)+str(cuotas)),.f.,.t.))
            fcanc := cta_cte->fecalt
         endif
      endif
   endif
endif

//tengo un cupon cargado posterior a la fecha de la ultima cancelacion
//y no tengo creditos activos
//entonces dar de baja

if !empty(fcanc) .and. max(fuc,fra) > fcanc .and. !creditoactivo .and. !creditolegscan
   rta:= .f. //dar baja
endif


/*
if !rta
   //si todavia es dar de baja
   if creditolegcan //tiene credito en abogado 4 cancelado
      if !creditoactivo //(no tiene credito activo (sin mora))
         if !empty(max(fultop2,max(fuc,fra)))
            if max(fultop1,fultop3) >= max(max(fultop2,fultop4),max(fuc,fra))
               //si la cancelacion fue posterior o igual a la fecha del
               //ultimo credito otorgado
               rta:= .t. //no dar baja
               ? mae_cred->codop,mae_cred->nrocred,"18"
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
            ? mae_cred->codop,mae_cred->nrocred,"19"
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
*/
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
