#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"

Procedure main()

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

cierres->(dbsetorder(2))
cierres->(dbseek(fstday(date()),.t.))
xdiacierre:= day(cierres->feccierre)
cierres->(dbskip(-1))
xdiavto:= day(cierres->fecvenc)
cierres->(dbsetorder(1))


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
   cierres->(dbSkip(-1))
   xxfec2:= cierres->feccierre
   cierres->(dbSkip(1))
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
nlpb:= actRecurso(58)

if !file('log/lt'+substr(dtos(date()),3)+'.dbf')
   copy file ('logtarj.dbf') to ('log/lt'+substr(dtos(date()),3)+'.dbf')
endif
nuse('log/lt'+substr(dtos(date()),3),{},.t.,.t.,,"logtarj")


select boletin
/*
1 atrazo
2 exceso
3 seven
4 extravio        ****
5 baja            ****
6 no autorizado   ****
7 cobrador
8 extrajudicial
9 abogado
10 incobrable
11 garantia       ****
12 tarj sin act   ****
13 credito
*/
set filter to ((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13) // .and. imprime<>"N"
sele tarjetas
set order to 2
go top
dbskip()
setcomp(.t.)
h:= 1
while !Eof()
   xobs:= ""
   xbaja:= 0
   logtarj->(ndbappend())
   logtarj->AB:= "B"
   logtarj->nrolst := nlpb
   logtarj->fecha  := date()
   logtarj->hora   := time()
   logtarj->dni    := tarjetas->dni
   logtarj->titular:= tarjetas->titular
   logtarj->ntarj  := tarjetas->ntarj
   logtarj->garante:= tarjetas->garante
   logtarj->completo:= .t.
   logtarj->vencim:= tarjetas->venc
   if (dni<>0 .and. titular<>0) .and. (posiblebaja(titular,dni,garante,ntarj,venc,@xobs) )
      if h==1 .or. prow() > 60
         if h>1
            eject
         endif
         ? "POSIBLES BAJAS MENSUAL N§",str(nlpb,6)
         ? "FECHA:",DATE(),TIME(),"   HOJA N§",Str(h++,4)
         ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
      endif
      ? dni,titular,ntarj,garante,mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.)),xobs
      if xbaja==1
         ?? "???"
      endif
      if tarj_PA->(dbSeek(str(tarjetas->titular,8)+str(tarjetas->dni,8)+str(tarjetas->garante,8)+tarjetas->ntarj,.f.))
         while tarj_PA->(!eof() .and. titular==tarjetas->titular .and. dni==tarjetas->dni .and. garante==tarjetas->garante .and. ntarj==tarjetas->ntarj)
            if tarj_PA->LstPB == 0
               tarj_PA->(nrlock())
               tarj_PA->LstPB := -1
            endif
            tarj_PA->(dbSkip())
         enddo
      endif
      if tarj_PB->(dbSeek(str(tarjetas->titular,8)+str(tarjetas->dni,8)+str(tarjetas->garante,8)+tarjetas->ntarj,.f.))
         while tarj_PB->(!eof() .and. titular==tarjetas->titular .and. dni==tarjetas->dni .and. garante==tarjetas->garante .and. ntarj==tarjetas->ntarj)
            if tarj_PB->LstPA == 0
               tarj_PB->(nrlock())
               tarj_PB->LstPA := -1
            endif
            tarj_PB->(dbSkip())
         enddo
      endif
      tarj_PB->(ndbAppend())
      tarj_PB->completo:= .t.
      tarj_PB->NroLst:= nlpb
      tarj_PB->Fecha:= Date()
      tarj_PB->dni:= tarjetas->dni
      tarj_PB->titular:= tarjetas->titular
      tarj_PB->ntarj:= tarjetas->ntarj
      tarj_PB->garante:= tarjetas->garante
      tarj_PB->observ := alltrim(xobs)
      tarj_PB->repet := 0
      tarj_PB->LstPA := 0
//////////////////////////////////
      /*
      if xbaja==1
         bajaAutom(tarjetas->dni)
      endif
      */
//////////////////////////////////
   endif
   logtarj->fin:= .t.
   
   say(str(tarjetas->titular),maxrow(),1)
   select tarjetas
   skip
enddo
dbunlockall()
dbCommitall()
setcomp(.f.)
eject
endprn()
Return

function posiblebaja(xtitular,xdni,xgarante,xntarj,xvenc,xobs)
local rta:= .f.,i,lgar:= {},lcom:= 0,lcre:= 0
local xsen
local   xnoimprime:= .f.
local   xvencida:= .f.
local xenlegales:= .f.
local xcredmal:= .t.
xobs:= ""
if boletin->(cmpreturn(xntarj,,1,.f.))
   //la tarjeta esta en boletin
   xobs+= str(boletin->codigo)+" "+mot_bole->(cmpreturn(boletin->codigo,{|| alltrim(descrip) },1,.f.))+" - "
   logtarj->obs:= xobs

   if xvenc<fstday(date()-90)
      xvencida:= .t.
   endif

   if .t. //boletin->(codigo>=1 .and. codigo<=3) .or. boletin->codigo==13
      //verificar seven (2 o mas lugares / o en fama)
      xsen:= .f.
      error:= .f.
      if verseven(xTitular,@error)
         if error
            xobs+= "ERROR SEVEN - "
	    logtarj->SEVEN:= "E"
         else
            xobs+= "SEVEN - "
	    logtarj->SEVEN:= "S"
         endif
         xsen:= .t.
      else
	 logtarj->SEVEN:= "N"
      endif
      aDisponible:= CredDispo(xtitular)
      if aDisponible[1]<0 .or. aDisponible[2]<0
         xobs+= "EXCESO - "
         xsen:= .t.
         logtarj->EXCESO:= "E"
      else
         logtarj->EXCESO:= "N"
      endif
      lgar:= listagar(xdni,@lcre,@lcom)
      if !verpagos(xtitular)
         xobs+= "ATRASO - "
         xsen:= .t.
	 logtarj->PAGOS:= "A"
      else
	 logtarj->PAGOS:= "N"
      endif
      for i:= 1 to len(lgar)
         if verlegal(lgar[i],xtitular)
            xobs+= "LEGALES - "
            xsen:= .t.
	    /*
            if xvencida
               xnoimprime:= .t.
               exit
            endif
	    */
	    logtarj->LEGALES:= alltrim(logtarj->LEGALES) + "A"
	    xenlegales:= .t.
         else
	    logtarj->LEGALES:= alltrim(logtarj->LEGALES) + "N"
         endif
         credmal:= ""
         if vercred(lgar[i],@credmal)
            xobs+= "CREDITO - "+credmal
            xsen:= .t.
	    logtarj->CREDITO:= alltrim(logtarj->CREDITO) + alltrim(credmal)
	    xcredmal:= .t.
         endif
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
      if _verbcra(xtitular)   
         xobs+= "BCRA - "
         logtarj->BCRA:= "S"
         xsen:= .t.
      endif 
	if !xsen
            rta:= .t.
        endif
        if xvencida
	    if !(xenlegales .or. xcredmal)
		//dar la baja por vencida
		rta:= .t.
	    endif
	endif
   endif
else
   logtarj->obs:= "NO ESTA EN BOLETIN"
endif
Return rta

Function verlegal(xdni,xtitular)
local rta := caj_tarj->(dbSeek(xdni,.f.))
/*
cambio matilde 14/05/2014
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
local mdni,xsexo,rta:= .f.,xx:= 0
mDni:= rdni(xDni,@xsexo)
error:= .f.

cantseven:= iSeven(val(mdni),xsexo,,.f.,,,.t.)
if cantseven[1]<0 .or. (cantseven[1]+cantseven[2])-(cantseven[3]+cantseven[4])>1 //cambiado el 28/11/2007 por matilde antes
   if cantseven[1]<0
      error:= .t.
   endif
   rta:= .t.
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
      //if round(liquida->((SALD_ACT+DSALD_ACT)*.95) - totpago,2) > 0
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
credmal:= ""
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
                           rta:= .t.
                           exit
                        endif
                     else
                        //acta sin firmar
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
                           rta:= .t.
                           exit
                        endif
                     else
                        //acta sin firmar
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

Function vieverCred(xDni)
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
            if en_ajc(mae_cred->codop,mae_cred->nrocred) .and. !str(caj_Cred->abogado,1)$'04'
               if empty(caj_cred->cancela)
                  //credito en legales sin cancelar --- no dar baja
                  creditolegscan:= .t.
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
                  creditoactivo:= .t.
                  if GetMora() > 0
                     //credito en mora ---- no dar baja
                     rta:= .t.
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
                              exit
                           endif
                        else
                           //acta sin firmar no dar baja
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
                           exit
                        endif
                     else
                        //acta sin firmar no dar baja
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
         //hay credito con problemas..... no dar baja
         return .t.
      endif
   endif
   if crta2
      mae_Cred->(cmpReturn(xDni,,2,.f.))
      mae_cred->(ordSetFocus(2))
      While mae_cred->(!Eof()) .and. mae_Cred->codGara==xDni
         if mae_cred->propio$"S "
            aAdd(aCred,mae_cred->(recno()))
            if ultcred<mae_cred->fecalta
               ultcred:= mae_cred->fecalta
            endif
            if en_ajc(mae_cred->codop,mae_cred->nrocred) .and. !str(caj_Cred->abogado,1)$'04'
               if empty(caj_cred->cancela)
                  //credito sin cancelar en legales no dar baja
                  creditolegscan:= .t.
                  rta:= .t.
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
                              exit
                           endif
                        else
                           //acta sin firmar no dar baja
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
                           exit
                        endif
                     else
                        //acta sin firmar no dar baja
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
               rta:= .t.
            endif
         else
            //dar de baja
            rta:= .f.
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
*/
Return rta


/*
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
            if en_ajc(mae_cred->codop,mae_cred->nrocred) .and. !str(caj_cred->abogado,1)$"40"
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
                  else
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
            if en_ajc(mae_cred->codop,mae_cred->nrocred) .and. !str(caj_cred->abogado,1)$"40"
               if !empty(caj_cred->cancela)
                  //credito cancelado
                  if caj_cred->abogado==4  .or. caj_cred->abogado==5 .or. caj_cred->abogado==0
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
*/

/* no se usa mas 12/6/2003
Function verCred(xDni)
local lcred,crta1,crta2
local rta:= .f.
local creditoactivo:= .f.
local creditolegcan:= .f.
local fultop1:= ctod('')
local fultop2:= ctod('')
local fultop3:= ctod('')
local fultop4:= ctod('')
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
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if !empty(caj_cred->cancela)
                  if caj_cred->abogado==4 .or. caj_cred->abogado==5 .or. caj_cred->abogado==0
                     //cancelado en abogado
                     creditolegcan:= .t.
                     if fultop1<caj_cred->cancela
                        fultop1:= caj_cred->cancela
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
               if mae_cred->cuotAdeu>0
                  if GetMora() > 0
                     rta:= .t.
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
                     creditoactivo:= .t.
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
                  if fultop2<mae_cred->fecalta
                     fultop2:= mae_cred->fecalta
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
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if !empty(caj_cred->cancela)
                  //credito cancelado
                  if caj_cred->abogado==4 .or. caj_cred->abogado==5 .or. caj_cred->abogado==0
                     //cancelado en abogado
                     creditolegcan:= .t.
                     creditoactivo:= .t.
                     if fultop3<caj_cred->cancela
                        fultop3:= caj_cred->cancela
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
               if mae_cred->cuotAdeu>0
                  if GetMora() > 0
                     rta:= .t.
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
                     creditoactivo:= .t.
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
                  if fultop4<mae_cred->fecalta
                     fultop4:= mae_cred->fecalta
                  endif
               endif
            endif
         endif
         mae_Cred->(dbSkip())
      EndDo
   endif
endif
if !rta
   if creditolegcan
      if !creditoactivo //(sin credito activo (sin mora))
         if !empty(max(fultop2,fultop4))
            if max(fultop1,fultop3) > max(fultop2,fultop4)
               rta:= .t.
            endif
         else
            rta:= .t.
         endif
      endif
   endif
endif
Return rta
*/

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

/* 24/01/2003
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
rdni := val(mae_cli->(cmpreturn(x,{||xsexo:=sexo, DNI},1,.f.,.t.)))
if empty(rdni)
   rdni:= x
endif
if !xsexo$"MF"
   xsexo:= nil
endif
return strzero(rdni,8)
