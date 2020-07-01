#include "print.ch"
#define NTRIM(n)                ( LTrim(Str(n)) )
#define ctx Color nGetColor(6)

Procedure infbolexdni()
local xdni:= 0
local xtitu:= 0
while .t.
   nrecu(5,5,10,70)
   @ 6,6 Say "DNI" get xdni Picture "99999999" valid tarjetas->(cmpreturn(xdni,,1,.f.))
   read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   xtitu:= tarjetas->titular
   ? "Control de cambios de boletin",date(),time()
   ? "DNI:",str(xdni,8),mae_cli->(cmpreturn(xdni,{|| nombre},.f.,1))
   if xtitu<>xdni
      ? "TITULAR:",str(xtitu,8),mae_cli->(cmpreturn(xtitu,{|| nombre},.f.,1))
   endif
   ? "FECHA    HORA  USUARIO   OP TARJETA           DETALLE"
   modibole->(dbsetorder(2))
   modibole->(dbseek(xtitu,.f.))
   while modibole->(!eof() .and. val(substr(ntarj,7,8))==xtitu)
      ? modibole->fecmod,;
        modibole->horamod,;
	padr(if(modibole->userid=="autom   " .or. empty(modibole->userid),"Automatico",n_whoami(modibole->userid)),10),;
	modibole->operacion,;
	modibole->ntarj,;
	modibole->nuemotiv,;
	mot_bole->(cmpreturn(modibole->nuenmotiv,{|| descrip},1,.f.))
      modibole->(dbskip())
   enddo
   eject
   endprn()
enddo
Return


Procedure lstPAB()
local nl:= 0
local h:= 1
local xtipo:= " "
While .t.
   nRecu(5,5,10,70)
   @ 7,6 Say "Numero Listado:" Get nl Picture "999999" valid nl > 0
   @ 8,6 Say "Altas/Bajas:" Get xTipo Picture "!" valid xTipo$"AB"
   read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   h:= 1
   if xTipo=="A"
      select tarj_pa
   else
      select tarj_pb
   endif
   set order to 0
   set filter to nrolst==nl
   dbgotop()
   setcomp(.t.)
   xFecha:= fecha
   while !eof()
      if h==1 .or. prow() > 60
         if h>1	
            eject
	 endif
	 if xtipo=="A"
            ? "LISTADO DE POSIBLES ALTAS N§",Str(nl,6)
	 else
            ? "LISTADO DE POSIBLES BAJAS N§",Str(nl,6)
	 endif
         ? "FECHA:",xFecha,"Reimpresion",DATE(),TIME(),"   N§",Str(h++,4)
         ? "DNI      TITULAR  TARJETA             GARANTE  NOMBRE"
      endif
      xdni:= dni
      ? dni,titular,ntarj,garante,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),observ
      IF xTipo=="A"
         ?? "",tarjetas->(cmpreturn(xdni,{||venc},1,.f.))
      endif	
      dbskip()
   enddo
   setcomp(.f.)
   set filter to
   eject
   endprn()
enddo
Return

Procedure testbole()

xdni:= 0
while .t.
   @ 5,5 Say "DNI" get xdni Picture "99999999"
   read
   if lastkey()==27
      exit
   endif
   if tarjetas->(cmpreturn(xdni,,1,.f.))

      xcod:= ""
      enbole:= .f.
      enb:= .f.
      lm:= 0
      lt:= 0
      retefe:= 0
      retze:= 0
      xerror:= chkbole2(xdni,tarjetas->titular,tarjetas->ntarj,@xcod,@enbole,.f.,@lm,@lt,@retefe,@enb,@retze)
      error(if(enb,"ESTA EN BOLETIN","NO ESTA EN BOLETIN"),if(xerror,"DEBERIA ESTAR","DEBERIA NO ESTAR")+" LM"+str(lm,7,0)+" LT"+str(lt,7,0)+" Ret.Efe"+str(retefe,7,0)+" Ret.ZE"+str(retze,7,0),xcod)
   endif
enddo
return

Function SaveDBFS()
LOCAL I
local cdb:= SELECT()
local STATUS_DBF:= {}
FOR I:= 1 TO 255
    IF !EMPTY(ALIAS(I))
       SELECT(I)
       AADD(STATUS_DBF,{I,INDEXORD(),ALIAS(),RECNO(),cdb==i})
    ENDIF
ENDFOR
SELECT (cdb)
RETURN status_dbf

***************************
PROCEDURE RestDBFS(status_dbf)
LOCAL I
LOCAL cdb:= 0
FOR I:= 1 TO LEN(STATUS_DBF)
    IF !EMPTY(ALIAS(STATUS_DBF[I,1])) .AND. ALIAS(STATUS_DBF[I,1])==STATUS_DBF[I,3]
       SELECT(STATUS_DBF[I,1])
       IF !EMPTY(STATUS_DBF[I,2])
          DBSETORDER(STATUS_DBF[I,2])
       ENDIF
       DBGOTO(STATUS_DBF[I,4])
    ENDIF
    if STATUS_DBF[I,5]
       cdb:= STATUS_DBF[I,1]
    endif
ENDFOR
FOR I:= 1 TO 255
    IF !EMPTY(ALIAS(I))
       if ascan(STATUS_DBF,{|X| X[3]==ALIAS(I)})==0
          //la tabla estaba cerrada
          //cerrarla
          select (i)
          nuse()
       endif
    endif
endfor
SELECT (cdb)
RETURN

*************************************************
Function chkbole2(xdni,xtitular,xntarj,xcod,enboletin,soloaltas,lm,lt,retefe,enb,retze,cantze)
local i,lgar:= {},lcom:= 0,lcre:= 0
local esjub
local xcierreant
local rta:= .f.
enb:= .f.
lm:= 0
lt:= 0
retefe:= 0
retze:= 0
cantze:= 0
ifnil(@soloaltas,.t.)
cdbf:= SaveDBFS()
cierres->(dbsetorder(2))
cierres->(dbseek(fstday(myDate()),.t.)) //aca 30/03/04
xdiacierre:= day(cierres->feccierre) //21 21/07/2010
cierres->(dbsetorder(1))
if day(myDate())<=xdiacierre
   xper:= GetCAct()
   jxxfec2:= cierres->feccierre //21/07/2010
   jxxfec:= Atod({1,cierres->mes,cierres->ano}) //01/07/2010
   cierres->(dbSkip(-1))
   jxfec2:= cierres->feccierre //19/06/2010
   jxfec:= Atod({1,cierres->mes,cierres->ano}) //01/06/2010
   jxxfec1:= cierres->feccierre+1 //20/06/2010
   cierres->(dbSkip(-1))
   jxfec1:= cierres->feccierre+1 //22/05/2010
endif
xper:= GetCAct()
cierres->(dbSkip(-1))
xcierreant:= cierres->feccierre //19/06/2010
cierres->(dbSkip(1))
if day(myDate())<=10
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})
   cierres->(dbSkip(-1))
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   xxfec1:= cierres->feccierre+1
   cierres->(dbSkip(-1))
   xfec1:= cierres->feccierre+1
endif
if day(myDate())>10 .and. day(myDate())<=xdiacierre
   xxfec2:= cierres->feccierre //21/07/2010
   xxfec:= Atod({1,cierres->mes,cierres->ano}) //01/07/2010
   xfec2:= cierres->feccierre //21/07/2010
   xfec:= Atod({1,cierres->mes,cierres->ano}) //01/07/2010
   cierres->(dbSkip(-1)) 
   xxfec1:= cierres->feccierre+1 //20/06/2010
   xfec1:= cierres->feccierre+1 //20/06/2010
endif
if day(myDate())>xdiacierre
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})
   cierres->(dbSkip(-1))
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   xxfec1:= cierres->feccierre+1
   cierres->(dbSkip(-1))
   xfec1:= cierres->feccierre+1
endif

enboletin:= .f.
if boletin->(cmpreturn(xntarj,,1,.f.))
   enb:= .t.
   if boletin->(((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13) .and. imprime$" S")
      /*
      1 atraso           ****
      2 exceso           ****
      3 seven            ****
      4 extravio
      5 baja/devuelta
      6 no autorizado
      7 cobrador         ****
      8 extrajudicial    ****
      9 abogado          ****
      10 incob           ****
      11 garantia        ****
      12 tarjeta sin act
      13 credito         ****
      */
      enboletin:= .t.
      //en este caso enboletin significa que el motivo por el que esta en boletin
      //puede ser dado de baja por alguna accion del cliente
      //como el pago o no estar mas en el seven
      //etc
   endif
endif
rta:= .f.

esjub:= .f. //cambiado el 14/07/2010
/*
if verJub(xtitular)
   esjub:= .t.
   if !jverpagos(xtitular)
      xcod+= "PAGOS "+str(xtitular,8)
      rta:= .t.
   endif
else
   esjub:= .f.
endif
*/

retefe:= verRetEfe(xtitular,xcierreant+1,@retze,@cantze)
lgar:= listagar(xdni,@lcom,@lcre)
aDisponible:= CredDispo(xtitular)
lm:= aDisponible[1]
lt:= aDisponible[2]
if aDisponible[1]<0 .or. aDisponible[2]<0
   xcod+= "EXCESO "
   rta:= .t.
endif
for i:= 1 to len(lgar)
   if verlegal(lgar[i],xtitular)
      xcod+= "LEGAL "+str(lgar[i],8)+" ABOG:"+alltrim(str(caj_tarj->abogado))
      if !empty(caj_tarj->cancela)
         xcod+= "CANCELADA "+DTOC(caj_tarj->cancela)
      endif         
      rta:= .t.
   endif
   if !esjub
      if !verpagos(lgar[i])
         xcod+= "PAGOS "+str(lgar[i],8)
         rta:= .t.
      endif
   endif
   credmal:= ""
   if vercred(lgar[i],@credmal)
      xcod+= "CREDITO "+str(lgar[i],8)+" "+credmal
      rta:= .t.
   endif
endfor
if verseven(xtitular)
   xcod+= "SEVEN "+str(xtitular,8)
   rta:= .t.
endif
restDBFS(cdbf)
Return rta

*************************************************
Function chkboletin(xdni,xtitular,xntarj,xcod,enboletin,soloaltas,lm,lt,retefe,enb,retze,cantze)
local i,lgar:= {},lcom:= 0,lcre:= 0
local esjub
local xcierreant
local rta:= 0
enb:= .f.
lm:= 0
lt:= 0
retefe:= 0
retze:= 0
cantze:= 0
ifnil(@soloaltas,.t.)
cdbf:= SaveDBFS()
cierres->(dbsetorder(2))
cierres->(dbseek(fstday(myDate()),.t.)) //aca 30/03/04
xdiacierre:= day(cierres->feccierre)
cierres->(dbsetorder(1))
if day(myDate())<=xdiacierre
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
cierres->(dbSkip(-1))
xcierreant:= cierres->feccierre
cierres->(dbSkip(1))
if day(myDate())<=10
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})
   cierres->(dbSkip(-1))
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   xxfec1:= cierres->feccierre+1
   cierres->(dbSkip(-1))
   xfec1:= cierres->feccierre+1
endif
if day(myDate())>10 .and. day(myDate())<=xdiacierre
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   cierres->(dbSkip(-1))
   xxfec1:= cierres->feccierre+1
   xfec1:= cierres->feccierre+1
endif
if day(myDate())>xdiacierre
   xxfec2:= cierres->feccierre
   xxfec:= Atod({1,cierres->mes,cierres->ano})
   cierres->(dbSkip(-1))
   xfec2:= cierres->feccierre
   xfec:= Atod({1,cierres->mes,cierres->ano})
   xxfec1:= cierres->feccierre+1
   cierres->(dbSkip(-1))
   xfec1:= cierres->feccierre+1
endif

enboletin:= .f.
if boletin->(cmpreturn(xntarj,,1,.f.))
   enb:= .t.
   if boletin->(((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13) .and. imprime$" S")
      /*
      1 atraso           ****
      2 exceso           ****
      3 seven            ****
      4 extravio
      5 baja/devuelta
      6 no autorizado
      7 cobrador         ****
      8 extrajudicial    ****
      9 abogado          ****
      10 incob           ****
      11 garantia        ****
      12 tarjeta sin act
      13 credito         ****
      */
      enboletin:= .t.
      //en este caso enboletin significa que el motivo por el que esta en boletin
      //puede ser dado de baja por alguna accion del cliente
      //como el pago o no estar mas en el seven
      //etc
   endif
endif

esjub:= .f. //cambiado el 14/07/2010
retefe:= verRetEfe(xtitular,xcierreant+1,@retze,@cantze)
lgar:= listagar(xdni,@lcom,@lcre)
aDisponible:= CredDispo(xtitular)
lm:= aDisponible[1]
lt:= aDisponible[2]

if soloaltas
   if !enboletin
      return 0 //por que no controlamos las altas
   endif
else
   if enboletin
      xcod+= "EN BOLETIN"
      return 10
   endif
endif
esjub:= .f. //cambiado el 14/07/2010
retefe:= verRetEfe(xtitular,xcierreant+1,@retze,@cantze)
lgar:= listagar(xdni,@lcom,@lcre)
aDisponible:= CredDispo(xtitular)
lm:= aDisponible[1]
lt:= aDisponible[2]
if aDisponible[1]<0 .or. aDisponible[2]<0
   xcod+= "EXCESO "
   return 2
endif
for i:= 1 to len(lgar)
   if verlegal(lgar[i],xtitular)
      xcod+= "LEGAL "+str(lgar[i],8)
      return 3
   endif
   if !esjub
      if !verpagos(lgar[i])
         xcod+= "PAGOS "+str(lgar[i],8)
         return 4
      endif
   endif
   credmal:= ""
   if vercred(lgar[i],@credmal)
      xcod+= "CREDITO "+str(lgar[i],8)+" "+credmal
      return 5
   endif
endfor
if verseven(xtitular)
   xcod+= "SEVEN "+str(xtitular,8)
   return 6
endif
restDBFS(cdbf)
Return 0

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
		     if _cuotaspagas<2
                        _credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
		     endif		     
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
		     if _cuotaspagas<2
                        _credmal+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+" "
		     endif		     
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

Function verJub(xDni)
local ultcred:= 0
local credjub:= .f.
//ver creditos
if day(myDate())<=21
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
local rta
caj_tarj->(dbsetorder(1))
rta := caj_tarj->(dbSeek(xdni,.f.))
/* 
   quitado por matilde. si la tarjeta esta en extra judicial o legales
   no sale del boletin.
   antes era que si la tarjeta estaba en extrajudicial cancelada
   entonces salia del boletin si le daban un credito nuevo
   14/05/2014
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


Function verseven(xDni)
local mdni,xsexo,rta:= .f.,xx:= 0
mDni:= rdni(xDni,@xsexo)

cantseven:= iSeven(val(mdni),xsexo,,.f.,,,.t.)
if cantseven[1]<0
   rta:= .t. //si hay error se considera en seven
else
   if cantseven[1]+cantseven[2]>0
      if (cantseven[1]+cantseven[2])-(cantseven[3]+cantseven[4])>0
         //esta en seven pero por otro motivo que no sea facil
         rta:= .t.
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
         if cta_Tarj->codint==2 .or. cta_Tarj->codint==10 .or. cta_Tarj->codint==13 .or. cta_tarj->codint==12
            totpago+= cta_Tarj->(haber-debe)
         endif
         cta_tarj->(dbSkip())
      EndDo
      //aca cambios por el pago minimo antes 0.95
      if round(liquida->((SALD_ACT+DSALD_ACT)*((pagomin-5)/100)) - totpago,2) > 0
         rta:= .f.
      endif
   endif
endif
Return Rta

Function verRetEfe(xtit,xdesde,xRetZE,xCantZE)
local rta:= .f.,xsaldo:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
local msubtot
local mtotal
local mcomision
local ai
local tautor
local t2autor
local xvto
local xcap
local xrn
local xor
xCantZE:= 0
xRetZE:= 0
cta_tarj->(dbSetOrder(1))
cta_tarj->(dbSeek(str(xtit,8)+dtos(xdesde),.t.))
while cta_tarj->(!eof() .and. titular==xtit)
   if !empty(cta_tarj->cupon)
      if cupones->(cmpReturn(cta_tarj->cupon,,2,.f.)) .and. cupones->comercio==3000
         if cupones->plan<>"MAR"
            msubtot=cupones->total
            mtotal=msubtot/(1+cupones->comision)
            mcomision=round((msubtot-mtotal),2)
         else
            mtotal=0
         endif
         if cupones->plan=="ZE "
            xRetZE+= mtotal
            xCantZE++
         else
            xsaldo+= mtotal
         endif
      endif
   endif
   cta_tarj->(dbSkip())
EndDo
ai:= {}
tautor:= autor_dni(xtit,@ai)
t2autor:= 0
aEval(ai,{|x| t2autor+= if(x[4]==3000 .and. x[11]<>"ZE ",x[10],0)})
aEval(ai,{|x| xRetZE+= if(x[4]==3000 .and. x[11]=="ZE ",x[10],0)})
aEval(ai,{|x| xCantZE+= if(x[4]==3000 .and. x[11]=="ZE ",1,0)})
//sumar los creditos CE
xcap:= 0
xrn:= mae_cred->(recno())
xor:= mae_cred->(indexord())
mae_cred->(dbsetorder(1))
if mae_cred->(dbseek(xtit,.f.))
    while mae_cred->(!eof() .and. codsolic==xtit)
	if left(mae_cred->codop,2)=="CE"
	    mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
	    if day(mydate())>mae_oper->diacorte
		xvto:= incmonth(fstday(mydate()),1+mae_oper->periodo)
	    else
		xvto:= incmonth(fstday(mydate()),mae_oper->periodo)
    	    endif
	    if fstday(mae_cred->fecvto)==xvto
		xcap+= mae_cred->capital
	    endif
	endif
	mae_cred->(dbskip())
    enddo
endif
mae_cred->(dbsetorder(xor))
mae_cred->(dbgoto(xrn))
mae_oper->(cmpreturn(mae_cred->codop,,1,.f.))
Return xsaldo+t2autor+xcap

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
      if !auto_cup->anulado .and. empty(auto_cup->nrocupon) .and. auto_cup->fecha>=myDate()-30 ;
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


*************************************************
Procedure WWWBoletin()
Local Op:=0,sl:=select()

private doscre:=savescreen()
private numpag:=4 //numero de paginas por defecto

// array de nros de tarjetas
Private antar:={},atitu:={}

dvige=myDate()
MONTO=140
PREMIO=10
cajas(13,15,20,55)
@14,17 SAY "Vigencia hasta:" ctx GET DVIGE
@15,17 say "Monto máximo sin autorizar:" ctx GET MONTO PICTURE "9999.99"
@16,17 SAY "Premio: " ctx GET PREMIO PICTURE "9999.99"
READ
if lastkey()=27
   return
endif
n_tar:= 0
select boletin
set filter to imprime<>"N"
go top
set order to 2
go top
while !eof()
   AAdd(antar,boletin->ntarj)
   AAdd(atitu,boletin->titular)
   n_tar++
   dbskip()
   work()
enddo
// eliminar repetidos
ontarj="zzzzzzzzzzzzzzz"
nelem=n_tar
for i=1 to n_tar
    if antar[i]=ontarj
      aDel(antar,i)
      aDel(atitu,i)
    endif
    ontarj=antar[i]
next
while .t.
   if anTar[nelem]==nil
      nelem--
   else
      exit
   endif
EndDo
anTar:= aSize(anTar,nElem)
aTitu:= aSize(atitu,nElem)
cantdoc=nelem
select bolecabe
Set Console Off
Set Print On
Set Print to ("BOLETIN.HTM")
Set Device To Printer
SetPrc(0,0)
? '<html>'
? ''
? '<head>'
? '<meta http-equiv="Content-Type"'
? 'content="text/html; charset=iso-8859-1">'
? '<meta name="GENERATOR" content="Microsoft FrontPage Express 2.0">'
? '<title>Boletin Protectivo Facil Card</title>'
? '</head>'
? ''
? '<body bgcolor="#FFFFFF" text="#000080" link="#0000FF"'
? 'vlink="#551A8B" alink="#FF0000">'
? ''
? '<p align="center"><img src="pic505.jpg" width="214" height="56"></p>'
? ''
? '<p align="center"><a name="Boletin Protectivo Facil Card"><font'
? 'color="#FF0000" size="5"><strong>Boletin Protectivo Facil Card</strong></font></a></p>'
? '<div align="center"><center>'
? ''
? '<table border="2">'
for i=1 to LEN(anTar)
   ? '    <tr>'
   ? '        <td align="center">'+anTar[i]+'</td>'
   ? '    </tr>'
next
? '</table>'
? '</center></div>'
? '</body>'
? '</html>'
Set Console On
Set Print Off
Set Print to
Set Device To Screen
rest scre from doscre
select boletin
set filter to
return

*************************************************
Procedure ImpreBoletin
Local Op:=0,sl:=select()

private doscre:=savescreen()
private numpag:=4 //numero de paginas por defecto

// array de nros de tarjetas
Private antar:={},atitu:={}

dvige=myDate()
MONTO=140
PREMIO=10
VCPI:= 20
VLPI:= 12
VCOL:= 7
VFIL:= 102
desti:= "I"
cajas(13,15,20,55)
@14,17 SAY "Vigencia hasta:" ctx GET DVIGE
@15,17 say "Monto máximo sin autorizar:" ctx GET MONTO PICTURE "9999.99"
@16,17 SAY "Premio: " ctx GET PREMIO PICTURE "9999.99"
@17,17 say "Páginas:" ctx get numpag picture "99" valid rangos(numpag,3,8)
@18,17 Say "DESTINO [A o B - Disco] [I - Impresora]:" ctx get desti Picture "!" valid desti$"ABI"
@19,17 Say "CPI:" GET VCPI
@20,17 Say "LPI:" GET VLPI
@21,17 Say "COL:" GET VCOL
@22,17 Say "FIL:" GET VFIL
READ
if lastkey()=27
   return
endif
private hoja:=1,enhoja:={0,0,0,0,0,0,0,0}
StrFec :=Str(Day(myDate()),2)+' de '+AllTrim(tMes(Month(myDate())))+' de '+Str(year(myDate()),4)+'.'
select boletin
set filter to imprime<>"N" .and. !("PR"$ntarj)
go top
private n_tar:=0 //contador de registros
oldord=indexord()
set order to 2
go top
while !eof()
   AAdd(antar,boletin->ntarj)
   AAdd(atitu,boletin->titular)
   n_tar++
   dbskip()
   work()
enddo
set order to oldord
// eliminar repetidos
ontarj="zzzzzzzzzzzzzzz"
nelem=n_tar
for i=1 to n_tar
    if antar[i]=ontarj
      aDel(antar,i)
      aDel(atitu,i)
    endif
    ontarj=antar[i]
next
while .t.
   if anTar[nelem]==nil
      nelem--
   else
      exit
   endif
EndDo
anTar:= aSize(anTar,nElem)
aTitu:= aSize(atitu,nElem)
@18,17 say "Tarjetas--> Total:"+alltrim(str(n_tar))+" No Repet.:"+ltrim(str(nelem)) ctx
cantdoc=nelem
select bolecabe
dp_h:=int(cantdoc/((numpag-1)+.8))
/*
if !CmpReturn(dp_h,,1,.t.)
   error("No se tienen previstos "+str(dp_h)," documentos por hoja")
   rest scre from doscre
   select boletin
   set filter to
   select (sl)
   return
endif
*/
if desti=='I'
   startprn(,1)
else
   Set Console Off
   Set Print On
   Set Print to ("F:\BOLETIN.TXT")
   Set Device To Printer
   SetPrc(0,0)
endif
titulo()
?"Este Boletín reemplaza al anterior.  Los Boletines aparecerán en las siguientes fechas: 15 y 30 de cada mes. Si no lo recibió, solicítelo en "+empresa
s=transform(MONTO,"9999.99")
s:=strtran(s,".",",")
?"Monto máximo sin autorizar Pesos... "+s
s=transform(PREMIO,"999.99")
s:=strtran(s,".",",")
?? "  Si recupera una tarjeta que figure en el boletín obtendrá un premio de Pesos:"+s
?"Busque por documento de arriba hacia abajo."
?
dporhoja=vcol*vfil
ncol=vcol
nfil=vfil
Q:=int(dporhoja*0.92)+1  //0.8
Z:=INT(Q/NCOL)  // obtiene un numero entero de filas
enhoja[1]:=Z*NCOL // obtiene paginas 'cuadradas'
cantdoc=cantdoc-enhoja[1]
h:=1
do while cantdoc>0
  h++
  enhoja[h]:=dporhoja
  cantdoc=cantdoc-dporhoja
enddo
// en este momento h contiene el numero de hojas (=4?), y
// enhoja[i], la cantidad de documentos que hay que poner en la hoja i
go top
setCourier(.t.,VCPI)
setlpi(VLPI)
ncr:=0
naimp=1
for i=1 to h
    cskip=enhoja[i]/ncol
    for j=1 to cskip
       r=naimp
       ?
       for k=1 to ncol
             IF naimp<=nelem
                 ??antar[naimp]+""
             endif
             r2=naimp
             naimp+=cskip
       next
       if j#cskip
          naimp:=r
          naimp++
        else
          naimp:=r2
          naimp++
      endif
    next
    if i<h
       if i==1 .or. i==3 .or.i==5 .or. i=7
       ?SPACE(4*vCPI)+"SIGUE AL DORSO ====================>"
       endif
    endif
    if desti=="I"
       eject
       setCourier(.t.,VCPI)
       setlpi(VLPI)
    else
       ?
       ?
       ?
    endif
    if i<h
        titulo()
        setCourier(.t.,vcpi)
        setlpi(vlpi)
    endif
next
if desti$"AB"
   Set Console On
   Set Print Off
   Set Print to
   Set Device To Screen
   Copy file F:\BOLETIN.TXT to (desti+":\BOLETIN.TXT")
else
   //EndPrn(,,,,,pContinuos)
   EndPrn(,,,,,pLaser)
endif
rest scre from doscre
select boletin
set filter to
select (sl)
return

Procedure titulo
setOmega(.t.,12)
setlpi(8)
if hoja==1
   ?? nitalico(nnegrita("FACIL CARD"))
endif
setOmega(.t.,8)
if hoja==1
   ?? "   "
   ??nitalico(nsubraya("BOLETIN PROTECTIVO"))
   ??nitalico("        Hoja No:"+alltrim(str(hoja++)))
   ??nitalico("                              "+Telef)
   ?nitalico("Vigencia hasta el :"+dtoc(dvige)+"  * INCLUSIVE *")
endif
return

******************
Function ControlBoletin()
* Control de altas, bajas y modificaciones al boletin protectivo.
local scr:= saveScreen()
local modo:= 0,aux:= ""
local altas:= bajas:= modi:= 0
hoja:= 1
fec1:= fec2:= myDate()
While .t.
   nRecu(10,10,20,70)
   @ 11,11 Say "Fecha desde:" get fec1 valid !empty(fec1)
   @ 12,11 Say "Fecha hasta:" get fec2 valid fec2>=fec1
   Read
   if lastkey()==27
      exit
   endif
   modo:= Confirm("Listar:",{"Altas","Bajas","Modificaciones","Total"})
   do case
      case modo==0
         exit
      case modo==1
         //altas
         aux:= "modibole->Operacion=='A'"
      case modo==2
         //bajas
         aux:= "modibole->Operacion=='B'"
      case modo==3
         //modificaciones
         aux:= "modibole->Operacion=='M'"
      case modo==4
         //total
         aux:= ".T."
   endcase
   if modibole->(cmpReturn(fec1,,1,.t.)) .and. modibole->fecmod<=fec2
      StartPrn(,1)
      while modibole->(!eof() .and. fecmod<=fec2)
         if &aux
            tituBole()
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
              modibole->UserId
            SetComp(.f.)
            do case
               case modibole->operacion=='A'
                  altas++
               case modibole->operacion=='B'
                  bajas++
               case modibole->operacion=='M'
                  modi++
            endcase
         endif
         modibole->(dbSkip())
      enddo
      ? Replicate("-",80)
      ?
      do case
         case modo==1
            //altas
            ? "Altas:",altas
         case modo==2
            //bajas
            ? "Bajas:",bajas
         case modo==3
            //modificaciones
            ? "Modificaciones:",modi
         case modo==4
            //total
            ? "Altas.........:",altas
            ? "Bajas.........:",bajas
            ? "Modificaciones:",modi
      endcase
      Eject
      EndPrn()
   else
      Error("No hay datos para listar")
   endif
enddo
Restore Screen From Scr
return

Function TituBole()
if hoja==1 .or. prow()>(ObtUltLin()-3)
   if hoja>1
      eject
   endif
   ? nNegrita("INFORME DE MODIFICACIONES AL BOLETIN PROTECTIVO")
   ?
   ? "Periodo:",nNegrita(dtoc(fec1)+"-"+dtoc(fec2)),"          Hoja",Str(Hoja,4)
   ?
   ? Replicate('-',80)
   SetComp(.t.)
   ? " Fecha    Hora Op.     Usuario        Fec.Ant. Fec.Nue. Mot.An. Mot.Nu. *Mot.An. *Mot.Nu. Operador"
   SetComp(.t.)
   ? Replicate('-',80)
   hoja++
endif
Return

Function listagar(xdni)
local lgar:= {xdni}
local tr:= tarjetas->(recno())
local or:= tarjetas->(indexord())
local xtitu,pos
tarjetas->(dbSetOrder(1))
tarjetas->(dbSeek(xdni,.f.))
if tarjetas->titular==tarjetas->dni
   //soy un titular
   //y mis garantes son la lista de adicionales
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
endif
tarjetas->(dbSetOrder(or))
tarjetas->(dbGoto(tr))
Return lgar

Function boleAutom(xmotivo,xdni,solodni,starj)
/*
1 atraso
2 exceso
3 seven
4 extravio/robo
5 baja/devuelta
6 no autorizado
7 cobrador
8 extrajudicial
9 abogado
10 incobrable
11 garantia
12 tarjeta sin activar
13 Credito
14 Fallecido
*/
local ldni:= {},i,xoper,rta:= .f.,trn:= tarjetas->(recno())
local tor:= tarjetas->(indexord())
if solodni==nil
   solodni:= .f.
endif
if !solodni //cambiado 21/10/2004
   ldni:= listagar(xdni)
else
   ldni:= {xdni}
endif
tmotivo:= xmotivo
if xmotivo==14
   amotivo:= 6
else
   amotivo:= xmotivo
endif
for i:= 1 to len(ldni)
   if solodni
      xxok:= tarjetas->(cmpreturn(starj,,3,.f.))
   else
      xxok:= tarjetas->(cmpreturn(ldni[i],,1,.f.))
   endif
   if xxok
      if tarjetas->dni==tarjetas->titular
         xmotivo:= tmotivo
      else
         xmotivo:= amotivo
      endif
      if boletin->(cmpreturn(tarjetas->ntarj,,1,.f.))
         // ya esta en boletin
         do case
         case boletin->codigo==6 .or. boletin->codigo==4 .or. boletin->codigo==5 .or. boletin->codigo==14
            //no toco esta tarjeta
            loop
         endcase
         boletin->(nrLock())
         xOper:= "M"
         do case
         case xmotivo==1
            xxmotivo:= "ATRASO"
         case xmotivo==2
            xxmotivo:= "EXCESO"
         case xmotivo==3
            xxmotivo:= "SEVEN"
            //si el nuevo motivo es seven
            //y ya figura en boletin
            //no toco esta tarjeta
            loop
         case xmotivo==4
            xxmotivo:= "EXT/R."
         case xmotivo==5
            xxmotivo:= "DEVUEL"
         case xmotivo==6
	    if tmotivo==14
	       xxmotivo:= "DEF.TIT"
	    else
               xxmotivo:= "NO AUT"
	    endif
         case xmotivo==7
            xxmotivo:= "COBRAD"
         case xmotivo==8
            xxmotivo:= "EXTRAF"
         case xmotivo==9
            xxmotivo:= "ABOGAD"
         case xmotivo==10
            xxmotivo:= "INCOBR"
         case xmotivo==11
            xxmotivo:= "GARANT"
         case xmotivo==12
            xxmotivo:= "S.ACT."
         case xmotivo==13
            xxmotivo:= "CREDI."
         case xmotivo==14
            xxmotivo:= "FALLE."
         endcase
      else
         // no esta en boletin
         boletin->(ndbAppend())
         xOper:= "A"
         do case
         case xmotivo==1
            xxmotivo:= "ATRASO"
         case xmotivo==2
            xxmotivo:= "EXCESO"
         case xmotivo==3
            xxmotivo:= "SEVEN"
         case xmotivo==4
            xxmotivo:= "EXT/R."
         case xmotivo==5
            xxmotivo:= "DEVUEL"
         case xmotivo==6
	    if tmotivo==14
	       xxmotivo:= "DEF.TIT"
	    else
               xxmotivo:= "NO AUT"
	    endif
         case xmotivo==7
            xxmotivo:= "COBRAD"
         case xmotivo==8
            xxmotivo:= "EXTRAF"
         case xmotivo==9
            xxmotivo:= "ABOGAD"
         case xmotivo==10
            xxmotivo:= "INCOBR"
         case xmotivo==11
            xxmotivo:= "GARANT"
         case xmotivo==12
            xxmotivo:= "S.ACT."
         case xmotivo==13
            xxmotivo:= "CREDI."
         case xmotivo==14
            xxmotivo:= "FALLE."
         endcase
      endif
      rta:= .t.
      nuemot:= xmotivo
      oldmot:= boletin->codigo
      replace boletin->ntarj   with tarjetas->ntarj
      replace boletin->titular with tarjetas->titular
      replace boletin->codigo  with xmotivo
      replace boletin->motivo  with xxmotivo
      //sacado 25/08/2006
      /*
      if right(boletin->ntarj,2)=="PR"
         replace boletin->imprime with "N"
      endif
      */
      if nuemot!=oldmot
         modibole->(ndbappend())
         replace modibole->Fecmod     with myDate(),;
                 modibole->horamod    with left(time(),5),;
                 modibole->UserId     with n_UserId(),;
                 modibole->Operacion  with xOper,;
                 modibole->ntarj      with tarjetas->ntarj,;
                 modibole->VieNMotiv  with oldmot,;
                 modibole->NueNMotiv  with nuemot,;
                 modibole->viefec     with boletin->fecha
         modibole->(ndbunlock())
         modibole->(dbcommit())
      endif
      replace boletin->userid with n_UserID()
      if empty(boletin->fecha) .or. oldMot<>0
         replace boletin->fecha with myDate()
      endif
      boletin->(ndbunlock())
      boletin->(dbcommit())
   endif
endfor
tarjetas->(dbgoto(trn))
tarjetas->(dbSetOrder(tor))
return rta

Function bajaAutom(ndni)

   boletin->(dbSetOrder(2))
   if boletin->(cmpreturn(ndni,,2,.f.))
      while boletin->(!Eof() .and. titular==ndni)
         if boletin->(((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13) .and. imprime$" S")
             boletin->(nrlock())
             modibole->(ndbappend())
             replace modibole->Fecmod with myDate(),modibole->horamod with left(time(),5),;
                     modibole->UserId with "autom",modibole->Operacion with "B",;
                     modibole->ntarj with boletin->ntarj,modibole->VieMotiv with boletin->motivo,;
                     modibole->VieFec with boletin->fecha,;
                     modibole->VieNMotiv with boletin->codigo
             modibole->(ndbunlock())
             modibole->(dbcommit())
             replace boletin->userid with n_UserID()
             boletin->(dbDelete())
             boletin->(ndbunlock())
             boletin->(dbcommit())
         endif
         boletin->(dbSkip())
      enddo
   endif
   boletin->(dbSetOrder(1))
   Return

