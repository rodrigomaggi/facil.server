#include "print.ch"
#include "inkey.ch"


Procedure main()
Local op:= 1

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

carred(.f.)

plaser:= GetPRN("LASER")
prndef(plaser)

While .t.
   cls
   nRecu(1,1,5,14)
   @ 2,2 PROMPT "CARGA       "
   @ 3,2 PROMPT "IMP/SERV    "
   @ 4,2 PROMPT "VENCIMIENTOS"
   MENU TO OP
   if op==0
      exit
   endif
   do case
   case op==1
      carga()
   case op==2
      abm_entidad()
   case op==3
      vencimientos()
   endcase
enddo   
Return

Procedure carga()
local xserv:= 0         
local xcomp:= space(15)
local cID:= space(15)
local cPer1:= substr(dtoc(myDate()),4)
Local cPer2:= substr(dtoc(myDate()),4)
Local tope:= ctod("01/11/2005")
While .t.
   nRecu(5,5,20,70,"CARGA DE PAGOS")
   @ 8,6 Say "   Servicio:" get xserv Picture "9999999999" valid ayuprov(@xserv)
   @ 9,6 Say "Comprobante:" get xcomp Picture "@!" valid !empty(xcomp) .and. !impuesto->(cmpreturn(str(xServ,10)+xcomp,,1,.f.))   
   @10,6 Say "         ID:" get cID   Picture "@!" valid ayuSubCuentas(cID,xServ,@tope)
   @11,6 Say "    Periodo:" get cPer1 Picture "99/9999" valid ctod("01/"+cper1)>=tope 
   @12,6 Say "      Hasta:" get cPer2 Picture "99/9999" when {|| cPer2:= cPer1,.t.} valid ctod("01/"+cper2)>=ctod("01/"+cper1)
   read
   if lastkey()==27
      exit
   endif
   //controlar si el periodo no esta pagado y si no se esta salteando algun periodo
   impuesto->(dbsetorder(2))
   auxper:= tope
   While auxper<ctod("01/"+cper1)
       if !impuesto->(dbseek(str(xserv,10)+cID+dtos(auxper),.f.))
          Error("Falta pagar Periodo",substr(dtoc(auxper),4))
       endif       
       auxper:= incmonth(auxper,1)
   enddo 
   //controlar que el periodo marcado no este ya abonado
   auxper:= ctod("01/"+cper1)
   While auxper<=ctod("01/"+cper2)
       if impuesto->(dbseek(str(xserv,10)+cID+dtos(auxper),.f.))
          Error("Ya esta abonado el Periodo",substr(dtoc(auxper),4))
       endif       
       auxper:= incmonth(auxper,1)
   enddo 
   impuesto->(dbsetorder(1))
   if confirm("Confirma carga de Datos",{"No","Si"})==2
      auxper:= ctod("01/"+cper1)
      While auxper<=ctod("01/"+cper2)
          impuesto->(ndbappend())
	  impuesto->serv_id := xserv
	  impuesto->id:= cID
	  impuesto->periodo:= auxper
	  impuesto->comp:= xcomp
	  impuesto->fecha:= mydate()
          auxper:= incmonth(auxper,1)
      enddo 
   endif      
   //      
enddo
return

Procedure abm_entidad()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"ID"                  ,"V","ID"             ,"9999999999"    ,".T.",".T."               ,"NuevoId()" })
aAdd(aDatos,{"ENTIDAD"             ,"M","NOMBRE"         ,"@!"            ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"SUBCUENTAS"          ,"F","'ENTER'"        ,"@!"            ,"SubCuentas(id)",".T."        ,Nil   })


aAdd(aIndices,{"NOMBRE:",2,'',.f.,.f.})
aAdd(aIndices,{"ID:"    ,1,'',.t.,.t.})

eproveed->(abmTabla(,,,,aDatos,2,,aIndices))

return

Function subcuentas(x)

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"PROVEEDOR"           ,"V","PROV_ID"             ,"9999999999"         ,".T.",".T."  ,"EPROVEED->ID"    })
aAdd(aDatos,{"ID"                  ,"M","ID"                  ,"@!"                 ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"PERSONA"             ,"M","PERSONA"             ,"@!"                 ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"FEC.ALTA"            ,"M","FECHA"               ,""                   ,".T.",".T."  ,"myDate()"   })

aAdd(aIndices,{"ID:",eservper->(indexcount())+1,'',.t.,.t.})

eservper->(abmTabla(,,,,aDatos,0,,aIndices,nil,{2,Str(x,10),"prov_id=="+AllTrim(Str(x,10)),".t.","ID"}))

Return nil

Function AyuSubCuentas(x,nProv_Id,t)
local rta:= .f.
if empty(x)
   xxProv_id:= nProv_id
   eservper->(dbSetFilter({|| prov_id==xxProv_id}))
   ayuda2("CODIGO DESCRIPCION","ID+'¦'+PERSONA","ID+chr(13)","ESERVPER",{{"Código:",1}})
   eservper->(dbclearfil())
   rta:= .f.
else
   rta:= eservper->(cmpReturn(str(nProv_id,10)+x,,4,.f.))
   if rta
      @ row(),col()+2 Say eservper->persona
      t:= fstday(fstday(eservper->fecha)-1)
   endif      
endif

Return rta


Function NuevoId()
local rta
local rn:= recno()
local or:= indexord()
dbsetorder(1)
dbgobottom()
rta:= id+1
dbSetOrder(or)
dbGoto(rn)
return rta

Function ayuprov(x)
local ca:= select()
local rta:= .f.
if x==0
   if ayuda2("ID ENTIDAD","STR(ID)+'¦'+NOMBRE",,"eproveed",{{"Nombre:",2},{"Código:",1}})
      x:= eproveed->id
      rta:= .t.
   else
      rta:= .f.
   endif
else
   if eproveed->(cmpreturn(x,,1,.f.))
      rta:= .t.
   else
      rta:= .f.
   endif
endif
return rta

Procedure vencimientos()
//ver los vencimientos pagados y no pagados en un mes
cPer:= "  /    "
while .t.
   nrecu(5,5,10,70)
   @ 6,6 Say "Periodo:" Get cPer valid !empty(ctod("01/"+cPer)) Picture "99/9999"
   read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   aProv:= {}
   eproveed->(dbsetorder(1))
   eproveed->(dbgotop())
   while eproveed->(!eof())
      aAdd(aProv,{eproveed->id,.f.})
      eproveed->(dbskip())
   enddo
   ? "Periodo:",cPer
   impuesto->(dbsetorder(3)) //ordenado por periodo + proveedor + id
   impuesto->(dbSeek(dtos(ctod("01/"+cPer)),.f.))
   while impuesto->(!eof() .and. periodo==ctod("01/"+cPer))
      xprov:= impuesto->serv_id
      xpos:= aScan(aProv,{|x| x[1]==xprov})
      if xpos>0
         aProv[xpos,2]:= .t.
      endif
      ? "Proveedor:",xprov,eproveed->(cmpreturn(xprov,{|| nombre},1,.f.))
      ? "-----------------------------------------------------------------------------------"
      ? "ID              COMPROBANTE     FEC.PAGO PERSONA"
      ? "-----------------------------------------------------------------------------------"
      aServ:= {}
      eservper->(dbsetOrder(2))
      eservper->(dbseek(str(xprov,10),.f.))
      while eservper->(!eof() .and. prov_id==xprov)
         if fstday(fstday(eservper->fecha)-1)>=ctod("01/"+cPer)
            eservper->(aAdd(aServ,{ID,PERSONA,.F.}))
	 endif    
	 eservper->(dbskip())
      enddo
      while impuesto->(!eof() .and. periodo==ctod("01/"+cPer) .and. xprov==serv_id)
         ? impuesto->id,impuesto->comp,impuesto->fecha
	 xpos:= ascan(aServ,{|x| x[1]==impuesto->id})
	 if xpos==0
	    ?? " ID no registrado"
	 else
	    ?? "",aServ[xpos,2]
	    aServ[xpos,3]:= .t.
	 endif   
         impuesto->(dbskip())
      enddo	 
      for s:= 1 to len(aServ)
         if !aServ[s,3]
	    ? aServ[s,1],"  FALTA PAGAR  ",space(8),aServ[s,2]
	 endif
      endfor      
      ? "-----------------------------------------------------------------------------------"
   enddo
   for p:= 1 to len(aProv)
      if !aProv[p,2]
         //este proveedor no se pago
	 xprov:= aProv[p,1]
         ? "Proveedor:",xprov,eproveed->(cmpreturn(xprov,{|| nombre},1,.f.))
         ? "-----------------------------------------------------------------------------------"
         ? "ID              COMPROBANTE     FEC.PAGO PERSONA"
         ? "-----------------------------------------------------------------------------------"
         eservper->(dbsetOrder(2))
         eservper->(dbseek(str(xprov,10),.f.))
         while eservper->(!eof() .and. prov_id==xprov)
	    ? eservper->id,"  FALTA PAGAR  ",space(8),eservper->persona
            eservper->(dbskip())
         enddo	 
      endif
   endfor
   eject
   endprn()
enddo


return