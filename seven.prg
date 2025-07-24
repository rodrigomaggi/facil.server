#include "print.ch"
#include "inkey.ch"

Function ActuFCli(xmodo)
local rta:= .f.
local scr:= savescreen()
local xnom:= fcli->nombre
local xsexo:= fcli->sexo
local xtipodoc:= 3
local xdomicilio:= fcli->domicilio
local xcuit:= fcli->cuit
local xbarrio:= fcli->barrio
local xLocalidad:= fcli->localidad
local xprovincia:= fcli->provincia
local xcodpost:= fcli->codpost
local xmail:= fcli->mail
local xfecnac:= fcli->fecnac
local xtelefono:= fcli->telefono
local xcuitemp:= fcli->cuitemp
local xdni:= fcli->dni
local xindep:= fcli->indep
local xnom1:= fcli->nombre1
local xnom2:= fcli->nombre2
local xsexo2:= fcli->sexo2
local xcuit2:= fcli->cuit2
local xdni2:= fcli->dni2

empre_ch->(dbseek(xcuitemp,.f.))
auxemp:= empre_ch->nombre

nrecu(5,5,24,80,"ACTUALIZA DATOS DE CLIENTE DE CHEQUES DE TERCEROS")
if xmodo
   @ 8,6 Say "Cheque: "+cheq_ter->nrocheque
endif
if empty(xnom1)
	xnom1:= xnom
endif
@ 9,6 Say "CLIENTE:" Get xNom Picture "@!" valid !empty(xNom)
@10,6 Say "CUIT:" get xcuit Picture "99-99999999-9" valid valicuit(xcuit,.f.)
@10,40 Say "DNI:" get xdni Picture "99999999" valid xdni==0 .or. xdni==val(substr(xcuit,4,8)) when !empty(xcuit)
@11,6 Say "NOMBRE:" get xnom1 Picture "@!" valid !empty(xnom1)
@11,55 Say "Sexo:(MFE)" Get xSexo Picture "!" valid if(xdni==0,xSexo=="E",xSexo$"MF")
@12,6 Say "Domicilio:" Get xDomicilio Picture "@!"
@13,6 Say "Barrio:" Get xBarrio  Picture "9999"   Valid {|| xx:= ayuBarrio2(@xBarrio),xx:= if(!xx,xx:=Carga_Barrios(@xBarrio),xx), if(xx,Say(BARRIOS->DESCRIP,13,32),Say(Space(25),13,32)), xx}
@14,6 Say "Localidad:" Get xLocalidad Picture "@!"
@15,6 Say "Codigo Postal:" Get xcodpost Picture "9999999999" valid xcodpost>0
@16,6 Say "Provincia:" Get xprovincia Picture "@!"
@17,6 Say "Mail:" Get xmail Picture "@!"
@18,6 Say "Fecha Nacimiento:" Get xFecNac
@19,6 Say "Telefono:" Get xTelefono
@20,6 Say "Independiente/Empleado:" Get xIndep Picture "!" valid xIndep$"IE" when xsexo$"MF"
@21,6 Say "Empresa CUIT:" get xcuitemp picture "99-99999999-9" when xSexo$"MF" .and. xIndep=="E" valid valiemp(@xcuitemp,@auxemp)
@21,34 Say auxemp
@22,6 Say "CUIT:" get xcuit2 Picture "99-99999999-9" valid valicuit(xcuit2,.f.) .or. empty(xcuit2)
@22,40 Say "DNI:" get xdni2 Picture "99999999" valid xdni2==0 .or. xdni2==val(substr(xcuit2,4,8)) when !empty(xcuit2)
@23,6 Say "NOMBRE:" get xnom2 Picture "@!" valid !empty(xnom2) when !(empty(xcuit2) .and. empty(xdni2))
@23,55 Say "Sexo:(MFE)" Get xSexo2 Picture "!" valid if(xdni2==0,xSexo2=="E",xSexo2$"MF") when !(empty(xcuit2) .and. empty(xdni2))
read
rta:= .f.
if lastkey()==13
    @ 20,34 Say auxemp
   if confirm("Confirma cambios:",{"Si","No"})==1
      fcli->(nrlock())
      fcli->cuit := xcuit
      fcli->dni := xdni
      fcli->tipodoc:= 3
      fcli->nombre := xNom
      fcli->nombre1 := xNom1
      fcli->sexo := xsexo
      fcli->domicilio := xdomicilio
      fcli->barrio := xbarrio
      fcli->localidad := xlocalidad
      fcli->codpost := xcodpost
      fcli->provincia := xprovincia
      fcli->mail := xmail
      fcli->fecnac := xfecnac
      fcli->telefono := xtelefono
      fcli->cuitemp:= xcuitemp
      fcli->indep:= xindep
      fcli->cuit2 := xcuit2
      fcli->dni2 := xdni2
      fcli->nombre2 := xNom2
      fcli->sexo2 := xsexo2
      fcli->(dbunlock())
      fcli->(dbcommit())
      rta:= .t.
   endif
endif
restore screen from scr
return rta

Function valiemp(x,auxemp)
local rta:= .f.
local xnombre
local xtelefono
local xdomicilio
local xbarrio
local xlocalidad
local xprovincia
local xcodpost
local scr:= savescreen()
local getlist:= {}
local empfound

rta:= valicuit(x,.f.)
if rta
    //buscar si existe dicha empresa
    empfound:= empre_ch->(dbseek(x,.f.))
    xnombre:= empre_ch->nombre
    xtelefono:= empre_ch->telefono
    xdomicilio:= empre_ch->domicilio
    xbarrio:= empre_ch->barrio
    xlocalidad:= empre_ch->localidad
    xprovincia:= empre_ch->provincia
    xcodpost:= empre_ch->codpost
    auxemp:= xnombre
    nRecu(10,10,19,70)
    @ 11,11 Say "CUIT:" get x when .f.
    @ 12,11 Say "EMPRESA:" get xnombre Picture "@!" valid !empty(xnombre)
    @ 13,11 Say "TELEFONO:" get xtelefono Picture "@!" valid !empty(xtelefono)
    @ 14,11 Say "DOMICILIO:" get xdomicilio Picture "@!" valid !empty(xdomicilio)
    @ 15,11 Say "BARRIO:" get xbarrio Picture "@!" valid !empty(xbarrio)
    @ 16,11 Say "LOCALIDAD:" get xlocalidad Picture "@!" valid !empty(xlocalidad)
    @ 17,11 Say "PROVINCIA:" get xprovincia Picture "@!" valid !empty(xprovincia)
    @ 18,11 Say "COD.POSTAL:" get xcodpost Picture "@!" valid !empty(xcodpost)
    read
    if lastkey()==13
	rta:= .t.
	if empfound
	    empre_ch->(nrlock())
	else
	    empre_ch->(ndbappend())
	endif
	empre_ch->cuit:= x
	empre_ch->nombre:= xnombre
	empre_ch->telefono:= xtelefono
	empre_ch->domicilio:= xdomicilio
	empre_ch->barrio:= xbarrio
	empre_ch->localidad:= xlocalidad
	empre_ch->provincia:= xprovincia
	empre_ch->codpost:= xcodpost
	empre_ch->(dbunlock())
	empre_ch->(dbcommit())	
	auxemp:= xnombre
    else
	if empfound
	    rta:= .t.
	else
	    rta:= .f.
	endif
    endif    
endif
restore screen from scr
Return rta

Procedure ActuBaseCHT()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

FACIL:= "/datos/sistema/facil/"
nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
cli:= 0
while .t.
   nRecu(2,5,4,70)
   @3,6 Say "Cliente:" get cli Picture "99999999" valid fayucli(@cli)
   Read
   if lastkey()==27
      exit
   endif
   ActuFCli(.f.)
enddo
Return

*****************
Procedure ChequesSeven()
Local aSol
Local aGar

FACIL:= "/datos/sistema/facil/"
nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
aStatus:= {"CART","TRAN","EGRE","DEV.","REC.","ABO.","RE.A"}

   xfechatope:= lstday(ctod("01/"+strzero(month(mydate()),2)+"/"+str(year(mydate())-5,4)))
   
   aSol:= {}
   aGar:= {}
   xcheq:= "CHEQ.DV" //"CH:"+nrocheque

   select cheq_ter
   dbSetOrder("FECHACAR")
   dbgotop()
   while !eof()
      xst:= chtStatus()

      if (xst==4 .and. dev_fecin<mydate()-30) .or. xst==6
         //devuelto o abogado
	 //tiene q ir al seven...
	 //primero ver si ya no esta en seven
	 if xst==6
	    if dev_fecin<xfechatope
		xcheq:= "CHE.JG"
	    else
		xcheq:= "CHEQ.JG"
	    endif
	 else
	    if dev_fecin<xfechatope
		xcheq:= "CHE.DV"
	    else
		xcheq:= "CHEQ.DV"
	    endif
	 endif
	 chCli()
	 xdni:= val(substr(fcli->cuit,4,8))
	 scli:= fcli->nombre
	 cc:= fcli->cuit
	 if fcli->controlsev<>"N" .and. xdni>100000 .and. val(left(cc,2))>=20 .and. val(left(cc,2))<30
	    if !estaEnSeven(xdni,xcheq+strzero(xdni,8))
	       //mandar al seven
	       
	       if empty(fcli->sexo)
	          rta:= ActuFCli(.t.)
		  if rta
	    	     if fcli->sexo$"MF"
            	        xdni:= val(substr(fcli->cuit,4,8))
            	        cc:= fcli->cuit
	                if !(xdni>100000 .and. val(left(cc,2))>=20 .and. val(left(cc,2))<30)
		    	    rta:= .f.
		        endif
		     else
		        rta:= .f.
		     endif
		  endif
	       else
	    	  if fcli->sexo$"MF"
  	             rta:= .t.
		  else
		     rta:= .f.
		  endif
	       endif

               if rta
                  xnom:= fcli->nombre
                  xdom:= fcli->domicilio
                  xtip:=  str(fcli->tipodoc) 
                  xsexo:= fcli->sexo 
		  
		  xpos:= aScan(aSol,{|x| x[1]==fcli->(recno())})
		  if xpos==0
  		     aAdd(aSol,{fcli->(recno()),xdni,.f.,.f.,.f.,.f.,.f.,.f.,.f.,.f.})
		     xpos:= len(aSol)
		  endif
		  if xst==4
		     aSol[xpos,3]:= .t.
     	             aSol[xpos,7]:= .f.
		  endif
		  if xst==6
		     aSol[xpos,4]:= .t.
     	             aSol[xpos,8]:= .f.
		  endif
	       endif
	    else
	       //esta en seven   
   	       xpos:= aScan(aSol,{|x| x[1]==fcli->(recno())})
	       if xpos==0
  	          aAdd(aSol,{fcli->(recno()),xdni,.f.,.f.,.f.,.f.,.f.,.f.,.f.,.f.})
	          xpos:= len(aSol)
	       endif
	       if xst==4
	          aSol[xpos,3]:= .t.
	          aSol[xpos,7]:= .t.
	       endif
	       if xst==6
	          aSol[xpos,4]:= .t.
	          aSol[xpos,8]:= .t.
	       endif
	    endif
	 endif
	 cldni:= xdni
	 
	 chLib()
	 xdni:= val(substr(fcli->cuit,4,8))
	 scli:= fcli->nombre
	 cc:= fcli->cuit
	 if fcli->controlsev<>"N" .and. xdni<>cldni .and. xdni>100000 .and. val(left(cc,2))>=20 .and. val(left(cc,2))<30
	    if !estaEnSeven(xdni,xcheq+strzero(xdni,8))
	       //mandar al seven

	       if empty(fcli->sexo)
	          rta:= ActuFCli(.t.)
		  if rta
	    	     if fcli->sexo$"MF"
            	        xdni:= val(substr(fcli->cuit,4,8))
            	        cc:= fcli->cuit
	                if !(xdni>100000 .and. val(left(cc,2))>=20 .and. val(left(cc,2))<30)
		    	    rta:= .f.
		        endif
		     else
		        rta:= .f.
		     endif
		  endif
	       else
	    	  if fcli->sexo$"MF"
  	             rta:= .t.
		  else
		     rta:= .f.
		  endif
	       endif

               if rta
                  xnom:= fcli->nombre
                  xdom:= fcli->domicilio
                  xtip:=  str(fcli->tipodoc)
                  xsexo:= fcli->sexo

		  xpos:= aScan(aGar,{|x| x[1]==fcli->(recno())})
		  if xpos==0
  		     aAdd(aGar,{fcli->(recno()),xdni,.f.,.f.,.f.,.f.,.f.,.f.,.f.,.f.})
		     xpos:= len(aGar)
		  endif
		  if xst==4
		     aGar[xpos,3]:= .t.
   	             aGar[xpos,7]:= .f.		  
		  endif
		  if xst==6
		     aGar[xpos,4]:= .t.
   	             aGar[xpos,8]:= .f.		  
		  endif
	       endif    	  
	    else
	       //esta en el seven   
	       xpos:= aScan(aGar,{|x| x[1]==fcli->(recno())})
	       if xpos==0
  	          aAdd(aGar,{fcli->(recno()),xdni,.f.,.f.,.f.,.f.,.f.,.f.,.f.,.f.})
	          xpos:= len(aGar)
	       endif
	       if xst==4
	          aGar[xpos,3]:= .t.
   	          aGar[xpos,7]:= .t.		  
	       endif
	       if xst==6
	          aGar[xpos,4]:= .t.
 	          aGar[xpos,8]:= .t.		  
	       endif
	    endif
	 endif
      endif
      if xst==5 .or. xst==7
	 if xst==7
	    if dev_fecin<xfechatope
		xcheq:= "CHE.JG"
	    else
		xcheq:= "CHEQ.JG"
	    endif
	 else
	    if dev_fecin<xfechatope
		xcheq:= "CHE.DV"
	    else
		xcheq:= "CHEQ.DV"
	    endif
	 endif
         //dar de baja
	 chCli()
	 xdni:= val(substr(fcli->cuit,4,8))
         if estaEnSeven(xdni,xcheq+strzero(xdni,8))
            //sacar del seven
                  xnom:= fcli->nombre
                  xdom:= fcli->domicilio
                  xtip:=  str(fcli->tipodoc)
                  xsexo:= fcli->sexo
		  
		  xpos:= aScan(aSol,{|x| x[1]==fcli->(recno())})
		  if xpos==0
  		     aAdd(aSol,{fcli->(recno()),xdni,.f.,.f.,.f.,.f.,.f.,.f.,.f.,.f.})
		     xpos:= len(aSol)
		  endif
  	          if xst==5
		     aSol[xpos,5]:= .t.
		     aSol[xpos,7]:= .t.
		  endif
		  if xst==7
		     aSol[xpos,6]:= .t.
 		     aSol[xpos,8]:= .t.
		  endif
		  
         else
		  xpos:= aScan(aSol,{|x| x[1]==fcli->(recno())})
		  if xpos==0
  		     aAdd(aSol,{fcli->(recno()),xdni,.f.,.f.,.f.,.f.,.f.,.f.,.f.,.f.})
		     xpos:= len(aSol)
		  endif
  	          if xst==5
		     aSol[xpos,5]:= .t.
		     aSol[xpos,7]:= .f.
		  endif
		  if xst==7
		     aSol[xpos,6]:= .t.
		     aSol[xpos,8]:= .f.
		  endif
	 endif
	 cldni:= xdni
	 chLib()
	 xdni:= val(substr(fcli->cuit,4,8))
	 if xdni<>cldni
            if estaEnSeven(xdni,xcheq+strzero(xdni,8))
               //sacar del seven
                  xnom:= fcli->nombre
                  xdom:= fcli->domicilio
                  xtip:=  str(fcli->tipodoc)
                  xsexo:= fcli->sexo

		  xpos:= aScan(aGar,{|x| x[1]==fcli->(recno())})
		  if xpos==0
  		     aAdd(aGar,{fcli->(recno()),xdni,.f.,.f.,.f.,.f.,.f.,.f.,.f.,.f.})
		     xpos:= len(aGar)
		  endif
		  if xst==5
		     aGar[xpos,5]:= .t.
     	             aGar[xpos,7]:= .t.
		  endif
		  if xst==7
		     aGar[xpos,6]:= .t.
     	             aGar[xpos,8]:= .t.
		  endif
            else
		  xpos:= aScan(aGar,{|x| x[1]==fcli->(recno())})
		  if xpos==0
  		     aAdd(aGar,{fcli->(recno()),xdni,.f.,.f.,.f.,.f.,.f.,.f.,.f.,.f.})
		     xpos:= len(aGar)
		  endif
		  if xst==5
		     aGar[xpos,5]:= .t.
       	             aGar[xpos,7]:= .f.
		  endif
		  if xst==7
		     aGar[xpos,6]:= .t.
       	             aGar[xpos,8]:= .f.
		  endif
   	    endif
	 endif

      endif
      work()
      dbskip()
   enddo
   
   /*
   3 --- devuelto
   4 --- en abogado
   5 --- recup
   6 --- recup abog   
   7 --- esta en seven por ch dev 
   8 --- esta en seven por ch abo
   */
   for xpos:= 1 to len(aSol)
      if aSol[xpos,3] .and. !aSol[xpos,7]
         xcheq:= "CHEQ.DV"
         
         //mandar al seven como moroso por cheque devuelto
	 	 fcli->(dbgoto(aSol[xpos,1]))
	 
         xnom:= fcli->nombre
         xdom:= fcli->domicilio
         xtip:=  str(fcli->tipodoc) 
         xsexo:= fcli->sexo 
	 	 xdni:= aSol[xpos,2]
		  
         seven->(ndbAppend())
         seven->ADHERENTE   := "1813"
         seven->NRO_DOCUME  := strzero(xdni,8)
         seven->NRO_CREDIT  := cinco(xcheq+strzero(xdni,8),seven->NRO_DOCUME)
   
         seven->TIPO        := xtip
         seven->SEXO        := xsexo
         seven->AYN         := xnom
         seven->DOMICILIO   := xdom
	       
         seven->CODIGO_COB  := "M "
	       
         seven->FECHA_INGR  := myDate()
         seven->CODIGO_ACT  := "0"
         seven->AVAL        := "05"
         seven->BARRIO      := barrios->(cmpReturn(fcli->barrio,{|| descrip },1,.f.))
         seven->LOCALIDAD   := fcli->localidad
         seven->CPOSTAL     := allTrim(str(fcli->codpost))
         seven->PROVINCIA   := fcli->provincia
         seven->(ndbunlock())
   	 seven->(dbcommit())

      else
         if !aSol[xpos,3] .and. aSol[xpos,5] .and. !aSol[xpos,4] .and. aSol[xpos,7]
            //sacar por cheque dev recuperado y no tiene mas cheques devueltos
	    //si no tiene cheques devueltos pero tiene todavia cheques en abogado
	    //tampoco lo doy de baja
    	    xcheq:= "CHEQ.DV"
	    
  	    fcli->(dbgoto(aSol[xpos,1]))
	 
            xnom:= fcli->nombre
            xdom:= fcli->domicilio
            xtip:=  str(fcli->tipodoc) 
            xsexo:= fcli->sexo 
	    xdni:= aSol[xpos,2]
		  
            seven->(ndbAppend())
            seven->ADHERENTE   := "1813"
            seven->NRO_DOCUME  := strzero(xdni,8)
            seven->NRO_CREDIT  := cinco(xcheq+strzero(xdni,8),seven->NRO_DOCUME,.t.)
   
            seven->TIPO        := xtip
            seven->SEXO        := xsexo
            seven->AYN         := xnom
            seven->DOMICILIO   := xdom
	       
            seven->CODIGO_COB  := "M "
	       
            seven->FECHA_INGR  := myDate()
            seven->CODIGO_ACT  := "1"
            seven->AVAL        := "05"
            seven->BARRIO      := barrios->(cmpReturn(fcli->barrio,{|| descrip },1,.f.))
            seven->LOCALIDAD   := fcli->localidad
            seven->CPOSTAL     := allTrim(str(fcli->codpost))
            seven->PROVINCIA   := fcli->provincia
            seven->(ndbunlock())
   	    seven->(dbcommit())
	 endif
      endif
      if aSol[xpos,4] .and. !aSol[xpos,8]
         //mandar al seven como moroso por cheque en abogado
         xcheq:= "CHEQ.JG"
	 
	 fcli->(dbgoto(aSol[xpos,1]))
	 
         xnom:= fcli->nombre
         xdom:= fcli->domicilio
         xtip:=  str(fcli->tipodoc) 
         xsexo:= fcli->sexo 
	 	 xdni:= aSol[xpos,2]
		  
         seven->(ndbAppend())
         seven->ADHERENTE   := "1813"
         seven->NRO_DOCUME  := strzero(xdni,8)
         seven->NRO_CREDIT  := cinco(xcheq+strzero(xdni,8),seven->NRO_DOCUME)
   
         seven->TIPO        := xtip
         seven->SEXO        := xsexo
         seven->AYN         := xnom
         seven->DOMICILIO   := xdom
	       
         seven->CODIGO_COB  := "AJ"
	       
         seven->FECHA_INGR  := myDate()
         seven->CODIGO_ACT  := "0"
         seven->AVAL        := "05"
         seven->BARRIO      := barrios->(cmpReturn(fcli->barrio,{|| descrip },1,.f.))
         seven->LOCALIDAD   := fcli->localidad
         seven->CPOSTAL     := allTrim(str(fcli->codpost))
         seven->PROVINCIA   := fcli->provincia
         seven->(ndbunlock())
   	 seven->(dbcommit())
      else
   /*
   3 --- devuelto
   4 --- en abogado
   5 --- recup
   6 --- recup abog   
   7 --- esta en seven por ch dev 
   8 --- esta en seven por ch abo
   */
         if aSol[xpos,6]  .and. !aSol[xpos,4] .and. aSol[xpos,8]
            //sacar por cheque recuperado y no tiene mas cheques en abogado
            xcheq:= "CHEQ.JG"
	    
  	    fcli->(dbgoto(aSol[xpos,1]))
	 
            xnom:= fcli->nombre
            xdom:= fcli->domicilio
            xtip:=  str(fcli->tipodoc) 
            xsexo:= fcli->sexo 
	    xdni:= aSol[xpos,2]
		  
            seven->(ndbAppend())
            seven->ADHERENTE   := "1813"
            seven->NRO_DOCUME  := strzero(xdni,8)
            seven->NRO_CREDIT  := cinco(xcheq+strzero(xdni,8),seven->NRO_DOCUME,.t.)
   
            seven->TIPO        := xtip
            seven->SEXO        := xsexo
            seven->AYN         := xnom
            seven->DOMICILIO   := xdom
	       
            seven->CODIGO_COB  := "AJ"
	       
            seven->FECHA_INGR  := myDate()
            seven->CODIGO_ACT  := "1"
            seven->AVAL        := "05"
            seven->BARRIO      := barrios->(cmpReturn(fcli->barrio,{|| descrip },1,.f.))
            seven->LOCALIDAD   := fcli->localidad
            seven->CPOSTAL     := allTrim(str(fcli->codpost))
            seven->PROVINCIA   := fcli->provincia
            seven->(ndbunlock())
   	    seven->(dbcommit())
	 endif	 
      endif
   endfor

   for xpos:= 1 to len(aGar)
      if aGar[xpos,3] .and. !aGar[xpos,7]
         xcheq:= "CHEQ.DV"
         
         //mandar al seven como moroso por cheque devuelto
	 fcli->(dbgoto(aGar[xpos,1]))
	 
         xnom:= fcli->nombre
         xdom:= fcli->domicilio
         xtip:=  str(fcli->tipodoc) 
         xsexo:= fcli->sexo 
	 xdni:= aGar[xpos,2]
		  
         seven->(ndbAppend())
         seven->ADHERENTE   := "1813"
         seven->NRO_DOCUME  := strzero(xdni,8)
         seven->NRO_CREDIT  := cinco(xcheq+strzero(xdni,8),seven->NRO_DOCUME)
   
         seven->TIPO        := xtip
         seven->SEXO        := xsexo
         seven->AYN         := xnom
         seven->DOMICILIO   := xdom
	       
         seven->CODIGO_COB  := "MG"
	       
         seven->FECHA_INGR  := myDate()
         seven->CODIGO_ACT  := "0"
         seven->AVAL        := "05"
         seven->BARRIO      := barrios->(cmpReturn(fcli->barrio,{|| descrip },1,.f.))
         seven->LOCALIDAD   := fcli->localidad
         seven->CPOSTAL     := allTrim(str(fcli->codpost))
         seven->PROVINCIA   := fcli->provincia
         seven->(ndbunlock())
   	 seven->(dbcommit())

      else
         if !aGar[xpos,3] .and. aGar[xpos,5] .and. !aGar[xpos,4] .and. aGar[xpos,7]
            //sacar por cheque dev recuperado y no tiene mas cheques devueltos
	    //y no tiene cheques en abogado.
	    //si no tiene cheques devueltos pero tiene todavia cheques en abogado
	    //tampoco lo doy de baja
            xcheq:= "CHEQ.DV"
	    
  	    fcli->(dbgoto(aGar[xpos,1]))
	 
            xnom:= fcli->nombre
            xdom:= fcli->domicilio
            xtip:=  str(fcli->tipodoc) 
            xsexo:= fcli->sexo 
	    xdni:= aGar[xpos,2]
		  
            seven->(ndbAppend())
            seven->ADHERENTE   := "1813"
            seven->NRO_DOCUME  := strzero(xdni,8)
            seven->NRO_CREDIT  := cinco(xcheq+strzero(xdni,8),seven->NRO_DOCUME,.t.)
   
            seven->TIPO        := xtip
            seven->SEXO        := xsexo
            seven->AYN         := xnom
            seven->DOMICILIO   := xdom
	       
            seven->CODIGO_COB  := "MG"
	       
            seven->FECHA_INGR  := myDate()
            seven->CODIGO_ACT  := "1"
            seven->AVAL        := "05"
            seven->BARRIO      := barrios->(cmpReturn(fcli->barrio,{|| descrip },1,.f.))
            seven->LOCALIDAD   := fcli->localidad
            seven->CPOSTAL     := allTrim(str(fcli->codpost))
            seven->PROVINCIA   := fcli->provincia
            seven->(ndbunlock())
   	    seven->(dbcommit())
	 endif
      endif
      if aGar[xpos,4] .and. !aGar[xpos,8]
         //mandar al seven como moroso por cheque en abogado
         xcheq:= "CHEQ.JG"
	 
	 fcli->(dbgoto(aGar[xpos,1]))
	 
         xnom:= fcli->nombre
         xdom:= fcli->domicilio
         xtip:=  str(fcli->tipodoc) 
         xsexo:= fcli->sexo 
	 xdni:= aGar[xpos,2]
		  
         seven->(ndbAppend())
         seven->ADHERENTE   := "1813"
         seven->NRO_DOCUME  := strzero(xdni,8)
         seven->NRO_CREDIT  := cinco(xcheq+strzero(xdni,8),seven->NRO_DOCUME)
   
         seven->TIPO        := xtip
         seven->SEXO        := xsexo
         seven->AYN         := xnom
         seven->DOMICILIO   := xdom
	       
         seven->CODIGO_COB  := "JG"
	       
         seven->FECHA_INGR  := myDate()
         seven->CODIGO_ACT  := "0"
         seven->AVAL        := "05"
         seven->BARRIO      := barrios->(cmpReturn(fcli->barrio,{|| descrip },1,.f.))
         seven->LOCALIDAD   := fcli->localidad
         seven->CPOSTAL     := allTrim(str(fcli->codpost))
         seven->PROVINCIA   := fcli->provincia
         seven->(ndbunlock())
   	 seven->(dbcommit())
      else
         if aGar[xpos,6]  .and. !aGar[xpos,4] .and. aGar[xpos,8]
            //sacar por cheque recuperado y no tiene mas cheques en abogado
            xcheq:= "CHEQ.JG"
	    
  	    fcli->(dbgoto(aGar[xpos,1]))
	 
            xnom:= fcli->nombre
            xdom:= fcli->domicilio
            xtip:=  str(fcli->tipodoc) 
            xsexo:= fcli->sexo 
	    xdni:= aGar[xpos,2]
		  
            seven->(ndbAppend())
            seven->ADHERENTE   := "1813"
            seven->NRO_DOCUME  := strzero(xdni,8)
            seven->NRO_CREDIT  := cinco(xcheq+strzero(xdni,8),seven->NRO_DOCUME,.t.)
   
            seven->TIPO        := xtip
            seven->SEXO        := xsexo
            seven->AYN         := xnom
            seven->DOMICILIO   := xdom
	       
            seven->CODIGO_COB  := "JG"
	       
            seven->FECHA_INGR  := myDate()
            seven->CODIGO_ACT  := "1"
            seven->AVAL        := "05"
            seven->BARRIO      := barrios->(cmpReturn(fcli->barrio,{|| descrip },1,.f.))
            seven->LOCALIDAD   := fcli->localidad
            seven->CPOSTAL     := allTrim(str(fcli->codpost))
            seven->PROVINCIA   := fcli->provincia
            seven->(ndbunlock())
   	    seven->(dbcommit())
	 endif	 
      endif
   endfor



fCli->(nuse())
Return


Procedure openalq()
if select("APERSONAS")==0
   ALQ:= "/datos/sistema/alq/"
   nUSE(ALQ+"personas",{ALQ+"persona1",ALQ+"persona2"},.T.,.T.,,"APERSONAS")
endif
return

Procedure SevenAlq(auto)
local c:= 0
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   if confirm("Confirma proceso de altas y bajas de alquiler",{"No","Si"})<>2
      return
   endif
endif
xtope:= fstday(lstday(mydate())-40) //usar esto si el tope es mora 2. van al seven de mora 2 sin pago a cuenta o mas de mora 2
openalq()
deptos->(dbSetOrder(1))
deptos->(dbgotop())
while deptos->(!eof())
   acontratos:= {}
   xcontrato:= getContrato(deptos->prop_id,deptos->id,@acontratos)
   for c:= 1 to len(acontratos)
      if acontratos[c]<>xcontrato
         contrato->(dbSetOrder(1))
         if contrato->(dbSeek(acontratos[c],.f.))
            enleg:= enlegales(acontratos[c])
            propi->(cmpreturn(contrato->prop_id,,1,.f.))
            xcred:= contrato->(alltrim(prop_id)+alltrim(depto_id))+"/"+alltrim(str(acontratos[c]))	    
		      ensev:= .f.
		      ensevg:= .f.
		      ensevg2:= .f.
		      if estaEnSeven(contrato->locador,xcred)
	    	      ensev:= .t.
		      endif
		      if contrato->garante>0 .and. estaEnSeven(contrato->garante,xcred)
	    	      ensevg:= .t.
		      endif
		      if contrato->garante2>0 .and. estaEnSeven(contrato->garante2,xcred)
		         ensevg2:= .t.
		      endif
		      if ensev
               apersonas->(dbSeek(contrato->locador,.f.))
		         seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_DOCUME  := strzero(contrato->locador,8)
               seven->NRO_CREDIT  := cinco(xcred,seven->NRO_DOCUME,.t.)
               seven->TIPO        := apersonas->tipo
               seven->SEXO        := apersonas->sexo
               seven->AYN         := apersonas->nombre
               seven->DOMICILIO   := propi->(alltrim(domicilio))+" "+contrato->(alltrim(depto_id))
		         if enleg
					   seven->CODIGO_COB  := "AJ"
		         else
    	            seven->CODIGO_COB  := "M "
		         endif
    	         seven->FECHA_INGR  := myDate()
          	   seven->CODIGO_ACT  := "1"
               seven->AVAL        := "03"
               seven->BARRIO      := propi->barrio
               seven->LOCALIDAD   := propi->localidad
               seven->CPOSTAL     := allTrim(propi->codpost)
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())
    	      endif		     
	         if ensevg
               apersonas->(dbSeek(contrato->garante,.f.))
	            seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_DOCUME  := strzero(contrato->garante,8)
               seven->NRO_CREDIT  := cinco(xcred,seven->NRO_DOCUME,.t.)
               seven->TIPO        := apersonas->tipo
               seven->SEXO        := apersonas->sexo
               seven->AYN         := apersonas->nombre
               seven->DOMICILIO   := propi->(alltrim(domicilio))+" "+contrato->(alltrim(depto_id))
	            if enleg
                  seven->CODIGO_COB  := "JG"
	            else
                  seven->CODIGO_COB  := "MG"
	            endif
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "1"
               seven->AVAL        := "03"
               seven->BARRIO      := propi->barrio
               seven->LOCALIDAD   := propi->localidad
               seven->CPOSTAL     := allTrim(propi->codpost)
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())
	         endif		     
	         if ensevg2
               apersonas->(dbSeek(contrato->garante2,.f.))
	            seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_DOCUME  := strzero(contrato->garante2,8)
               seven->NRO_CREDIT  := cinco(xcred,seven->NRO_DOCUME,.t.)
               seven->TIPO        := apersonas->tipo
               seven->SEXO        := apersonas->sexo
               seven->AYN         := apersonas->nombre
               seven->DOMICILIO   := propi->(alltrim(domicilio))+" "+contrato->(alltrim(depto_id))
	            if enleg
                  seven->CODIGO_COB  := "JG"
	            else
                  seven->CODIGO_COB  := "MG"
	            endif
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "1"
               seven->AVAL        := "03"
               seven->BARRIO      := propi->barrio
               seven->LOCALIDAD   := propi->localidad
               seven->CPOSTAL     := allTrim(propi->codpost)
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())
	         endif		     
	      endif
      endif
   end for
   if xcontrato>0
      contrato->(dbSetOrder(1))
      if contrato->(dbSeek(xcontrato,.f.))
         propi->(cmpreturn(deptos->prop_id,,1,.f.))
         xcred:= deptos->(alltrim(prop_id)+alltrim(id))+"/"+alltrim(str(xcontrato))	    
         s:= {}
         enleg:= enlegales(xcontrato,,@s)
         rta:= StatusContrato(xcontrato)
         if rta<>nil
            /*
            XTOPE 01/12/2011
            ult periodo
            no mandar 01/12/2011 con pago a cuenta es mora 2 no mandar me debe diciembre y enero
            no mandar 01/12/2011 sin pago a cuenta es mora 1 no mandar me debe enero
            mandar 01/11/2011 sin pago a cuenta es mora 2 me debe diciembre y enero
            mandar 01/11/2011 con pago a cuenta es mora 3 me debe noviembre (con pago) diciembre y enero
            mandar 01/10/2011 es mora 3 me debe noviembre diciembre y enero
            */
	    
	    	   __rta:= rta[1] 
		      if rta[3]>=day(mydate())
		         __rta:= incmonth(__rta,1)
		      endif
	    
		      if __rta<xtope .or. (enleg .and. s[3]<>"CANCELADO")
               if !estaEnSeven(contrato->locador,xcred)
                  apersonas->(dbSeek(contrato->locador,.f.))
		            //mandar al locador
		            seven->(ndbAppend())
                  seven->ADHERENTE   := "1813"
                  seven->NRO_DOCUME  := strzero(contrato->locador,8)
                  seven->NRO_CREDIT  := cinco(xcred,seven->NRO_DOCUME)
                  seven->TIPO        := apersonas->tipo
                  seven->SEXO        := apersonas->sexo
                  seven->AYN         := apersonas->nombre
                  seven->DOMICILIO   := propi->(alltrim(domicilio))+" "+deptos->(alltrim(id))
				      if enleg
                     seven->CODIGO_COB  := "AJ"
				      else
                     seven->CODIGO_COB  := "M "
				      endif
                  seven->FECHA_INGR  := myDate()
                  seven->CODIGO_ACT  := "0"
                  seven->AVAL        := "03"
                  seven->BARRIO      := propi->barrio
                  seven->LOCALIDAD   := propi->localidad
                  seven->CPOSTAL     := allTrim(propi->codpost)
                  seven->PROVINCIA   := "CORDOBA"
                  seven->(ndbunlock())
		         endif
               if !empty(contrato->garante) .and. !estaEnSeven(contrato->garante,xcred)
	    	         //mandar al garante
                  apersonas->(dbSeek(contrato->garante,.f.))
	        	      seven->(ndbAppend())
                  seven->ADHERENTE   := "1813"
                  seven->NRO_DOCUME  := strzero(contrato->garante,8)
                  seven->NRO_CREDIT  := cinco(xcred,seven->NRO_DOCUME)
                  seven->TIPO        := apersonas->tipo
                  seven->SEXO        := apersonas->sexo
                  seven->AYN         := apersonas->nombre
                  seven->DOMICILIO   := propi->(alltrim(domicilio))+" "+deptos->(alltrim(id))
				      if enleg
                     seven->CODIGO_COB  := "JG"
				      else
                     seven->CODIGO_COB  := "MG"
				      endif
                  seven->FECHA_INGR  := myDate()
                  seven->CODIGO_ACT  := "0"
                  seven->AVAL        := "03"
                  seven->BARRIO      := propi->barrio
                  seven->LOCALIDAD   := propi->localidad
                  seven->CPOSTAL     := allTrim(propi->codpost)
                  seven->PROVINCIA   := "CORDOBA"
                  seven->(ndbunlock())
		         endif
               if !empty(contrato->garante2) .and. !estaEnSeven(contrato->garante2,xcred)
		            //mandar al garante2
                  apersonas->(dbSeek(contrato->garante2,.f.))
		            seven->(ndbAppend())
                  seven->ADHERENTE   := "1813"
                  seven->NRO_DOCUME  := strzero(contrato->garante2,8)
                  seven->NRO_CREDIT  := cinco(xcred,seven->NRO_DOCUME)
                  seven->TIPO        := apersonas->tipo
                  seven->SEXO        := apersonas->sexo
                  seven->AYN         := apersonas->nombre
                  seven->DOMICILIO   := propi->(alltrim(domicilio))+" "+deptos->(alltrim(id))
				      if enleg
                     seven->CODIGO_COB  := "JG"
				      else
                     seven->CODIGO_COB  := "MG"
				      endif
                  seven->FECHA_INGR  := myDate()
                  seven->CODIGO_ACT  := "0"
                  seven->AVAL        := "03"
                  seven->BARRIO      := propi->barrio
                  seven->LOCALIDAD   := propi->localidad
                  seven->CPOSTAL     := allTrim(propi->codpost)
                  seven->PROVINCIA   := "CORDOBA"
                  seven->(ndbunlock())
		         endif
   		       /*
               ? deptos->prop_id,deptos->id
               ?? "",apersonas->nombre
               ?? "",dtoc(rta[1])
               ?? "",str(rta[2],10,2)
	   	       */
		         //esto enviar al seven
		      else
		         //si esta en seven
	    	      ensev:= .f.
		         ensevg:= .f.
		         ensevg2:= .f.
	    	      if estaEnSeven(contrato->locador,xcred)
	        	      ensev:= .t.
		         endif
		         if contrato->garante>0 .and. estaEnSeven(contrato->garante,xcred)
	    	         ensevg:= .t.
		         endif
		         if contrato->garante2>0 .and. estaEnSeven(contrato->garante2,xcred)
	    	         ensevg2:= .t.
			      endif
		         if ensev .or. ensevg .or. ensevg2
	    	         dardebaja:= .f.
  		            if enleg 
				         if s[3]=="CANCELADO"
    	                  //si esta en legales solo doy de baja por cancelacion
						      //sacar del seven
						      dardebaja:= .t.
		    		      endif
	  	            else
				         //cambio en el modo de dar de baja 30/09/2014
		    		      //antes
				         /*
  	    	            if __rta>xtope .or. (__rta==xtope .and. rta[2]>10)
		    		         //si esta en mora 3 pero con pago a cuenta o
				            //tiene menos de mora 3
				            //sacar del seven
						      dardebaja:= .t.
			    	      endif
				         */
                     //ahora
                     //solo si se pone al dia
                     //y si es el ultimo mes... hay que esperar que 
                     //este entregada la llave
                     //rta[1] contiene el ultimo periodo abonado o a cuenta
                     //rta[2] contiene los pagos a cuenta
                     //rta[3] contiene el dia de vencimiento
				         if rta[2] == 0
				            //no hay pago a cuenta
						      //es pago completo
						      __ultperpago:= fstday(rta[1])
				         else
				            //hay pago a cuenta
						      //el ultimo pago completo es el mes anterior
						      __ultperpago:= fstday(fstday(rta[1])-1)
				         endif
				         if rta[3]<=day(mydate())
				            //si esto despues del dia de vencimiento
						      //el ultimo periodo que debe estar pago
						      //es el actual
						      __ultper:= fstday(mydate())
				         else
						      __ultper:= fstday(fstday(mydate())-1)
				         endif
				         if __ultperpago>=__ultper
				            //regularizo... 
						      //dar de baja
						      if __ultperpago==fstday(contrato->hasta)
						         //si es el ultimo mes hay que esperar a 
						         //que entregue la llave
						         if !empty(contrato->entllave)
						            dardebaja:= .t.
						         endif
						      else
						         dardebaja:= .t.
						      endif
				         endif
				      endif
				      if dardebaja
				         if ensev
                        apersonas->(dbSeek(contrato->locador,.f.))
		                  seven->(ndbAppend())
                        seven->ADHERENTE   := "1813"
                        seven->NRO_DOCUME  := strzero(contrato->locador,8)
                        seven->NRO_CREDIT  := cinco(xcred,seven->NRO_DOCUME,.t.)
                        seven->TIPO        := apersonas->tipo
                        seven->SEXO        := apersonas->sexo
                        seven->AYN         := apersonas->nombre
                        seven->DOMICILIO   := propi->(alltrim(domicilio))+" "+deptos->(alltrim(id))
				            if enleg
                           seven->CODIGO_COB  := "AJ"
		    		         else
                           seven->CODIGO_COB  := "M "
				            endif
                        seven->FECHA_INGR  := myDate()
                        seven->CODIGO_ACT  := "1"
                        seven->AVAL        := "03"
                        seven->BARRIO      := propi->barrio
                        seven->LOCALIDAD   := propi->localidad
                        seven->CPOSTAL     := allTrim(propi->codpost)
                        seven->PROVINCIA   := "CORDOBA"
                        seven->(ndbunlock())
				         endif		     
				         if ensevg
                        apersonas->(dbSeek(contrato->garante,.f.))
	    	               seven->(ndbAppend())
                        seven->ADHERENTE   := "1813"
                        seven->NRO_DOCUME  := strzero(contrato->garante,8)
                        seven->NRO_CREDIT  := cinco(xcred,seven->NRO_DOCUME,.t.)
                        seven->TIPO        := apersonas->tipo
                        seven->SEXO        := apersonas->sexo
                        seven->AYN         := apersonas->nombre
                        seven->DOMICILIO   := propi->(alltrim(domicilio))+" "+deptos->(alltrim(id))
				            if enleg
                           seven->CODIGO_COB  := "JG"
		        		      else
                           seven->CODIGO_COB  := "MG"
				            endif
                        seven->FECHA_INGR  := myDate()
                        seven->CODIGO_ACT  := "1"
                        seven->AVAL        := "03"
                        seven->BARRIO      := propi->barrio
                        seven->LOCALIDAD   := propi->localidad
                        seven->CPOSTAL     := allTrim(propi->codpost)
                        seven->PROVINCIA   := "CORDOBA"
                        seven->(ndbunlock())
				         endif		     
				         if ensevg2
                        apersonas->(dbSeek(contrato->garante2,.f.))
	    	               seven->(ndbAppend())
                        seven->ADHERENTE   := "1813"
                        seven->NRO_DOCUME  := strzero(contrato->garante2,8)
                        seven->NRO_CREDIT  := cinco(xcred,seven->NRO_DOCUME,.t.)
                        seven->TIPO        := apersonas->tipo
                        seven->SEXO        := apersonas->sexo
                        seven->AYN         := apersonas->nombre
                        seven->DOMICILIO   := propi->(alltrim(domicilio))+" "+deptos->(alltrim(id))
		    		         if enleg
                           seven->CODIGO_COB  := "JG"
				            else
                           seven->CODIGO_COB  := "MG"
				            endif
                        seven->FECHA_INGR  := myDate()
                        seven->CODIGO_ACT  := "1"
                        seven->AVAL        := "03"
                        seven->BARRIO      := propi->barrio
                        seven->LOCALIDAD   := propi->localidad
                        seven->CPOSTAL     := allTrim(propi->codpost)
                        seven->PROVINCIA   := "CORDOBA"
                        seven->(ndbunlock())
				         endif		     
				      endif
		         endif
		      endif
         endif
      endif
   endif
   deptos->(dbskip())
enddo
Return

function enlegales(x,f,s)
local rta:= .f.
ifnil(@f,date())
s:= {}
contleg->(dbsetorder(2))
if contleg->(dbseek(str(x,10),.f.))
   while contleg->(!eof() .and. contratoid==x .and. fecha<=f)
      if alltrim(contleg->status)=="ACTIVO"
         rta:= .f.
      else
         rta:= .t.
      endif
      abogado->(dbsetorder(1))
      abogado->(dbseek(contleg->abogado,.f.))
      s:= {contleg->abogado,contleg->fecha,alltrim(contleg->status),abogado->nombre}
      contleg->(dbskip())
   enddo
endif
contleg->(dbsetorder(1))
return rta



Function StatusContrato(xcontrato)
/* esta funcion devuelve el ultimo periodo pagado
o con pago a cuenta
si no tiene ningun pago devuelve como ultimo periodo pagado el mes anterior al ingreso
*/
local rta
local xpagoacta
local xper
local xperiodo
local xtotpuni
local xup
local xsaldo
local xdias
local xpunitorios
local pagoum:= 0
local xdeuda:= 0
select recibos
set filter to !anulado
xtotpuni:= 0
contrato->(dbSetOrder(1))
if contrato->(dbSeek(xcontrato,.f.))
   //busco primer periodo impago
   recibos->(dbSetOrder(2))
   if recibos->(dbseek(str(xcontrato,10),.f.,.t.))
      //aca encuentro el ultimo pago
      xper:= recibos->periodo
      //veo si esta pagado y mientras voy mostrando la cuenta corriente
      if recibos->acuenta>0
         rta:= {recibos->periodo,recibos->acuenta,if(empty(contrato->diavto),10,contrato->diavto)}
      else
         rta:= {recibos->periodo,0,if(empty(contrato->diavto),10,contrato->diavto)}
      endif
   else
      rta:= {fstday(fstday(contrato->desde)-1),0,if(empty(contrato->diavto),10,contrato->diavto)}
   endif
else
   rta:= nil
endif
select recibos
set filter to
return rta

Function GetAlq(p)
local rta:= contrato->alquiler
xuse("alquiler",.t.,.t.)
if alquiler->(dbseek(str(contrato->id),.f.))
   while alquiler->(!eof() .and. contrato==contrato->id)
      if fstday(alquiler->periodo)<=fstday(p)
         rta:= alquiler->importe
      else
         exit
      endif
      alquiler->(dbskip())
   enddo
endif
alquiler->(dbclosearea())
Return rta

Function RTotal()
Return recibos->(alquiler+impuestos+expensas+agua+luz+punitorios+gastos+otros+acuenta-descuento)

Function getCargos(xcontrato,xperiodo,fd,fh,ximpuestos,xexpensas,xagua,xluz,xgastos,xpunitorios,aDeta)
Local rta:= 0

ifnil(@ximpuestos,0)
ifnil(@xexpensas,0)
ifnil(@xagua,0)
ifnil(@xluz,0)
ifnil(@xgastos,0)
ifnil(@xpunitorios,0)

aDeta:= {}
cargos->(dbSetOrder(2))
cargos->(dbSeek(str(xcontrato,10)+dtos(xperiodo),.f.))
while cargos->(!eof() .and. contrato==xcontrato .and. periodo==xperiodo)

   xok:= .t.
   if fh<>nil
      if cargos->fecha>fh
         xok:= .f.
      endif
   endif
   if fd<>nil
      if cargos->fecha<fd
         xok:= .f.
      endif
   endif
   if xok
      rta += cargos->impuestos
      rta += cargos->expensas
      rta += cargos->agua
      rta += cargos->luz
      rta += cargos->gastos
      rta += cargos->punitorios

      ximpuestos += cargos->impuestos
      xexpensas  += cargos->expensas
      xagua      += cargos->agua
      xluz       += cargos->luz
      xgastos    += cargos->gastos
      xpunitorios+= cargos->punitorios
      if !empty(cargos->nota)
         aAdd(aDeta,alltrim(cargos->nota)+" $"+alltrim(str(cargos->(impuestos+expensas+agua+luz+gastos+punitorios),10,2)))
      endif
   endif
   cargos->(dbSkip())
enddo
Return rta


Function getContrato(p,d,acto)
local rta:= 0
local or:= contrato->(indexord())
local rn:= contrato->(recno())
acto:= {}

contrato->(dbSetorder(5))
if contrato->(dbseek(deptos->(p+d),.f.))
   while contrato->(!eof() .and. prop_id==p .and. depto_id==d)
      if contrato->desde<=mydate() .and. empty(contrato->entllave) //.and. mydate()<=contrato->hasta
         //esto esta mal.... 
	 //hay que considerar si la llave esta sin entregar. en lugar de la fecha hasta
         IF contrato->id>rta
            rta:= contrato->id
         endif
      endif
      aAdd(acto,contrato->id)
      contrato->(dbSkip())
   enddo
endif
contrato->(dbSetOrder(or))
contrato->(dbGoto(rn))
return rta

Function cinco(xcred,xdni,esbaja)
local xcambio:= ""
local xfin:= .f.
local srn:= seven->(recno())
local xletras:= " .ABCDE"
local nletra:= 0
local xletra:= ""
local xfechatope
ifnil(@esbaja,.f.)
if esbaja
   //este cambio es para que se pida la baja segun como el credito figura en 
   //la base del seven
   if estaenseven(val(xDni),xcred)
      return padr(moroso->cred,16)
   endif
endif
seven->(dbSetOrder(2))
xfechatope:= lstday(ctod("01/"+strzero(month(mydate()),2)+"/"+str(year(mydate())-5,4)))
xcred:= padr(xcred,16)
nLetra:= len(xletras)+1
while !xfin
	nletra--
	if nletra==0
		exit
	endif
	xletra:= substr(xletras,nletra,1) 
	xcred2:= padr(alltrim(xcred)+xletra,16)
	if seven->(dbSeek(xcred2,.f.))
		while seven->(!eof() .and. nro_credit==xcred2)
			if alltrim(xdni)==alltrim(seven->nro_docume)
				//existe con xletra
				xfin:= .t.
				xcambio:= xletra
				if seven->codigo_act=="0"
					if seven->fecha_ingr<=xfechatope
						//cambiar por letra A/B/C la letra que sigue
						xcambio:= substr(xletras,nletra+1,1) 
						exit
					endif
				endif
			endif
			seven->(dbSkip())
		enddo
	endif
enddo
seven->(dbSetOrder(1))
seven->(dbGoTo(srn))
if xcambio=="."
	xcambio:= "A" //no va mas el punto, solo letras
endif
Return padr(alltrim(xcred)+xcambio,16)

Procedure ControlSev()
local arr:= {}
error("inicio")
select seven
set filter to fecha_ingr==mydate() .and. codigo_act=="0"
dbgotop()
while !eof()
   aadd(arr,{nro_credit,nro_docume,"",recno()})
   dbskip()
enddo
set filter to fecha_ingr<mydate()
dbgotop()
for j:= 1 to len(arr)
   xxx:= cinco(arr[j,1],arr[j,2])
   if alltrim(arr[j,1])==alltrim(xxx)
   else
      arr[j,3]:= xxx
      error(xxx)
   endif
endfor
set filter to
/*
for j:= 1 to len(arr)
   if !empty(arr[j,3])
      dbgoto(arr[j,4])
      seven->(nrlock())
      seven->nro_credit:= arr[j,3]
      moroso->(dbSeek(seven->nro_docume,.f.))
      while moroso->(!eof() .and. doc==seven->nro_docume)
         if moroso->adh == "1813"
            if alltrim(moroso->cred) == alltrim(arr[j,1])
	       moroso->(nrlock())
               moroso->cred := arr[j,3]
            endif
         endif
         moroso->(dbSkip())
      enddo
   endif
endfor
*/
return


Procedure SevenCompleto()
Local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
//primero ver si recibimos el mail del seven
   rr:= {}
   aDir:= Directory("/datos/sistema/?1813.???")
   for i:= 1 to len(aDir)
       if upper(aDir[i,1])=="A1813.DBF"
          aAdd(rr,{i,dtos(aDir[i,3])+aDir[i,4]})
       endif
   endfor
   if len(rr)<1
      Error("El archivo A1813.DBF no esta guardado","en la carpeta /srv/sistema/")
      if confirm("Seleccione:",{"Reintentar","Seguir sin el archivo"})==2
      else
            return
      endif
   else
      rr:= aSort(rr,,,{|x,y| x[2]>y[2]})
      i:= rr[1,1]
      __run('chmod 777 '+aDir[i,1])
      if aDir[i,3]<=myDate()-5
         Error("El archivo A1813.DBF es muy antiguo ("+dtoc(aDir[i,3])+")",;
               "por favor solicite al seven uno actualizado.",;
               "el mismo llega por mail y debe guardarse en la carpeta /srv/sistema/")
         if confirm("Seleccione:",{"Reintentar","Continuar"})==2
            //si no es a1813.dbf copiar el archivo como a1813.dbf
            if aDir[i,1]<>"a1813.dbf"
               	copy file (aDir[i,1]) to ('a1813.dbf')
	       		__run('chmod 777 a1813.dbf')
            endif
	    	_mensaje:= "El archivo A1813.DBF es muy antiguo ("+dtoc(aDir[i,3])+")"
         else
            Return
         endif
      else
         //si no es a1813.dbf copiar el archivo como a1813.dbf
         if aDir[i,1]<>"a1813.dbf"
            copy file (aDir[i,1]) to ('a1813.dbf')
	    	__run('chmod 777 a1813.dbf')
         endif
         Error("Archivo A1813.DBF",;
               "Fecha: "+dtoc(aDir[i,3])+" "+aDir[i,4],;
               "Tamaño: "+alltrim(Str(aDir[i,2],15,0))+"kb")
         _mensaje:= "El archivo A1813.DBF es del dia "+dtoc(aDir[i,3])
      endif
   endif

//


if confirm("confirma proceso",{"No","Si"})==2

   nRecu(1,5,21,70,"PROCESO DE SEVEN")
   @04,6 Say " 1- Actualiza Moroso    "
   @05,6 Say " 2- Alquileres          "
   @06,6 Say " 3- Cheques de Terceros "
   @07,6 Say " 3- Alta de Creditos    "
   @08,6 Say " 4- Alta de Tarjetas    "
   @09,6 Say " 5- Alta Cred.en Legales"
   @10,6 Say " 6- Alta Tarj.en Legales"
   @11,6 Say " 7- Listado de Altas    "
   @12,6 Say " 8- Baja de Creditos    "
   @13,6 Say " 9- Baja de Tarjetas    "
   @14,6 Say "10- Baja Cred.en Legales"
   @15,6 Say "11- Baja Tarj.en Legales"
   @16,6 Say "12- Listado de Bajas    "
   @17,6 Say "13- Cambio de Estado    "
   @18,6 Say "14- Carga Disco Seven   "
   @19,6 Say "15- Actualizacion DBF   "
   @20,6 Say "16- Mail                "
   scr:= saveScreen()
   addproceso("SEVEN COMPLETO","SEVEN COMPLETO")
   xp:= procesos->(recno())
   tilde(1,scr)
   CambiaMorosos(.t.)
   endproceso("CAMBIA MOROSOS",xp)
   tilde(2,scr)
   SevenAlq(.t.)
   endproceso("ALTAS Y BAJAS DE ALQUILERES",xp)
   tilde(3,scr)
   
   ChequesSeven()
   endproceso("ALTAS Y BAJAS DE CHEQUES DE TERCEROS",xp)
   tilde(4,scr)
   Altas_Seven(.t.)
   endproceso("ALTA CREDITOS",xp)
   tilde(5,scr)
   Altas_SBlue(.t.)
   endproceso("ALTA TARJETAS",xp)
   tilde(6,scr)
   Altas_JSeven(.t.)
   endproceso("ALTA CREDITOS LEGALES",xp)
   tilde(7,scr)
   Altas_BJSeven(.t.)
   endproceso("ALTA TARJETAS LEGALES",xp)
   tilde(8,scr)
   lisSeven("A",.t.)
   endproceso("LISTADO DE ALTAS",xp)
   tilde(9,scr)
   Bajas_Seven(.t.)
   endproceso("BAJA CREDITOS",xp)
   tilde(10,scr)
   Bajas_SBlue(.t.)
   endproceso("BAJA TARJETAS",xp)
   tilde(11,scr)
   Bajas_JSeven(.t.)
   endproceso("BAJA CREDITOS LEGALES",xp)
   tilde(12,scr)
   Bajas_SJBlue(.t.)
   endproceso("BAJA TARJETA LEGALES",xp)
   tilde(13,scr)
   lisSeven("B",.t.)
   endproceso("LISTADO DE BAJAS",xp)
   tilde(14,scr)
   CambioEstado(.t.)
   endproceso("CAMBIOS DE ESTADO",xp)
   tilde(15,scr)
   Carga_Disco(.t.)
   endproceso("DISQUETE",xp)
   tilde(16,scr)
   ModiMoroso(.t.)
   endproceso("MODIFICA BASE DE MOROSOS",xp)
   tilde(17,scr)
   mailseven(.t.)
   endproceso("MAIL SEVEN",xp)
   endproceso(,xp)
   Error("Seven Completo")
   restore screen from scr
endif
Return

Procedure mailseven(xmodo)
if !xmodo
	if !n_Login()
		Return
	endif
	if !Autorizado("EXTRASUP")
		Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
		Return
	endif
	rta:= confirm("Envia Informacion al seven",{"Si","No"})==1
else
	rta:= .t.
endif
if rta
	@ 1,1 Say ""
	__run('php -f /var/www/phpmailer/mailseven.php')
endif
return


Procedure tilde(x,scr)
local j
restore screen from scr
for j:= 1 to x-1
    @ 3+j,32 Say "*"
endfor
@ 3+x,32 Say "«"
close data
Return

Procedure CambiaMorosos(auto)
Local aDir
local _mensaje:= ""
local i
local rr:= {}
ifnil(@auto,.f.)
while .t.
   rr:= {}
   aDir:= Directory("/datos/sistema/?1813.???")
   for i:= 1 to len(aDir)
       if upper(aDir[i,1])=="A1813.DBF"
          aAdd(rr,{i,dtos(aDir[i,3])+aDir[i,4]})
       endif
   endfor
   if len(rr)<1
      Error("El archivo A1813.DBF no esta guardado","en la carpeta /srv/sistema/")
      if confirm("Seleccione:",{"Reintentar","Seguir sin el archivo"})==2
         if !auto
            addproceso("ACTUALIZA MOROSOS","EL ARCHIVO A1813.DBF NO EXISTE. SE CONTINUA SIN EL ARCHIVO.")
            endproceso()
	 endif
         return
      else
         Loop
      endif
   else
      rr:= aSort(rr,,,{|x,y| x[2]>y[2]})
      i:= rr[1,1]
      __run('chmod 777 '+aDir[i,1])
      if aDir[i,3]<=myDate()-5
         Error("El archivo A1813.DBF es muy antiguo ("+dtoc(aDir[i,3])+")",;
               "por favor solicite al seven uno actualizado.",;
               "el mismo llega por mail y debe guardarse en la carpeta /srv/sistema/")
         if confirm("Seleccione:",{"Reintentar","Continuar"})==2
            //si no es a1813.dbf copiar el archivo como a1813.dbf
            if aDir[i,1]<>"a1813.dbf"
               copy file (aDir[i,1]) to ('a1813.dbf')
	       __run('chmod 777 a1813.dbf')
            endif
	    	_mensaje:= "El archivo A1813.DBF es muy antiguo ("+dtoc(aDir[i,3])+")"
            exit
         else
            Loop
         endif
      else
         //si no es a1813.dbf copiar el archivo como a1813.dbf
         if aDir[i,1]<>"a1813.dbf"
            copy file (aDir[i,1]) to ('a1813.dbf')
	    __run('chmod 777 a1813.dbf')
         endif
         Error("Archivo A1813.DBF",;
               "Fecha: "+dtoc(aDir[i,3])+" "+aDir[i,4],;
               "Tamaño: "+alltrim(Str(aDir[i,2],15,0))+"kb")
         _mensaje:= "El archivo A1813.DBF es del dia "+dtoc(aDir[i,3])
      endif
   endif
   exit
enddo
if confirm("Actualiza base de morosos",{"No","Si"})==2
   if !auto
      addproceso("ACTUALIZA MOROSOS",_mensaje)
   endif
   Select a1813
   index on NRO_DOCUME+NRO_CREDIT to a1813
   __run('chmod 777 a1813.ntx')
   dbGoTop()
   Select Moroso
   dbSetOrder(2)
   dbSeek("1813",.F.)
   aAltas:= {}
   aBajas:= {}
   finmoroso:= .f.
   fina1813:= .f.
   while !(finmoroso .and. fina1813)
      xkey1:= moroso->(adh+doc+cred)
      xkey2:= a1813->("1813"+NRO_DOCUME+NRO_CREDIT)
      do case
      case fina1813
         moroso->(aAdd(aBajas,{doc,cred,recno()}))
         moroso->(dbSkip())
      case finmoroso
         a1813->(aAdd(aAltas,{NRO_DOCUME,NRO_CREDIT,recno()}))
         a1813->(dbSkip())
      otherwise
         do case
         case xkey1==xkey2
            moroso->(dbSkip())
            a1813->(dbSkip())
         case xkey1>xkey2
            a1813->(aAdd(aAltas,{NRO_DOCUME,NRO_CREDIT,recno()}))
            a1813->(dbSkip())
         otherwise
            moroso->(aAdd(aBajas,{doc,cred,recno()}))
            moroso->(dbSkip())
         endcase
      endcase
      if moroso->(eof() .or. adh<>"1813")
         finmoroso:= .t.
      endif
      if a1813->(eof())
         fina1813:= .t.
      endif
   EndDo
   //StartPrn(.f.,1)
   if len(aAltas)>0
      //? "**** Altas ****"
      for i:= 1 to len(aAltas)
         a1813->(dbGoto(aAltas[i,3]))
         moroso->(ndbAppend())
         moroso->adh  := "1813"
         moroso->cred := a1813->NRO_CREDIT
         moroso->doc  := a1813->NRO_DOCUME
         moroso->sexo := a1813->SEXO
         moroso->fecha:= a1813->FECHA_INGR
         moroso->quien:= a1813->CODIGO_COB
         moroso->ape  := a1813->AYN
         chgsev->(ndbappend())
         chgsev->cred := moroso->CRED
         chgsev->doc  := moroso->DOC
         chgsev->sexo := moroso->SEXO
         chgsev->fecha:= moroso->FECHA
         chgsev->quien:= moroso->QUIEN
         chgsev->fecmov:= myDate()
         chgsev->oper := "A"
         //? chgsev->doc,chgsev->cred,chgsev->quien
      EndFor
   endif
   if len(aBajas)>0
      //? "**** Bajas ****"
      for i:= 1 to len(aBajas)
         moroso->(dbGoto(aBajas[i,3]))
         chgsev->(ndbappend())
         chgsev->cred := moroso->CRED
         chgsev->doc  := moroso->DOC
         chgsev->sexo := moroso->SEXO
         chgsev->fecha:= moroso->FECHA
         chgsev->quien:= moroso->QUIEN
         chgsev->fecmov:= myDate()
         chgsev->oper := "B"
         //? chgsev->doc,chgsev->cred,chgsev->quien
         moroso->(nrlock())
         moroso->(dbDelete())
      EndFor
   endif
   //eject
   //EndPrn(2,.f.)
   dbunlockall()
   dbcommitall()
   if !auto
      endproceso()
   endif
else
   if !auto
      addproceso("ACTUALIZA MOROSOS","el proceso se cancelo. "+_mensaje)
      endproceso()
   endif
endif
Return

Procedure ModiMoroso(auto)
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
endif
select seven
dbSetOrder(1)
dbSeek(dtos(myDate()),.t.)
while !Eof()
   if codigo_act=="0"
      noesta:= .t.
      moroso->(dbSeek(seven->nro_docume,.f.))
      while moroso->(!eof() .and. doc==seven->nro_docume)
         if moroso->adh == "1813"
            if moroso->cred == NRO_CREDIT
               noesta:= .f.
            endif
         endif
         moroso->(dbSkip())
      enddo
      if noesta
         moroso->(ndbAppend())
         moroso->adh  := "1813"
         moroso->cred := NRO_CREDIT
         moroso->doc  := NRO_DOCUME
         moroso->sexo := SEXO
         moroso->tipo := TIPO
         moroso->ape  := AYN
         moroso->dom  := DOMICILIO
         moroso->fecha:= FECHA_INGR
         moroso->quien:= CODIGO_COB
      endif
   else
      moroso->(dbSeek(seven->nro_docume,.f.))
      while moroso->(!eof() .and. doc==seven->nro_docume)
         if moroso->adh == "1813"
            if moroso->cred == NRO_CREDIT
               moroso->(nrlock())
               moroso->(dbDelete())
            endif
         endif
         moroso->(dbSkip())
      enddo
   endif
   dbSkip()
enddo
select actseven
locate for fecha_ingr>=myDate()
while !eof()
   if fecha_ingr>=myDate()
      moroso->(dbSeek(actseven->nro_docume,.f.))
      while moroso->(!eof() .and. doc==actseven->nro_docume)
         if moroso->adh == "1813"
            if moroso->cred == NRO_CREDIT
               moroso->(nrlock())
               moroso->quien:= CODIGO_NUE
            endif
         endif
         moroso->(dbSkip())
      enddo
   endif
   dbSkip()
enddo
Return

************************************
Procedure CambioEstado(auto)
//cambio de estado de MOROSO A AC_JUD
Local xop,nrec
Local aLista:= {}
ifnil(@auto,.f.)
if !auto
   xop:= Confirm("Seleccione:",{"Listado","Listado y Disquete"})
   if xop==0
      return
   endif
else
   xop:= 2
endif
if xop==2
   select actseven
   locate for fecha_ingr==(myDate())
   if found()
      Error("Disco ya armado")
      //reimprimir y rearmar disquete
      nrec:= recno()
      h:= 1
      startprn(,1)
      aLista:= {}
      while !eof()
         xdni:= val(nro_docume)
	 rdni:= rdni(xdni)
	 xcred:= nro_credit
         aadd(aLista,{xcred,rdni,ayn,padr(xcred,12),codigo_ant,"x "+codigo_nue})
	 dbskip()
      enddo	
      aLista:= aSort(aLista,,,{|x,y| x[1]<y[1]})
      titCambio(@h,xop)
      for i:= 1 to len(aLista)
         titCambio(@h,xop)
         ? aLista[i,2],aLista[i,3],aLista[i,4],aLista[i,5],aLista[i,6]
      endfor              
      select actseven
      copy to modseven for recno()>nrec
      select modseven
      auxntx:= getnomdbfaux("ACTS",".NTX")
      index on NRO_CREDIT to (auxntx)
      dbgotop()
      copy file modseven.dbf to /datos/seven/modseven.dbf
      mntfloppy(.t.)
      copy file modseven.dbf to /srv/floppy/modseven.dbf
      mntfloppy(.f.)
      dbCloseArea()
      ferase(auxntx)
      ? "**************DISCO COPIADO****************"
      eject
      EndPrn()
      return
   endif
   dbGoBottom()
   nrec:= recno()
endif
h:= 1
if !auto
   startprn(,1)
else
   StartPrn(.f.,1)
endif
select caj_tarj
dbGoTop()
While !Eof()
   if empty(cancela)
      xdni:= titular
      rdni:= rdni(xdni)
      if estaEnSeven(xdni,strtran(str(titular,8),' ','0'))
         if moroso->quien<>"AJ"
            //titCambio(@h,xop)
            //? rdni,mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.)),padr(strzero(titular,8),12),moroso->quien,"x AJ"
            aadd(aLista,{strzero(titular,8),rdni,mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.)),padr(strzero(titular,8),12),moroso->quien,"x AJ"})
            if xop==2
               RegCambio(rdni,strzero(titular,8),mae_cli->nombre,moroso->quien,mae_cli->sexo,str(mae_cli->tipodoc),"AJ")
            endif
         endif
      endif
      tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
      xdni:= tarjetas->garante
      rdni:= rdni(xdni)
      if xdni<>0 .and. xdni<>titular
         if estaEnSeven(xdni,strtran(str(titular,8),' ','0'))
            if moroso->quien<>"JG"
               //titCambio(@h,xop)
               //? rdni,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),padr(strzero(titular,8),12),moroso->quien,"x JG"
               aadd(aLista,{strzero(titular,8),rdni,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),padr(strzero(titular,8),12),moroso->quien,"x JG"})
               if xop==2
                  RegCambio(rdni,strzero(titular,8),mae_cli->nombre,moroso->quien,mae_cli->sexo,str(mae_cli->tipodoc),"JG")
               endif
            endif
         endif
      endif
   endif
   dbSkip()
   work()
enddo
select caj_cred
dbGoTop()
While !Eof()
   if empty(cancela) .and. propio$" S"
      mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
      xdni:= mae_cred->codsolic
      rdni:= rdni(xdni)
      xcred:= mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop))
      if estaEnSeven(xdni,xcred)
         if moroso->quien<>"AJ"
            //titCambio(@h,xop)
            //? rdni,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),padr(xcred,12),moroso->quien,"x AJ"
            aadd(aLista,{xcred,rdni,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),padr(xcred,12),moroso->quien,"x AJ"})
            if xop==2
               RegCambio(rdni,xcred,mae_cli->nombre,moroso->quien,mae_cli->sexo,str(mae_cli->tipodoc),"AJ")
            endif
         endif
      endif
      xdni:= mae_cred->codgara
      rdni:= rdni(xdni)
      if xdni<>0 .and. xdni<>mae_cred->codsolic
         if estaEnSeven(xdni,xcred)
            if moroso->quien<>"JG"
               //titCambio(@h,xop)
               //? rdni,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),padr(xcred,12),moroso->quien,"x JG"
               aadd(aLista,{xcred,rdni,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),padr(xcred,12),moroso->quien,"x JG"})
               if xop==2
                  RegCambio(rdni,xcred,mae_cli->nombre,moroso->quien,mae_cli->sexo,str(mae_cli->tipodoc),"JG")
               endif
            endif
         endif
      endif
   endif
   dbSkip()
   work()
enddo
aLista:= aSort(aLista,,,{|x,y| x[1]<y[1]})
titCambio(@h,xop)
for i:= 1 to len(aLista)
   titCambio(@h,xop)
   ? aLista[i,2],aLista[i,3],aLista[i,4],aLista[i,5],aLista[i,6]
endfor
if xop==2
   select actseven
   copy to modseven for recno()>nrec
   select modseven
   auxntx:= getnomdbfaux("ACTS",".NTX")
   index on NRO_CREDIT to (auxntx)
   dbgotop()
   copy file modseven.dbf to /datos/seven/modseven.dbf
   mntfloppy(.t.)
   copy file modseven.dbf to /srv/floppy/modseven.dbf
   mntfloppy(.f.)
   dbCloseArea()
   ferase(auxntx)
   ? "**************DISCO COPIADO****************"
endif
eject
if !auto
   EndPrn()
else
   EndPrn(2,.f.)
endif
Return

Procedure RegCambio(xdni,xcred,xnom,xcodant,xsexo,xtip,xcodnue)
actseven->(ndbAppend())
actseven->FECHA_INGR  := myDate()
actseven->ADHERENTE   := "1813"
actseven->NRO_CREDIT  := xcred
actseven->NRO_DOCUME  := xdni
actseven->AYN         := xnom
actseven->CODIGO_ANT  := xcodant
actseven->CODIGO_NUE  := xcodnue
actseven->SEXO        := xsexo
actseven->TIPO        := xtip
actseven->AVAL        := "03"
actseven->(ndbunlock())
Return

Procedure titCambio(h,xop)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "Listado de cambios de estado de SEVEN:",myDate(),"  Nº",Str(h++,3)
   if xop==2
      ? "(Con creacion de disco)"
   endif
   ? "----------------------------------------------------------------------------"
   ? "DOC.     NOMBRE                                   CREDITO       CAMBIAR     "
   ? "----------------------------------------------------------------------------"
   // 12345678 1234567890123456789012345678901234567890 123456789012  12 X 12
endif
Return

Function ControlCartas(xcod,xnro,sog,xtitu)
local xok:= .f.
local cartaenviada:= .f.
if xtitu<>nil
   carseven->(dbSetOrder(2))
   if sog=="S"
      cartaenviada:= carseven->(dbSeek(str(tarjetas->titular)+"T ",.f.))
   else
      cartaenviada:= carseven->(dbSeek(str(tarjetas->titular)+"GT",.f.))
   endif
else
   carseven->(dbSetOrder(1))
   if sog=="S"
      cartaenviada:= carseven->(dbSeek(xcod+str(xnro,10)+"C ",.f.))
   else
      cartaenviada:= carseven->(dbSeek(xcod+str(xnro,10)+"GC",.f.))
   endif
endif
Return cartaenviada

Function vControlCartas(xcod,xnro,sog,xtitu)
local xok:= .f.
local cartaenviada:= .f.
//si no mande la carta entonces lo mando igual visto con contador y con
//matilde por telefono
if xtitu<>nil
   carseven->(dbSetOrder(2))
   carseven->(dbSeek(str(xtitu,8),.f.))
   while carseven->(!Eof() .and. titular==xtitu)
      if sog=="G"
         if carseven->modo=="GC" ;
           .and. empty(carseven->rechazado) ;
           .and. empty(carseven->fecha_alta)
           cartaenviada:= .t.
           if carseven->recibida=="R"
              xok:= .t.
              exit
           endif
         endif
      else
         if carseven->modo<>"GC" ;
           .and. empty(carseven->rechazado) ;
           .and. empty(carseven->fecha_alta)
           cartaenviada:= .t.
           if carseven->recibida=="R"
              xok:= .t.
              exit
           endif
         endif
      endif
      carseven->(dbSkip())
   enddo
   if xok
      carseven->(nrlock())
      carseven->fecha_alta:= myDate()
   endif
else
   carseven->(dbSetOrder(1))
   carseven->(dbSeek(xcod+str(xnro,10),.f.))
   while carseven->(!Eof() .and. codop==xcod .and. nrocred==xnro)
      if sog=="G"
         if carseven->modo=="GC" ;
           .and. empty(carseven->rechazado) ;
           .and. empty(carseven->fecha_alta)
           cartaenviada:= .t.
           if carseven->recibida=="R"
              xok:= .t.
              exit
           endif
         endif
      else
         if carseven->modo<>"GC" ;
           .and. empty(carseven->rechazado) ;
           .and. empty(carseven->fecha_alta)
           cartaenviada:= .t.
           if carseven->recibida=="R"
              xok:= .t.
              exit
           endif
         endif
      endif
      carseven->(dbSkip())
   enddo
   if xok
      carseven->(nrlock())
      carseven->fecha_alta:= myDate()
   endif
endif
Return xok .or. !cartaenviada

************************************
Procedure Altas_Seven(auto)
local scr:= saveScreen(),xCod:= "   "
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   nRecu(5,5,7,50)
   @ 6,6 Say "Codigo (nada -> total):" Get xCod Picture "@!" valid Empty(xCod) .or. ayucodoper(xCod)
   Read
   If lastkey()==K_ENTER .AND. confirm("Confirma altas al SEVEN?",{"No","Si"})!=2
      return
   endif
endif
mae_cred->(ordSetFocus(3))
mae_cred->(dbGoTop())
if !empty(xcod)
   mae_Cred->(dbSeek(xcod,.f.))
endif
while mae_cred->(!eof() .and. if(empty(xcod),.t.,mae_Cred->codop==xCod))
   ss:= gg:= .f.
   if !mae_cred->propio$NOPROPIO
      if mandoalseven(mae_cred->codsolic,mae_cred->codgara,@ss,@gg,xcod)
         if mae_cred->ctrlseve=="S"
            ss:= .f.
		 endif
         if mae_cred->ctrlseve=="G"
            gg:= .f.
		 endif
         Start_TTS()
         if ss
            if mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
               xnom:= mae_cli->nombre
               xdom:= mae_cli->domicilio
               xtip:=  str(mae_cli->tipodoc)
               xsexo:= mae_cli->sexo
            else
               xdom:= ""
               xnom:= ""
               xtip:= ""
               xsexo:= ""
            endif

            //if ControlCartas(mae_cred->codop,mae_cred->nrocred,"S")

               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_DOCUME  := rdni(mae_cred->codsolic) //strTran(str(mae_cred->codsolic),' ','0')
               seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)),seven->NRO_DOCUME)
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "M "
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "0"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())
               seven->(dbcommit())

               boleAutom(3,mae_Cred->codsolic)

            //endif
         endif
         if !empty(mae_cred->codgara) .and. gg
            if mae_cli->(cmpReturn(mae_cred->codgara,,1,.f.))
               xnom:= mae_cli->nombre
               xdom:= mae_cli->domicilio
               xtip:=  str(mae_cli->tipodoc)
               xsexo:= mae_cli->sexo
            else
               xdom:= ""
               xnom:= ""
               xtip:= ""
               xsexo:= ""
            endif

            //if ControlCartas(mae_cred->codop,mae_cred->nrocred,"G")
               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_DOCUME  := rdni(mae_cred->codgara) //strTran(str(mae_cred->codgara),' ','0')
               seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)),seven->NRO_DOCUME)
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "MG"
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "0"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())
               seven->(dbcommit())

               boleAutom(11,mae_Cred->codgara)
            //endif
         endif
         ctrl_cre->(ndbAppend())
         replace ctrl_cre->nrocred with mae_cred->nrocred
         replace ctrl_cre->codop   with mae_cred->codop
         replace ctrl_cre->fecing  with myDate()
         replace ctrl_cre->estado  with 1 //seven
         replace ctrl_cre->userid  with n_userid()
         ctrl_cre->(ndbunlock())
         ctrl_cre->(dbcommit())
         End_TTS()
      endif
   endif
   mae_cred->(dbSkip())
   Say(mae_cred->(codop+str(nrocred)),maxrow(),1)
endDo
Restore Screen From Scr
Return

Function MandoAlSeven(xdni,xgar,ss,gg,xcod)
local rta:= .f.
local mm
local btarj:= {|| !PROPIO$NOPROPIO}
if mae_cred->propio$NOPROPIO
   return .f.
endif
ss:= .t.
gg:= xgar!=nil .and. xgar>0
Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.))
if mae_cred->ctrlseve=="A"
   return .f.
endif
if empty(xcod) .and. (mae_oper->mutual .and. mae_cred->mutual!="N")
   Return .f.
endif
if TotAnti(mae_cred->codop,mae_cred->nrocred)>0
   return .f.
endif
if estaEnSeven(xdni,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
   ss:= .f.
   if xgar!=nil .and. xgar>0
      if estaEnSeven(xgar,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
         Return .f.
      else
         gg:= .t.
      endif
   else
      Return .f.
   endif
else
   //ver si el garante esta en seven
   gg:= .f.
   if xgar!=nil .and. xgar>0
      if !estaEnSeven(xgar,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
         gg:= .t.
      endif
   endif
endif
/* si esta en la otra pantalla no va al seven porque va por otro proceso*/
if caj_cred->(cmpReturn(mae_cred->(codop+Str(nrocred)),,1,.f.,,btarj))
   return .f.
endif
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
         rta:= .t.
         return rta
      endif
   else
      rta:= .t.
      return rta
   endif
endif
mm:= GetMora()
do case
case mm>=2
	rta:= .t.
case mm==1
	rta:= .f.
endcase
Return rta

************************************
Procedure Altas_SBlue(auto)
local scr:= saveScreen()
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma altas al SEVEN de Facil Card?",{"No","Si"})!=2
      return
   endif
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
tarjetas->(ordSetFocus(2))
tarjetas->(dbGoTop())
While tarjetas->(!eof())
   if tarjetas->(eval(btarj))
      if tarjetas->ctrlseve!="N" //tarjetas->dni==tarjetas->titular .and.
         ss:= gg:= .f.
         if bmandoalseven(tarjetas->titular,dCierreAct,dCierreNext,tarjetas->garante,@ss,@gg,tarjetas->dni)
            Start_TTS()
            if ss
               if mae_cli->(cmpReturn(tarjetas->dni,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif

               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_DOCUME  := rdni(tarjetas->dni) //strTran(str(tarjetas->titular),' ','0')
               seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'),seven->NRO_DOCUME)
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               if tarjetas->titular==tarjetas->dni
                  seven->CODIGO_COB  := "M "
               else
                  seven->CODIGO_COB  := "MG"
               endif
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "0"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               boleAutom(3,tarjetas->dni)
            endif
            if !empty(tarjetas->garante) .and. gg
               if mae_cli->(cmpReturn(tarjetas->garante,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_DOCUME  := rdni(tarjetas->garante) //strTran(str(tarjetas->garante),' ','0')
               seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'),seven->NRO_DOCUME)
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "MG"
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "0"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               boleAutom(11,tarjetas->garante)
            endif
            ctrl_tar->(ndbAppend())
            replace ctrl_tar->titular with tarjetas->titular
            replace ctrl_tar->fecing  with myDate()
            replace ctrl_tar->estado  with 1 //seven
            replace ctrl_tar->userid  with n_userid()
            ctrl_tar->(ndbunlock())
            End_TTS()
         endif
      endif
   endif
   tarjetas->(dbSkip())
   Say(str(tarjetas->dni),maxrow(),1)
endDo
Restore Screen From Scr
Return

***********************
Function bMandoAlSeven(xdni,dCierreAct,dCierreNext,xgar,ss,gg,tdni)
local btarj:= {|| !PROPIO$NOPROPIO}
local rta:= .f.
local mm
ss:= .t.
gg:= xgar!=nil .and. xgar>0
if estaEnSeven(tdni,strtran(str(xdni,8),' ','0'))
   ss:= .f.
   if xgar!=nil .and. xgar>0
      if estaEnSeven(xgar,strtran(str(xdni,8),' ','0'))
         Return .f.
      else
         gg:= .t.
      endif
   else
      Return .f.
   endif
else
   gg:= .f.
   if xgar!=nil .and. xgar>0
      if !estaEnSeven(xgar,strtran(str(xdni,8),' ','0'))
         gg:= .t.
      endif
   endif
endif
/* si esta en la otra pantalla y cancelo y el numero de tarjeta es igual al
actual significa que la tarjeta no esta activa */
if caj_Tarj->(cmpReturn(xdni,,1,.f.,,btarj))
   if !empty(caj_tarj->cancela)
      return .f.
   else
      return .f.
   endif
endif
mm:= GetMoraTarj(xdni,dCierreNext,dCierreAct,.t.,,0.10)
if mm>=2
   rta:= .t.
endif
Return rta

************************************
Procedure Altas_JSeven(auto)
local scr:= saveScreen()
local btarj:= {|| !PROPIO$NOPROPIO }
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma altas al SEVEN Acción Judicial?",{"No","Si"})!=2
      return
   endif
endif
caj_cred->(dbGoTop())
While caj_cred->(!eof())
   if caj_cred->(eval(btarj))
      if mae_cred->(cmpReturn(caj_cred->(codop+str(nrocred)),,3,.f.)) .and. mae_cred->ctrlseve!="A"
         ss:= gg:= .f.
         if jmandoalseven(mae_cred->codsolic,mae_cred->codgara,@ss,@gg)
	    if mae_cred->ctrlseve=="S"
	       ss:= .f.
	    endif
	    if mae_cred->ctrlseve=="G"
	       gg:= .f.
	    endif
            Start_TTS()
            if ss
               if mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif

               //if ControlCartas(mae_cred->codop,mae_cred->nrocred,"S")

                  seven->(ndbAppend())
                  seven->ADHERENTE   := "1813"
                  seven->NRO_DOCUME  := rdni(mae_cred->codsolic) //strTran(str(mae_cred->codsolic),' ','0')
                  seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)),seven->NRO_DOCUME)
                  seven->TIPO        := xtip
                  seven->SEXO        := xsexo
                  seven->AYN         := xnom
                  seven->DOMICILIO   := xdom
                  seven->CODIGO_COB  := "AJ"
                  seven->FECHA_INGR  := myDate()
                  seven->CODIGO_ACT  := "0"
                  seven->AVAL        := "03"
                  seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
                  seven->LOCALIDAD   := mae_cli->localidad
                  seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
                  seven->PROVINCIA   := "CORDOBA"
                  seven->(ndbunlock())

                  boleAutom(3,mae_cred->codsolic)
               //endif
            endif
            if !empty(mae_cred->codgara) .and. gg
               if mae_cli->(cmpReturn(mae_cred->codgara,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               //if ControlCartas(mae_cred->codop,mae_cred->nrocred,"G")
                  seven->(ndbAppend())
                  seven->ADHERENTE   := "1813"
                  seven->NRO_DOCUME  := rdni(mae_cred->codgara)  //strTran(str(mae_cred->codgara),' ','0')
                  seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)),seven->NRO_DOCUME)
                  seven->TIPO        := xtip
                  seven->SEXO        := xsexo
                  seven->AYN         := xnom
                  seven->DOMICILIO   := xdom
                  seven->CODIGO_COB  := "JG"
                  seven->FECHA_INGR  := myDate()
                  seven->CODIGO_ACT  := "0"
                  seven->AVAL        := "03"
                  seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
                  seven->LOCALIDAD   := mae_cli->localidad
                  seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
                  seven->PROVINCIA   := "CORDOBA"
                  seven->(ndbunlock())

                  boleAutom(11,mae_cred->codgara)
               //endif
            endif
            ctrl_cre->(ndbAppend())
            replace ctrl_cre->nrocred with mae_cred->nrocred
            replace ctrl_cre->codop   with mae_cred->codop
            replace ctrl_cre->fecing  with myDate()
            replace ctrl_cre->estado  with 1 //seven
            replace ctrl_cre->userid  with n_userid()
            ctrl_cre->(ndbunlock())
            End_TTS()
         endif
      endif
   endif
   caj_cred->(dbSkip())
   Say(caj_cred->(codop+str(nrocred)),maxrow(),1)
endDo
Restore Screen From Scr
Return

Function jMandoAlSeven(xdni,xgar,ss,gg)
local rta:= .f.
local mm
ss:= .t.
gg:= xgar!=nil .and. xgar>0
if mae_cred->ctrlseve=="N"
   return .f.
endif
Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.)) //aca para creditos en dolares
/*
if mae_oper->moneda==2
   return .f.
endif */
if TotAnti(mae_cred->codop,mae_cred->nrocred)>0
   return .f.
endif
if estaEnSeven(xdni,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
   ss:= .f.
   if xgar!=nil .and. xgar>0
      if estaEnSeven(xgar,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
         Return .f.
      else
         gg:= .t.
      endif
   else
      Return .f.
   endif
else
   gg:= .f.
   if xgar!=nil .and. xgar>0
      if !estaEnSeven(xgar,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
         gg:= .t.
      endif
   endif
endif
if !str(caj_cred->abogado,1)$"0456"
   Rta:= empty(caj_cred->cancela)
else
   if !empty(caj_cred->cancela)
      rta:= .f.
   else
      Rta:= GetMora()>=2
      if !rta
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
                  rta:= .t.
                  return rta
               endif
            else
               rta:= .t.
               return rta
            endif
         endif
      endif
   endif
endif
Return rta

************************************
Procedure Altas_BJSeven(auto)
local scr:= saveScreen()
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma altas al SEVEN Acción Judicial?",{"No","Si"})!=2
      return
   endif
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
caj_tarj->(dbGoTop())
While caj_tarj->(!eof())
   if caj_tarj->(eval(btarj))
      //hacer un bucle por cada adicional
      tarjetas->(dbSetOrder(2))
      tarjetas->(cmpReturn(caj_tarj->titular,,2,.f.))
      while tarjetas->(!eof() .and. titular==caj_tarj->titular)
         rntarj:= tarjetas->(recno())
         if tarjetas->ctrlseve!="N"
            if bjmandoalseven(caj_Tarj->titular,tarjetas->dni)
               Start_TTS()
               if mae_cli->(cmpReturn(tarjetas->dni,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               //if ControlCartas(,,"S",tarjetas->titular)
                  seven->(ndbAppend())
                  seven->ADHERENTE   := "1813"
                  seven->NRO_DOCUME  := rdni(tarjetas->dni)  //strTran(str(tarjetas->titular),' ','0')
                  seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'),seven->NRO_DOCUME)
                  seven->TIPO        := xtip
                  seven->SEXO        := xsexo
                  seven->AYN         := xnom
                  seven->DOMICILIO   := xdom
                  if tarjetas->titular==tarjetas->dni
                     seven->CODIGO_COB  := "AJ"
                  else
                     seven->CODIGO_COB  := "JG"
                  endif
                  seven->FECHA_INGR  := myDate()
                  seven->CODIGO_ACT  := "0"
                  seven->AVAL        := "03"
                  seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
                  seven->LOCALIDAD   := mae_cli->localidad
                  seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
                  seven->PROVINCIA   := "CORDOBA"
                  seven->(ndbunlock())

                  boleAutom(3,tarjetas->dni)
               //endif
               if !empty(tarjetas->garante)
                  if mae_cli->(cmpReturn(tarjetas->garante,,1,.f.))
                     xnom:= mae_cli->nombre
                     xdom:= mae_cli->domicilio
                     xtip:=  str(mae_cli->tipodoc)
                     xsexo:= mae_cli->sexo
                  else
                     xdom:= ""
                     xnom:= ""
                     xtip:= ""
                     xsexo:= ""
                  endif
                  //if ControlCartas(,,"G",tarjetas->titular)
                     seven->(ndbAppend())
                     seven->ADHERENTE   := "1813"
                     seven->NRO_DOCUME  := rdni(tarjetas->garante)  //strTran(str(tarjetas->garante),' ','0')
                     seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'),seven->NRO_DOCUME)
                     seven->TIPO        := xtip
                     seven->SEXO        := xsexo
                     seven->AYN         := xnom
                     seven->DOMICILIO   := xdom
                     seven->CODIGO_COB  := "JG"
                     seven->FECHA_INGR  := myDate()
                     seven->CODIGO_ACT  := "0"
                     seven->AVAL        := "03"
                     seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
                     seven->LOCALIDAD   := mae_cli->localidad
                     seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
                     seven->PROVINCIA   := "CORDOBA"
                     seven->(ndbunlock())

                     boleAutom(11,tarjetas->garante)
                  //endif
               endif
               ctrl_tar->(ndbAppend())
               replace ctrl_tar->titular with tarjetas->titular
               replace ctrl_tar->fecing  with myDate()
               replace ctrl_tar->estado  with 1 //seven
               replace ctrl_tar->userid  with n_userid()
               ctrl_tar->(ndbunlock())
               End_TTS()
            endif
         endif
         tarjetas->(dbSetOrder(2))
         tarjetas->(dbGoto(rntarj))
         tarjetas->(dbSkip())
      enddo
   endif
   caj_tarj->(dbSkip())
   Say(caj_tarj->titular,maxrow(),1)
endDo
Restore Screen From Scr
Return

Function BJMandoAlSeven(xdni,xadi)
local rta:= .f.
if estaEnSeven(xadi,strtran(str(xdni,8),' ','0'))
   Return .f.
endif
/////////////
if !str(caj_tarj->abogado,1)$"045"
   Rta:= empty(caj_tarj->cancela)
else
   if !empty(caj_tarj->cancela)
      rta:= .f.
   else
      Rta:= GetMoraTarj(xdni,dCierreNext,dCierreAct,.t.,,0.10)>=2
   endif
endif
////////////
Return rta




************************************
Procedure Bajas_Seven(auto)
local scr:= saveScreen()
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma bajas al SEVEN?",{"No","Si"})!=2
      return
   endif
endif
mae_cred->(ordSetFocus(3))
mae_cred->(dbGoTop())
While mae_cred->(!eof())
   if mae_cred->(eval(btarj))
      if !en_ajc(mae_Cred->codop,mae_Cred->nrocred)
         Start_TTS()
         if bajoseven(mae_cred->codsolic)
            if mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
               xnom:= mae_cli->nombre
               xdom:= mae_cli->domicilio
               xtip:=  str(mae_cli->tipodoc)
               xsexo:= mae_cli->sexo
            else
               xdom:= ""
               xnom:= ""
               xtip:= ""
               xsexo:= ""
            endif
            seven->(ndbAppend())
            seven->ADHERENTE   := "1813"
            seven->NRO_DOCUME  := rdni(mae_cred->codsolic)  //strTran(str(mae_cred->codsolic),' ','0')
            seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)),seven->NRO_DOCUME,.t.)
            seven->TIPO        := xtip
            seven->SEXO        := xsexo
            seven->AYN         := xnom
            seven->DOMICILIO   := xdom
            seven->CODIGO_COB  := "M "
            seven->FECHA_INGR  := myDate()
            seven->CODIGO_ACT  := "1"
            seven->AVAL        := "03"
            seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
            seven->LOCALIDAD   := mae_cli->localidad
            seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
            seven->PROVINCIA   := "CORDOBA"
            seven->(ndbunlock())

            ctrl_cre->(ndbAppend())
            replace ctrl_cre->nrocred with mae_cred->nrocred
            replace ctrl_cre->codop   with mae_cred->codop
            replace ctrl_cre->fecegr  with myDate()
            replace ctrl_cre->estado  with 1 //seven
            replace ctrl_cre->userid  with n_userid()
            ctrl_cre->(ndbunlock())
         endif
         if !empty(mae_cred->codgara)
            if bajoseven(mae_cred->codgara)
               if mae_cli->(cmpReturn(mae_cred->codgara,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_DOCUME  := rdni(mae_cred->codgara)  //strTran(str(mae_cred->codgara),' ','0')
               seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)),seven->NRO_DOCUME,.t.)
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "MG"
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "1"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               ctrl_cre->(ndbAppend())
               replace ctrl_cre->nrocred with mae_cred->nrocred
               replace ctrl_cre->codop   with mae_cred->codop
               replace ctrl_cre->fecegr  with myDate()
               replace ctrl_cre->estado  with 99 //seven
               replace ctrl_cre->userid  with n_userid()
               ctrl_cre->(ndbunlock())
            endif
         endif
         End_TTS()
      endif
   endif
   mae_cred->(dbSkip())
   Say(mae_cred->(codop+str(nrocred)),maxrow(),1)
endDo
Restore Screen From Scr
Return

Function BajoSeven(xdni)
local rta:= .f.
local btarj:= {|| !PROPIO$NOPROPIO}
if mae_cred->(eval(btarj))
   if GetMora()==0 .or. SaldoCre()<=5
      stacta:= statusacta()
      if str(stacta,1)$"023" //sin acta o con acta firmada al dia o cancelada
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
               rta:= .f.
               return rta
            endif
         endif
         rta:= estaEnSeven(xdni,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
      endif
   endif
endif
Return rta

************************************
Procedure Bajas_SBlue(auto)
local scr:= saveScreen(),dCierreAct
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma bajas del SEVEN de Facil Card?",{"No","Si"})!=2
      return
   endif
endif
GetCAnt()
if cierres->(!bof())
   dCierreAct:= cierres->feccierre
else
   Error("Error en archivo de cierres")
   Return
endif
tarjetas->(ordSetFocus(2))
tarjetas->(dbGoTop())
While tarjetas->(!eof())
   if tarjetas->(eval(btarj))
      if !en_ajt(tarjetas->titular,,tarjetas->ntarj)
         Start_TTS()
         if bBajoSeven(tarjetas->titular,dCierreAct,,tarjetas->dni)
            if mae_cli->(cmpReturn(tarjetas->dni,,1,.f.))
               xnom:= mae_cli->nombre
               xdom:= mae_cli->domicilio
               xtip:=  str(mae_cli->tipodoc)
               xsexo:= mae_cli->sexo
            else
               xdom:= ""
               xnom:= ""
               xtip:= ""
               xsexo:= ""
            endif
            seven->(ndbAppend())
            seven->ADHERENTE   := "1813"
            seven->NRO_DOCUME  := rdni(tarjetas->dni)  //strTran(str(tarjetas->titular),' ','0')
            seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'),seven->NRO_DOCUME,.t.)
            seven->TIPO        := xtip
            seven->SEXO        := xsexo
            seven->AYN         := xnom
            seven->DOMICILIO   := xdom
            seven->CODIGO_COB  := "M "
            seven->FECHA_INGR  := myDate()
            seven->CODIGO_ACT  := "1"
            seven->AVAL        := "03"
            seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
            seven->LOCALIDAD   := mae_cli->localidad
            seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
            seven->PROVINCIA   := "CORDOBA"
            seven->(ndbunlock())

            ctrl_tar->(ndbAppend())
            replace ctrl_tar->titular with tarjetas->titular
            replace ctrl_tar->fecegr  with myDate()
            replace ctrl_tar->estado  with 1 //seven
            replace ctrl_tar->userid  with n_userid()
            ctrl_tar->(ndbunlock())
         endif
         if !empty(tarjetas->garante)
            if bBajoSeven(tarjetas->titular,dCierreAct,tarjetas->garante,tarjetas->dni)
               if mae_cli->(cmpReturn(tarjetas->garante,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_DOCUME  := rdni(tarjetas->garante) //strTran(str(tarjetas->garante),' ','0')
               seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'),seven->NRO_DOCUME,.t.)
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "MG"
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "1"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               ctrl_tar->(ndbAppend())
               replace ctrl_tar->titular with tarjetas->titular
               replace ctrl_tar->fecegr  with myDate()
               replace ctrl_tar->estado  with 99 //seven
               replace ctrl_tar->userid  with n_userid()
               ctrl_tar->(ndbunlock())
            endif
         endif
         End_TTS()
      endif
   endif
   tarjetas->(dbSkip())
   Say(str(tarjetas->titular),maxrow(),1)
endDo
Restore Screen From Scr
Return

******************
Function bBajoSeven(xdni,dCierreAct,xgar,xadi)
local rta:= .f.
local xPagos:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
if estaEnSeven(xadi,strtran(str(xdni,8),' ','0')) .or. (xgar!=nil .and. estaEnSeven(xgar,strtran(str(xdni,8),' ','0')))
   xAjustes:= 0
   xDescu:= 0
   xPagos:= PagosTarj(xdni,myDate(),dCierreAct,@xAjustes,@xDescu)
   liquida->(cmpReturn(str(xdni+1,8),,2,.t.))
   liquida->(ordSetFocus(2))
   liquida->(dbSkip(-1))
   While liquida->(!Bof() .and. titular==xdni)
      If liquida->(eval(btarj))
         exit
      endif
      liquida->(dbSkip(-1))
   endDo
   liquida->(ordSetFocus(1))
   if liquida->titular==xdni .and. liquida->(eval(btarj))
      if liquida->feccierre<dCierreAct
         rta:= .t.
      else
         rta:= xPagos+xAjustes+xDescu>=Liquida->(Sald_Act*((pagomin-5)/100)) .or. Liquida->Sald_Act<=5
      endif
   endif
endif
Return rta

************************************
Procedure Bajas_SJBlue(auto)
local scr:= saveScreen(),dCierreAct
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma bajas del SEVEN de Facil Card (A.J.)?",{"No","Si"})!=2
      return
   endif
endif
caj_tarj->(dbGoTop())
While caj_tarj->(!eof())
   if caj_tarj->(eval(btarj))
      tarjetas->(dbSetOrder(2))
      tarjetas->(cmpReturn(caj_tarj->titular,,2,.f.))
      while tarjetas->(!eof() .and. titular==caj_tarj->titular)
         Start_TTS()
         if bJBajoSeven(tarjetas->titular,,tarjetas->dni)
            if mae_cli->(cmpReturn(tarjetas->dni,,1,.f.))
               xnom:= mae_cli->nombre
               xdom:= mae_cli->domicilio
               xtip:=  str(mae_cli->tipodoc)
               xsexo:= mae_cli->sexo
            else
               xdom:= ""
               xnom:= ""
               xtip:= ""
               xsexo:= ""
            endif
            seven->(ndbAppend())
            seven->ADHERENTE   := "1813"
            seven->NRO_DOCUME  := rdni(tarjetas->dni)  //strTran(str(tarjetas->titular),' ','0')
            seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'),seven->NRO_DOCUME,.t.)
            seven->TIPO        := xtip
            seven->SEXO        := xsexo
            seven->AYN         := xnom
            seven->DOMICILIO   := xdom
            seven->CODIGO_COB  := "AJ"
            seven->FECHA_INGR  := myDate()
            seven->CODIGO_ACT  := "1"
            seven->AVAL        := "03"
            seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
            seven->LOCALIDAD   := mae_cli->localidad
            seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
            seven->PROVINCIA   := "CORDOBA"
            seven->(ndbunlock())

            ctrl_tar->(ndbAppend())
            replace ctrl_tar->titular with tarjetas->titular
            replace ctrl_tar->fecegr  with myDate()
            replace ctrl_tar->estado  with 1 //seven
            replace ctrl_tar->userid  with n_userid()
            ctrl_tar->(ndbunlock())
         endif
         if !empty(tarjetas->garante)
            if bJBajoSeven(tarjetas->titular,tarjetas->garante)
               if mae_cli->(cmpReturn(tarjetas->garante,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_DOCUME  := rdni(tarjetas->garante)  //strTran(str(tarjetas->garante),' ','0')
               seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'),seven->NRO_DOCUME,.t.)
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "JG"
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "1"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               ctrl_tar->(ndbAppend())
               replace ctrl_tar->titular with tarjetas->titular
               replace ctrl_tar->fecegr  with myDate()
               replace ctrl_tar->estado  with 99 //seven
               replace ctrl_tar->userid  with n_userid()
               ctrl_tar->(ndbunlock())
            endif
         endif
         End_TTS()
         tarjetas->(dbSkip())
      enddo
   endif
   caj_tarj->(dbSkip())
   Say(str(caj_tarj->titular),maxrow(),1)
endDo
Restore Screen From Scr
Return

******************
Function bJBajoSeven(xdni,xgar,xadi)
local rta:= .f.
local xPagos:= 0
if xgar!=nil
   if estaEnSeven(xgar,strtran(str(xdni,8),' ','0'))
      rta:= !empty(caj_tarj->cancela)
   endif
else
   if estaEnSeven(xadi,strtran(str(xdni,8),' ','0'))
      rta:= !empty(caj_tarj->cancela)
   endif
endif
Return rta

************************************
Procedure Bajas_JSeven(auto)
local scr:= saveScreen(),dCierreAct
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma bajas del SEVEN de Creditos (A.J.)?",{"No","Si"})!=2
      return
   endif
endif
caj_cred->(dbGoTop())
While caj_cred->(!eof())
   if caj_cred->(eval(btarj))
      if mae_cred->(cmpReturn(caj_cred->(codop+str(nrocred)),,3,.f.))
         Start_TTS()
         if JBajoSeven(mae_cred->codsolic)
            if mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
               xnom:= mae_cli->nombre
               xdom:= mae_cli->domicilio
               xtip:=  str(mae_cli->tipodoc)
               xsexo:= mae_cli->sexo
            else
               xdom:= ""
               xnom:= ""
               xtip:= ""
               xsexo:= ""
            endif
            seven->(ndbAppend())
            seven->ADHERENTE   := "1813"
            seven->NRO_DOCUME  := rdni(mae_cred->codsolic)  //strTran(str(mae_cred->codsolic),' ','0')
            seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)),seven->NRO_DOCUME,.t.)
            seven->TIPO        := xtip
            seven->SEXO        := xsexo
            seven->AYN         := xnom
            seven->DOMICILIO   := xdom
            seven->CODIGO_COB  := "AJ"
            seven->FECHA_INGR  := myDate()
            seven->CODIGO_ACT  := "1"
            seven->AVAL        := "03"
            seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
            seven->LOCALIDAD   := mae_cli->localidad
            seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
            seven->PROVINCIA   := "CORDOBA"
            seven->(ndbunlock())

            ctrl_cre->(ndbAppend())
            replace ctrl_cre->nrocred with mae_cred->nrocred
            replace ctrl_cre->codop   with mae_cred->codop
            replace ctrl_cre->fecegr  with myDate()
            replace ctrl_cre->estado  with 1 //seven
            replace ctrl_cre->userid  with n_userid()
            ctrl_cre->(ndbunlock())
         endif
         if !empty(mae_cred->codgara)
            if JBajoSeven(mae_cred->codsolic,mae_Cred->codgara)
               if mae_cli->(cmpReturn(mae_cred->codgara,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_DOCUME  := rdni(mae_cred->codgara) //strTran(str(mae_cred->codgara),' ','0')
               seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)),seven->NRO_DOCUME,.t.)
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "JG"
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "1"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               ctrl_cre->(ndbAppend())
               replace ctrl_cre->nrocred with mae_cred->nrocred
               replace ctrl_cre->codop   with mae_cred->codop
               replace ctrl_cre->fecegr  with myDate()
               replace ctrl_cre->estado  with 99 //seven
               replace ctrl_cre->userid  with n_userid()
               ctrl_cre->(ndbunlock())
            endif
         endif
         End_TTS()
      endif
   endif
   caj_cred->(dbSkip())
   Say(caj_cred->(codop+str(nrocred)),maxrow(),1)
endDo
Restore Screen From Scr
Return

******************
Function JBajoSeven(xdni,xgar)
local rta:= .f.
local xPagos:= 0
local _rn:= 0
if xgar!=nil
   if estaEnSeven(xgar,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
      if !empty(caj_cred->cancela)
         rta:= .t.
      else
         if str(caj_cred->abogado,1)$"0456"
            //rta := mae_cred->cuotadeu<=0 cambiado el 17/01/2006
            if GetMora()==0 .or. SaldoCre()<=5
	       //ver si tiene acta
               stacta:= statusacta()
               if str(stacta,1)$"023" //sin acta o con acta firmada al dia o cancelada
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
                        rta:= .f.
                     endif
                  endif
		  rta:= .t.
               else
	          rta:= .f.	
               endif
	       
	    else
	       rta:= .f.
	    endif	    
         endif
      endif
   endif
else
   if estaEnSeven(xdni,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
      if !empty(caj_cred->cancela)
         rta:= .t.
      else
         if str(caj_cred->abogado,1)$"0456"
            //rta := mae_cred->cuotadeu<=0 cambiado el 17/01/2006
            if GetMora()==0 .or. SaldoCre()<=5
	       //ver si tiene acta
               stacta:= statusacta()
               if str(stacta,1)$"023" //sin acta o con acta firmada al dia o cancelada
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
                        rta:= .f.
                     endif
                  endif
		  rta:= .t.
               else
	          rta:= .f.	
               endif
	       
	    else
	       rta:= .f.
	    endif	    
         endif
      endif
   endif
endif
/*
if rta
   if str(caj_cred->abogado,1)$"0456"
      stacta:= statusacta()
      if str(stacta,1)$"023" //sin acta o con acta firmada al dia o cancelada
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
               rta:= .f.
            else
               rta:= .t.
            endif
         else
            rta:= .t.
         endif
      else
         rta:= .f.
      endif
   endif
endif
*/
if rta
   //ver si es una refinanciacion
   if reficred->(cmpreturn(mae_cred->(codop+str(nrocred,10)),,1,.f.))
      _rn:= mae_cred->(recno())
      if mae_cred->(cmpreturn(reficred->(ncodop+str(nnrocred,10)),,3,.f.))
         if PrimCuotAdeu() <= reficred->cuotpagas
            rta:= .f.
         endif
      endif
      mae_cred->(dbgoto(_rn))
   endif
endif
Return rta


***************
Function Carga_Disco(auto)
local scr:= saveScreen(),scr2
local nFec:= myDate(),error1:= error2:= .f.,uni
While .t.
   error1:=nerror2:= .f.
   uni:= "A"
   ifnil(@auto,.f.)
   if !auto
      nRecu(10,10,13,70)
      @ 11,11 Say "Fecha:" Get nFec Valid !Empty(nFec)
      Read
      if lastkey()==27
         exit
      endif
   endif
   uni:= "F"
   if !Seven->(cmpReturn(dtos(nfec),,1,.f.))
      error("FECHA SIN MOVIMIENTOS","VERIFIQUE!!!")
      error1:= .t.
      LOOP
   endif
   Save Screen to scr2
   ErrorZ("COPIANDO ALTAS Y BAJAS")
   select seven
   Copy To ('/datos/seven/novedad.dbf') While SEVEN->FECHA_INGR==nfec For !delete()
   mntfloppy(.t.)
   Copy File /datos/seven/novedad.dbf To /srv/floppy/novedad.dbf
   mntfloppy(.f.)
   Restore Screen from scr2
   Close Data
   Error("PROCESO DE COPIA FINALIZO OK")
   Close Data
   if auto
      exit
   endif
enddo
Return


****************************************************
* Listado de Cancelados de Acción Judicial en SEVEN
****************************************************
Procedure cance_seven
private pan1,conhoj,pone1:=pone2:= '',xcs:=' ',fech1:=fech2:=myDate()
save screen to pan1
nrecu(4,10,6,70)
@ 5,12 say " LISTADO DE CANCELADOS DE ACCION JUDICIAL EN SEVEN"
nrecu(10,18,13,70)
@ 11,20 say "Ingrese fecha comienzo de Período    : " get fech1
@ 12,20 say "Ingrese fecha finalización de Período: " get fech2  valid (fech2>=fech1)
Read
if lastkey()<>27
   startprn(,1)
   sele Caj_cred
   go top
   conhoj=0
   tit_seve()
   do while !eof()
      if prow()>67
          tit_seve()
      endif
      pone1=" "
      pone2=" "
      if cancela>=fech1 .and. cancela<=fech2
         sele mae_cred
         set order to 3
         dbseek(caj_cred->(codop+str(nrocred)),.f.)
         If EstaEnSeven(CodSolic,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
                     pone1=" SEVEN"
         endif
         If EstaEnSeven(CodGara,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
                     pone2=" SEVEN"
         endif
         If pone1=" SEVEN" .or. pone2=" SEVEN"
             ? " "+codop+" "+str(nrocred,10)+" "+str(codsolic,8)+"   "+mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))+" "+dtoc(caj_cred->cancela)+pone1
             if codgara<>0
                  ? "                "+str(codgara,8)+"   "+mae_cli->(cmpreturn(mae_cred->codgara,{|| nombre},1,.f.))+"         "+pone2
             endif
         endif
      endif
      sele caj_cred
      skip
   enddo
eject
endprn()
endif
restore screen from pan1
Return

procedure tit_seve()
conhoj=conhoj+1
if conhoj>1
   eject
endif
? nexpande(" CANCELADOS DE ACCION JUDICIAL EN SEVEN")
? nnegrita(empresa)+"                                                    HOJA: "+str(conhoj,3)
? "         Cancelados de A. J. en Seven en el Período: "+dtoc(fech1)+" al "+dtoc(fech2)
? " "
? Replicate('-',80)
?" CodOp. NroCred.    DNI                 Nombre                Fecha Cancel."
? Replicate('-',80)
return



********************************
Function ABM_BSEVEN()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CRED."               ,"M","CRED"           ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"DNI"                 ,"M","DOC"            ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"NOMBRE"              ,"M","APE"            ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOM"            ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"TIPO"                ,"M","QUIEN"          ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"VIGENCIA"            ,"M","VIGENCIA"       ,"@!"        ,".T.",".T.",Nil  })

aAdd(aIndices,{"FECHA:",1,'',.t.,.t.})

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
bajas->(abmTabla(,,,,aDatos,1,,aIndices))

Return

********************************
Function ABM_ABSEVEN()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CRED."               ,"M","NRO_CREDIT"          ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"TIPO;3-DNI"          ,"M","TIPO"                ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"DNI"                 ,"M","NRO_DOCUME"          ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"SEXO"                ,"M","SEXO"                ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"NOMBRE"              ,"M","AYN"                 ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"           ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"TIPO"                ,"M","CODIGO_COB"          ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"VIGENCIA"            ,"M","FECHA_INGR"          ,""        ,".T.",".T.",Nil  })
aAdd(aDatos,{"0-ALTA;1-BAJA"       ,"M","CODIGO_ACT"          ,"@!"        ,".T.",".T.",Nil  })

aAdd(aIndices,{"FECHA:",1,'',.t.,.t.})

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
seven->(abmTabla(,,,,aDatos,1,,aIndices))

Return

///LISTADO NUEVO DE SEVEN

Function lisSeven(xmodo,auto)

data1:= data2:= myDate()
cconf:= "S"

   aob:= xmodo //"A o B"

   select seven
   dbSeek(dtos(data1),.t.)
   auxi:= "'"+dtos(data1)+"'"
   if aob=="A"
      index on nro_Credit to /datos/seven/seven1 while dtos(FECHA_INGR)==&auxi For codigo_Act=="0"
   else
      index on nro_Credit to /datos/seven/seven1 while dtos(FECHA_INGR)==&auxi For codigo_Act=="1"
   endif
   go top
   data1:= fecha_ingr

   ifnil(@auto,.f.)
   if !auto
      StartPrn(,1)
   else
      StartPrn(.f.,1)
   endif
   MSel(0)
   SetComp(.T.)
   TituSeven(AoB)


while !eof()
     If Prow() > 41
         If AoB=='A'
            ? "+------------------------------------------------------------------------------------------------------------------------------+"
         ElseIf AoB=='B'
            ? "                   +------------------------------------------------------------------------------------------+"
         EndIf
         PieSeven()
         Eject
         TituSeven(AoB)
      EndIf


      if aob=="A" .and. codigo_Act=="0"
         ? "¦  "+Sexo+" ¦ "+SubStr(ayn,1,28)+" ¦ "+left(Domicilio,25)+"   ¦    "+TIPO+" ¦ "+Nro_Docume+"  ¦ "+left(Nro_Credit,14)+" ¦    "+codigo_cob+"    ¦   "+aval+"  ¦     ¦"
      endif
      if aob=="B" .and. codigo_Act=="1"
         ? "                   ¦     ¦  "+Sexo+"  ¦ "+SubStr(ayn,1,28)+"              ¦ "+Nro_Docume+"  ¦ "+LEFT(Nro_Credit,14)+" ¦     ¦"
      endif
      Skip
   EndDo
   If AoB=='A'
      Do while Prow() < 42
         ? "¦    ¦                              ¦                             ¦      ¦           ¦                ¦          ¦       ¦     ¦"
      Enddo
      ? "+------------------------------------------------------------------------------------------------------------------------------+"
   Else
      Do while Prow() < 42
         ? "                   ¦     ¦     ¦                                           ¦           ¦                ¦     ¦"
      Enddo
         ? "                   +------------------------------------------------------------------------------------------+"
   EndIf
   PieSeven()
   Eject
   SetComp(.F.)
   if !auto
      EndPrn()
   else
      EndPrn(2,.f.)
   endif
   //TSEVE->(NUSE())
   SEVEN->(NUSE())
Return

***********

Function TituSeven(AB)
   If AB=='A'
      Movim:='  A L T A S '
   Else
      Movim:='  B A J A S '
   EndIf
   ? "                                                                                                          "
   ? "                                                                                                          "
   ? "                                                                                                          "
   ? "                                                                                                          "
   ? "                                                                                                          "
   ? "                                                                                                          "
   ? "Señores de                                                                                                Adherente Nº 1813 "
   ? "SEVEN S.R.L.                                                                                          Córdoba  : "+ DTOC(myDate())
   ? "CORDOBA                                                                        "
   ? ""
   ? "Comunicamos a ustedes las siguientes "+Movim+" registradas durante el mes de "+tMes(data1)+" de "+str(year(data1),4)+" para ser publicadas mediante"
   ? "el Servicio de Deudores Morosos, de uso confidencial y estrictamente resevado para Adherentes."
   ?
   ?
   If AB=='A'
      ? "+------------------------------------------------------------------------------------------------------------------------------+"
      ? "¦SEXO¦      APELLIDO Y NOMBRE       ¦          DOMICILIO          ¦ TIPO ¦ DOCUMENTO ¦   Nº CREDITO   ¦ GESTION  ¦ AVAL  ¦ USO ¦"
      ? "¦    ¦                              ¦                             ¦      ¦ IDENTIDAD ¦                ¦ COBRANZA ¦       ¦ INT.¦"
      ? "+----+------------------------------+-----------------------------+------+-----------+----------------+----------+-------+-----¦"
   Else
      ? "                   +------------------------------------------------------------------------------------------+"
      ? "                   ¦ USO ¦ SEXO¦            APELLIDO Y NOMBRE              ¦ DOCUMENTO ¦   Nº CREDITO   ¦ USO ¦"
      ? "                   ¦ INT.¦     ¦                                           ¦ IDENTIDAD ¦                ¦ INT.¦"
      ? "                   +-----+-----+-------------------------------------------+-----------+----------------+-----¦"
   Endif
Return Nil

**********

Procedure PieSeven
   ?      ""
   ?      "Observaciones:_____________________________________________________________________________________________________________"
   ?      "                                                                                                                           "
   ?      "---------------------------------------------------------------------------------------------------------------------------"
   ?      ""
   ?      ""
   ?      "        +--------------------------------------+"
   ?      "        ¦           Para Uso Interno           ¦"
   ?      "        +--------------------------------------¦"
   ?      "        ¦ Ingreso:                             ¦"
   ?      "        +--------------------------------------¦"
   ?      "        ¦          ¦    F.A.M.   ¦   Proceso   ¦"
   ?      "        +----------+-------------+-------------¦"
   ?      "        ¦ Controlo ¦             ¦             ¦"
   ?      "        ¦          ¦             ¦             ¦"
   ?      "        +--------------------------------------¦                                    ----------------------------------     "
   ?      "        ¦ Planilla Nº                          ¦                                              Firma y Sello                "
   ?      "        +--------------------------------------+                                                                           "
Return




Function GetAltaBaja(cC)
   Local cRta:=Space(5)
   Do Case
      Case cC='A'
         cRta := 'Altas'
      Case cC='A'
         cRta := 'Bajas'
   EndCase
Return cRta


procedure mandocred()

   if mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
      xnom:= mae_cli->nombre
      xdom:= mae_cli->domicilio
      xtip:=  str(mae_cli->tipodoc)
      xsexo:= mae_cli->sexo
   else
      xdom:= ""
      xnom:= ""
      xtip:= ""
      xsexo:= ""
   endif

   seven->(ndbAppend())
   seven->ADHERENTE   := "1813"
   seven->NRO_DOCUME  := rdni(mae_cred->codsolic) //strTran(str(mae_cred->codsolic),' ','0')
   seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)),seven->NRO_DOCUME)
   seven->TIPO        := xtip
   seven->SEXO        := xsexo
   seven->AYN         := xnom
   seven->DOMICILIO   := xdom
   seven->CODIGO_COB  := "M "
   seven->FECHA_INGR  := myDate()
   seven->CODIGO_ACT  := "0"
   seven->AVAL        := "03"
   seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
   seven->LOCALIDAD   := mae_cli->localidad
   seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
   seven->PROVINCIA   := "CORDOBA"
   seven->(ndbunlock())

   boleAutom(3,mae_Cred->codsolic)

return
