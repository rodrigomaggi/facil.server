#include "print.ch"
#include "inkey.ch"

Function valifoto(xfoto,xdni)
local rta:= .f.
if xfoto==0
   rta:= .t.
else
    if xfoto<10000
	_foto:= "100_"+strzero(xfoto,4)+".jpg"
    else
	sfoto:= alltrim(str(xfoto))
	do case
	case len(sfoto)==5
	    _foto:= "10"+left(sfoto,1)+"_"+substr(sfoto,2)+".jpg"
	case len(sfoto)==6
	    _foto:= "1"+left(sfoto,2)+"_"+substr(sfoto,3)+".jpg"
	case len(sfoto)==7
	    _foto:= left(sfoto,3)+"_"+substr(sfoto,4)+".jpg"
	end case
    endif

   rta:= !fotos->(cmpreturn(_foto,,1,.f.))
   if !rta
      if fotos->dni==xdni .and. fotos->tipo=="INVESTIGACION DE DOM"
         rta:= .t.
      else
         Error("Foto ya registrada",str(fotos->dni)+" "+dtoc(fotos->fecha),fotos->tipo)
      endif
   endif
endif
return rta

Procedure CargaInfoInvestiga()
local scr:= saveScreen()
local xdni:= 0
local xom:= " "
local aStr:= {}
if !n_Login()
   Return
endif
if !Autorizado("COBRA")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(1,1,23,70)
   @ 2,2 Say "DNI:" Get xdni Picture "99999999" valid {|| x:= ayucli(@xdni),Say(mae_cli->nombre),x}
   read
   if lastkey()==27
      exit
   endif
   xom:= " "
   aRec:= {}
   aStr:= {}
   investig->(dbsetorder(1))
   if investig->(dbseek(str(xdni,8),.f.))
      while investig->(!eof() .and. dni==xdni)
         aAdd(aStr,investig->(dtoc(fecha)+"|"+status+"|"+if(dt=="T","Emp: "+alltrim(empresa)+"|","")+alltrim(domicilio)+"|"+alltrim(localidad)))
	 aAdd(aRec,investig->(recno()))
         investig->(dbskip())
      enddo
   endif
   if len(astr)==0
      Error("Sin investigaciones para cargar")
   else      
      xopc:= confirm("Seleccione:",aStr,3,2,"M")
      if xopc>0
         investig->(dbgoto(aRec[xopc]))
	 @ 3,50 Say investig->fecha
	 xFoto:= val(strtran(substr(investig->foto,1,8),"_",""))
	 xEmpresa:= investig->empresa
	 xDomicilio:= investig->domicilio
	 xDomiOK:= investig->domiok
	 xLocalidad:= investig->localidad
         xAtendio:= investig->atendio
         xVivienda:= investig->vivienda
         xDerecho:= investig->derecho
         xIzquierdo:= investig->izquierdo
         xFrente:= investig->frente
         xFachada:= investig->fachada
	 xobs:= investig->obs
	 xFecConf:= investig->fecconf
	 do case
	 case investig->dt=="D"
	    do case
	    case investig->status==" "
	       @ 3,2 Say "Informe de domicilio sin registrar"
	    case investig->status=="O"
	       @ 3,2 Say "Informe de domicilio Registrado y OK"
	       xOM:= "O"
	    case investig->status=="M"
	       @ 3,2 Say "Informe de domicilio Registrado y Mal"
	       xOM:= "M"
	    end case
	    @ 4,2 Say "Domicilio [O]k/[M]al/Mal con [D]etalles:" get xOM Picture "!" valid xOM$"OMD"
	    @ 4,50 Say "Foto:" Get xFoto Picture "9999999" when xOM$"OD" valid valifoto(xfoto,xdni) 
	    @ 5,2 Say "Domicilio: "+investig->domicilio
	    @ 6,2 Say "Correccion Domicilio:" Get xDomiOK Picture "@!" when xOM$"OD" 
	    @ 7,2 Say "Localidad: "+investig->localidad
	    @ 8,2 Say "Atendio:" Get xAtendio Picture "@!" when xOM$"OD" 
	    @ 9,2 Say "Vivienda:" Get xVivienda Picture "@!" when xOM$"OD"
	    @10,2 Say "Derecho:" Get xDerecho Picture "@!" when xOM$"OD"
	    @11,2 Say "Izquierdo:" Get xIzquierdo Picture "@!" when xOM$"OD"
	    @12,2 Say "Frente:" Get xFrente Picture "@!" when xOM$"OD"
	    @13,2 Say "Fachada:" Get xFachada Picture "@!" when xOM$"OD"
	    @14,2 Say "Fecha Confirmacion:" Get xFecConf valid xFecConf<=mydate() .and. xFecConf>=investig->fecha
	 case investig->dt=="T"
	    do case
	    case investig->status==" "
	       @ 3,2 Say "Informe de empleo sin registrar"
	    case investig->status=="O"
	       @ 3,2 Say "Informe de empleo Registrado y OK"
	       xOM:= "O"
	    case investig->status=="M"
	       @ 3,2 Say "Informe de empleo Registrado y Mal"
	       xOM:= "M"
	    end case
	    @ 4,2 Say "Empresa: "+investig->empresa
	    @ 5,2 Say "Empresa [O]k/[M]al/Mal con [D]etalles:" get xOM Picture "!" valid xOM$"OMD"
	    @ 6,2 Say "Domicilio: "+investig->domicilio
	    @ 7,2 Say "Correccion Domicilio:" Get xDomiOK Picture "@!" when xOM$"OD"
	    @ 8,2 Say "Localidad: "+investig->localidad
	    @ 9,2 Say "Atendio:" Get xAtendio Picture "@!" when xOM$"OD"
	    @10,2 Say "Obs:" Get xObs Picture "@!" when xOM$"OD"
	    @11,2 Say "Fecha Confirmacion:" Get xFecConf valid xFecConf<=mydate() .and. xFecConf>=investig->fecha
	 end case
	 Read
	 if lastkey()==13
	    if confirm("Confirma datos:",{"Si","No"})==1
	       if xOM=="D"
	          xOM:= "M"
	       endif
	       if xfoto>0 
    		    if xfoto<10000
    			_foto:= "100_"+strzero(xfoto,4)+".jpg"
    		    else
			sfoto:= alltrim(str(xfoto))
			do case
			case len(sfoto)==5
        		    _foto:= "10"+left(sfoto,1)+"_"+substr(sfoto,2)+".jpg"
			case len(sfoto)==6
        		    _foto:= "1"+left(sfoto,2)+"_"+substr(sfoto,3)+".jpg"
			case len(sfoto)==7
        		    _foto:= left(sfoto,3)+"_"+substr(sfoto,4)+".jpg"
			end case
    		    endif

	          if !fotos->(cmpreturn(_foto,,1,.f.))
   	             fotos->(ndbappend())
   	             fotos->dni:= xdni
	             fotos->foto:= _foto
	             fotos->fecha:= mydate()
	             fotos->tipo:= "INVESTIGACION DE DOMICILIO"
	             fotos->userid:= n_userid()	       
				 fotos->detalle:= investig->(alltrim(domicilio)+"|"+alltrim(localidad))
	             fotos->(dbunlock())
	             fotos->(dbcommit())
		  else
	             if !(fotos->dni==xdni .and. fotos->tipo=="INVESTIGACION DE DOM")
		        xfoto:= 0
		     endif
		  endif
	       else
	          xfoto:= 0
	       endif	       
	       investig->(nrlock())
	       investig->status:= xOM
	       investig->domiok:= xdomiok
	       investig->atendio:= xatendio
	       investig->obs:= xobs
	       if investig->dt=="D"
	          investig->vivienda:= xvivienda
		  investig->derecho:= xderecho
		  investig->izquierdo:= xizquierdo
		  investig->frente:= xfrente
		  investig->fachada:= xfachada
		  if xfoto>0
   		     investig->foto:= _foto
		  endif
	       endif
	       investig->fecconf:= xfecconf
	       investig->(dbunlock())
	       investig->(dbcommit())
	    endif
	 endif
      endif
   endif
enddo
restore Screen From Scr
Return

Procedure prninvestiga()
local xfec:= mydate()
local xdni:= 999
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha:" Get xFec valid !empty(xFec)
   @ 7,6 Say "DNI:" Get xdni Picture "99999999" valid {|| x:= xdni==999 .or. ayucli(@xdni),Say(if(xdni==999,"Todos            ",mae_cli->nombre)),x}
   read
   if lastkey()==27
      exit
   endif
   startprint(pLaser,1)
   select investig
   investig->(dbsetorder(2)) 
   if xdni==999
      set filter to !impreso
      investig->(dbseek(dtos(xfec),.f.))
      xbloq:= {|| investig->(!eof() .and. fecha==xfec)}
   else
      investig->(dbseek(dtos(xfec)+str(xdni,8),.f.))
      xbloq:= {|| investig->(!eof() .and. fecha==xfec .and. dni==xdni)}
   endif
   while eval(xbloq)
      xdni:= investig->dni
      ?
      ?
      ? nExpande("Facil S.A.")
      ? nNegrita("Préstamos personales         INFORMES Y GESTIONES")
      ? "---------------------------------------------------------------------------"
      ? nComprime(direcc+" - "+telef),"    ",nNegrita(dtoc(xfec)),"   FOTO NRO: ___-________.JPG"
      ?
      ? "CLIENTE:",mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),"DOCUMENTO",str(xdni,8)
      if investig->(!eof() .and. dni==xdni .and. fecha==xfec .and. dt=="D")
         ? "-----------------------------------------------------------------------------------"
         ? "OK | MAL |  FECHA   | DOMICILIOS                                       CORRECCIONES"
         ? "-----------------------------------------------------------------------------------"
         while investig->(!eof() .and. dni==xdni .and. fecha==xfec .and. dt=="D")
            ? "   |     |    /     | "+alltrim(investig->domicilio)+"|"+alltrim(investig->localidad)
            ? "-----------------------------------------------------------------------------------"
	    investig->(nrlock())
	    investig->impreso:= .t.
	    investig->(dbunlock())
	    investig->(dbcommit())
            investig->(dbskip())
         enddo
	 ?
         ? "Atendio: ___________________ Vivienda: ________________"
         ? "                                                               ÀÄÄÄÄÄÄÙ    "
         ? "Derecho: ______________________________________________                    "
         ? "                                                           ¿   ÚÄÄÄÄÄÄ¿   Ú"
         ? "Izquierdo: ____________________________________________    ³   ³      ³   ³"
         ? "                                                           ³   ³      ³   ³"
         ? "Frente: _______________________________________________    Ù   ÀÄÄÄÄÄÄÙ   À"
         ? "                                                                           "
         ? "Fachada: ______________________________________________        ÚÄÄÄÄÄÄ¿    "
      endif
      ?
      if  investig->(!eof() .and. dni==xdni .and. fecha==xfec .and. dt=="T")
         ? "-----------------------------------------------------------------------------------"
         ? "OK | MAL |  FECHA   | TRABAJOS                                         CORRECCIONES"
         ? "-----------------------------------------------------------------------------------"
         while investig->(!eof() .and. dni==xdni .and. fecha==xfec .and. dt=="T")
            ? "   |     |    /     | "+alltrim(investig->domicilio)+"|"+alltrim(investig->localidad)+"|"+alltrim(investig->empresa)
            ? "-----------------------------------------------------------------------------------"
	    investig->(nrlock())
	    investig->impreso:= .t.
	    investig->(dbunlock())
	    investig->(dbcommit())
            investig->(dbskip())
         enddo
	 ?
         ? "                                                               ÀÄÄÄÄÄÄÙ    "
         ? "Atendio: ______________________________________________                    "
         ? "                                                           ¿   ÚÄÄÄÄÄÄ¿   Ú"
         ? "Obs: __________________________________________________    ³   ³      ³   ³"
         ? "                                                           ³   ³      ³   ³"
         ? "_______________________________________________________    Ù   ÀÄÄÄÄÄÄÙ   À"
         ? "                                                                           "
         ? "_______________________________________________________        ÚÄÄÄÄÄÄ¿    "
      endif
      eject
   enddo
   set filter to
   endprint()
   Error("Formularios para investigar impresos")
enddo
return

Procedure lstinvestigaciones()
local xfec:= mydate()
local xfec1:= mydate()
local xfec2:= mydate()
local xdni:= 999
local xmodo:= "A"
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" Get xFec1 valid !empty(xFec1)
   @ 7,6 Say "      hasta:" Get xFec2 valid xFec2>=xFec1
   @ 8,6 Say "[P]endientes/[C]ompletos/[A]mbos:" Get xModo Picture "!" valid xModo$"PCA"
   read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   aLista:= {}
   select investig
   investig->(dbsetorder(2)) //por fecha y dni + dt
   investig->(dbseek(dtos(xfec1),.t.))
   while investig->(!eof() .and. fecha<=xfec2)
      xdni:= investig->dni
      aAdd(aLista,{xdni,0,0,.f.,.t.})
      xpos:= len(aLista)
      xfec:= investig->fecha
      while investig->(!eof() .and. dni==xdni .and. fecha==xfec .and. dt=="D")
         if !investig->impreso
	    aLista[xpos,4]:= .t.
	 endif
	 if investig->status==" "
	    aLista[xpos,5]:= .f. //con uno que esta pendiente, se considera pendiente
	 endif
         aLista[xpos,2]++
         investig->(dbskip())
      enddo
      while investig->(!eof() .and. dni==xdni .and. fecha==xfec .and. dt=="T")
         if !investig->impreso
	    aLista[xpos,4]:= .t.
	 endif
	 if investig->status==" "
	    aLista[xpos,5]:= .f. //con uno que esta pendiente, se considera pendiente
	 endif
         aLista[xpos,3]++
         investig->(dbskip())
      enddo
   enddo
   ? "FACIL S.A."
   ? "PRESTAMOS PERSONALES    INFORMES Y GESTIONES        "+dtoc(xfec1)+" "+dtoc(xfec2)
   ? "-------------------------------------------------------------------------------"
   ? "Listado de personas con domicilios y empleos investigados" 
   do case 
   case xmodo=="P"
      ?? " - Pendientes"
   case xmodo=="C"
      ?? " - Completos"
   end case
   ? "-------------------------------------------------------------------------------"
   ? "DNI      NOMBRE                                   DOM EMP"
   ? "-------------------------------------------------------------------------------"
   for xpos:= 1 to len(aLista)
      do case 
      case xmodo=="P"
         xok:= !aLista[xpos,5]
      case xmodo=="C"
         xok:= aLista[xpos,5]
      case xmodo=="A"
         xok:= .t.
      end case
      if xok
         ? str(aLista[xpos,1],8),mae_cli->(cmpreturn(aLista[xpos,1],{|| nombre},1,.f.)),str(alista[xpos,2],3),str(alista[xpos,3],3)
	 if aLista[xpos,5]
  	    ?? " C"
	 else
  	    ?? " P"
	 endif
         if aLista[xpos,4]
            ?? " Sin Imprimir"
         endif
      endif
   endfor
   ? "-------------------------------------------------------------------------------"
   eject
   endprn()
enddo
return

Function muestroinv(xdni,xcarga)
local xr:= 12
xcarga:= 0
investig->(dbsetorder(1))
if investig->(dbseek(str(xdni,8)+dtos(mydate()),.f.))
   while investig->(!eof() .and. dni==xdni .and. fecha==mydate())
      @ xr,6 Say investig->(if(dt=="T",alltrim(empresa)+"|","")+alltrim(xdomicilio)+"|"+alltrim(localidad))
      xr++
      xcarga++
      investig->(dbskip())
   enddo
endif
return .t.

Function validxx()
local xpos
local auxxx:= ""
xpos:= aScan(aRec,{|x| x[1]==row()})
if xpos>0 
   investig->(dbgoto(aRec[xpos,2]))
   if investig->fecha<mydate()
      auxxx:= "RB "
      if xx$"RB " 
         aRec[xpos,3]:= xx
      endif
   else
      auxxx:= "B "
      if xx$"B "
         aRec[xpos,3]:= xx
      endif
   endif
endif
return xx$auxxx

Function istatus()
local xstatus
local xdomicilio
         xstatus:= ""
         if investig->dt=="D"
            do case
   	    case investig->status==" "
	       xstatus:= "D.Pen"
	    case investig->status=="O"
	       xstatus:= "D.Ok."
	    case investig->status=="M"
	       xstatus:= "D.Mal"
            end case
         else
            do case
	    case investig->status==" "
	       xstatus:= "E.Pen"
	    case investig->status=="O"
	       xstatus:= "E.Ok."
	    case investig->status=="M"
	       xstatus:= "E.Mal"
            end case
         endif
         xdomicilio:= alltrim(investig->domicilio)
         if !Empty(investig->domiok)
            xdomicilio+= " ["+alltrim(investig->domiok)+"]"
         endif
return {xstatus,xdomicilio}


Function InvPosibDom()
local scr:= saveScreen()
local xdni:= 0
local xDT:= " "
local xEmpresa:= space(50)
local xDomicilio:= space(50)
local xLocalidad:= space(30)
if !n_Login()
   Return
endif
if !Autorizado("COBRA")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   xDT:= " "
   xEmpresa:= space(50)
   xDomicilio:= space(50)
   xLocalidad:= space(30)
   xcarga:= 0
   nRecu(5,5,23,95)
   @ 6,6 Say "DNI:" Get xdni Picture "99999999" valid {|| x:= ayucli(@xdni),Say(mae_cli->nombre),x}
   read
   if lastkey()==27
      exit
   endif
   xr:= 7
   aRec:= {}
   investig->(dbsetorder(1))
   if investig->(dbseek(str(xdni,8),.f.))
      while investig->(!eof() .and. dni==xdni)
         xstatus:= ""
         if investig->dt=="D"
            do case
   	    case investig->status==" "
	       xstatus:= "D.Pen"
	    case investig->status=="O"
	       xstatus:= "D.Ok."
	    case investig->status=="M"
	       xstatus:= "D.Mal"
            end case
         else
            do case
	    case investig->status==" "
	       xstatus:= "E.Pen"
	    case investig->status=="O"
	       xstatus:= "E.Ok."
	    case investig->status=="M"
	       xstatus:= "E.Mal"
            end case
         endif
         xdomicilio:= alltrim(investig->domicilio)
         if !Empty(investig->domiok)
            xdomicilio:= investig->domiok
         endif
         aAdd(aRec,{xr,investig->(recno())," "})
	 xx:= " "
         @ xr,6 Say investig->(xstatus+"|"+dtoc(fecha))+" (*1)" Get xx when {|| xx:= " ",.t.} Picture "!" valid validxx()
         @ xr,28 Say investig->(if(dt=="T",alltrim(empresa)+"|","")+alltrim(xdomicilio)+"|"+alltrim(localidad))
         xr++
         investig->(dbskip())
      enddo
   endif
   xI:= "S"
   xDomicilio:= space(50)
   @ xr,6 Say "Domicilio/Trabajo:" Get xDT picture "!" valid xDT$"DT "
   @ xr+1,6 Say "Empresa:" Get xEmpresa Picture "@!" when xDT=="T" valid !empty(xEmpresa)
   @ xr+2,6 Say "Domicilio:" Get xDomicilio Picture "@!" valid !empty(xDomicilio) when xDT$"DT"
   @ xr+3,6 Say "Localidad:" Get xLocalidad Picture "@!" valid !empty(xLocalidad) when xDT$"DT"
   @ xr+4,6 Say "Para Imprimir:" Get xI Picture "@!" valid xI$"SN"
   @ xr+5,6 Say "(*1) R -> Reenviar | B -> Borrar"
   read
   if lastkey()==27
      loop
   endif
   for i:= 1 to len(aRec)
      if aRec[i,3]$"RB"
         investig->(dbgoto(aRec[i,2]))
         if aRec[i,3]=="R"
	    rDT:= investig->dt
	    rempresa:= investig->empresa
	    rdomicilio:= investig->domicilio
	    if !empty(investig->domiok)
	       rdomicilio:= investig->domiok
	    endif
	    rlocalidad:= investig->localidad
            investig->(ndbappend())
            investig->dni:= xdni
            investig->dt:= rdt
            investig->empresa:= rEmpresa
            investig->domicilio:= rDomicilio
            investig->localidad:= rlocalidad
            investig->fecha:= mydate()
            investig->hora:= time()
            investig->impreso:= xI=="N"
            investig->userid := n_UserId()
	 else
	    //es baja
	    investig->(nrlock())
	    investig->(dbdelete())
	 endif
         investig->(dbunlock())
         investig->(dbcommit())
      endif
   endfor
   if xDT$"DT"
      investig->(ndbappend())
      investig->dni:= xdni
      investig->dt:= xdt
      investig->empresa:= xEmpresa
      investig->domicilio:= xDomicilio
      investig->localidad:= xlocalidad
      investig->fecha:= mydate()
      investig->hora:= time()
      investig->impreso:= xI=="N"
      investig->userid := n_UserId()
      investig->(dbunlock())
      investig->(dbcommit())
   endif
enddo
restore Screen From Scr
Return


Function CargaInfo()
local scr:= saveScreen()
local xdni:= 0
if !n_Login()
   Return
endif
if !Autorizado("COBRA")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "DNI:" Get xdni valid {|| x:= ayucli(@xdni),Say(mae_cli->nombre),x}
   read
   if lastkey()==27
      exit
   endif
   Cobrador(xdni,5,.f.)
enddo
restore Screen From Scr
Return

Function AltasCobrador()
local scr:= saveScreen(),h
local rn
local btarj:= {|| !PROPIO$NOPROPIO}
local xdias:= 0
if !n_Login()
   Return
endif
if !Autorizado("COBRA")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if confirm("Confirma carga de creditos al cobrador",{"No","Si"})<>2
   return
endif
While .t.
   h:= 1
   xMora:= 0
   xMoraH:= 0
   nRecu(10,10,20,70)
   @ 11,11 Say "Mora desde:" Get xmora Picture "99" valid xmora>=1
   @ 12,11 Say "     hasta:" Get xmorah Picture "99" valid xmorah>=xmora
   read
   if lastkey()==27
      exit
   endif
   xops:= confirm("Seleccione:",{"Todos","Con Pagos Registrados","Sin Pagos Registrados"})
   if xops==0
      Loop
   endif
   infocob->(dbSetOrder(1))
   cta_cte->(dbSetOrder(1))
   aStru:= {}
   aAdd(aStru,{"Barrio" ,"C",25,0})
   aAdd(aStru,{"codop"  ,"C", 3,0})
   aAdd(aStru,{"nrocred","N",10,0})
   aAdd(aStru,{"NTarj"  ,"C",19,0})
   aAdd(aStru,{"dni"    ,"N", 8,0})
   aAdd(aStru,{"gar"    ,"N", 8,0})
   aAdd(aStru,{"abogado","N", 3,0})
   aAdd(aStru,{"mora"   ,"N", 5,0})
   aAdd(aStru,{"morat"  ,"N", 5,0})
   aAdd(aStru,{"saldo"  ,"N",10,2})
   aAdd(aStru,{"fec3"   ,"D", 8,0})
   aAdd(aStru,{"cancela","D", 8,0})
   aAdd(aStru,{"cobrador","N",3,0})
   aAdd(aStru,{"fecultp","D",8,0})
   aAdd(aStru,{"fecultpt","D",8,0})
   aAdd(aStru,{"fecultcd","D",8,0})
   aAdd(aStru,{"feccob" ,"D",8,0})
   aAdd(aStru,{"cobdom" ,"D",8,0})
   aAdd(aStru,{"cobtra" ,"D",8,0})
   aAdd(aStru,{"DTA"    ,"C",1,0})
   tmp:= getnomdbfaux("crm")
   dbCreate(tmp,aStru)
   nUse(tmp,{},.f.)
   nArea:= Select()
   index on dni to (left(tmp,8))
   impupago->(dbSetOrder(1))
   mae_Cred->(dbSetOrder(3))
   mae_Cred->(dbGoTop())
   xblo:= {|| mae_cred->(!Eof())}
   eBlo:= {|| .t.}
   While Eval(xblo)
      if mae_cred->(eval(btarj))
         ajok:= .t.
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            if str(caj_cred->abogado,1)$"045" .and. empty(caj_cred->cancela)
               if !empty(caj_cred->fec3)
                  ajok:= .f.
               endif
            else
               ajok:= .f.
            endif
         else
            if mae_cred->cuotadeu==0
               if str(statusacta(),1)$"03" //sin acta o acta cancelada
                  ajok:= .f.  //credito cancelado
               endif
            endif
         endif
         if ajok
            ultfec:= ctod('')
            ultinfo:= ctod('')
            ultinfot:= ctod('')
            //buscar cambio de domicilio....
            xucd:= ctod('')
            if domic->(dbseek(str(mae_cred->codsolic,8),.f.,.t.))
               xucd:= domic->fecha
            endif
            if !encobrador(mae_cred->codsolic,@ultfec,max(xucd,mae_cred->fecalta),@ultinfo,@ultinfot)
               nMora:= GetMora()
               //veo si esta en mora con la moratoria
               mvto:= ctod("")
               mfec:= moracred->fecha
               msaldoven:= 0
               mctavenc:= 0
               moramora:= 0
               rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred,,.t.)
               if rtamorato[1] .and. rtaMorato[7]=="C"
                  //esta en moratoria
                  For i:= 1 to len(rtaMorato[12])
                     if rtaMorato[12,i,2]<myDate() .and. rtaMorato[12,i,3]>0
                        if empty(mvto)
                           mvto:= rtaMorato[12,i,2]
                        endif
                        msaldoven+= rtaMorato[12,i,1]
                        mctavenc++
                     endif
                  EndFor
               endif
               if !empty(mvto)
                  //tiene una moratoria atrazada
                  moramora:= ((year(myDate())-year(mvto))*12)+(month(myDate())-month(mvto))
                  if day(mvto)<day(myDate())
                     moramora++
                  endif
               endif
               if rtamorato[1] .and. rtaMorato[7]=="C"
                  nMora:= min(nMora,moramora)
               endif
               //fin de mora de moratoria
               if nMora>=xmora .and. nMora<=xMorah
                  //buscar fecha de ultimo pago
                  fup:= ctod('')
                  cta_cte->(dbSeek(mae_cred->(codop+Str(nrocred+1,10)),.t.))
                  cta_cte->(dbSkip(-1))
                  if cta_cte->(codop+Str(nrocred)) == mae_cred->(codop+Str(nrocred))
                     While cta_cte->(!bof() .and. cta_cte->(codop+Str(nrocred)) == mae_cred->(codop+Str(nrocred)))
                        if cta_cte->codint == 2
                           fup:= cta_cte->fecalt
                           exit
                        endif
                        cta_cte->(dbSkip(-1))
                     Enddo
                  endif
                  rec_dol->(dbSetOrder(2))
                  if rec_dol->(dbSeek(mae_cred->(codop+Str(nrocred)),.f.,.t.))
                     if fup<rec_dol->fecha
                        fup:= rec_dol->fecha
                     endif
                  endif
                  fupt:= ctod('')
                  if tarjetas->(cmpreturn(mae_Cred->codsolic,,1,.f.))
                     cta_tarj->(dbSeek(str(mae_Cred->codsolic+1,8),.t.))
                     cta_tarj->(dbSkip(-1))
                     if cta_tarj->titular == mae_Cred->codsolic
                        While cta_tarj->(!bof() .and. cta_tarj->titular == mae_Cred->codsolic)
                           if cta_tarj->codint == 2
                              fupt:= cta_tarj->fecmov
                              exit
                           endif
                           cta_tarj->(dbskip(-1))
                        enddo
                     endif
                  endif
                  //fin buscar
                  do case
                  case xops==1 //todos
                     xok:= .t.
                  case xops==2 //conpagos
                     xok:= !empty(max(fup,fupt))
                  case xops==3 //sin pagos
                     xok:= empty(max(fup,fupt))
                  endcase
                  if xok
                     (nArea)->(ndbAppend())
                     replace (nArea)->codop with mae_cred->codop
                     replace (nArea)->nrocred with mae_cred->nrocred
                     replace (nArea)->nTarj with tarjetas->ntarj
                     replace (nArea)->dni with mae_cred->codsolic
                     replace (nArea)->mora with nMora
                     replace (nArea)->fecultp with fup
                     replace (nArea)->fecultpt with fupt
                     replace (nArea)->fecultcd with xucd
                     replace (nArea)->feccob with ultfec
                     replace (nArea)->cobdom with ultinfo
                     replace (nArea)->cobtra with ultinfot
                     mae_cli->(cmpreturn((nArea)->dni,,1,.f.))
                     replace (nArea)->Barrio with getbarrio(mae_cli->barrio)
                  endif
               endif
            endif
         endif
      endif
      mae_Cred->(dbSkip())
      work()
   endDo
   impupago->(dbSetOrder(1))
   GetCAnt()
   if cierres->(!bof())
      dCierreAct:= cierres->feccierre
      dCierreAnt:= nCierre(dCierreAct,-1)
      dCierreNext:= nCierre(dCierreAct,1)
   else
      Error("Error en archivo de cierres")
      Return
   endif
   //grabar tarjetas
   cta_tarj->(dbSetOrder(1))
   Tarjetas->(dbSetOrder(3))
   tarjetas->(dbGoTop())
   While Tarjetas->(!Eof())
      if Tarjetas->(Eval(bTarj))
         if Tarjetas->dni == Tarjetas->titular
            ajok:= .t.
            if en_ajt(tarjetas->titular,,tarjetas->ntarj)
               if str(caj_tarj->abogado,1)$"045" .and. empty(caj_tarj->cancela)
                  if !empty(caj_tarj->fec3)
                     ajok:= .f.
                  endif
               else
                  ajok:= .f.
               endif
            endif
            if ajok
               fuc:= ctod("")
               cta_tarj->(dbSeek(str(tarjetas->titular+1,8),.t.))
               cta_tarj->(dbSkip(-1))
               if cta_tarj->titular == tarjetas->titular
                  While cta_tarj->(!bof() .and. cta_tarj->titular == tarjetas->titular)
                     if cta_tarj->codint == 1
                        fuc:= cta_tarj->fecmov
                        exit
                     endif
                     cta_tarj->(dbskip(-1))
                  enddo
               endif
               ultfec:= ctod('')
               ultinfo:= ctod('')
               ultinfot:= ctod('')
               //buscar cambio de domicilio....
               xucd:= ctod('')
               if domic->(dbseek(str(tarjetas->titular,8),.f.,.t.))
                  xucd:= domic->fecha
               endif
               if !encobrador(tarjetas->titular,@ultfec,max(xucd,fuc),@ultinfo,@ultinfot)
                  nMora:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct,.t.,0.30)
                  //moratoria de tarjeta
                  mvto:= ctod("")
                  mfec:= moracred->fecha
                  msaldoven:= 0
                  mctavenc:= 0
                  moramora:= 0
                  rtaMorato:= enMoratoria(,,tarjetas->titular,.t.)
                  if rtamorato[2] .and. rtaMorato[8]=="C"
                     //esta en moratoria
                     For i:= 1 to len(rtaMorato[14])
                        if rtaMorato[14,i,2]<myDate() .and. rtaMorato[14,i,3]>0
                           if empty(mvto)
                              mvto:= rtaMorato[14,i,2]
                           endif
                           msaldoven+= rtaMorato[14,i,1]
                           mctavenc++
                        endif
                     EndFor
                  endif
                  if !empty(mvto)
                     //tiene una moratoria atrazada
                     moramora:= ((year(myDate())-year(mvto))*12)+(month(myDate())-month(mvto))
                     if day(mvto)<day(myDate())
                        moramora++
                     endif
                  endif
                  if rtamorato[2] .and. rtaMorato[8]=="C"
                     nMora:= min(nMora,moramora)
                  endif
                  //fin moratoria de tarjeta
                  //marco el dia que entro en mora2
                  if nMora>=xmora .and. nMora<=xMorah
                     fupt:= ctod('')
                     cta_tarj->(dbSeek(str(tarjetas->titular+1,8),.t.))
                     cta_tarj->(dbSkip(-1))
                     if cta_tarj->titular == tarjetas->titular
                        While cta_tarj->(!bof() .and. cta_tarj->titular == tarjetas->titular)
                           if cta_tarj->codint == 2
                              fupt:= cta_tarj->fecmov
                              exit
                           endif
                           cta_tarj->(dbskip(-1))
                        enddo
                     endif
                     fup:= ctod('')
                     rn:= 0
                     rn2:= 0
                     mae_cred->(dbSetOrder(1))
                     if mae_cred->(dbSeek(tarjetas->titular,.f.))
                        while mae_Cred->(!Eof() .and. codsolic==tarjetas->titular)
                           if mae_cred->(eval(btarj))
                              cta_cte->(dbSeek(mae_cred->(codop+Str(nrocred+1,10)),.t.))
                              cta_cte->(dbSkip(-1))
                              if cta_cte->(codop+Str(nrocred)) == mae_cred->(codop+Str(nrocred))
                                 While cta_cte->(!bof() .and. cta_cte->(codop+Str(nrocred)) == mae_cred->(codop+Str(nrocred)))
                                    if cta_cte->codint == 2
                                       if fup<cta_cte->fecalt
                                          fup:= cta_cte->fecalt
                                       endif
                                       exit
                                    endif
                                    cta_cte->(dbSkip(-1))
                                 Enddo
                              endif
                              rec_dol->(dbSetOrder(2))
                              if rec_dol->(dbSeek(mae_cred->(codop+Str(nrocred)),.f.,.t.))
                                 if fup<rec_dol->fecha
                                    fup:= rec_dol->fecha
                                 endif
                              endif
                              if mae_cred->CuotAdeu>0
                                 //credito activo
                                 if rn2 < mae_Cred->(recno())
                                    rn2:= mae_Cred->(recno())
                                 endif
                              endif
                           endif
                           mae_cred->(dbSkip())
                        enddo
                     endif
                     if rn2<>0
                        mae_cred->(dbgoto(rn2))
                     else
                        mae_Cred->(dbgoto(lastrec()+1))
                     endif
                     do case
                     case xops==1 //todos
                        xok:= .t.
                     case xops==2 //conpagos
                        xok:= !empty(max(fup,fupt))
                     case xops==3 //sin pagos
                        xok:= empty(max(fup,fupt))
                     endcase
                     if xok
                        if !(nArea)->(dbSeek(tarjetas->titular,.f.))
                           (nArea)->(ndbAppend())
                           replace (nArea)->dni with tarjetas->titular
                           replace (nArea)->nTarj with tarjetas->ntarj
                           replace (nArea)->morat with nMora
                           replace (nArea)->fecultp with fup
                           replace (nArea)->fecultpt with fupt
                           replace (nArea)->fecultcd with xucd
                           replace (nArea)->feccob with ultfec
                           replace (nArea)->cobdom with ultinfo
                           replace (nArea)->cobtra with ultinfot
                           mae_cli->(cmpreturn((nArea)->dni,,1,.f.))
                           replace (nArea)->Barrio with getbarrio(mae_cli->barrio)
                        else
                           (nArea)->(nrlock())
                           replace (nArea)->nTarj with tarjetas->ntarj
                           replace (nArea)->morat with nMora
                           replace (nArea)->fecultp with fup
                           replace (nArea)->fecultpt with fupt
                           mae_cli->(cmpreturn((nArea)->dni,,1,.f.))
                           replace (nArea)->Barrio with getbarrio(mae_cli->barrio)
                        endif
                     endif
                  endif
               endif
            endif
         endif
      EndIf
      Tarjetas->(dbSkip())
      Work()
   EndDo

   //////
   ultrec:= (nArea)->(lastrec())
   for rec:= 1 to ultrec
      (nArea)->(dbGoTo(rec))
      xdni:= (nArea)->dni
      BucleGar(xdni)
   endfor

   Select infocob
   dbSetOrder(1)
   dbGotop()
   While !Eof()
      //veo si la persona tiene alguna garantia por sus creditos adeudados
      //y o tarjetas
      xdni:= titular
      rn:= recno()
      BucleGar(xdni)
      select infocob
      dbgoto(rn)
      while !Eof() .and. titular==xdni
         dbSkip()
         work()
      enddo
   EndDo
   /////

   select (nArea)
   index on barrio+str(dni) to (left(tmp,8))

   xcantreg:= 0
   xcantmal:= 0
   
   xfin:= .f.
   while !xfin
      (nArea)->(dbGoTop())
      if (nArea)->(!eof())

         //abrir grilla de cobrador
         (nArea)->(Grillacob("S"))
      
         xcantreg:= 0
	      xcantmal:= 0
         (nArea)->(dbGoTop())
         While (nArea)->(!Eof())
            if (nArea)->Cobrador <> 0 .and. !empty((nArea)->DTA)
	            xcantreg++	     
	         endif	 
            if (nArea)->Cobrador <> 0 .and. empty((nArea)->DTA)
	            xcantmal++
	         endif
            if (nArea)->Cobrador == 0 .and. !empty((nArea)->DTA)
	            xcantmal++
	         endif
            (nArea)->(dbSkip())
	      enddo
	      if xcantreg==0
	         if confirm("No selecciono ningun registro para enviar a cobrador",{"volver","salir"})==2
	            xfin:= .t.
	         else
	            xfin:= .f.
	         endif
	      else
	         if xcantmal<>0
	            if confirm("Hay registros que le falta el cobrador o el destino",{"volver","salir"})==2
	               xfin:= .t.
	            else
	               xfin:= .f.
	            endif
	         else
	            xfin:= .t.
	         endif
	      endif	 
      else
         xfin:= .t.
      endif      
   enddo
   
   if xcantreg==0 
      xgrabar:= .f.
   else
      Error("Se van a enviar "+alltrim(str(xcantreg,10))+" registros","a cobrador")
      xgrabar:= .t.
   endif

   if xgrabar
      aCob:= {}
      (nArea)->(dbGoTop())
      While (nArea)->(!Eof())
         if (nArea)->Cobrador <> 0 .and. !empty((nArea)->DTA)
            if aScan(aCob,(nArea)->Cobrador)==0
               aAdd(aCob,(nArea)->Cobrador)
            endif
            //grabar cobrador
            infocob->(ndbAppend())
            replace infoCob->titular with (nArea)->dni
            if (narea)->morat>0
               replace infoCob->ntarj with (nArea)->ntarj
            endif
            replace infoCob->codCob with (nArea)->Cobrador
            replace infoCob->fecCob with myDate()
            if (narea)->mora>0
               replace infoCob->codop with (nArea)->codop
               replace infoCob->nrocred with (nArea)->nrocred
            endif
            replace infocob->DTA with (nArea)->DTA
            replace infocob->userid with n_UserId()
            infoCob->(ndbunlock())
            infoCob->(dbCommit())
         endif
         (nArea)->(dbSkip())
      EndDo
   
      for xcob:= 1 to len(aCob)
         startprint(pLaser,1)
         ? "Pedidos al cobrador:",cobrador->(cmpReturn(aCob[xcob],{|| nombre},1,.f.)),"con fecha:",myDate()
         ? "----------------------------------------------------------------"
         (nArea)->(dbGoTop())
         While (nArea)->(!Eof())
            if (nArea)->Cobrador == aCob[xcob] .and. !empty((nArea)->DTA)
               if empty((narea)->gar)
                  printcob((narea)->dni,"S",,(narea)->dta)
               else
                  printcob((narea)->dni,"G",(narea)->gar,(narea)->dta)
               endif
            endif
            (nArea)->(dbSkip())
         EndDo
         eject
         endprint()
      endfor
      for xcob:= 1 to len(aCob)
         (nArea)->(dbGoTop())
         While (nArea)->(!Eof())
            if (nArea)->Cobrador == aCob[xcob] .and. !empty((nArea)->DTA)
               prnInfoCob((narea)->dni,(nArea)->Cobrador,(narea)->(verct()),(nArea)->DTA)
            endif
            (nArea)->(dbSkip())
         EndDo
      endfor
   endif
   (nArea)->(nUse())
   fErase(tmp)
   fErase(left(tmp,8)+'.ntx')
   exit
EndDo
Restore Screen From Scr
Return

Procedure BucleGar(xdni)
local btarj:= {|| !PROPIO$NOPROPIO}
      mae_Cred->(dbSetOrder(1))
      mae_cred->(dbSeek(xdni,.f.))
      while mae_cred->(!Eof() .and. codsolic==xdni)
         if mae_cred->propio$"S "
            if mae_Cred->cuotadeu>0
               if mae_cred->codgara>0 .and. mae_Cred->codgara<>xdni
                  //es una garantia de un credito
                  ultfec:= ctod('')
                  ultinfo:= ctod('')
                  ultinfot:= ctod('')
                  //buscar cambio de domicilio....
                  xucd:= ctod('')
                  if domic->(dbseek(str(mae_cred->codgara,8),.f.,.t.))
                     xucd:= domic->fecha
                  endif
                  if !encobrador(mae_cred->codgara,@ultfec,max(xucd,mae_cred->fecalta),@ultinfo,@ultinfot)
                     ajok:= .t.
                     if en_ajc(mae_cred->codop,mae_cred->nrocred)
                        if str(caj_cred->abogado,1)$"045"
                           if !empty(caj_cred->fec3)
                              ajok:= .f.
                           endif
                        else
                           ajok:= .f.
                        endif
                     endif
                     if ajok
                        //veo si el credito esta adeudado
                        xxmora:= getmora()
                        //veo si esta en mora con la moratoria
                        mvto:= ctod("")
                        mfec:= moracred->fecha
                        msaldoven:= 0
                        mctavenc:= 0
                        moramora:= 0
                        rtaMorato:= enMoratoria(mae_cred->codop,mae_cred->nrocred,,.t.)
                        if rtamorato[1] .and. rtaMorato[7]=="C"
                           //esta en moratoria
                           For i:= 1 to len(rtaMorato[12])
                              if rtaMorato[12,i,2]<myDate() .and. rtaMorato[12,i,3]>0
                                 if empty(mvto)
                                    mvto:= rtaMorato[12,i,2]
                                 endif
                                 msaldoven+= rtaMorato[12,i,1]
                                 mctavenc++
                              endif
                           EndFor
                        endif
                        if !empty(mvto)
                           //tiene una moratoria atrazada
                           moramora:= ((year(myDate())-year(mvto))*12)+(month(myDate())-month(mvto))
                           if day(mvto)<day(myDate())
                              moramora++
                           endif
                        endif
                        if rtamorato[1] .and. rtaMorato[7]=="C"
                           xxMora:= min(xxMora,moramora)
                        endif
                        //fin de mora de moratoria
                        xok:= xxMora>=xmora .and. xxMora<=xMorah
                        if xok
                           //buscar fecha de ultimo pago
			   //aca error... buscar la ultima fecha...
                           fup:= ctod('')
                           impupago->(dbSeek(mae_cred->(codop+Str(nrocred,10)),.f.))
			                  while impupago->(!eof() .and. codop+Str(nrocred) == mae_cred->(codop+Str(nrocred)))
			                     if fup<impupago->fecha
                                 fup:= impupago->fecha
			                     endif
                              impupago->(dbSkip())
			                  enddo
                           fupt:= ctod('')
                           if tarjetas->(cmpreturn(mae_Cred->codsolic,,1,.f.))
                              cta_tarj->(dbSeek(str(mae_Cred->codsolic+1,8),.t.))
                              cta_tarj->(dbSkip(-1))
                              if cta_tarj->titular == mae_Cred->codsolic
                                 While cta_tarj->(!bof() .and. cta_tarj->titular == mae_Cred->codsolic)
                                    if cta_tarj->codint == 2
                                       fupt:= cta_tarj->fecmov
                                       exit
                                    endif
                                    cta_tarj->(dbskip(-1))
                                 enddo
                              endif
                           endif
                           //fin buscar
                           xok:= xxMora>=xmora .and. xxMora<=xMorah
                           if xok
                              do case
                              case xops==1 //todos
                                 xok:= .t.
                              case xops==2 //conpagos
                                 xok:= !empty(max(fup,fupt))
                              case xops==3 //sin pagos
                                 xok:= empty(max(fup,fupt))
                              endcase
                           endif
                           if xok
                              if !(nArea)->(dbSeek(mae_cred->codgara,.f.))
                                 (nArea)->(ndbAppend())
                                 replace (nArea)->codop with mae_cred->codop
                                 replace (nArea)->nrocred with mae_cred->nrocred
                                 replace (nArea)->gar with mae_cred->codsolic
                                 replace (nArea)->dni with mae_cred->codgara
                                 replace (nArea)->mora with xxmora
                                 replace (nArea)->fecultp with fup
                                 replace (nArea)->fecultpt with fupt
                                 replace (nArea)->feccob with ultfec
                                 replace (nArea)->fecultcd with xucd
                                 replace (nArea)->cobdom with ultinfo
                                 replace (nArea)->cobtra with ultinfot
                                 mae_cli->(cmpreturn((nArea)->dni,,1,.f.))
                                 replace (nArea)->Barrio with getbarrio(mae_cli->barrio)
                              endif
                           endif
                        endif
                     endif
                  endif
               endif
            endif
         endif
         mae_cred->(dbSkip())
      enddo
      xctrltarj:= .f.
      xtarjadeu:= .f.
      tarjetas->(dbSetOrder(1))
      if tarjetas->(dbSeek(xdni,.f.))
         if tarjetas->garante<>0
            fuc:= ctod("")
            cta_tarj->(dbSeek(str(tarjetas->titular+1,8),.t.))
            cta_tarj->(dbSkip(-1))
            if cta_tarj->titular == tarjetas->titular
               While cta_tarj->(!bof() .and. cta_tarj->titular == tarjetas->titular)
                  if cta_tarj->codint == 1
                     fuc:= cta_tarj->fecmov
                     exit
                  endif
                  cta_tarj->(dbskip(-1))
               enddo
            endif
            ultfec:= ctod('')
            ultinfo:= ctod('')
            ultinfot:= ctod('')
            //buscar cambio de domicilio....
            xucd:= ctod('')
            if domic->(dbseek(str(tarjetas->garante,8),.f.,.t.))
               xucd:= domic->fecha
            endif
            if !encobrador(tarjetas->garante,@ultfec,max(xucd,fuc),@ultinfo,@ultinfot)
               ajok:= .t.
               if en_ajt(tarjetas->titular)
                  if str(caj_tarj->abogado,1)$"045"
                     if !empty(caj_tarj->fec3)
                        ajok:= .f.
                     endif
                  else
                     ajok:= .f.
                  endif
               endif
               if ajok
                  xctrltarj:= .t.
                  xtarjadeu:= .f.
                  //veo si la tarjeta esta adeudada
                  nMora:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct,.t.,0.30)
                  //moratoria de tarjeta
                  mvto:= ctod("")
                  mfec:= moracred->fecha
                  msaldoven:= 0
                  mctavenc:= 0
                  moramora:= 0
                  rtaMorato:= enMoratoria(,,tarjetas->titular,.t.)
                  if rtamorato[2] .and. rtaMorato[8]=="C"
                     //esta en moratoria
                     For i:= 1 to len(rtaMorato[14])
                        if rtaMorato[14,i,2]<myDate() .and. rtaMorato[14,i,3]>0
                           if empty(mvto)
                              mvto:= rtaMorato[14,i,2]
                           endif
                           msaldoven+= rtaMorato[14,i,1]
                           mctavenc++
                        endif
                     EndFor
                  endif
                  if !empty(mvto)
                     //tiene una moratoria atrazada
                     moramora:= ((year(myDate())-year(mvto))*12)+(month(myDate())-month(mvto))
                     if day(mvto)<day(myDate())
                        moramora++
                     endif
                  endif
                  if rtamorato[2] .and. rtaMorato[8]=="C"
                     nMora:= min(nMora,moramora)
                  endif
                  //fin moratoria de tarjeta
                  xok:= nMora>=xmora .and. nMora<=xMorah
                  if xOk
                     fupt:= ctod('')
                     cta_tarj->(dbSeek(str(tarjetas->titular+1,8),.t.))
                     cta_tarj->(dbSkip(-1))
                     if cta_tarj->titular == tarjetas->titular
                        While cta_tarj->(!bof() .and. cta_tarj->titular == tarjetas->titular)
                           if cta_tarj->codint == 2
                              fupt:= cta_tarj->fecmov
                              exit
                           endif
                           cta_tarj->(dbskip(-1))
                        enddo
                     endif
                     fup:= ctod('')
                     rn1:= 0
                     rn2:= 0
                     mae_cred->(dbSetOrder(1))
                     if mae_cred->(dbSeek(tarjetas->titular,.f.))
                        while mae_Cred->(!Eof() .and. codsolic==tarjetas->titular)
                           if mae_cred->(eval(btarj))
                              impupago->(dbSeek(mae_cred->(codop+Str(nrocred,10)),.f.))
  			      while impupago->(!eof() .and. codop+Str(nrocred) == mae_cred->(codop+Str(nrocred)))
			          if fup<impupago->fecha
                                     fup:= impupago->fecha
                                     rn1:= mae_cred->(recno())
			          endif
                                  impupago->(dbSkip())
			      enddo
			      /*
                              impupago->(dbSeek(mae_cred->(codop+Str(nrocred+1,10)),.t.))
                              impupago->(dbSkip(-1))
                              if impupago->(codop+Str(nrocred)) == mae_cred->(codop+Str(nrocred))
                                 if fup<impupago->fecha
                                    fup:= impupago->fecha
                                    rn1:= mae_cred->(recno())
                                 endif
                              endif
			      */
                              if mae_cred->CuotAdeu>0
                                 //credito activo
                                 if rn2 < mae_Cred->(recno())
                                    rn2:= mae_Cred->(recno())
                                 endif
                              endif
                           endif
                           mae_cred->(dbSkip())
                        enddo
                     endif
                     if rn1<>0
                        mae_cred->(dbgoto(rn1))
                     else
                        if rn2<>0
                           mae_cred->(dbgoto(rn2))
                        else
                           mae_Cred->(dbgoto(lastrec()+1))
                        endif
                     endif
                     xok:= nMora>=xmora .and. nMora<=xMorah
                     if xok
                        do case
                        case xops==1 //todos
                           xok:= .t.
                        case xops==2 //conpagos
                           xok:= !empty(max(fup,fupt))
                        case xops==3 //sin pagos
                           xok:= empty(max(fup,fupt))
                        endcase
                     endif
                     if xok
                        xtarjadeu:= .t.
                        if !(nArea)->(dbSeek(tarjetas->garante,.f.))
                           (nArea)->(ndbAppend())
                           replace (nArea)->gar with tarjetas->titular
                           replace (nArea)->dni with tarjetas->garante
                           replace (nArea)->nTarj with tarjetas->ntarj
                           replace (nArea)->morat with nMora
                           replace (nArea)->fecultp with fup
                           replace (nArea)->fecultpt with fupt
                           replace (nArea)->fecultcd with xucd
                           replace (nArea)->feccob with ultfec
                           replace (nArea)->cobdom with ultinfo
                           replace (nArea)->cobtra with ultinfot
                           mae_cli->(cmpreturn((nArea)->dni,,1,.f.))
                           replace (nArea)->Barrio with getbarrio(mae_cli->barrio)
                        endif
                     endif
                  endif
               endif
            endif
         endif
         if !(en_ajt(tarjetas->titular) .and. !str(caj_tarj->abogado,1)$"045")
            tarjetas->(dbSetOrder(2))
            if tarjetas->(dbSeek(xdni,.f.))
               while tarjetas->(!eof() .and. titular==xdni)
                  if tarjetas->dni<>tarjetas->titular
                     fuc:= ctod("")
                     cta_tarj->(dbSeek(str(tarjetas->titular+1,8),.t.))
                     cta_tarj->(dbSkip(-1))
                     if cta_tarj->titular == tarjetas->titular
                        While cta_tarj->(!bof() .and. cta_tarj->titular == tarjetas->titular)
                           if cta_tarj->codint == 1
                              fuc:= cta_tarj->fecmov
                              exit
                           endif
                           cta_tarj->(dbskip(-1))
                        enddo
                     endif
                     ultfec:= ctod('')
                     ultinfo:= ctod('')
                     ultinfot:= ctod('')
                     if !encobrador(tarjetas->dni,@ultfec,fuc,@ultinfo,@ultinfot)
                        //veo si la tarjeta esta adeudada
                        if !xctrltarj
                           xctrltarj:= .t.
                           xtarjadeu:= .f.
                           nMora:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct,.t.,0.30)
                           //moratoria de tarjeta
                           mvto:= ctod("")
                           mfec:= moracred->fecha
                           msaldoven:= 0
                           mctavenc:= 0
                           moramora:= 0
                           rtaMorato:= enMoratoria(,,tarjetas->titular,.t.)
                           if rtamorato[2] .and. rtaMorato[8]=="C"
                              //esta en moratoria
                              For i:= 1 to len(rtaMorato[14])
                                 if rtaMorato[14,i,2]<myDate() .and. rtaMorato[14,i,3]>0
                                    if empty(mvto)
                                       mvto:= rtaMorato[14,i,2]
                                    endif
                                    msaldoven+= rtaMorato[14,i,1]
                                    mctavenc++
                                 endif
                              EndFor
                           endif
                           if !empty(mvto)
                              //tiene una moratoria atrazada
                              moramora:= ((year(myDate())-year(mvto))*12)+(month(myDate())-month(mvto))
                              if day(mvto)<day(myDate())
                                 moramora++
                              endif
                           endif
                           if rtamorato[2] .and. rtaMorato[8]=="C"
                              nMora:= min(nMora,moramora)
                           endif
                           //fin moratoria de tarjeta
                           if nMora>=xmora .and. nMora<=xMorah
                              fupt:= ctod('')
                              cta_tarj->(dbSeek(str(tarjetas->titular+1,8),.t.))
                              cta_tarj->(dbSkip(-1))
                              if cta_tarj->titular == tarjetas->titular
                                 While cta_tarj->(!bof() .and. cta_tarj->titular == tarjetas->titular)
                                    if cta_tarj->codint == 2
                                       fupt:= cta_tarj->fecmov
                                       exit
                                    endif
                                    cta_tarj->(dbskip(-1))
                                 enddo
                              endif
                              fup:= ctod('')
                              rn1:= 0
                              rn2:= 0
                              mae_cred->(dbSetOrder(1))
                              if mae_cred->(dbSeek(tarjetas->titular,.f.))
                                 while mae_Cred->(!Eof() .and. codsolic==tarjetas->titular)
                                    if mae_cred->(eval(btarj))
                                       impupago->(dbSeek(mae_cred->(codop+Str(nrocred+1,10)),.t.))
                                       impupago->(dbSkip(-1))
                                       if impupago->(codop+Str(nrocred)) == mae_cred->(codop+Str(nrocred))
                                          if fup<impupago->fecha
                                             fup:= impupago->fecha
                                             rn1:= mae_cred->(recno())
                                          endif
                                       endif
                                       if mae_cred->CuotAdeu>0
                                          //credito activo
                                          if rn2 < mae_Cred->(recno())
                                             rn2:= mae_Cred->(recno())
                                          endif
                                       endif
                                    endif
                                    mae_cred->(dbSkip())
                                 enddo
                              endif
                              if rn1<>0
                                 mae_cred->(dbgoto(rn1))
                              else
                                 if rn2<>0
                                    mae_cred->(dbgoto(rn2))
                                 else
                                    mae_Cred->(dbgoto(lastrec()+1))
                                 endif
                              endif
                              xok:= nMora>=xmora .and. nMora<=xMorah
                           else
                              xok:= xtarjadeu
                           endif
                           if xok
                              xtarjadeu:= .t.
                              if !(nArea)->(dbSeek(tarjetas->dni,.f.))
                                 (nArea)->(ndbAppend())
                                 replace (nArea)->gar with xdni
                                 replace (nArea)->dni with tarjetas->dni
                                 replace (nArea)->nTarj with tarjetas->ntarj
                                 replace (nArea)->morat with nMora
                                 replace (nArea)->fecultp with fup
                                 replace (nArea)->fecultpt with fupt
                                 replace (nArea)->feccob with ultfec
                                 replace (nArea)->cobdom with ultinfo
                                 replace (nArea)->cobtra with ultinfot
                                 mae_cli->(cmpreturn((nArea)->dni,,1,.f.))
                                 replace (nArea)->Barrio with getbarrio(mae_cli->barrio)
                              endif
                           endif
                        endif
                     endif
                  endif
                  tarjetas->(dbSkip())
               enddo
            endif
         endif
      endif
      return


Function AltaGarCob()
local xdni,rn
local scr:= saveScreen(),h
local btarj:= {|| !PROPIO$NOPROPIO}
if !n_Login()
   Return
endif
if !Autorizado("COBRA")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if confirm("Confirma carga de garantias al cobrador",{"No","Si"})<>2
   return
endif
While .t.

   infocob->(dbSetOrder(1))
   aStru:= {}
   aAdd(aStru,{"Barrio" ,"C",25,0})
   aAdd(aStru,{"codop"  ,"C", 3,0})
   aAdd(aStru,{"nrocred","N",10,0})
   aAdd(aStru,{"NTarj"  ,"C",19,0})
   aAdd(aStru,{"dni"    ,"N", 8,0})
   aAdd(aStru,{"gar"    ,"N", 8,0})
   aAdd(aStru,{"abogado","N", 3,0})
   aAdd(aStru,{"mora"   ,"N", 5,0})
   aAdd(aStru,{"morat"  ,"N", 5,0})
   aAdd(aStru,{"saldo"  ,"N",10,2})
   aAdd(aStru,{"fec3"   ,"D", 8,0})
   aAdd(aStru,{"cancela","D", 8,0})
   aAdd(aStru,{"cobrador","N",3,0})
   aAdd(aStru,{"fecultp","D",8,0})
   aAdd(aStru,{"fecultpt","D",8,0})
   aAdd(aStru,{"feccob" ,"D",8,0})
   aAdd(aStru,{"cobdom" ,"D",8,0})
   aAdd(aStru,{"cobtra" ,"D",8,0})
   aAdd(aStru,{"DTA"    ,"C",1,0})
   tmp:= getnomdbfaux("crm")
   dbCreate(tmp,aStru)
   nUse(tmp,{},.f.)
   nArea:= Select()
   index on gar to (left(tmp,8))

   GetCAnt()
   if cierres->(!bof())
      dCierreAct:= cierres->feccierre
      dCierreAnt:= nCierre(dCierreAct,-1)
      dCierreNext:= nCierre(dCierreAct,1)
   else
      Error("Error en archivo de cierres")
      Return
   endif


   Select infocob
   dbSetOrder(1)
   dbGotop()
   While !Eof()
      //veo si la persona tiene alguna garantia por sus creditos adeudados
      //y o tarjetas
      xdni:= titular
      rn:= recno()
      mae_Cred->(dbSetOrder(1))
      mae_cred->(dbSeek(xdni,.f.))
      while mae_cred->(!Eof() .and. codsolic==xdni)
         if mae_cred->propio$"S "
            if mae_Cred->cuotadeu>0
               if mae_cred->codgara>0 .and. mae_Cred->codgara<>xdni
                  //es una garantia de un credito
                  if !encobrador(mae_cred->codgara)
                     ajok:= .t.
                     if en_ajc(mae_cred->codop,mae_cred->nrocred)
                        if str(caj_cred->abogado,1)$"045"
                           if !empty(caj_cred->fec3)
                              ajok:= .f.
                           endif
                        else
                           ajok:= .f.
                        endif
                     endif
                     if ajok
                        //veo si el credito esta adeudado
                        xxmora:= getmora()
                        if xxMora==2
                           xvencim:= day(Mae_Cred->fecvto)
                           if day(myDate())<=xvencim
                              xvencim:= fstday(fstday(myDate())-1)+xvencim-1
                           else
                              xvencim:= fstday(myDate())+xvencim-1
                           endif
                           xok:= xvencim+10<=myDate()
                        else
                           xok:= xxMora>=2
                        endif
                        if xok
                           //buscar fecha de ultimo pago
                           fup:= ctod('')
                           impupago->(dbSeek(mae_cred->(codop+Str(nrocred+1,10)),.t.))
                           impupago->(dbSkip(-1))
                           if impupago->(codop+Str(nrocred)) == mae_cred->(codop+Str(nrocred))
                              fup:= impupago->fecha
                           endif
                           fupt:= ctod('')
                           if tarjetas->(cmpreturn(mae_Cred->codsolic,,1,.f.))
                              cta_tarj->(dbSeek(str(mae_Cred->codsolic+1,8),.t.))
                              cta_tarj->(dbSkip(-1))
                              if cta_tarj->titular == mae_Cred->codsolic
                                 While cta_tarj->(!bof() .and. cta_tarj->titular == mae_Cred->codsolic)
                                    if cta_tarj->codint == 2
                                       fupt:= cta_tarj->fecmov
                                       exit
                                    endif
                                    cta_tarj->(dbskip(-1))
                                 enddo
                              endif
                           endif
                           //fin buscar
                           if xxmora==2
                              xok:= max(fup,fupt)<myDate()-30
                           else
                              if xxmora>3
                                 xok:= .t.
                              else
                                 xok:= max(fup,fupt)<myDate()-30
                              endif
                           endif
                           if xok
                              (nArea)->(ndbAppend())
                              replace (nArea)->codop with mae_cred->codop
                              replace (nArea)->nrocred with mae_cred->nrocred
                              replace (nArea)->gar with mae_cred->codsolic
                              replace (nArea)->dni with mae_cred->codgara
                              replace (nArea)->mora with xxmora
                              mae_cli->(cmpreturn((nArea)->dni,,1,.f.))
                              replace (nArea)->Barrio with getbarrio(mae_cli->barrio)
                           endif
                        endif
                     endif
                  endif
               endif
            endif
         endif
         mae_cred->(dbSkip())
      enddo
      xctrltarj:= .f.
      xtarjadeu:= .f.
      tarjetas->(dbSetOrder(1))
      if tarjetas->(dbSeek(xdni,.f.))
         if tarjetas->garante<>0
            if !encobrador(tarjetas->garante)
               ajok:= .t.
               if en_ajt(tarjetas->titular,,tarjetas->ntarj)
                  if str(caj_tarj->abogado,1)$"045"
                     if !empty(caj_tarj->fec3)
                        ajok:= .f.
                     endif
                  else
                     ajok:= .f.
                  endif
               endif
               if ajok
                  xctrltarj:= .t.
                  xtarjadeu:= .f.
                  //veo si la tarjeta esta adeudada
                  nMora:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct,.t.,0.30)
                  if nMora==2
                     xvencim:= 10
                     if day(myDate())<=xvencim
                        xvencim:= fstday(fstday(myDate())-1)+xvencim-1
                     else
                        xvencim:= fstday(myDate())+xvencim-1
                     endif
                     xok:= xvencim+10<=myDate()
                  else
                     xok:= nMora>=2
                  endif
                  if xOk
                     fupt:= ctod('')
                     cta_tarj->(dbSeek(str(tarjetas->titular+1,8),.t.))
                     cta_tarj->(dbSkip(-1))
                     if cta_tarj->titular == tarjetas->titular
                        While cta_tarj->(!bof() .and. cta_tarj->titular == tarjetas->titular)
                           if cta_tarj->codint == 2
                              fupt:= cta_tarj->fecmov
                              exit
                           endif
                           cta_tarj->(dbskip(-1))
                        enddo
                     endif
                     fup:= ctod('')
                     rn1:= 0
                     rn2:= 0
                     mae_cred->(dbSetOrder(1))
                     if mae_cred->(dbSeek(tarjetas->titular,.f.))
                        while mae_Cred->(!Eof() .and. codsolic==tarjetas->titular)
                           if mae_cred->(eval(btarj))
                              impupago->(dbSeek(mae_cred->(codop+Str(nrocred+1,10)),.t.))
                              impupago->(dbSkip(-1))
                              if impupago->(codop+Str(nrocred)) == mae_cred->(codop+Str(nrocred))
                                 if fup<impupago->fecha
                                    fup:= impupago->fecha
                                    rn1:= mae_cred->(recno())
                                 endif
                              endif
                              if mae_cred->CuotAdeu>0
                                 //credito activo
                                 if rn2 < mae_Cred->(recno())
                                    rn2:= mae_Cred->(recno())
                                 endif
                              endif
                           endif
                           mae_cred->(dbSkip())
                        enddo
                     endif
                     if rn1<>0
                        mae_cred->(dbgoto(rn1))
                     else
                        if rn2<>0
                           mae_cred->(dbgoto(rn2))
                        else
                           mae_Cred->(dbgoto(lastrec()+1))
                        endif
                     endif
                     if nmora==2
                        xok:= max(fup,fupt)<myDate()-30
                     else
                        if nMora>3
                           xok:= .t.
                        else
                           xok:= max(fup,fupt)<myDate()-30
                        endif
                     endif
                     if xok
                        xtarjadeu:= .t.
                        (nArea)->(ndbAppend())
                        replace (nArea)->gar with tarjetas->titular
                        replace (nArea)->dni with tarjetas->garante
                        replace (nArea)->nTarj with tarjetas->ntarj
                        replace (nArea)->morat with nMora
                        mae_cli->(cmpreturn((nArea)->dni,,1,.f.))
                        replace (nArea)->Barrio with getbarrio(mae_cli->barrio)
                     endif
                  endif
               endif
            endif
            if !(en_ajt(tarjetas->titular,,tarjetas->ntarj) .and. !str(caj_tarj->abogado,1)$"045")
               tarjetas->(dbSetOrder(2))
               if tarjetas->(dbSeek(xdni,.f.))
                  while tarjetas->(!eof() .and. titular==xdni)
                     if tarjetas->dni<>tarjetas->titular
                        if !encobrador(tarjetas->garante)
                           //veo si la tarjeta esta adeudada
                           if !xctrltarj
                              xctrltarj:= .t.
                              xtarjadeu:= .f.
                              nMora:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct,.t.,0.30)
                              if nMora>=2
                                 fupt:= ctod('')
                                 cta_tarj->(dbSeek(str(tarjetas->titular+1,8),.t.))
                                 cta_tarj->(dbSkip(-1))
                                 if cta_tarj->titular == tarjetas->titular
                                    While cta_tarj->(!bof() .and. cta_tarj->titular == tarjetas->titular)
                                       if cta_tarj->codint == 2
                                          fupt:= cta_tarj->fecmov
                                          exit
                                       endif
                                       cta_tarj->(dbskip(-1))
                                    enddo
                                 endif
                                 fup:= ctod('')
                                 rn1:= 0
                                 rn2:= 0
                                 mae_cred->(dbSetOrder(1))
                                 if mae_cred->(dbSeek(tarjetas->titular,.f.))
                                    while mae_Cred->(!Eof() .and. codsolic==tarjetas->titular)
                                       if mae_cred->(eval(btarj))
                                          impupago->(dbSeek(mae_cred->(codop+Str(nrocred+1,10)),.t.))
                                          impupago->(dbSkip(-1))
                                          if impupago->(codop+Str(nrocred)) == mae_cred->(codop+Str(nrocred))
                                             if fup<impupago->fecha
                                                fup:= impupago->fecha
                                                rn1:= mae_cred->(recno())
                                             endif
                                          endif
                                          if mae_cred->CuotAdeu>0
                                             //credito activo
                                             if rn2 < mae_Cred->(recno())
                                                rn2:= mae_Cred->(recno())
                                             endif
                                          endif
                                       endif
                                       mae_cred->(dbSkip())
                                    enddo
                                 endif
                                 if rn1<>0
                                    mae_cred->(dbgoto(rn1))
                                 else
                                    if rn2<>0
                                       mae_cred->(dbgoto(rn2))
                                    else
                                       mae_Cred->(dbgoto(lastrec()+1))
                                    endif
                                 endif
                                 if nmora==2
                                    xok:= empty(fupt) .and. fup<myDate()-30
                                 else
                                    xok:= max(fup,fupt)<myDate()-30
                                 endif
                              else
                                 xok:= xtarjadeu
                              endif
                              if xok
                                 xtarjadeu:= .t.
                                 (nArea)->(ndbAppend())
                                 replace (nArea)->gar with xdni
                                 replace (nArea)->dni with tarjetas->garante
                                 replace (nArea)->nTarj with tarjetas->ntarj
                                 replace (nArea)->morat with nMora
                                 mae_cli->(cmpreturn((nArea)->dni,,1,.f.))
                                 replace (nArea)->Barrio with getbarrio(mae_cli->barrio)
                              endif
                           endif
                        endif
                     endif
                     tarjetas->(dbSkip())
                  enddo
               endif
            endif
         endif
      endif

      select infocob
      dbgoto(rn)
      while !Eof() .and. titular==xdni
         dbSkip()
         work()
      enddo
   EndDo

   (nArea)->(dbGoTop())

   //abrir grilla de cobrador
   (nArea)->(Grillacob("G"))

   aCob:= {}
   (nArea)->(dbGoTop())
   While (nArea)->(!Eof())
      if (nArea)->Cobrador <> 0
         if aScan(aCob,(nArea)->Cobrador)==0
            aAdd(aCob,(nArea)->Cobrador)
         endif
         //grabar cobrador
         infocob->(ndbAppend())
         replace infoCob->titular with (nArea)->dni
         if (narea)->morat>0
            replace infoCob->ntarj with (nArea)->ntarj
         endif
         replace infoCob->codCob with (nArea)->Cobrador
         replace infoCob->fecCob with myDate()
         if (narea)->mora>0
            replace infoCob->codop with (nArea)->codop
            replace infoCob->nrocred with (nArea)->nrocred
         endif
         replace infocob->DTA with (nArea)->DTA
         replace infocob->userid with n_UserId()
         infoCob->(ndbunlock())
         infoCob->(dbCommit())
      endif
      (nArea)->(dbSkip())
   EndDo

   for xcob:= 1 to len(aCob)
      startprint(pLaser,1)
      ? "Pedidos al cobrador:",cobrador->(cmpReturn(aCob[xcob],{|| nombre},1,.f.)),"con fecha:",myDate()
      ? "----------------------------------------------------------------"
      (nArea)->(dbGoTop())
      While (nArea)->(!Eof())
         if (nArea)->Cobrador == aCob[xcob]
            printcob((narea)->dni,"G",(narea)->gar,(narea)->dta)
         endif
         (nArea)->(dbSkip())
      EndDo
      eject
      endprint()
   endfor
   (nArea)->(nUse())
   fErase(tmp)
   fErase(left(tmp,8)+'.ntx')
   exit
EndDo
Restore Screen From Scr
Return

Function encobrador(xdni,ultfec,fecop,ultinfo,ultinfot)
local xjub:= .f.
//buscar credito o tarjeta en cobrador desde hace un año
if infocob->(cmpreturn(xdni,,1,.f.))
   infocob->(dbSetOrder(1))
   infocob->(cmpreturn(xdni+1,,1,.t.))
   infocob->(dbSkip(-1))
   ultfec:= infocob->feccob
   ultinfo:= infocob->fecinfo
   ultinfot:= infocob->fecinfot
   if !empty(fecop) .and. infocob->feccob<fecop
      //fecha de cobrador es anterior al ultimo credito o cupon
      //no esta en cobrador
      return .f.
   endif
   if infocob->feccob>=myDate()-365
      //fecha de cobrador posterior al año
      //esta en cobrador
      if infocob->feccob<myDate()-15  //agregado el 15/07/2004
         //si esta en cobrador por mas de 15 dias
         //ver si esta con los informes confirmados
         /// ojo si es jubilado .... no se verifica el trabajo
         xjub:= .f.
         mae_cli->(cmpreturn(xdni,,1,.f.))
         if empresas->(cmpreturn(mae_cli->emprecod,,1,.f.))
            if empresas->rubro == 3
               //es un jubilado
               xjub:= .t.
            endif
         endif
         if xjub
            if empty(infocob->fecinfo)
               //no estan confirmados.. no esta en cobrador
               return .f.
            endif
         else
	    xxconf:= .f.
	    do case
	    case infocob->dta=="A"
	       xxconf:= !empty(infocob->fecinfo) .and. !empty(infocob->fecinfot)
	    case infocob->dta=="D"
	       //si el informe es de domicilio o de trabajo solamente
	       //es que falta completar el informe cambiado 25/10/2012
	       xxconf:= .f.
	       //xxconf:= !empty(infocob->fecinfo)
	    case infocob->dta=="T"
	       xxconf:= .f.
	       //xxconf:= !empty(infocob->fecinfot)
	    endcase
	    return xxconf
         endif
      endif
      return .t.
   endif
endif
return .f.

Function ValiDTA()
Local rta:= field->DTA$'DTA'
local xdni:= field->dni
local xgar:= field->gar
if rta
   /*if !empty(xgar)
      mae_cli->(cmpreturn(xgar,,1,.f.))
      //en el xdni siempre esta o el titular o el garante
      //en garante esta que dni es garantia de garante
   else
      */
      mae_cli->(cmpreturn(xdni,,1,.f.))
   //endif
   if empresas->(cmpreturn(mae_cli->emprecod,,1,.f.))
      if empresas->rubro == 3
         //es un jubilado
         rta:= field->DTA$'D'
         Error("Cliente es un jubilado")
      endif
   endif
endif
Return rta

Function RengOk()
local rta:= " "
do case
case cobrador<>0 .and. empty(dta)
   rta:= "E"
case cobrador==0 .and. !empty(dta)
   rta:= "E"
case cobrador<>0 .and. !empty(dta)
   rta:= "O"
end case 
Return rta


Procedure Grillacob(xmodo)

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"*"                   ,"V","RengOk()"       ,"!"         ,".F.",".T."               ,Nil   })
aAdd(aDatos,{"BARRIO"              ,"V","BARRIO"         ,"@!"        ,".F.",".T."               ,Nil   })
aAdd(aDatos,{"APELLIDO Y NOMBRE(S)","V","getnomcli(DNI)" ,"@!"        ,".F.",".T."               ,Nil   })
aAdd(aDatos,{"CREDITO/TARJ"        ,"V","verct()"        ,"@!"        ,".F.",".T."               ,Nil   })
aAdd(aDatos,{"COBRADOR"            ,"M","COBRADOR"       ,"999"       ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"DOM/TRAB/AMBOS"      ,"M","DTA"            ,"!"         ,".T.","validta()"         ,Nil   })

aAdd(aIndices,{"CREDI.:",1,'',.f.,.f.})

smodo:= xmodo

xbloq:= {|| otrosdatos(smodo)}
txtmora:= ""
okf8:= setkey(K_F8,{|| showmoratoria()})
abmTabla(12,,,,aDatos,1,{|| .f.},aIndices,{|| .f.},,xbloq)
setkey(K_F8,okf8)
Return

Function showmoratoria()
local scr:= saveScreen()
local ft:= txtmora
local lin
local xrow:= 1
local pos
if !empty(txtmora)
   cls
   While len(ft)>0
      pos:= at("",ft)
      if pos==0
         exit
      endif
      lin:= left(ft,pos-1)
      ft:= substr(ft,pos+1)
      @ xrow++,1 say padr(lin,80)
      if xrow>=24
         @ xrow++,1 say padr("PRESIONE UNA TECLA PARA CONTINUAR",80)
         ninkey(0)
         xrow:= 1
         cls
      endif
   enddo
   @ xrow++,1 say padr("PRESIONE UNA TECLA PARA CONTINUAR",80)
   ninkey(0)
endif
restore screen from scr
return

Function otrosdatos(smodo)
local xdni:= dni
local xgar:= gar
local xrow:= row()
local xcol:= col()
local _rc:= ""
local i
@ 1,1 clear to 12,80
mae_cli->(cmpreturn(xdni,,1,.f.))
if !empty(xgar)
   @ 1,1 Say "Garante....: "+str(xdni,8)+" "+mae_cli->nombre
else
   mae_cli->(cmpreturn(xdni,,1,.f.))
   @ 1,1 Say "Solicitante: "+str(xdni,8)+" "+mae_cli->nombre
endif
@ 2,1 Say "Domicilio..: "+mae_cli->domicilio
@ 3,1 Say "Barrio.....: "+getBarrio(mae_cli->barrio)
@ 4,1 Say "Localidad..: "+mae_cli->localidad
empresas->(cmpreturn(mae_cli->emprecod,,1,.f.))
@ 5,1 Say "Empresa....: "+empresas->nombre
@ 6,1 Say "Domicilio..: "+empresas->domicilio
@ 7,1 Say "Barrio.....: "+getBarrio(empresas->barrio)
@ 8,1 Say "Localidad..: "+empresas->localidad
if !empty(xgar)
   mae_cli->(cmpreturn(xgar,,1,.f.))
   @ 1,51 Say "Solicitante: "+mae_cli->nombre
   @ 2,51 Say "Domicilio..: "+mae_cli->domicilio
   @ 3,51 Say "Barrio.....: "+getBarrio(mae_cli->barrio)
   @ 4,51 Say "Localidad..: "+mae_cli->localidad
   empresas->(cmpreturn(mae_cli->emprecod,,1,.f.))
   @ 5,51 Say "Empresa....: "+empresas->nombre
   @ 6,51 Say "Domicilio..: "+empresas->domicilio
   @ 7,51 Say "Barrio.....: "+getBarrio(empresas->barrio)
   @ 8,51 Say "Localidad..: "+empresas->localidad
endif
xinfo:= ""
if !empty(cobtra)
   if cobtra==ctod("01/01/1901")
      xinfo+= "CONFIRM."
   else
      xinfo+= "TRAB."
      if !empty(cobdom)
         xinfo+= "DOM."
      endif
   endif
else
   if !empty(cobdom)
      xinfo+= "DOM."
   endif
endif
if empty(xinfo)
   if !empty(feccob)
      xinfo:= "SIN CONF."
   endif
endif
@ 9,1 Say "U.Pag:"+dtoc(fecultp)+" Mora:"+alltrim(str(mora))+" TARJ:"+dtoc(fecultpt)+" Mora:"+alltrim(str(morat))+" Domi:"+dtoc(fecultcd)+" INF:"+dtoc(feccob)+" "+xinfo
//ver estado de moratoria
txtmora:= ""
//if !empty(xgar)
   xrow:= 10
   tarjetas->(cmpreturn(xdni,,1,.f.))
   if moratarj->(cmpReturn(str(tarjetas->titular,8),,1,.f.))
      rtaMorato:= enMoratoria(,,tarjetas->titular,.f.)
      moratarj->(dbSetOrder(1))
      moratarj->(cmpReturn(str(tarjetas->titular+1,8),,1,.t.))
      moratarj->(dbSkip(-1))
      @ xrow,1 Say "MORATORIA DE TARJETA VTO:"+dtoc(moratarj->FecVen)
      xrow++
      txtmora+= "MORATORIA DE TARJETA VTO:"+dtoc(moratarj->FecVen)+_rc
      txtmora+= "EMISION: "+dtoc(moratarj->fecha)+" PLAN A: "+str(moratarj->plan_a)+_rc
      txtmora+= "Plan: "+moratarj->planact
      if moratarj->planact=="C"
         txtmora+= " Anticipo: "+str(moratarj->anti)+" "+str(moratarj->(plan_c/cuotas),10,2)+" x "+str(moratarj->cuotas)+" "+str(moratarj->plan_c)+_rc
         txtmora+= "-----------------------------------------------------"+_rc
         txtmora+= "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios"+_rc
         txtmora+= "-----------------------------------------------------"+_rc
         For i:= 1 to len(rtaMorato[14])
            txtmora+= str(i,2)+" "+str(rtaMorato[14,i,1],10,2)+" "+dtoc(rtaMorato[14,i,2])+" "+str(rtaMorato[14,i,3],10,2)+" "+dtoc(rtaMorato[14,i,4])+" "+Str(rtaMorato[14,i,5],10,2)+_rc
         EndFor
      else
         txtmora+= _rc
      Endif
   endif

   cod:= (narea)->codop
   cre:= (narea)->nrocred
   if moracred->(cmpReturn((narea)->(codop+Str(nrocred,10)),,1,.f.))
      rtaMorato:= enMoratoria((narea)->codop,(narea)->nrocred,,.f.)
      moracred->(dbSetOrder(1))
      moracred->(cmpReturn(cod+Str(cre+1,10),,1,.t.))
      moracred->(dbSkip(-1))
      @ xrow,1 Say "MORATORIA DE CREDITO VTO:"+dtoc(moracred->FecVen)
      xrow++
      txtmora+= "MORATORIA DE CREDITO VTO:"+dtoc(moracred->FecVen)+_rc
      txtmora+= "EMISION: "+dtoc(moracred->fecha)+" PLAN A: "+str(moracred->plan_a)+_rc
      txtmora+= "Plan: "+moracred->planact
      if moracred->planact=="C"
         txtmora+= " Anticipo: "+str(moracred->anti)+" "+str(moracred->(plan_c/cuotas),10,2)+" x "+str(moracred->cuotas)+" "+str(moracred->plan_c)+_rc
         txtmora+= "-----------------------------------------------------"+_rc
         txtmora+= "Ct. Monto Cta  Vencim.      Saldo Ult.Pago Punitorios"+_rc
         txtmora+= "-----------------------------------------------------"+_rc
         For i:= 1 to len(rtaMorato[12])
            txtmora+= str(i,2)+" "+str(rtaMorato[12,i,1],10,2)+" "+dtoc(rtaMorato[12,i,2])+" "+str(rtaMorato[12,i,3],10,2)+" "+dtoc(rtaMorato[12,i,4])+" "+Str(rtaMorato[12,i,5],10,2)+_rc
         EndFor
      else
         txtmora+= _rc
      Endif
   endif
   if xrow>10
      @ 10,50 Say "F8 Ver moratoria"
   endif
//endif

//fin estado de moratoria

//poner saldo de cuotas en mora del credito solo las ultimas 3
rcc:= 8
if !empty((narea)->codop)
   if mae_cred->(cmpreturn((narea)->(codop+str(nrocred)),,3,.f.))
      cod:= (narea)->codop
      cre:= (narea)->nrocred
      mae_oper->(dbseek(cod,.f.))
      for cc:= mae_cred->cuotas to 1 step -1
         i:= cc
         xvto:= vencimcuot(cc)
	 if xvto<=mydate()
	    sc:= saldocuota(cc)
	    if sc>0
	       //sumar punitorios
               sinpunit:= .f.
               if !en_AJC(cod,cre)
                  punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
               else
                  if !empty(caj_Cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
	             //si esta en juicio o bien si de incobrable paso a juicio
                     punitAux:= 0
                     sinpunit:= .t.
                  else
                     punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                  endif
               endif
               saldoCuot:= SaldoCuota(I)
	  
               xvar:= 0

               sc:= Round((SaldoCuot+xvar)+Round((SaldoCuot+xvar)*PunitAux,2),2)

	       //fin punitorios
	    
               @ rcc,50 Say "Ct:"+str(cc,2)+" "+dtoc(xvto)+" "+alltrim(str(sc,10,2))
   	       rcc--
	    endif   
	 endif
      endfor
   endif   
endif
//fin saldo de cuotas en mora del credito

setpos(xrow,xcol)
Return ""

Function verct()
rta:= ""
if !empty(mora)
   IF gar<>0
      Rta:= "GAR: "
   endif
   Rta+= alltrim(codop)+"-"+alltrim(str(nrocred))+"  "
endif
if !empty(morat)
   IF gar<>0
      Rta:= "GAR: "
   endif
   rta+= "TARJ"
endif
return padR(rta,12)

Function GetBarrio(x)
return barrios->(cmpReturn(x,{|| descrip },1,.f.))

Function PrintCob(xdni,smodo,xgar,xdta)
if prow()>50
   eject
endif
mae_cli->(cmpreturn(xdni,,1,.f.))
? "Documento..: "+str(xdni,8),Space(10)
if (narea)->mora>0
   ?? (narea)->codop,(narea)->nrocred
endif
if (narea)->morat>0
  ?? "",(narea)->ntarj
endif
? "Cliente....: "+mae_cli->nombre
if xdta$"DA"
   ? "Domicilio..: "+mae_cli->domicilio
   ? "Barrio.....: "+getBarrio(mae_cli->barrio)
   ? "Localidad..: "+mae_cli->localidad
endif
if xdta$"TA"
   if empty(mae_cli->emprecod)
      ? "Empresa....: "+mae_cli->trab
      ? "Domicilio..: "+mae_cli->dirt
   else
      empresas->(cmpreturn(mae_cli->emprecod,,1,.f.))
      ? "Empresa....: "+empresas->nombre
      ? "Domicilio..: "+empresas->domicilio
      ? "Barrio.....: "+getBarrio(empresas->barrio)
      ? "Localidad..: "+empresas->localidad
   endif
endif
if smodo=="G"
   mae_cli->(cmpreturn(xgar,,1,.f.))
   ? nNegrita("Garante de: "+str(xgar,8)+" - "+mae_cli->nombre)
endif
? "----------------------------------------------------------------"
Return

Function printfoto(x)
local rta:= ""
rta:= space(50-pcol())
if fotos->(!eof() .and. dni==x)
   rta+= alltrim(fotos->foto)
   if !file("/datos/fotos/"+alltrim(fotos->foto))
      rta += "! "
   else
      rta += "  "
   endif
   fotos->(dbskip())
   if fotos->(!eof() .and. dni==x)
      rta+= alltrim(fotos->foto)
      if !file("/datos/fotos/"+alltrim(fotos->foto))
         rta += "! "
      else
         rta += "  "
      endif
      fotos->(dbskip())
   endif
endif
return rta


Function prnInfoCob(pdni,xcob,xdeta,xdta)
   local scr:= savescreen()
   local dCierreAct
   local dCierreNext
   local mMora
   While .t.
      xdni:= 0
      if pdni==nil
         nRecu(5,5,10,70)
         @ 6,6 Say "DNI:" get xdni Picture "99999999" valid xdni>0
         Read
         if lastkey()==27
            exit
         endif
         infocob->(dbSetOrder(1))
         infocob->(dbseek(xdni,.f.,.t.))
         xcob:= infocob->codcob
         xdta:= infocob->dta
         xdeta:= ""
         //ver referencias
         mae_cred->(dbsetorder(1))
         mae_cred->(dbSeek(xdni,.f.))
         while mae_cred->(!eof() .and. codsolic==xdni)
            if mae_cred->propio$"S "
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
                  if empty(caj_cred->cancela)
                     xdeta += mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))+"  "
                  endif
               else
                  if mae_cred->cuotadeu>0
                     xdeta += mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))+"  "
                  endif
               endif
            endif
            mae_cred->(dbSkip())
         enddo
         mae_cred->(dbsetorder(2))
         mae_cred->(dbSeek(xdni,.f.))
         while mae_cred->(!eof() .and. codgara==xdni)
            if mae_cred->propio$"S "
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
                  if empty(caj_cred->cancela)
                     xdeta += "GAR: "+mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))+"  "
                  endif
               else
                  if mae_cred->cuotadeu>0
                     xdeta += "GAR: "+mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))+"  "
                  endif
               endif
            endif
            mae_cred->(dbSkip())
         enddo
         if tarjetas->(cmpreturn(xdni,,1,.f.))
            if en_ajt(tarjetas->titular,,tarjetas->ntarj)
               if empty(caj_tarj->cancela)
                  xdeta+= "TARJ"
               endif
            else
               GetCAnt()
               if cierres->(!bof())
                  dCierreAct:= cierres->feccierre
                  dCierreNext:= nCierre(dCierreAct,1)
                  mMora:= GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct)
                  if mMora>0
                     xDeta+= "TARJ"
                  endif
               endif
            endif
         endif
      else
         xdni:= pdni
      endif
      if mae_cli->(cmpreturn(xdni,,1,.f.))
         startprint(,1)
         ?
         ?
         ? nExpande("Facil S.A.")
         ? nNegrita("Préstamos personales         INFORMES Y GESTIONES")
         ? "---------------------------------------------------------------------------"
         ? nComprime(direcc+" - "+telef),"    ",nNegrita(dtoc(myDate()))," Cob:",cobrador->(cmpReturn(xcob,{|| nombre},1,.f.))
         ?
         ? "Sr/Sra: ",mae_cli->nombre,"Documento:",mae_cli->codigo
         ? "                            REF:",xdeta
         if xdta$"DA"
            fotos->(dbsetorder(2))
            fotos->(dbseek(str(mae_cli->codigo),.f.))
            /////////////// domicilio
            ? "DOMICILIO",printfoto(mae_cli->codigo)
            ? printfoto(mae_cli->codigo)
            ? "Domicilio:",mae_cli->DOMICILIO,printfoto(mae_cli->codigo)
            ? "Barrio:",mae_cli->BARRIO,BARRIOS(mae_cli->BARRIO),printfoto(mae_cli->codigo)
            ? "CP:",mae_cli->CODPOST,"Localidad:",mae_cli->LOCALIDAD,"FOTO NRO: ___-________.JPG"
            ? "Correcto [ ]   Incorrecto [ ]   Modificar [ ]                  ÀÄÄÄÄÄÄÙ    "
            ? "Modificaciones:________________________________________                    "
            ? "                                                           ¿   ÚÄÄÄÄÄÄ¿   Ú"
            ? "_______________________________________________________    ³   ³  ^   ³   ³"
            ? "                                                           ³   ³  ¦N  ³   ³"
            ? "_______________________________________________________    Ù   ÀÄÄÄÄÄÄÙ   À"
            ? "                                                                           "
            ? "UBICACION, TIPO DE VIVIENDA Y CONDICION DE PROPIEDAD           ÚÄÄÄÄÄÄ¿    "
            ? "                                                        ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
            ? "Lateral Derecho: ______________________________________ ³ Villa   [ ]     ³"
            ? "                                                        ³ Pobre   [ ]     ³"
            ? "Lateral Izquierdo: ____________________________________ ³ Buena   [ ]     ³"
            ? "                                                        ³ M/Buena [ ]     ³"
            ? "Al frente: ____________________________________________ ³ Alquila [ ]     ³"
            ? "                                                        ³ Propie. [ ]     ³"
            ? "Fachada de Casa: ______________________________________ ³ Paterna [ ]     ³"
            ? "                                                        ³ Otros[         ]³"
            ? "Obs: __________________________________________________ ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
            ? "                                                                           "
            ? "___________________________________________________________________________"
            ? "                                                                           "
            ? "___________________________________________________________________________"
            ? "                                                                           "
            ? "Entrevistado: _____________________________________________________________"
            ? "                                                        ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
            ? "Parentezco: ____________________________________________³Fecha:   /   /   ³"
            ? "                                                        ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
         endif
         if xdta$"TA"
            /////////////////// trabajo
            ? "ESTADO LABORAL"
            ?
            if mae_cli->emprecod<>0
               if empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
                  ? "Empresa..:",empresas->CODIGO,empresas->nombre
                  ? "Domicilio:",empresas->domicilio
                  ? "Barrio...:",Barrios(empresas->barrio)
                  ? "CP:",empresas->codpost,"Localidad:",empresas->localidad
               endif
            else
               ? "Empresa..:",mae_cli->TRAB
               ? "Direccion:",mae_cli->DIRT
               ? "C.Postal.:",mae_cli->CODT
            endif
            ?
            ? "Entrevistado: _________________________________________ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
            ? "                                                        ³Confirmado   [ ] ³"
            ? "Cargo: ________________________________________________ ³Nuevo Empleo [ ] ³"
            ? "                                                        ³Sin Empleo   [ ] ³"
            ? "Obs: __________________________________________________ ³Otros[          ]³"
            ? "                                                        ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
         endif
         Eject
         endprint()
      endif
      if pdni<>nil
         exit
      endif
   enddo
   restore screen from scr
Return
