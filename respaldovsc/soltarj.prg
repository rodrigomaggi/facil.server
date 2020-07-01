#include "inkey.ch"
#include "print.ch"

Procedure ImprimeSolTarj()
local xtitular:= 0
Local aEstCiv:= {;
"Soltero    ",;
"Casado     ",;
"Divorciado ",;
"Separado   ",;
"Viudo      ",;
"Concubinato";
}

if !n_Login()
   Return
endif
if !Autorizado("FACTURACION")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
    nRecu(5,5,15,70)
    @ 6,6 Say "Titular:" Get xtitular Picture "99999999" valid ayucli(@xtitular)
    read
    if lastkey()==27
	exit
    endif
    @ 7,6 Say mae_cli->nombre
    if !tarjetas->(cmpreturn(xtitular,,1,.f.))
	Error("Cliente no tiene tarjeta")
	Loop
    else
	if tarjetas->dni<>tarjetas->titular
	    Error("Cliente no es titular tarjeta")
	    Loop
	endif
    endif
    select soltarj
    locate for nrosol==tarjetas->nrosol
    __alta:= !found()
    if !__alta
	xopc:= confirm("solicitud ya impresa",{"Volver","Reimprimir"})
    else
	xopc:= 2
    endif
    if xopc<=1
	Loop
    endif
    mae_cred->(dbsetorder(1))
    if mae_cred->(dbseek(xtitular,.f.,.t.))
	if !empty(mae_cred->fecing)
	    xantig:= year(date())-year(mae_cred->fecing)
	    if xantig>999
		xantig:= 1
	    endif
	else
	    xantig:= 1
	endif
    else
	xantig:= 1
    endif
    xpropietario:= "N"
    anexodp->(dbsetorder(1))
    anexodp->(dbseek(str(xtitular,8),.f.))
    while anexodp->(!eof() .and. dni==xtitular)
	if anexodp->tipobien=="V"
	    xpropietario:= "S"
	    exit
	endif
	anexodp->(dbskip())
    enddo

    if __alta
	xconyuge:= space(50)
	xing_mens:= 0
	xotros_ing:= space(50)
	xotras_tarj:= space(50)
	xalquiler:= 0
	if salario->(cmpreturn(str(xtitular,8),,1,.f.,,,.t.))
	    xing_mens:= salario->sueldo
	endif
    else
	xotros_ing:= soltarj->otros_ing
	xotras_tarj:= soltarj->otras_tarj
	xantig:= soltarj->antig
	xpropietario:= left(soltarj->propiet,1)
	xalquiler:= soltarj->alquiler
	xconyuge:= soltarj->conyuge
	xing_mens:= soltarj->ing_mens
    endif
    @ 8,6 Say "OTRAS TARJETAS:" get xotras_tarj Picture "@!"
    @ 9,6 Say "CONYUGE:" get xconyuge Picture "@!"
    @10,6 Say "ALQUILER:" get xalquiler Picture "9999999.99" valid xalquiler>=0
    read
    if lastkey()==27
	Loop
    endif
    if __alta
	soltarj->(ndbappend())
    else
	soltarj->(nrlock())
    endif

    soltarj->otros_ing:= xotros_ing
    soltarj->otras_tarj:= xotras_tarj
    soltarj->antig:= xantig
    soltarj->propiet:= if(xpropietario=="S","SI","NO")
    soltarj->alquiler:= xalquiler
    soltarj->conyuge:= xconyuge

    soltarj->nrosol:= tarjetas->nrosol
    soltarj->nrotarj:= tarjetas->ntarj
    soltarj->nombre:= mae_cli->nombre
    soltarj->dia:= day(date())
    soltarj->mes:= tmes(date())
    soltarj->ano:= year(date())
    soltarj->pais:= "ARGENTINO"
    if mae_cli->estciv>0
	soltarj->estcivil:= Upper(aEstCiv[mae_cli->estciv])
    endif
    soltarj->sexo:= mae_cli->sexo
    soltarj->domicilio:= mae_cli->domicilio
    soltarj->localidad:= mae_cli->localidad
    if empty(soltarj->localidad)
	soltarj->localidad:= "CORDOBA"
    endif
    soltarj->fecnac:= mae_cli->fecnac
    if mae_cli->dni<>0
	soltarj->dni:= mae_cli->dni
    else
	soltarj->dni:= mae_cli->codigo
    endif
    do case
    case mae_cli->tipo=="J"
	soltarj->actividad:= "JUBILADO"
    case mae_cli->tipo=="P"
	soltarj->actividad:= "PENSIONADO"
    otherwise
        soltarj->actividad:= "EMPLEADO"
    endcase
    soltarj->empresa:= mae_cli->trab
    soltarj->ing_mens:= xing_mens
    if mae_cli->celular==0
	soltarj->tel_part:= alltrim(mae_cli->telefono)
    else
	soltarj->tel_part:= alltrim(str(mae_cli->celular,10,0))
    endif
    soltarj->tel_com:= alltrim(mae_cli->telt)
    soltarj->dom_empre:= alltrim(mae_cli->dirt)
    if alltrim(mae_cli->email)<>"SIN MAIL"
	soltarj->mail:= mae_cli->email
    endif
    soltarj->lim_cred:= max(tarjetas->limcre,tarjetas->limcom)
    soltarj->lim_com:= min(tarjetas->limcre,tarjetas->limcom)

    //ver datos de adicional
    xadi:= 0
    tarjetas->(dbsetorder(2))
    tarjetas->(dbseek(xtitular,.f.))
    while tarjetas->(!eof() .and. titular==xtitular)
	if tarjetas->dni<>xtitular
	    if mae_cli->(cmpreturn(tarjetas->dni,,1,.f.))
		xadi++
		do case
		case xadi==1
		    soltarj->nombre_1:= mae_cli->nombre
		    soltarj->pais_1:= "ARGENTINO"
		    if mae_cli->estciv>0
			soltarj->estcivil_1:= Upper(aEstCiv[mae_cli->estciv])
		    endif
		    soltarj->sexo_1:= mae_cli->sexo
		    soltarj->domicilio1:= mae_cli->domicilio
		    soltarj->localidad1:= mae_cli->localidad
		    if empty(soltarj->localidad1)
			soltarj->localidad1:= "CORDOBA"
		    endif
		    soltarj->fecnac_1:= dtoc(mae_cli->fecnac)
		    if mae_cli->dni<>0
			soltarj->dni_1:= str(mae_cli->dni)
		    else
			soltarj->dni_1:= str(mae_cli->codigo)
		    endif
		    soltarj->dom_com_1:= alltrim(mae_cli->dirt)
		    if mae_cli->celular==0
			soltarj->tel_par_1:= alltrim(mae_cli->telefono)
		    else
			soltarj->tel_par_1:= alltrim(str(mae_cli->celular,10,0))
		    endif
		    soltarj->tel_com_1:= alltrim(mae_cli->telt)
		    if alltrim(mae_cli->email)<>"SIN MAIL"
			soltarj->mail_1:= mae_cli->email
		    endif
		case xadi==2
		    soltarj->nombre_2:= mae_cli->nombre
		    soltarj->pais_2:= "ARGENTINO"
		    if mae_cli->estciv>0
		        soltarj->estcivil_2:= Upper(aEstCiv[mae_cli->estciv])
		    endif
		    soltarj->sexo_2:= mae_cli->sexo
		    soltarj->domicilio2:= mae_cli->domicilio
		    soltarj->localidad2:= mae_cli->localidad
		    if empty(soltarj->localidad2)
			soltarj->localidad2:= "CORDOBA"
		    endif
		    soltarj->fecnac_2:= dtoc(mae_cli->fecnac)
		    if mae_cli->dni<>0
		        soltarj->dni_2:= str(mae_cli->dni)
		    else
		        soltarj->dni_2:= str(mae_cli->codigo)
		    endif
		    soltarj->dom_com_2:= alltrim(mae_cli->dirt)
		    if mae_cli->celular==0
		        soltarj->tel_par_2:= alltrim(mae_cli->telefono)
		    else
		        soltarj->tel_par_2:= alltrim(str(mae_cli->celular,10,0))
		    endif
		    soltarj->tel_com_2:= alltrim(mae_cli->telt)
		    if alltrim(mae_cli->email)<>"SIN MAIL"
		        soltarj->mail_2:= mae_cli->email
		    endif
		    exit
	        endcase
	    endif
	endif
	tarjetas->(dbskip())
    enddo
    //poner datos en blanco con guiones

    poneguion("tel_part")
    poneguion("tel_com")
    poneguion("empresa")
    poneguion("dom_empre")
    poneguion("otros_ing")
    poneguion("otras_tarj")
    poneguion("conyuge")
    poneguion("mail")

    poneguion("nombre_1")
    poneguion("pais_1")
    poneguion("estcivil_1")
    poneguion("sexo_1")
    poneguion("domicilio1")
    poneguion("fecnac_1")
    poneguion("dni_1")
    poneguion("dom_com_1")
    poneguion("tel_par_1")
    poneguion("tel_com_1")
    poneguion("mail_1")
    poneguion("nombre_2")
    poneguion("pais_2")
    poneguion("estcivil_2")
    poneguion("sexo_2")
    poneguion("domicilio2")
    poneguion("fecnac_2")
    poneguion("dni_2")
    poneguion("dom_com_2")
    poneguion("tel_par_2")
    poneguion("tel_com_2")
    poneguion("mail_2")

    getcact()

    __TNA:= cierres->tna
    __TEA:= (((1+((__TNA/100)/12))^12)-1)*100

    soltarj->gastosadm:= param->montores/1.21 //sin iva
    soltarj->gastosxmor:= param->ggc1/1.21 //sin iva
    soltarj->TEA:= __TEA
    soltarj->CFT:= round(cierres->tna*1.28,2)

    soltarj->userid:= n_userid()
    soltarj->fecha:= date()
    soltarj->hora:= time()
    soltarj->(dbunlock())
    soltarj->(dbcommit())
    Error("Numero de solicitud",str(soltarj->nrosol))
    hb_run("libreoffice --writer --nologo /srv/sistema/cartas/contrato.odt /srv/sistema/cartas/anexocontrato.odt")
Enddo
Return

procedure poneguion(campo)
local p:= soltarj->(fieldpos(campo))
if empty(soltarj->(fieldget(p)))
    soltarj->(fieldput(p,"----------"))
endif
return


Procedure LstSolic()
startprn(,1)
aStru:= {}
aAdd(aStru,{"NROSOL","N",10,0})
aAdd(aStru,{"DNI"   ,"N", 8,0})
aAdd(aStru,{"NOMBRE","C",30,0})
aAdd(aStru,{"STATUS","C", 1,0})
tmpdbf:= getnomdbfaux("SOL",".DBF")
dbCreate(tmpdbf,astru)
nuse(tmpdbf,{},.t.,.t.,,"TMPSOL")
select tmpsol
tmpntx:= getnomdbfaux("SOL",".NTX")
index on nrosol to (tmpntx)

sol_tarj->(dbSetOrder(1))
sol_tarj->(dbGoTop())
while sol_tarj->(!eof())
   mae_cli->(dbSeek(sol_tarj->titular,.f.))
   tmpsol->(ndbappend())
   tmpsol->nrosol:= sol_tarj->nsolic
   tmpsol->dni:= sol_tarj->titular
   tmpsol->status:= ""
   sol_tarj->(dbSeek(str(tmpsol->nrosol),.f.,.t.))
   sol_tarj->(dbskip())
enddo
sol_anu->(dbgotop())
while sol_anu->(!eof())
   if !tmpsol->(dbSeek(sol_anu->nsolic,.f.))
      tmpsol->(ndbappend())
      tmpsol->nrosol:= sol_anu->nsolic
      if mae_cli->(dbSeek(sol_anu->titular,.f.))
         tmpsol->dni:= sol_anu->titular
         tmpsol->nombre:= mae_cli->nombre
      endif
      tmpsol->status:= "A"
   else
      tmpsol->(nrlock())
      tmpsol->status:= "A"
   endif
   sol_anu->(dbskip())
enddo
tarjetas->(dbgotop())
while tarjetas->(!eof())
   if tarjetas->dni==tarjetas->titular
      if !tmpsol->(dbSeek(tarjetas->nrosol,.f.))
         mae_cli->(dbSeek(tarjetas->titular,.f.))
         tmpsol->(ndbappend())
         tmpsol->nrosol:= tarjetas->nrosol
         tmpsol->dni:= tarjetas->titular
         tmpsol->nombre:= mae_cli->nombre
         tmpsol->status:= "T"
      else
         tmpsol->(nrlock())
         tmpsol->status:= "T"
      endif
   endif
   tarjetas->(dbSkip())
enddo
h:= 1
xcol:= 1
select tmpsol
for j:= 1 to 8100
   if !dbSeek(j,.f.)
      if xcol==1 .and. (h==1 .or. prow()>60)
         if h>1
            eject
         endif
         ? "listado de solicitudes salteadas",myDate(),"  Hoja",str(h++,3)
      endif
      if xcol==1
         setcomp(.t.)
         ?
      endif
      ?? "³",str(j,5)
      xcol++
      if xcol>10
         setcomp(.f.)
         xcol:= 1
      endif
   endif
endfor
eject
//index on dni to (tmpntx)
tmpsol->(dbgotop())
h:= 1
xcol:= 1
while tmpsol->(!eof())
   if xcol==1 .and. (h==1 .or. prow()>60)
      if h>1
         eject
      endif
      ? "listado de solicitudes",myDate(),"      Hoja",str(h++,3)
   endif
   if xcol==1
      setcomp(.t.)
      ?
   endif
   ?? "³",tmpsol->dni,tmpsol->nrosol
   if sol_anu->(dbSeek(tmpsol->nrosol,.f.))
      ?? " A"
   else
      if tarjetas->(dbSeek(tmpsol->dni,.f.))
         if caj_tarj->(dbseek(tarjetas->titular,.f.))
            if !empty(caj_tarj->fec3)
               xcod:= "I"
            else
               if str(caj_tarj->abogado,1)$"045"
                  if caj_tarj->abogado==5
                     xcod:= "M"
                  else
                     xcod:= "E"
                  endif
               else
                  xcod:= "N"
               endif
            endif
         else
            xcod:= "«"
         endif
      else
         xcod:= "X"
      endif
      ?? " "+xcod
   endif
   xcol++
   if xcol>5
      setcomp(.f.)
      xcol:= 1
   endif
   tmpsol->(dbskip())
enddo
eject
endprn()
Return

Procedure AnulaSolicitud()

if n_login(,,"CLAVE DE SUPERVISOR PARA ANULAR SOLICITUD")
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      return
   endif
else
   return
endif
xSolic:= 0
xObs:= Space(50)
while .t.
   nRecu(5,5,20,70)
   @ 6,6 Say "Nº Solicitud:" Get xSolic Picture "9999999999" valid xsolic>0
   Read
   if lastkey()==27
      exit
   endif
   sol_Tarj->(dbSetOrder(1))
   if sol_tarj->(dbSeek(str(xSolic,10),.f.))
      xtitular:= sol_tarj->titular
      mae_cli->(cmpreturn(xtitular,,1,.f.))
      @ 8,6 Say "Titular: "+str(xtitular,8)
      @ 8,32 Say mae_cli->nombre
      auxrn1:= sol_tarj->(recno())
      auxrn2:= mae_cli->(recno())
      CtrlDni(xtitular,.f.)
      sol_tarj->(dbgoto(auxrn1))
      mae_cli->(dbgoto(auxrn2))
   else
      @ 8,6 Say "Solicitud no registrada"
      xtitular:= 0
   endif
   //mostrar el titular
   @ 7,6 Say "Obs.:" Get xObs Picture "@!" valid !empty(xObs)
   read
   if lastkey()==27
      loop
   endif
   if sol_anu->(cmpreturn(xsolic,,1,.f.))
      Error("Solicitud ya anulada")
      Loop
   endif
   if xtitular>0
      tarjetas->(dbsetorder(2))
      if tarjetas->(dbSeek(xtitular,.f.))
         Error("Solicitud no se puede anular","Tarjeta ya cargada")
         Loop
      endif
   endif

   aultcod:= {}
   sol_tarj->(dbSetOrder(1))
   if sol_tarj->(dbSeek(str(xsolic,10),.f.))
      while sol_tarj->(!Eof() .and. nsolic==xsolic)
         xtarj:= sol_tarj->ntarj
         xvenc:= lstday(sol_tarj->venc)
         xpos:= ascan(aultcod,{|x| x[1]==xtarj})
         if xpos==0
            aAdd(aultcod,{xtarj,xvenc,sol_tarj->(recno()),sol_tarj->codint,.F.,"",""})
         else
            if aultcod[xpos,2]<xvenc
               aultcod[xpos,2]:= xvenc
               aultcod[xpos,3]:= sol_tarj->(recno())
               aultcod[xpos,4]:= sol_tarj->codint
            else
               if aultcod[xpos,2]==xvenc
                  if aultcod[xpos,3]<sol_tarj->(recno())
                     aultcod[xpos,3]:= sol_tarj->(recno())
                     aultcod[xpos,4]:= sol_tarj->codint
                  endif
               endif
            endif
         endif
         sol_tarj->(dbskip())
      enddo
      noseanula:= .f.
      for xpos:= 1 to len(aultcod)
         uc:= aultcod[xpos,4]
         xaccion:= ""
         xmsg:= ""
         do case
         case uc==1
            xmsg:= "SOLICITUD DE TARJETA "    //anular pedido de plastico. se puede anular
            xaccion:= "ANULAR PEDIDO DE PLASTICO"
            noseanula:= .t.
         case uc==2
            xmsg:= "PEDIDO DE IMPRESION  "    //no se puede anular
            noseanula:= .t.
         case uc==3
            xmsg:= "RECEPCION DE PLASTICO"    //no se puede anular
            noseanula:= .t.
         case uc==4
            xmsg:= "ENVIO A DOMICILIO    "    //no se puede anular
            noseanula:= .t.
         case uc==5
            xmsg:= "RECEPCION DE ENVIO   "    //no se puede anular
            noseanula:= .t.
         case uc==6
            xmsg:= "ENVIO DEVUELTO       "    //solicitar que el plastico se destruya primero
            xaccion:= "DESTRUIR PLASTICO"
            noseanula:= .t.
         case uc==7
            xmsg:= "ACTIVACION DE TARJETA"    //no se puede anular
            noseanula:= .t.
         case uc==8
            xmsg:= "EXTRAVIO             "    //no se puede anular
            noseanula:= .t.
         case uc==9
            xmsg:= "RENOVACION           "    //no se puede anular
            noseanula:= .t.
         case uc==10
            xmsg:= "SOL.DE TARJ.ADICIONAL"    //anular pedido de plastico. se puede anular
            xaccion:= "ANULAR PEDIDO DE PLASTICO"
            noseanula:= .t.
         case uc==11
            xmsg:= "DESTRUCCION DE PLAST."    //se puede anular
         endcase
         aultcod[xpos,5]:= noseanula
         aultcod[xpos,6]:= xmsg
         aultcod[xpos,7]:= xaccion
         if !empty(xaccion)
            Error("TARJETA:"+aultcod[xpos,1],"ESTADO: "+xmsg,"ACCION: "+xaccion)
            if uc==1
               if confirm("Confirma anulacion del pedido",{"Si","No"})==1
                  noseanula:= .f.
                  sol_tarj->(dbgoto(aultcod[xpos,3]))
                  sol_tarj->(nrlock())
                  sol_tarj->(dbdelete())
               endif
            endif
         else
            if noseanula
               Error("TARJETA:"+aultcod[xpos,1],"ESTADO: "+xmsg)
            endif
         endif
      endfor
   else
      noseanula:= .f.
   endif
   if !noseanula .and. confirm("confirma anulacion",{"Si","No"})==1
      sol_anu->(ndbappend())
      sol_anu->nsolic := xsolic
      sol_anu->titular:= xtitular
      sol_anu->fecha  := myDate()
      sol_anu->hora   := time()
      sol_anu->obs    := xobs
      sol_anu->userid := n_userid()
      dbunlockall()
      dbcommitall()
   endif
enddo

Return

Procedure CtrlCodSol()
xFec1:= xFec2:= myDate()
xCod:= 0
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xFec1
   @ 7,6 Say "Fecha hasta:" get xFec2
   @ 8,6 Say "Codigo:" get xCod Picture "99"
   read
   if lastkey()==27
      exit
   endif
   @ 9,6 Say stcodtar(xCod)
   StartPrn(,1)
   h:= 1
   Select Sol_tarj
   set order to 1
   Set Filter to Fecha>=xFec1 .and. Fecha<=xFec2 .and. codint==xCod
   dbGoTop()
   While !Eof()
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? nExpande(empresa)
         ? "Control de Movimientos de Tarjetas                     Hoja Nº",str(h++,3)
         ? "Periodo:",xFec1,xFec2,"   Codigo",stcodtar(xCod)
         SetComp(.t.)
         ? "---------------------------------------------------------------------------------------------------------------------------------------"
         ? " SOLICITUD      DNI CLIENTE                                  TARJETA             VENCIM.   FECHA   OBSERV.         USUARIO"
         ? "---------------------------------------------------------------------------------------------------------------------------------------"
         SetComp(.f.)
          //1234567890 12345678 1234567890123456789012345678901234567890 1234567890123456789 12345678 12345678 123456789012345 12345678
      endif
      if adicional==0
         xdni:= titular
      else
         xdni:= adicional
      endif
      SetComp(.t.)
      ? nsolic,str(xdni,8),mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),ntarj,venc,fecha,entrega,n_whoami(userid)
      SetComp(.f.)
      dbSkip()
   EndDo
   eject
   endprn()
enddo
Return

Procedure lstCartasNoEnt()
if confirm("Emite de Cartas de Recepcion no Enviadas",{"Si","No"})==1
   select crnoent
   dbgotop()
   while !Eof()
      if empty(fecent)
         xtitular:= titular
         xadicional:= adicional
         if xadicional<>0
            xok:= !tarjetas->(cmpreturn(xadicional,,1,.f.))
         else
            xok:= !tarjetas->(cmpreturn(xtitular,,1,.f.))
         endif
         if xok
            //ver si mando carta de recepcion
            //controlar el seven
            xsexo:= ""
            sevdni:= val(rdni(xtitular,@xsexo))
            cantseven:= iSeven(sevdni,xsexo,,.t.)
            xseven := cantseven[1]<0 .or. cantseven[1]+cantseven[2]>0
            xok:= .f.
            if !xseven
               //controlo creditos
               xpago2:= .f.
               xcant:= 0
               mae_Cred->(cmpreturn(xtitular,,1,.f.))
               while mae_Cred->(!eof() .and. CODSOLIC==xtitular)
                  if mae_cred->propio$" S"
                     if PrimCuotAdeu()>2
                        xpago2:= .t.
                     endif
                     xcant++
                  endif
                  mae_cred->(dbSkip())
               enddo
               if xcant==0
                  xok:= .t.
               else
                  if xcant>1
                     xok:= .t.
                  else
                     xok:= xpago2
                  endif
               endif
            else
               xok:= .f.
            endif
         endif
         if xok
            mae_cli->(cmpreturn(if(xadicional<>0,xadicional,xtitular),,1,.f.))
            if mae_cli->nomandardo
               xok:= .f.
            endif
         endif
         select crnoent
         if xok
            nrlock()
            crnoent->fecent:= myDate()
            crnoent->horaent:= time()
            if xadicional<>0
               CartaRecep(xadicional)
            else
               CartaRecep(xtitular)
            endif
         endif
      endif
      dbskip()
      work()
   enddo
endif
Return

Procedure lstTSE()
Local aReng:= {}
if confirm("Listado de Tarjetas Para Entregar",{"Si","No"})==1
   StartPrn(,1)
   select crnoent
   dbgotop()
   while !Eof()
      if empty(fecent)
         xtitular:= titular
         xadicional:= adicional
         if xadicional<>0
            xok:= !tarjetas->(cmpreturn(xadicional,,1,.f.))
         else
            xok:= !tarjetas->(cmpreturn(xtitular,,1,.f.))
         endif
         if xok
            //ver si mando carta de recepcion
            //controlar el seven
            xsexo:= ""
            sevdni:= val(rdni(xtitular,@xsexo))
            cantseven:= iSeven(sevdni,xsexo,,.t.)
            xseven := cantseven[1]<0 .or. cantseven[1]+cantseven[2]>0
            xok:= .f.
            if !xseven
               //controlo creditos
               xpago2:= .f.
               xcant:= 0
               mae_Cred->(cmpreturn(xtitular,,1,.f.))
               while mae_Cred->(!eof() .and. CODSOLIC==xtitular)
                  if mae_cred->propio$" S"
                     if PrimCuotAdeu()>2
                        xpago2:= .t.
                     endif
                     xcant++
                  endif
                  mae_cred->(dbSkip())
               enddo
               if xcant==0
                  xok:= .t.
               else
                  if xcant>1
                     xok:= .t.
                  else
                     xok:= xpago2
                  endif
               endif
            else
               xok:= .f.
            endif
         endif
         if xok
            mae_cli->(cmpreturn(if(xadicional<>0,xadicional,xtitular),,1,.f.))
            if mae_cli->nomandardo
               xok:= .f.
            endif
         endif
         select crnoent
         if xok
            sReng:= ""
            Plastico->(dbSetOrder(2))
            if xadicional<>0
               Plastico->(dbSeek(str(xadicional,8),.f.,.t.))
               sReng:= "A³"+plastico->tarjeta+"³"+;
                 strzero(month(plastico->vto),2)+"/"+strzero(year(plastico->vto),4)+"³"+;
                 mae_cli->(cmpreturn(xadicional,{|| nombre },1,.f.))
            else
               Plastico->(dbSeek(str(xtitular,8),.f.,.t.))
               sReng:= "T³"+plastico->tarjeta+"³"+;
                 strzero(month(plastico->vto),2)+"/"+strzero(year(plastico->vto),4)+"³"+;
                 mae_cli->(cmpreturn(xtitular,{|| nombre },1,.f.))
            endif
            sReng+= "³"+AllTrim(mae_cli->Domicilio)+"/"+;
                        barrios->(cmpReturn(mae_cli->barrio,{|| AllTrim(descrip) },1,.f.))+"/"+;
                        AllTrim(mae_cli->localidad)+"/"+;
                        "CP:"+str(mae_cli->codpost,5)
            aAdd(aReng,{sreng,barrios->descrip+mae_cli->domicilio})
         endif
      endif
      dbskip()
      work()
   enddo
   h:= 1
   aReng:= aSort(aReng,,,{|x,y| x[2]<=y[2] })
   For i:= 1 to len(aReng)
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? nExpande(empresa),Space(10),myDate()
         ? "Listado de tarjetas para entregar      Hoja Nº",str(h++,3)
         SetComp(.t.)
         ? "--------------------------------------------------------------------"
         ? "T Plastico          Venc.   Cliente                                  Domcicilio"
         ? "--------------------------------------------------------------------"
          //1 12 12 12345678 12 12/1234 1234567890123456789012345678901234567890 1234567890123456789012345678901234567890
         SetComp(.f.)
      endif
      SetComp(.t.)
      ? aReng[i,1]
      SetComp(.f.)
   endFor
   Eject
   EndPrn()
endif
Return

Function StUltSol(xdni)
local aTarj:= {}
local xpos
local i
local xpv:= .t.
local aRta:= {}
tarjhist->(dbSetOrder(3))
sol_tarj->(dbSetOrder(3))
if sol_tarj->(dbSeek(xdni,.f.))
   while sol_tarj->(!Eof() .and. titular==xdni)
      xpos:= aScan(aTarj,{|x| x[1]==sol_tarj->nsolic .and. x[2]==sol_tarj->ntarj .and. x[3]==sol_tarj->venc})
      if xpos==0
         aAdd(aTarj,{sol_tarj->nsolic,sol_tarj->ntarj,sol_tarj->venc,sol_tarj->codint,sol_tarj->(recno())})
      else
         if aTarj[xpos,5]<sol_tarj->(recno())
            aTarj[xpos,5]:= sol_tarj->(recno())
            aTarj[xpos,4]:= sol_tarj->codint
         endif
      endif
      sol_tarj->(dbskip())
   enddo
   for i:= 1 to len(aTarj)
      if Str(aTarj[i,4],2)$" 1^ 2^ 3^ 4^ 5^ 6^10^11^"
         sol_tarj->(dbGoTo(aTarj[i,5]))
         xtarjacti:= .f.
         if tarjetas->(cmpreturn(aTarj[i,2],,3,.f.))
            if fstday(tarjetas->venc)==fstday(aTarj[i,3])
               if tarjhist->(dbSeek(aTarj[i,2]))
                  auxfec:= tarjhist->fecha
               else
                  auxfec:= tarjetas->fecalta
               endif
               if auxfec>=sol_tarj->fecha
                  xtarjacti:= .t.
               else
                  xtarjacti:= .f.
               endif
            endif
         endif
         if !xtarjacti
            //tarjeta no esta activada
            sol_tarj->(dbGoTo(aTarj[i,5]))
            //       " SOLICITUD   TARJETA     VENCIM.   ESTADO    RECNO          FECHA         ENTREGA   "
            aAdd(aRta,{aTarj[i,1],aTarj[i,2],aTarj[i,3],aTarj[i,4],aTarj[i,5],sol_tarj->fecha,sol_tarj->entrega})
         endif
      endif
   endfor
endif
aTarj:= {}
sol_tarj->(dbSetOrder(4))
//orden por adicional
if sol_tarj->(dbSeek(xdni,.f.))
   while sol_tarj->(!Eof() .and. adicional==xdni)
      if sol_tarj->(adicional<>titular)
          xpos:= aScan(aTarj,{|x| x[1]==sol_tarj->nsolic .and. x[2]==sol_tarj->ntarj .and. x[3]==sol_tarj->venc})
          if xpos==0
             aAdd(aTarj,{sol_tarj->nsolic,sol_tarj->ntarj,sol_tarj->venc,sol_tarj->codint,sol_tarj->(recno())})
          else
             if aTarj[xpos,5]<sol_tarj->(recno())
                aTarj[xpos,5]:= sol_tarj->(recno())
                aTarj[xpos,4]:= sol_tarj->codint
             endif
          endif
      endif
      sol_tarj->(dbskip())
   enddo
   for i:= 1 to len(aTarj)
      if Str(aTarj[i,4],2)$" 1^ 2^ 3^ 4^ 5^ 6^10^11^"
         if !(tarjetas->(cmpreturn(aTarj[i,2],,3,.f.)) .and. lstday(tarjetas->venc)==lstday(aTarj[i,3]))
            sol_tarj->(dbGoTo(aTarj[i,5]))
            //       " SOLICITUD   TARJETA     VENCIM.   ESTADO    RECNO          FECHA         ENTREGA   "
            aAdd(aRta,{aTarj[i,1],aTarj[i,2],aTarj[i,3],aTarj[i,4],aTarj[i,5],sol_tarj->fecha,sol_tarj->entrega})
         endif
      endif
   endfor
endif
sol_tarj->(dbSetorder(1))
return aRta


Function verSolTarj(xdni,startprn)
local aTarj:= {}
local xpos
local i
local xpv:= .t.
local rn
local asolic:= {}
rn:= mae_cred->(recno())
tarjhist->(dbSetOrder(3))
sol_tarj->(dbSetOrder(3))
ifnil(@startprn,.t.)
if sol_tarj->(dbSeek(xdni,.f.))
   while sol_tarj->(!Eof() .and. titular==xdni)
      if aScan(aSolic,sol_tarj->nsolic)==0
         aAdd(aSolic,sol_tarj->nsolic)
      endif
      xpos:= aScan(aTarj,{|x| x[1]==sol_tarj->nsolic .and. x[2]==sol_tarj->ntarj .and. x[3]==sol_tarj->venc})
      if xpos==0
         //                                                          solicitud
         //                                                          pedido a boretini
         //                                                          recibida de boretini
         //                                                          enviada a domicilio
         //
         aAdd(aTarj,{sol_tarj->nsolic,sol_tarj->ntarj,sol_tarj->venc,sol_tarj->codint,sol_tarj->(recno()),sol_tarj->autoriza})
      else
         if aTarj[xpos,5]<sol_tarj->(recno())
            aTarj[xpos,5]:= sol_tarj->(recno())
            aTarj[xpos,4]:= sol_tarj->codint
         endif
         if empty(aTarj[xpos,6])
            aTarj[xpos,6]:= sol_tarj->autoriza
         endif
      endif
      sol_tarj->(dbskip())
   enddo
   for i:= 1 to len(aTarj)
      if Str(aTarj[i,4],2)$" 1^ 2^ 3^ 4^ 5^ 6^10^11^"
         sol_tarj->(dbGoTo(aTarj[i,5]))
         xtarjacti:= .f.
         if tarjetas->(cmpreturn(aTarj[i,2],,3,.f.))
            if fstday(tarjetas->venc)==fstday(aTarj[i,3])
               if tarjhist->(dbSeek(aTarj[i,2]))
                  auxfec:= tarjhist->fecha
               else
                  auxfec:= tarjetas->fecalta
               endif
               if auxfec>=sol_tarj->fecha
                  xtarjacti:= .t.
               else
                  xtarjacti:= .f.
               endif
            endif
         endif
         if !xtarjacti
            //tarjeta no esta activada
            if xpv
               if startprn
                  startprn(.t.)
               endif
               ? " SOLICITUD      TARJETA         VENCIM. ESTADO                 FECHA"
               xpv:= .f.
            endif
            ? aTarj[i,1],aTarj[i,2],aTarj[i,3],stcodtar(aTarj[i,4])
            sol_tarj->(dbGoTo(aTarj[i,5]))
            ?? "",sol_tarj->fecha,sol_tarj->entrega
	    ?? sol_tarj->adicional,mae_cli->(cmpreturn(sol_tarj->adicional,{|| nombre},1,.f.,.t.))
            if sol_tarj->codint==4 .and. sol_tarj->recibo<>0
               xrepartidor:= ""
               xobs:= ""
               xfecdev:= ""
               tstatus:= rectarst(sol_tarj->recibo,@xrepartidor,@xobs,@xfecdev)
               do case
               case tstatus=="F"
                  ? " EN FACIL"
               case tstatus=="S"
                  ? " EN REPARTO ("+n_whoami(xrepartidor)+")"
               case tstatus=="E"
                  ? " ENTREGADA ("+n_whoami(xrepartidor)+") "+alltrim(xobs)+" "+dtoc(xfecdev)
               case tstatus=="D"
                  ? " DEVUELTA ("+n_whoami(xrepartidor)+") "+alltrim(xobs)+" "+dtoc(xfecdev)
               case tstatus=="A"
                  ? " AVISO ("+n_whoami(xrepartidor)+") "+alltrim(xobs)+" "+dtoc(xfecdev)
               endcase
               ?? "",sol_tarj->recibo
            endif
            if !empty(sol_tarj->obs)
               ? "    +->",alltrim(sol_tarj->obs)
            endif
	    if sol_anu->(cmpreturn(sol_tarj->nsolic,,1,.f.))
               ?? " *SOLICITUD ANULADA*"
            endif
            if sol_tarj->nproceso==0 .and. (sol_tarj->codint==1 .or. sol_tarj->codint==10 .or. sol_tarj->codint==3 .or. sol_tarj->codint==6)
               xcanc:= .f.
               auxobs:= ""
               if !CtrlPedirTarj(sol_tarj->titular,@xcanc,sol_tarj->ntarj,@auxobs,aTarj[i,6])
                  ? "    +->",auxobs
               endif
            endif
         endif
      endif
   endfor
endif
aTarj:= {}
sol_tarj->(dbSetOrder(4))
//orden por adicional
if sol_tarj->(dbSeek(xdni,.f.))
   while sol_tarj->(!Eof() .and. adicional==xdni)
      if sol_tarj->(adicional<>titular)
         if aScan(aSolic,sol_tarj->nsolic)==0
            aAdd(aSolic,sol_tarj->nsolic)
         endif
         xpos:= aScan(aTarj,{|x| x[1]==sol_tarj->nsolic .and. x[2]==sol_tarj->ntarj .and. x[3]==sol_tarj->venc})
         if xpos==0
            //                                                          solicitud
            //                                                          pedido a boretini
            //                                                          recibida de boretini
            //                                                          enviada a domicilio
            //
            aAdd(aTarj,{sol_tarj->nsolic,sol_tarj->ntarj,sol_tarj->venc,sol_tarj->codint,sol_tarj->(recno())})
         else
            if aTarj[xpos,5]<sol_tarj->(recno())
               aTarj[xpos,5]:= sol_tarj->(recno())
               aTarj[xpos,4]:= sol_tarj->codint
            endif
         endif
      endif
      sol_tarj->(dbskip())
   enddo
   for i:= 1 to len(aTarj)
      if Str(aTarj[i,4],2)$" 1^ 2^ 3^ 4^ 5^ 6^10^11^"
         if !(tarjetas->(cmpreturn(aTarj[i,2],,3,.f.)) .and. lstday(tarjetas->venc)==lstday(aTarj[i,3]))
            if xpv
               if startprn
                  startprn(.t.)
               endif
               ? " SOLICITUD      TARJETA         VENCIM. ESTADO"
               xpv:= .f.
            endif
            ? aTarj[i,1],aTarj[i,2],aTarj[i,3],stcodtar(aTarj[i,4])
            sol_tarj->(dbGoTo(aTarj[i,5]))
            ?? "",sol_tarj->fecha,sol_tarj->entrega
            if !empty(sol_tarj->obs)
               ? "    +->",alltrim(sol_tarj->obs)
            endif
	    if sol_anu->(cmpreturn(sol_tarj->nsolic,,1,.f.))
               ?? " *SOLICITUD ANULADA*"
            endif
            if sol_tarj->nproceso==0 .and. (sol_tarj->codint==1 .or. sol_tarj->codint==10)
               xcanc:= .f.
               auxobs:= ""
               if !CtrlPedirTarj(sol_tarj->titular,@xcanc,sol_tarj->ntarj,@auxobs)
                  ? "    +->",auxobs
               endif
            endif
         endif
      endif
   endfor
endif
/*
for x:= 1 to len(aSolic)
   if sol_anu->(cmpreturn(aSolic[x],,1,.f.))
      ? "    +-> SOLICITUD ANULADA ("+alltrim(str(aSolic[x]))+")"
   endif
endfor
*/
if !xpv
   if startprn
      eject
      endprn()
   endif
endif
sol_tarj->(dbSetorder(1))
mae_cred->(dbgoto(rn))
return

Procedure CambiarSol()
if !n_Login()
   Return
endif
if !Autorizado("FACTURACION")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   xtitu:= 0
   xsol:= 0
   xnsol:= 0
   sol_Tarj->(dbSetOrder(1))
   nRecu(5,5,12,70,"Cambio de Nº de Solicitud")
   @ 8,6 Say "Nº Solic:" Get xsol  Picture "9999999999" valid xsol==-1 .or. (xsol>0 .and. sol_tarj->(dbSeek(str(xSol,10),.f.)) .and. verCliST())
   @ 9,6 Say "Titular.:" Get xtitu Picture "99999999" when xsol==-1 valid {|| xxx:= ayuCli(@xtitu),if(mae_cli->codigo==xTitu,Say(mae_cli->nombre,8,42),nil),if(xxx,VerMensajes(xTitu),nil),xxx .and. sol_tarj->(cmpreturn(xtitu,,3,.f.)) .and. sol_tarj->nsolic==-1 }
   @10,6 Say "Nuevo Nº:" Get xnsol Picture "9999999999" valid xnsol>0 .and. xnsol<>xsol .and. !sol_tarj->(dbSeek(str(xnSol,10),.f.))
   read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma cambio de Nº de Solicitud",{"Si","No"})==1
      if xsol<>-1
         if !Autorizado("EXRTASUP")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Return
         endif
      endif
      if xsol==-1
         sol_Tarj->(dbSetOrder(3))
         sol_tarj->(dbSeek(xtitu,.f.))
         if tarjetas->(cmpreturn(sol_tarj->titular,,1,.f.))
            tarjetas->(nrlock())
            tarjetas->nrosol:= xnsol
         endif
         While sol_tarj->(!eof() .and. titular==xtitu)
            sol_tarj->(nrlock())
            sol_Tarj->nsolic:= xnsol
            sol_Tarj->(dbSkip())
            work()
         enddo
      else
         sol_Tarj->(dbSetOrder(1))
         sol_tarj->(dbSeek(str(xSol,10),.f.))
         xtituaux:= sol_tarj->titular
         xdnierror:= ""
         if tarjetas->(cmpreturn(sol_tarj->titular,,1,.f.))
            tarjetas->(nrlock())
            tarjetas->nrosol:= xnsol
         endif
         While sol_tarj->(dbSeek(str(xSol,10),.f.))
            if sol_tarj->titular==xtituaux
               sol_tarj->(nrlock())
               sol_Tarj->nsolic:= xnsol
            else
               if !str(sol_tarj->titular)$xdnierror
                  xdnierror+= str(sol_tarj->titular)+"-"
               endif
            endif
            work()
         enddo
         if !empty(xdnierror)
            Error("Atencion error en cliente(s)",xdnierror)
         endif
	 xtitu:= xtituaux
      endif
      dbunlockall()
      dbCommitAll()
      if confirm("imprime anexo?",{"Si","No"})==1
         TAnexoDatosPers(.t.,xtitu,0,xnsol)
      endif           
   endif
   exit
enddo
Return


Function verCliST()
mae_cli->(cmpreturn(sol_tarj->titular,,1,.f.))
@ 8,32 Say sol_tarj->titular Picture "99999999"
@ 8,42 Say mae_cli->nombre
return .t.

Procedure receplast()
Local aDatos:= {}
if !n_Login()
   Return
endif

aStru:= {}
aAdd(aStru,{"NORDEN"     ,"N",10,0})
aAdd(aStru,{"NSOLIC"     ,"N",10,0})
aAdd(aStru,{"TITULAR"    ,"N", 8,0})
aAdd(aStru,{"ADICIONAL"  ,"N", 8,0})
aAdd(aStru,{"NOMBRE"     ,"C",28,0})
aAdd(aStru,{"NTARJ"      ,"C",19,0})
aAdd(aStru,{"VENC"       ,"D", 8,0})
aAdd(aStru,{"WAV"        ,"C", 1,0})
aAdd(aStru,{"PLASTICO"   ,"N", 7,0})
aAdd(aStru,{"CARGADA"    ,"C", 1,0})
aAdd(aStru,{"RECIBIDA"   ,"C", 1,0})


aAdd(aDatos,{"NTARJ"               ,"V","NTARJ"               ,"@!"                 ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"VENC"                ,"V","VENC"                ,""                   ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","NOMBRE"              ,"@!"                 ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"OK"                  ,"M","RECIBIDA"            ,"@!"                 ,"WAV=='S' .AND. CARGADA=='N'","RECIBIDA$'SN'"  ,Nil   })
aAdd(aDatos,{"WAV"                 ,"V","WAV"                 ,"@!"                 ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"CARG."               ,"V","CARGADA"             ,"@!"                 ,".F.",".T."  ,Nil   })

xnp:= 0
while .t.
    nrecu(5,5,10,70)
    @ 6,6 Say "Numero de Proceso:" Get xnp Picture "99999999" valid xnp>0
    read
    if lastkey()==27
       exit
    endif
    
    tmpdbf:= getnomdbfaux("RP",".DBF")
    dbCreate(tmpdbf,astru)
    nuse(tmpdbf,{},.f.,.t.,,"TEMPO")
    tmpntx:= getnomdbfaux("RP",".NTX")
    select tempo
    index on norden to (tmpntx)
    
    Sol_tarj->(dbSetOrder(2))
    Sol_Tarj->(cmpReturn(str(xnp,10),,2,.t.))
    while sol_tarj->(!Eof() .and. nproceso==xnp)
	if sol_tarj->codint==1 .or. sol_tarj->codint==10
	    
    	    tempo->(ndbappend())
	    tempo->nsolic:= sol_tarj->nsolic
	    tempo->titular:= sol_tarj->titular
	    tempo->ntarj:= sol_tarj->ntarj
	    tempo->adicional:= sol_tarj->adicional
	    tempo->venc:= sol_tarj->venc
            if sol_tarj->adicional<>0 .and. sol_tarj->adicional<>sol_tarj->titular
  	       tempo->adicional:= sol_tarj->adicional
               tempo->wav:= if(tienewav(sol_tarj->adicional),"S","N")
	       xdni:= sol_tarj->adicional
            else
	       tempo->adicional:= 0
               tempo->wav:= if(tienewav(sol_tarj->titular),"S","N")
	       xdni:= sol_tarj->titular
            endif
	    plastico->(dbsetorder(2)) //str(titular)+dtos(fecha) donde titular es el 
	                                                        //dni del titular o del adicional
        								
            plastico->(dbseek(str(xdni,8),.f.))
	    while plastico->(!eof() .and. titular==xdni)
		if plastico->nproceso==xnp .and. plastico->norden<>0 .and. val(substr(plastico->tarjeta,7,8))==sol_tarj->titular .and. substr(plastico->tarjeta,1,2)$"^10^25^"
                   tempo->plastico:= plastico->(recno())		
		   tempo->nombre:= plastico->nombre
		   tempo->norden:= plastico->norden
		endif
		plastico->(dbskip())
	    enddo
	    //verificar que no se recibio
	    xrn:= sol_tarj->(recno())
            if Sol_Tarj->(cmpReturn(str(tempo->nsolic)+tempo->ntarj+dtos(tempo->venc)+str(3,2),,1,.f.))
	       tempo->cargada:= "S"
	    else
	       tempo->cargada:= "N"
	    endif
	    sol_tarj->(dbgoto(xrn))
	endif
	sol_tarj->(dbskip())
    enddo
    
    tempo->(dbgotop())
    tempo->(abmTabla(12,,,,aDatos,2,{|| .f.},,{|| .f.},,))

    if confirm("Confirma recepcion",{"Si","No"})==1
       tempo->(dbgotop())
       while tempo->(!eof())    
            if tempo->recibida=="S"
               sol_tarj->(ndbAppend())
               sol_tarj->nsolic:= tempo->nsolic
               sol_tarj->titular:= tempo->titular
               sol_tarj->adicional:= tempo->adicional
               sol_tarj->fecha:= myDate()
               sol_tarj->codint:= 3
               sol_tarj->ntarj:= tempo->ntarj
               sol_tarj->venc:= lstday(tempo->venc)
               sol_tarj->userid:= n_userid()
   	    endif
	    tempo->(dbskip())	 
       enddo
    endif  
   
    tempo->(nuse())
    ferase(tmpdbf)
    ferase(tmpntx)
enddo    
    


Return



Function GestionTarjeta()
local scr:= saveScreen(),xsen

if !n_Login()
   Return
endif
While .t.

   aTarjetas:= {}
   iTarj:= {}
   xvenc:= "  /    "
   xvencnue:= "  /    "
   xSolic:= 0
   xAdicional:= 0
   nRecu(5,5,20,70)
   @ 6,6 Say "Nº Solicitud:" Get xSolic Picture "9999999999" valid xsolic>=-1
   Read
   if lastkey()==27
      exit
   endif
   if sol_anu->(cmpreturn(xsolic,,1,.f.))
      Error("Solicitud ya anulada",sol_anu->obs)
      Loop
   endif
   xadicional:= 0
   xcodint:= 0
   sol_Tarj->(dbSetOrder(1))
   if xsolic==-1
      xsolic:= 0
      xtitular:= 0
      @ 7,6 Say "Titular:" Color nGetColor(6) Get xtitular    Picture "99999999"   valid AyuCli(@xtitular) .or. !mae_cli->(cmpreturn(xtitular,,1,.f.))
   else
      if xsolic<>0 .and. sol_tarj->(dbSeek(str(xSolic,10),.f.))
         xtitular:= sol_tarj->titular
         if mae_cli->(cmpreturn(xtitular,,1,.f.))
            @ 7,6 Say "Titular:" Get xtitular Picture "99999999" when .f.
            @ 7,32 Say mae_cli->nombre
         else
            @ 7,6 Say "Titular:" Color nGetColor(6) Get xtitular    Picture "99999999"   valid {|| xxx:= ayuCliCarga(@xtitular,"TITULAR",7,32,.t.),EMPRE:= mae_cli->EmpreCod,xxx .and. verfirma(xtitular)}
         endif
      else
         xtitular:= 0
         @ 7,6 Say "Titular:" Color nGetColor(6) Get xtitular    Picture "99999999"   valid {|| xxx:= ayuCliCarga(@xtitular,"TITULAR",7,32,.t.),EMPRE:= mae_cli->EmpreCod,xxx .and. verfirma(xtitular)}
      endif
   endif
   Read
   if lastkey()==27
      Loop
   endif
   xCambiar:= .f.
   tarjetas->(dbsetorder(2))
   tarjetas->(dbSeek(xtitular,.f.))
   while tarjetas->(!Eof() .and. titular==xtitular)
      aAdd(aTarjetas,left(tarjetas->ntarj,17)+"  ")
      aAdd(itarj,tarjetas->(recno()))
      tarjetas->(dbSkip())
   enddo
   tarjetas->(dbsetorder(1))
   if xsolic==0
      sol_tarj->(dbSetOrder(3))
      if sol_tarj->(dbSeek(xtitular,.f.))
         xsolic:= sol_tarj->nsolic
      else
         //buscar en archivo de tarjetas
         xsolic:= val(tarjetas->(cmpreturn(xtitular,{|| nrosol },1,.f.)))
         if xsolic==0
            error("no se encuentra un numero","de solicitud para este cliente")
            loop
         endif
      endif
      if xSolic<0
         xCambiar:= .t.
      endif
      @ 6,6 Say "Nº Solicitud:" Get xSolic Picture "9999999999" when xSolic<0 valid (xSolic>0 .and. if(sol_tarj->(cmpreturn(str(xSolic,10),,1,.f.)),sol_tarj->titular==xtitular,.t.)) .or. xsolic==-1
   else
      //controlar que el titular no tenga otro numero de solicitud
      //y si es -1 automaticamente tomar el cambio
      sol_tarj->(dbSetOrder(3))
      if sol_tarj->(dbSeek(xtitular,.f.))
         xsen:= .f.
         while sol_tarj->(!Eof() .and. titular==xtitular)
            if sol_tarj->nsolic<0
               xcambiar:= .t.
            else
               if sol_Tarj->nsolic<>xsolic
                  if !sol_anu->(cmpreturn(sol_Tarj->nsolic,,1,.f.))
                     Error("El Cliente ya tiene solicitud","Nº "+str(sol_Tarj->nsolic))
                     xsen:= .t.
                     exit
                  endif
               endif
            endif
            sol_tarj->(dbskip())
         enddo
         if xsen
            Loop
         endif
      endif
   endif
   //aca fallecido
   if defunc->(dbseek(mae_cli->codigo,.f.))
      Error("Cliente Fallecido","Verifique")
   endif
   xobs:= space(60)
   mae_cli->(nrlock())
   if xcambiar
      if confirm("Solo cambiar el numero?",{"Si","No"})<>1
         xcodint:= ayuCodTarj()
      else
         xcodint:= 0
      endif	 
   else
      xcodint:= ayuCodTarj()
   endif
   do case
   case xcodint==1
      //solicitud de tarjeta
      //busco si es una persona que viene por el mercado SUD
      //sobres->(dbSetOrder(1)) //STR(DNI)+STR(CODSOB)+DTOS(FECHA)
      //if sobres->(dbSeek(str(xtitular,8)+str(77,3),.f.))
      //   xtarjeta:= "25-00-"+strtran(str(xtitular,8)," ","0")+"-01"
      //else
         xtarjeta:= "10-00-"+strtran(str(xtitular,8)," ","0")+"-01"
      //endif
      xvenc:= "  /    "
      xvenc:= strtran(str(month(myDate()),2)+"/"+str(year(myDate())+2,4)," ","0")
      //verificar que no se haya pedido antes.
      xerror:= .f.
      sol_tarj->(dbSetOrder(3))
      if sol_tarj->(dbSeek(xtitular,.f.))
         while sol_tarj->(!Eof() .and. titular==xtitular)
            if alltrim(sol_tarj->ntarj)==xtarjeta .and. sol_tarj->codint==1 .and. sol_Tarj->nsolic==xsolic
               //tarjeta ya pedida
               xerror:= .t.
               Exit
            endif
            sol_tarj->(dbskip())
         enddo
      endif
      sol_tarj->(dbSetorder(1))
      if xerror
         Error("Tarjeta ya pedida","Verifique")
         Loop
      endif
      if en_ajt(xtitular)
         Error("Tarjeta en legales","Verifique")
         Loop
      endif
      /*
      if left(xTarjeta,2)=="25"
         Error("Tarjeta Por Mercado SUD")
      endif
      */
      //fin de verificar.
      @ 9,6 Say "TARJETA:" get xtarjeta when .f.
      @10,6 Say "VENCIM.:" get xvenc Picture "99/9999" when .f.
   case xcodint==2
      //automatica
   case xcodint==3
      //recepcion de plastico de borettini
      //validar contra los plasticos pedidos
      aPlasti:= {}
      pInfo:= {}
      select plastico
      set filter to norden<>0 .and. val(substr(tarjeta,7,8))==xtitular .and. substr(tarjeta,1,2)$"^10^25^"
      dbGoTop()
      while plastico->(!Eof())
         xpos:= aScan(aPlasti,plastico->(tarjeta+" "+strtran(str(month(vto),2)+"/"+str(year(vto),4)," ","0")))
         if xpos==0
            aAdd(aPlasti,plastico->(tarjeta+" "+strtran(str(month(vto),2)+"/"+str(year(vto),4)," ","0")))
            aAdd(pInfo,plastico->(recno()))
         else
            pInfo[xpos]:= plastico->(recno())
         endif
         plastico->(dbSkip())
      enddo
      set filter to
      tselec:= confirm("TARJETA",aPlasti,9,50,"M")
      if tselec==0
         clear gets
         loop
      endif
      xtarjeta:= strtran(left(aPlasti[tSelec],17)," ","-")
      xvenc:= right(aPlasti[tSelec],7)
      plastico->(dbgoto(pInfo[tselec]))
      if xtitular<>plastico->titular
         xadicional:= plastico->titular
      else
         xadicional:= 0
      endif
      //verificar que no se haya pedido antes.
      xfecultped:= ctod('')
      xFecultrec:= ctod('')
      xcantped:= 0
      xcantrec:= 0
      xerror:= .f.
      sol_tarj->(dbSetOrder(3))
      if sol_tarj->(dbSeek(xtitular,.f.))
         while sol_tarj->(!Eof() .and. titular==xtitular)
            if alltrim(sol_tarj->ntarj)==alltrim(xtarjeta) .and. lstday(sol_tarj->venc)==lstday(ctod("01/"+xvenc)) .and. sol_Tarj->nsolic==xsolic
               if sol_tarj->codint==2
                  //pedido a boretini
                  xcantped++
                  if xFecultped < sol_tarj->fecha
                     xFecultped:= sol_tarj->fecha
                  endif
               endif
               if sol_tarj->codint==3
                  //recepcion de boretini
                  xcantrec++
                  if xFecultrec < sol_tarj->fecha
                     xFecultrec:= sol_tarj->fecha
                  endif
               endif
            endif
            sol_tarj->(dbskip())
         enddo
         if xcantped==0
            xerror:= .t.
         else
            if xcantped<=xcantrec
               xerror:= .t.
            endif
         endif
      else
         xerror:= .t.
      endif
      sol_tarj->(dbSetorder(1))
      if !xerror
         //ver si esta grabado el archivo de sonidos
         if xadicional<>0
            xerror:= !tienewav(xadicional)
         else
            xerror:= !tienewav(xtitular)
         endif
         if xerror
            Error("No tiene el archivo de sonidos grabado")
            Loop
         endif
      endif
      if xerror
         Error("La recepcion del Plastico ya esta registrada","Verifique")
         Loop
      endif
      @ 9,6 Say "TARJETA:" get xtarjeta when .f.
      @10,6 Say "VENCIM.:" get xvenc when .f.

   case xcodint==4
      //envio a domicilio
      aPlasti:= {}
      pInfo:= {}
      select plastico
      set filter to norden<>0 .and. val(substr(tarjeta,7,8))==xtitular .and. substr(tarjeta,1,2)$"^10^25^"
      dbGoTop()
      while plastico->(!Eof())
         aAdd(aPlasti,plastico->(tarjeta+" "+strtran(str(month(vto),2)+"/"+str(year(vto),4)," ","0")))
         aAdd(pInfo,plastico->(recno()))
         plastico->(dbSkip())
      enddo
      set filter to
      tselec:= confirm("TARJETA",aPlasti,9,50,"M")
      if tselec==0
         clear gets
         loop
      endif
      xtarjeta:= strtran(left(aPlasti[tSelec],17)," ","-")
      xvenc:= right(aPlasti[tSelec],7)
      plastico->(dbgoto(pInfo[tselec]))
      if xtitular<>plastico->titular
         xadicional:= plastico->titular
      else
         xadicional:= 0
      endif
      //verificar que no se haya pedido antes.
      xerror:= .f.
      sol_tarj->(dbSetOrder(3))
      if sol_tarj->(dbSeek(xtitular,.f.))
         while sol_tarj->(!Eof() .and. titular==xtitular)
            if alltrim(sol_tarj->ntarj)==alltrim(xtarjeta) .and. lstday(sol_tarj->venc)==lstday(ctod("01/"+xvenc)) .and. sol_tarj->codint==4 .and. sol_tarj->fecha==myDate() .and. sol_Tarj->nsolic==xsolic
               //envio por correo ya reg.
               xerror:= .t.
               Exit
            endif
            sol_tarj->(dbskip())
         enddo
      endif
      sol_tarj->(dbSetorder(1))
      if xerror
         Error("El envio a domicilio ya esta registrado","Verifique")
         Loop
      endif
      @ 9,6 Say "TARJETA:" get xtarjeta when .f.
      @10,6 Say "VENCIM.:" get xvenc when .f.
   case xcodint==5

         //recepcion de envio por correo
         aPlasti:= {}
         pInfo:= {}
         select plastico
         set filter to norden<>0 .and. val(substr(tarjeta,7,8))==xtitular .and. substr(tarjeta,1,2)$"^10^25^"
         dbGoTop()
         while plastico->(!Eof())
            aAdd(aPlasti,plastico->(tarjeta+" "+strtran(str(month(vto),2)+"/"+str(year(vto),4)," ","0")))
            aAdd(pInfo,plastico->(recno()))
            plastico->(dbSkip())
         enddo
         set filter to
         tselec:= confirm("TARJETA",aPlasti,9,50,"M")
         if tselec==0
            clear gets
            loop
         endif
         xtarjeta:= strtran(left(aPlasti[tSelec],17)," ","-")
         xvenc:= right(aPlasti[tSelec],7)
         plastico->(dbgoto(pInfo[tselec]))
         if xtitular<>plastico->titular
            xadicional:= plastico->titular
         else
            xadicional:= 0
         endif
         xrn:= 0
         xesdelista:= .f.
         ultcod:= 0
         sol_tarj->(dbSetOrder(1))
         if sol_tarj->(dbSeek(str(xsolic,10),.f.))
            while sol_tarj->(!Eof() .and. nsolic==xsolic)
               if left(xtarjeta+"  ",19)==sol_tarj->ntarj .and. lstday(ctod("01/"+xvenc))==lstday(sol_tarj->venc) .and. sol_tarj->(recno())>xrn
                  ultcod:= sol_tarj->codint
                  if ultcod==1 .and. sol_tarj->userid=="POR LIST"
                     xesdelista:= .t.
                  endif
                  xrn:= sol_tarj->(recno())
               endif
               sol_tarj->(dbskip())
            enddo
         endif
         if str(ultcod,1)$"^3^6^1^2^"
            Error("El plastico esta en poder de Facil")
            Loop
         else
            //verificar que no se haya pedido antes.
            xerror:= .f.
            sol_tarj->(dbSetOrder(3))
            if sol_tarj->(dbSeek(xtitular,.f.))
               while sol_tarj->(!Eof() .and. titular==xtitular)
                  if alltrim(sol_tarj->ntarj)==alltrim(xtarjeta) .and. lstday(sol_tarj->venc)==lstday(ctod("01/"+xvenc)) .and. sol_tarj->codint==5 .and. sol_tarj->fecha==myDate() .and. sol_Tarj->nsolic==xsolic
                     //recepcion del envio por correo ya reg.
                     xerror:= .t.
                     Exit
                  endif
                  sol_tarj->(dbskip())
               enddo
            endif
            sol_tarj->(dbSetorder(1))
            if xerror
               Error("La recepcion del envio por correo ya registrada","Verifique")
               Loop
            endif
            @ 9,6 Say "TARJETA:" get xtarjeta when .f.
            @10,6 Say "VENCIM.:" get xvenc when .f.
         endif
   case xcodint==6
      //envio por correo devuelto
      aPlasti:= {}
      pInfo:= {}
      select plastico
      set filter to norden<>0 .and. val(substr(tarjeta,7,8))==xtitular .and. substr(tarjeta,1,2)$"^10^25^"
      dbGoTop()
      while plastico->(!Eof())
         aAdd(aPlasti,plastico->(tarjeta+" "+strtran(str(month(vto),2)+"/"+str(year(vto),4)," ","0")))
         aAdd(pInfo,plastico->(recno()))
         plastico->(dbSkip())
      enddo
      set filter to
      tselec:= confirm("TARJETA",aPlasti,9,50,"M")
      if tselec==0
         clear gets
         loop
      endif
      xtarjeta:= strtran(left(aPlasti[tSelec],17)," ","-")
      xvenc:= right(aPlasti[tSelec],7)
      plastico->(dbgoto(pInfo[tselec]))
      if xtitular<>plastico->titular
         xadicional:= plastico->titular
      else
         xadicional:= 0
      endif
      //verificar que no se haya pedido antes.
      xerror:= .f.
      sol_tarj->(dbSetOrder(3))
      if sol_tarj->(dbSeek(xtitular,.f.))
         while sol_tarj->(!Eof() .and. titular==xtitular)
            if alltrim(sol_tarj->ntarj)==alltrim(xtarjeta) .and. lstday(sol_tarj->venc)==lstday(ctod("01/"+xvenc)) .and. sol_tarj->codint==6 .and. sol_tarj->fecha==myDate() .and. sol_Tarj->nsolic==xsolic
               //devolucion de carta ya reg.
               xerror:= .t.
               Exit
            endif
            sol_tarj->(dbskip())
         enddo
      endif
      sol_tarj->(dbSetorder(1))
      if xerror
         Error("Devolucion de carta ya registrada","Verifique")
         Loop
      endif
      @ 9,6 Say "TARJETA:" get xtarjeta when .f.
      @10,6 Say "VENCIM.:" get xvenc when .f.
      @11,6 Say "OBS.:" get xobs Picture "@!"
   case xcodint==7
      //automatica o bien una reactivacion del plastico
      aPlasti:= {}
      pInfo:= {}
      select plastico
      set filter to norden<>0 .and. val(substr(tarjeta,7,8))==xtitular .and. substr(tarjeta,1,2)$"^10^25^" .and. status=="N"
      dbGoTop()
      while plastico->(!Eof())
         aAdd(aPlasti,plastico->(tarjeta+" "+strtran(str(month(vto),2)+"/"+str(year(vto),4)," ","0")))
         aAdd(pInfo,plastico->(recno()))
         plastico->(dbSkip())
      enddo
      set filter to
      if len(aPlasti)==0
         Error("No hay registro en archivo de plasticos")
         clear gets
         loop
      endif
      tselec:= confirm("TARJETA",aPlasti,9,50,"M")
      if tselec==0
         clear gets
         loop
      endif
      xtarjeta:= strtran(left(aPlasti[tSelec],17)," ","-")
      xvenc:= right(aPlasti[tSelec],7)
      plastico->(dbgoto(pInfo[tselec]))
      xopsel:= plastico->(tarjeta+" "+strtran(str(month(vto),2)+"/"+str(year(vto),4)," ","0"))
      if xtitular<>plastico->titular
         xadicional:= plastico->titular
      else
         xadicional:= 0
      endif
      //verificar que no se haya pedido antes.
      xcant:= 0
      sol_tarj->(dbSetOrder(3))
      if sol_tarj->(dbSeek(xtitular,.f.))
         while sol_tarj->(!Eof() .and. titular==xtitular)
            if alltrim(sol_tarj->ntarj)==alltrim(xtarjeta) .and. lstday(sol_tarj->venc)==lstday(ctod("01/"+xvenc)) .and. sol_tarj->codint==7 .and. sol_Tarj->nsolic==xsolic
               //activacion ya reg.
               xcant++
            endif
            sol_tarj->(dbskip())
         enddo
      endif
      sol_tarj->(dbSetorder(1))
      xcant2:= 0
      aEval(aPlasti,{|x| xcant2+= if(x==xopsel,1,0)})
      if xcant>=xcant2
         Error("activacion ya registrada","Verifique")
         Loop
      endif
      @ 9,6 Say "TARJETA:" get xtarjeta when .f.
      @10,6 Say "VENCIM.:" get xvenc when .f.
   case xcodint==8
      //extravio
      if len(aTarjetas)==0
         Error("Cliente sin tarjetas activadas")
         Loop
      endif
      tselec:= confirm("TARJETA",aTarjetas,9,50,"M")
      if tselec==0
         clear gets
         loop
      endif
      xtarjeta:= aTarjetas[tSelec]
      tarjetas->(dbGoto(iTarj[tSelec]))
      xvenc:= strtran(str(month(tarjetas->venc),2)+"/"+str(year(tarjetas->venc),4)," ","0")
      xvencnue:= strtran(str(month(tarjetas->venc),2)+"/"+str(year(tarjetas->venc),4)," ","0")
      xadicional:= 0
      if tarjetas->dni<>tarjetas->titular
         xadicional:= tarjetas->dni
      endif

      //verificar que no se haya pedido antes.
      xerror:= .f.
      sol_tarj->(dbSetOrder(3))
      if sol_tarj->(dbSeek(tarjetas->titular,.f.))
         while sol_tarj->(!Eof() .and. titular==tarjetas->titular)
            if alltrim(sol_tarj->ntarj)==alltrim(left(tarjetas->ntarj,17)+"  ") .and. lstday(sol_tarj->venc)==lstday(ctod("01/"+xvenc)) .and. sol_tarj->codint==8 .and. sol_Tarj->nsolic==xsolic
               //extravio ya pedido
               xerror:= .t.
               Exit
            endif
            sol_tarj->(dbskip())
         enddo
      endif
      sol_tarj->(dbSetorder(1))
      if xerror
         Error("Extravio de Tarjeta ya registrado","Verifique")
         Loop
      endif

      @ 9,6 Say "TARJETA:" get xtarjeta when .f.
      @10,6 Say "VENCIM.:" get xvenc when .f.
      if len(iTarj)==1
         xvencnue:= strtran(str(month(myDate()),2)+"/"+str(year(myDate())+2,4)," ","0")
      else
         if tarjetas->dni==tarjetas->titular
            if tarjetas->venc<=myDate()+180
               xvencnue:= strtran(str(month(myDate()),2)+"/"+str(year(myDate())+2,4)," ","0")
            endif
         endif
      endif
   case xcodint==9
      //renovacion genera automaticamente una solicitud con vencim.
      if en_ajt(xtitular)
         Error("Tarjeta en legales","Verifique")
         Loop
      endif
      lastvtotit:= ctod("")
      aDni:= {}
      aPlasti:= {}
      pInfo:= {}
      select plastico
      set filter to norden<>0 .and. val(substr(tarjeta,7,8))==xtitular .and. substr(tarjeta,1,2)$"^10^25^" // .and. status=="A"
      dbGoTop()
      while plastico->(!Eof())
         __pos:= aScan(aDni,{|x| x==plastico->titular})
         if __pos==0
            aAdd(aDni,plastico->titular)
            aAdd(aPlasti,plastico->(tarjeta+" "+strtran(str(month(vto),2)+"/"+str(year(vto),4)," ","0"))+" ")
            aAdd(pInfo,plastico->(recno()))
         else
            aPlasti[__pos]:= plastico->(tarjeta+" "+strtran(str(month(vto),2)+"/"+str(year(vto),4)," ","0"))+" "
            pInfo[__pos]:= plastico->(recno())
         endif
         if plastico->titular==val(substr(plastico->tarjeta,7,8))
	    if plastico->vto>lastvtotit
		lastvtotit:= lstday(plastico->vto)
	    endif
	 endif
         plastico->(dbSkip())
      enddo
      set filter to
      if len(aPlasti)==0
         Error("No hay registro en archivo de plasticos")
         clear gets
         Loop
      endif
      aR:= nPickLst(aPlasti,7,50)
      if len(aR)==0
         clear gets
         Loop
      endif
      aRenov:= {}
      For x:= 1 to len(aR)
         tSelec:= aR[x]
         xtarjeta:= strtran(left(aPlasti[tSelec],17)," ","-")
         xvenc:= right(aPlasti[tSelec],7)
         plastico->(dbgoto(pInfo[tselec]))
         if xtitular==plastico->titular
            auxdni:= xtitular
         else
            auxdni:= plastico->titular
         endif
         aAdd(aRenov,{auxdni,xtarjeta,xvenc,pInfo[tselec]})
      EndFor
   case xcodint==10
      //adicional de tarjeta solicitud
      if en_ajt(xtitular)
         Error("Tarjeta en legales","Verifique")
         Loop
      endif
      xadi:= 1
      for it:= 1 to len(aTarjetas)
         if val(right(alltrim(atarjetas[it]),2))==1
            tarjetas->(dbGoto(iTarj[it]))
            //titular
            xvenc:= strtran(str(month(tarjetas->venc),2)+"/"+str(year(tarjetas->venc),4)," ","0")
         endif
         if val(right(alltrim(atarjetas[it]),2))>xadi
            xadi:= val(right(alltrim(atarjetas[it]),2))
         endif
      endfor
      //es una solicitud nueva
      //buscar el vencimiento en el archivo de solicitudes
      aDNIAdic:= {}
      sol_tarj->(dbSetOrder(3))
      if sol_tarj->(dbSeek(xtitular,.f.))
         while sol_tarj->(!Eof() .and. titular==xtitular)
            if sol_Tarj->nsolic==xsolic
               if sol_tarj->venc>lstday(ctod("01/"+xvenc))
                  xvenc:= strtran(str(month(sol_tarj->venc),2)+"/"+str(year(sol_tarj->venc),4)," ","0")
               endif
               if val(right(alltrim(sol_tarj->ntarj),2))>xadi
                  xadi:= val(right(alltrim(sol_tarj->ntarj),2))
               endif
               if sol_tarj->adicional<>0
                  aAdd(aDNIAdic,sol_tarj->adicional)
               endif
            endif
            sol_tarj->(dbSkip())
         enddo
      endif
      xadi++
      xadicional:= 0
      //sobres->(dbSetOrder(1)) //STR(DNI)+STR(CODSOB)+DTOS(FECHA)
      //if sobres->(dbSeek(str(xtitular,8)+str(77,3),.f.))
      //   xtarjeta:= "25-00-"+strtran(str(xtitular,8)," ","0")+"-"+strtran(str(xadi,2)," ","0")
      //else
         xtarjeta:= "10-00-"+strtran(str(xtitular,8)," ","0")+"-"+strtran(str(xadi,2)," ","0")
      //endif
      @ 9,6 Say "ADIC...:" Color nGetColor(6) Get xadicional  Picture "99999999"   valid {|| xxx:= ayuCliCarga(@xadicional,"ADICIONAL",7,32),xxx:= xxx .and. aScan(aDNIAdic,xadicional)==0,xxx .and. verfirma(xadicional)}
      @10,6 Say "TARJETA:" get xtarjeta Picture "99-99-99999999-99" when .f.
      @11,6 Say "VENCIM.:" get xvenc Picture "99/9999" when empty(xvenc) .or. xvenc=="  /    "
   case xcodint==11
      if !Autorizado("EXTRASUP")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         Loop
      endif
      //destruccion
      aPlasti:= {}
      pInfo:= {}
      select plastico
      set filter to norden<>0 .and. val(substr(tarjeta,7,8))==xtitular .and. substr(tarjeta,1,2)$"^10^25^"
      dbGoTop()
      while plastico->(!Eof())
         aAdd(aPlasti,plastico->(tarjeta+" "+strtran(str(month(vto),2)+"/"+str(year(vto),4)," ","0")))
         aAdd(pInfo,plastico->(recno()))
         plastico->(dbSkip())
      enddo
      set filter to
      if empty(aPlasti)
         Error("PLASTICO NO EXISTE")
         clear gets
         loop
      endif
      tselec:= confirm("TARJETA",aPlasti,9,50,"M")
      if tselec==0
         clear gets
         loop
      endif
      xtarjeta:= strtran(left(aPlasti[tSelec],17)," ","-")
      xvenc:= right(aPlasti[tSelec],7)
      plastico->(dbgoto(pInfo[tselec]))
      if xtitular<>plastico->titular
         xadicional:= plastico->titular
      else
         xadicional:= 0
      endif
      //verificar que no se haya pedido antes.
      xerror:= .f.
      sol_tarj->(dbSetOrder(3))
      if sol_tarj->(dbSeek(xtitular,.f.))
         while sol_tarj->(!Eof() .and. titular==xtitular)
            if alltrim(sol_tarj->ntarj)==alltrim(xtarjeta) .and. lstday(sol_tarj->venc)==lstday(ctod("01/"+xvenc)) .and. sol_tarj->codint==11 .and. sol_tarj->fecha==myDate() .and. sol_Tarj->nsolic==xsolic
               //envio por correo ya reg.
               xerror:= .t.
               Exit
            endif
            sol_tarj->(dbskip())
         enddo
      endif
      sol_tarj->(dbSetorder(1))
      if xerror
         Error("La Destruccion del plastico ya esta registrada","Verifique")
         Loop
      endif
      @ 9,6 Say "TARJETA:" get xtarjeta when .f.
      @10,6 Say "VENCIM.:" get xvenc when .f.
      @11,6 Say "OBS.:" get xobs Picture "@!"
      //clear  gets
   endcase
   if xcodint>0 .and. xcodint<>9
      read
      if lastkey()==27
         Loop
      endif
   endif
   if sol_anu->(cmpreturn(xsolic,,1,.f.))
      Error("Solicitud ya anulada",sol_anu->obs)
      Loop
   endif
   if confirm("Confirma operacion",{"Si","No"})==1
      if xCambiar
         //cambiar solicitud -1 por el numero correcto
         sol_tarj->(dbSetOrder(3))
         if sol_tarj->(dbSeek(xtitular,.f.))
            while sol_tarj->(!Eof() .and. titular==xtitular)
               if sol_tarj->nsolic<=0
                  sol_Tarj->(nrlock())
                  sol_tarj->nsolic:= xsolic
                  sol_tarj->(dbunlock())
                  sol_tarj->(dbCommit())
               endif
               sol_tarj->(dbSkip())
            enddo
         endif

      endif
      xvenc:= lstday(ctod("01/"+xvenc))
      if xvencnue=="  /    "
	 xvencnue:= xvenc
      else
         xvencnue:= lstday(ctod("01/"+xvencnue))
      endif
      do case
      case xcodint==1
         //solic tarjeta
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsolic
         sol_tarj->titular:= xtitular
         sol_tarj->fecha:= myDate()
         sol_tarj->codint:= xcodint
         sol_tarj->ntarj:= xtarjeta
         sol_tarj->venc:= lstday(xvenc)
         sol_tarj->userid:= n_userid()
         TAnexoDatosPers(.t.,xtitular,0,xsolic)
      case xcodint==2
         //automatica envio a boretini
      case xcodint==3
         //recepcion de plastico de borettini
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsolic
         sol_tarj->titular:= xtitular
         sol_tarj->adicional:= xadicional
         sol_tarj->fecha:= myDate()
         sol_tarj->codint:= xcodint
         sol_tarj->ntarj:= xtarjeta
         sol_tarj->venc:= lstday(xvenc)
         sol_tarj->userid:= n_userid()

         if confirm("Emite carta de recepcion",{"No","Si"})==2
            //ver si mando carta de recepcion
            //controlar el seven
            xsexo:= ""
            sevdni:= val(rdni(xtitular,@xsexo))
            cantseven:= iSeven(sevdni,xsexo,,.t.)
            xseven := cantseven[1]<0 .or. cantseven[1]+cantseven[2]>0
            xok:= .f.
            if !xseven
               //controlo creditos
               xpago2:= .f.
               xcant:= 0
               mae_Cred->(cmpreturn(xtitular,,1,.f.))
               while mae_Cred->(!eof() .and. CODSOLIC==xtitular)
                  if mae_cred->propio$" S"
                     if PrimCuotAdeu()>2
                        xpago2:= .t.
                     endif
                     xcant++
                  endif
                  mae_cred->(dbSkip())
               enddo
               if xcant==0
                  xok:= .t.
               else
                  if xcant>1
                     xok:= .t.
                  else
                     xok:= xpago2
                  endif
               endif
            else
               xok:= .f.
            endif
            if xok
               mae_cli->(cmpreturn(if(xadicional<>0,xadicional,xtitular),,1,.f.))
               if mae_cli->nomandardo
                  xok:= .f.
               endif
            endif
            //fin
            if xok
               if xadicional<>0
                  CartaRecep(xadicional)
               else
                  CartaRecep(xtitular)
               endif
            else
               CRNoEnt->(ndbAppend())
               CRNoEnt->titular:= xtitular
               CRNoEnt->adicional:= xadicional
               CRNoEnt->fecha:= myDate()
               CRNoEnt->hora:= time()
               Error("Carta de Recepcion no Emitida")
            endif
         else
            CRNoEnt->(ndbAppend())
            CRNoEnt->titular:= xtitular
            CRNoEnt->adicional:= xadicional
            CRNoEnt->fecha:= myDate()
            CRNoEnt->hora:= time()
         endif
      case xcodint==4
         //envio por correo
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsolic
         sol_tarj->titular:= xtitular
         sol_tarj->adicional:= xadicional
         sol_tarj->fecha:= myDate()
         sol_tarj->codint:= xcodint
         sol_tarj->ntarj:= xtarjeta
         sol_tarj->venc:= lstday(xvenc)
         sol_tarj->userid:= n_userid()
      case xcodint==5
         if xadicional<>0
            tarjetas->(dbsetorder(1))
            if !tarjetas->(dbSeek(xtitular,.f.))
               Error("Titular debe ser cargado primero")
            else
               tarjetas->(dbsetorder(1))
               if tarjetas->(dbSeek(xadicional,.f.))
                  ABM_Tarj(.f.,xadicional,xsolic,lstday(xvenc),xtarjeta)
               else
                  Alta_Tarj(xtitular,xadicional,xsolic,lstday(xvenc),xtarjeta)
               endif
            endif
         else
            tarjetas->(dbsetorder(1))
            if tarjetas->(dbSeek(xtitular,.f.))
               ABM_Tarj(.f.,xtitular,xsolic,lstday(xvenc),xtarjeta)
            else
               Alta_Tarj(xtitular,,xsolic,lstday(xvenc),xtarjeta)
    	       if xesdelista
   	          TAnexoDatosPers(.t.,xtitular,0,xsolic)
	       endif     
            endif
         endif
      case xcodint==6
         //envio por correo devuelto
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsolic
         sol_tarj->titular:= xtitular
         sol_tarj->adicional:= xadicional
         sol_tarj->fecha:= myDate()
         sol_tarj->codint:= xcodint
         sol_tarj->ntarj:= xtarjeta
         sol_tarj->venc:= lstday(xvenc)
         sol_tarj->obs := xobs
         sol_tarj->userid:= n_userid()
      case xcodint==7
         //automatica activacion de tarjeta o manual
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsolic
         sol_tarj->titular:= xtitular
         sol_tarj->adicional:= xadicional
         sol_tarj->fecha:= myDate()
         sol_tarj->codint:= xcodint
         sol_tarj->ntarj:= xtarjeta
         sol_tarj->venc:= lstday(xvenc)
         sol_tarj->userid:= n_userid()
         //aca
         plastico->(nrlock())
         plastico->status:= "A"
         plastico->(dbunlock())
         plastico->(dbCommit())
      case xcodint==8
         //extravio
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsolic
         sol_tarj->titular:= xtitular
         sol_tarj->adicional:= xadicional
         sol_tarj->fecha:= myDate()
         sol_tarj->codint:= xcodint
         sol_tarj->ntarj:= xtarjeta
         sol_tarj->venc:= lstday(xvenc)
         sol_tarj->userid:= n_userid()
         boleAutom(4,xtitular,.t.,xtarjeta)
         //la solicitud se renueva con un numero de tarjeta nuevo
         //ej 10-00-dni-01
         //   10-01-dni-01
         xtarjetanue:= left(xtarjeta,3)+strtran(str(val(substr(xtarjeta,4,2))+1,2)," ","0")+substr(xtarjeta,6)
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsolic
         sol_tarj->titular:= xtitular
         sol_tarj->adicional:= xadicional
         sol_tarj->fecha:= myDate()
         if xadicional<>0
            sol_tarj->codint:= 10
         else
            sol_tarj->codint:= 1
         endif
         sol_tarj->ntarj:= xtarjetanue
         sol_tarj->venc:= lstday(xvencnue)
         sol_tarj->userid:= n_userid()

	 //cargar automaticamente un gasto de $30 por reposicion por extravio
	 //en el resumen
         GastosTr->(ndbAppend())
         Replace GastosTr->userid with n_UserId()
         Replace GastosTr->titular with xtitular
         Replace GastosTr->tarjeta with xtarjetanue
         Replace GastosTr->monto with 30
         Replace GastosTr->fecha with myDate()
         Replace GastosTr->codigo with 23
         GastosTr->(ndbunlock())
         GastosTr->(dbCommit())
         cta_Tarj->(ndbAppend())
         replace cta_Tarj->USERID  with "RENxROBO"
         replace cta_Tarj->TITULAR with xtitular
         replace cta_Tarj->DNI     with xadicional
         replace cta_Tarj->NTARJ   with xtarjetanue
         replace cta_Tarj->FECALT  with myDate()
         replace cta_Tarj->FECMOV  with myDate()
         replace cta_Tarj->CODINT  with 8
         replace cta_Tarj->DEBE    with 30
         replace cta_Tarj->HABER   with 0
         imputarj->(ndbappend())
         imputarj->titular := xtitular
         imputarj->ntarj := xtarjetanue
         imputarj->codint:= 8
         imputarj->fecha:= myDate()
         imputarj->venc:= myDate()
         imputarj->gastos:= 30
         cta_Tarj->(ndbunlock())
         cta_Tarj->(dbCommit())
	 //fin de carga de gastos
      case xcodint==9
         //renovacion genera automaticamente una solicitud con vencim.
         //verificar que no se haya pedido antes.
         xerror:= .f.
         actrl:= StUltSol(xtitular)
         if !empty(actrl)
            For jjj:= 1 to len(actrl)
               auxpos:= aScan(aRenov,{|x| alltrim(x[2])==alltrim(actrl[jjj,2])})
               if auxpos>0	       
                  if Str(actrl[jjj,4],2)$"^ 1^ 2^ 3^ 4^ 5^ 6^10^"
                     Error("Error",actrl[jjj,2]+" Vto "+dtoc(actrl[jjj,3]),stcodtar(actrl[jjj,4]))
                     xerror:= .t.
                  endif
	       endif    	  
            EndFor
         endif
         if xerror
            Loop
         endif

         //asi viene el array con los que hay que renovar
         //aAdd(aRenov,{auxdni,xtarjeta,xvenc,pInfo[tselec]})

         wautoriza:= ""
         fautoriza:= ctod("")
         sol_tarj->(dbSetOrder(3))
         if sol_tarj->(dbSeek(xtitular,.f.))
            while sol_tarj->(!Eof() .and. titular==xtitular)
               if sol_Tarj->nsolic==xsolic
                  if sol_tarj->adicional==0 .or. sol_tarj->adicional==sol_tarj->titular
                     auxpos:= aScan(aRenov,{|x| x[1]==sol_tarj->titular})
                  else
                     auxpos:= aScan(aRenov,{|x| x[1]==sol_tarj->adicional})
                  endif
                  if auxpos>0
                     if sol_tarj->codint==9 .and. sol_tarj->fecha>=myDate()-30
                        //renovacion ya pedida
                        xerror:= .t.
                        Exit
                     endif
                     if (sol_tarj->codint==1 .or. sol_tarj->codint==10) .and. !empty(sol_tarj->autoriza)
                        fautoriza:= sol_tarj->fecha
                        wautoriza:= sol_tarj->autoriza
                     endif
                  endif
               endif
               sol_tarj->(dbskip())
            enddo
         endif
         sol_tarj->(dbSetorder(1))
         if xerror
            Error("Renovacion de Tarjeta ya pedida","Verifique")
            Loop
         endif
	 xnoautoriza:= .f.
	 if !empty(fautoriza)
    	    //buscar si la persona a vuelto a entrar en legales luego de la fecha
    	    //fautoriza
    	    if en_ajt(xtitular)
                if caj_tarj->fecha >= fautoriza
        	    xnoautoriza:= .t.
            	endif
    	    endif
    	    if !xnoautoriza
                //buscar creditos en legales
                mae_cred->(dbsetorder(1))
                if mae_cred->(dbseek(xtitular,.f.))
            	    while mae_cred->(!eof() .and. codsolic==xtitular)
                        if mae_cred->propio$" S"
                    	    if en_ajc(mae_cred->codop,mae_cred->nrocred)
                    	        if caj_cred->fecha >= fautoriza
                        	    xnoautoriza:= .t.
                            	    exit
                        	endif
                    	    endif
                    	endif
                    	mae_cred->(dbskip())
            	    enddo
            	endif
    	    endif
    	    if !xnoautoriza
                //buscar creditos en legales
                mae_cred->(dbsetorder(2))
                if mae_cred->(dbseek(xtitular,.f.))
            	    while mae_cred->(!eof() .and. codgara==xtitular)
                        if mae_cred->propio$" S"
                    	    if en_ajc(mae_cred->codop,mae_cred->nrocred)
                    		if caj_cred->fecha >= fautoriza
                            	    xnoautoriza:= .t.
               			    exit
                        	endif
                    	    endif
                    	endif
                    	mae_cred->(dbskip())
            	    enddo
            	endif
            	mae_cred->(dbsetorder(1))
    	    endif
    	endif
        if !empty(fautoriza)
    	    if xnoautoriza
                fautoriza:= ctod("")
                wautoriza:= ""
    	    endif
        endif
	//aca cesar quitar el +1
	if month(mydate())==12
    	   xvencnue:= strtran("01/"+str(year(myDate())+3,4)," ","0")
        else
           xvencnue:= strtran(str(month(myDate())+1,2)+"/"+str(year(myDate())+2,4)," ","0")
	endif

        xvencnue:= lstday(ctod("01/"+xvencnue))
        

        if len(itarj)==0
            //busco la ultima tarjeta pedida y la renuevo
            aAdicional:= {}
            tarj1:= ""
            tarj2:= ""
            venc1:= ctod("")
            venc2:= ctod("")
            sol_tarj->(dbSetOrder(3))
            if sol_tarj->(dbSeek(xtitular,.f.))
               while sol_tarj->(!Eof() .and. titular==xtitular)
                  if sol_Tarj->nsolic==xsolic
                     if sol_tarj->adicional==0 .or. sol_tarj->adicional==sol_tarj->titular
                        auxpos:= aScan(aRenov,{|x| x[1]==sol_tarj->titular})
                     else
                        auxpos:= aScan(aRenov,{|x| x[1]==sol_tarj->adicional})
                     endif
                     if auxpos>0

                        if sol_tarj->codint==1
                           tarj1:= sol_tarj->ntarj
                           venc1:= sol_tarj->venc
                        endif
                        if sol_tarj->codint==10
                           auxpos:= aScan(aAdicional,{|x| x[1]==sol_tarj->adicional})
                           if auxpos==0
                              aAdd(aAdicional,{sol_tarj->adicional,sol_tarj->ntarj,sol_tarj->venc})
                           else
                              aAdicional[auxpos,2]:= sol_tarj->ntarj
                              aAdicional[auxpos,3]:= sol_tarj->venc
                           endif
                        endif
                     endif
                  endif
                  sol_tarj->(dbskip())
               enddo
            endif
            sol_tarj->(dbSetorder(1))
            xerror:= .f.
            if !empty(tarj1)
               if venc1>=myDate()+100
                  Error("Tarjeta:"+tarj1,"Con vencimiento:"+dtoc(venc1))
                  xError:= .t.
               endif
            endif
            if !xerror
               for auxpos:= 1 to len(aAdicional)
                  if lstday(aAdicional[auxpos,3])>=myDate()+100
                     Error("Tarjeta:"+aAdicional[auxpos,2],"Con vencimiento:"+dtoc(lstday(aAdicional[auxpos,3])))
                     xError:= .t.
                  endif
               endfor
            endif
            if xerror
               if !Autorizado("EXTRASUP")
                  Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                  Loop
               endif
               if confirm("Pide renovacion igual",{"No","Si"})<>2
                  Loop
               endif
            endif
            if !empty(tarj1)

               if aScan(aRenov,{|x| x[1]==xtitular})>0

                  newtarj:= GetTarjeta(xtitular,0,"D")

                  sol_tarj->(ndbAppend())
                  sol_tarj->nsolic:= xsolic
                  sol_tarj->titular:= xtitular
                  sol_tarj->fecha:= myDate()
                  sol_tarj->codint:= xcodint
                  sol_tarj->ntarj:= tarj1
                  sol_tarj->venc:= lstday(venc1)
                  sol_tarj->userid:= n_userid()
                  sol_tarj->autoriza:= wautoriza

                  sol_tarj->(ndbAppend())
                  sol_tarj->nsolic:= xsolic
                  sol_tarj->titular:= xtitular
                  sol_tarj->fecha:= myDate()
                  sol_tarj->codint:= 1
                  sol_tarj->ntarj:= newtarj
                  sol_tarj->venc:= lstday(xvencnue)
                  sol_tarj->userid:= n_userid()
                  sol_tarj->autoriza:= wautoriza

		  lastvtotit:= lstday(xvencnue)


               endif
            endif

	    if lstday(xvencnue) > lastvtotit
		xvencnue:= lstday(xvencnue)
	    endif

            for auxpos:= 1 to len(aAdicional)

               if aScan(aRenov,{|x| x[1]==aAdicional[auxpos,1]})>0

                  newtarj:= GetTarjeta(xtitular,aAdicional[auxpos,1],"D")

                  sol_tarj->(ndbAppend())
                  sol_tarj->nsolic:= xsolic
                  sol_tarj->titular:= xtitular
                  sol_tarj->adicional:= aAdicional[auxpos,1]
                  sol_tarj->fecha:= myDate()
                  sol_tarj->codint:= xcodint
                  sol_tarj->ntarj:= aAdicional[auxpos,2]
                  sol_tarj->venc:= lstday(aAdicional[auxpos,3])
                  sol_tarj->userid:= n_userid()
                  sol_tarj->autoriza:= wautoriza

                  sol_tarj->(ndbAppend())
                  sol_tarj->nsolic:= xsolic
                  sol_tarj->titular:= xtitular
                  sol_tarj->adicional:= aAdicional[auxpos,1]
                  sol_tarj->fecha:= myDate()
                  sol_tarj->codint:= 10
                  sol_tarj->ntarj:= newtarj
                  sol_tarj->venc:= lstday(xvencnue)
                  sol_tarj->userid:= n_userid()
                  sol_tarj->autoriza:= wautoriza

               endif

            endfor
         else  ///itarj
            lforzado:= .f.
            tarjetas->(cmpreturn(xtitular,,1,.f.))
            tok:= .f.
            vtotitu:= lstday(tarjetas->venc)
            if aScan(aRenov,{|x| x[1]==xtitular})>0
               if vtotitu <> xvencnue
                  if vtotitu > myDate()+100
                     if !Autorizado("EXTRASUP")
                        Error(n_WhoAmi(),"USUARIO NO AUTORIZADO","TITULAR TIENE OTRO PLASTICO A VENCER")
                        xvencnue:= lstday(vtotitu)

                     else
                        Error("TIENE OTRO PLASTICO A VENCER")
                        if confirm("Pide renovacion igual",{"No","Si"})<>2
            		         xvencnue:= lstday(vtotitu)
            		      else
                           lforzado:= .t.
                           tok:= .t.
                        endif
                     endif
                  else
                     vtotitu:= lstday(xvencnue)
                     tok:= .t.
                  endif
               else
                  tok:= .f.
               endif
            endif
            for it:= 1 to len(itarj)
               xtarjeta:= aTarjetas[it]
               tarjetas->(dbGoto(iTarj[it]))
               xvenc:= lstday(tarjetas->venc)
               if aScan(aRenov,{|x| x[1]==tarjetas->dni})>0
                  if tarjetas->dni==tarjetas->titular
            	      vok:= tok
                     if vok
                        Error("Tarjeta:"+tarjetas->ntarj,"Vto:"+dtoc(xvenc),"Se Renueva con vto:"+dtoc(xvencnue))
            	      else
                        Error("Tarjeta:"+tarjetas->ntarj,"Vto:"+dtoc(xvenc),"No Se Renueva")
            	      endif
            	   else
                     vok:= .f.
            		   if xvenc <> xvencnue
                        if xvenc > myDate()+100
                           vok:= lforzado
                           if vok
                              Error("Tarjeta:"+tarjetas->ntarj,"Vto:"+dtoc(xvenc),"Se Renueva con vto:"+dtoc(xvencnue))
                           else
                              Error("Tarjeta:"+tarjetas->ntarj,"Vto:"+dtoc(xvenc),"No Se Renueva")
            		         endif
                        else
                           Error("Tarjeta:"+tarjetas->ntarj,"Vto:"+dtoc(xvenc),"Se Renueva con vto:"+dtoc(xvencnue))
                           vok:= .t.
                        endif
            		   else
                        Error("Tarjeta:"+tarjetas->ntarj,"Vto:"+dtoc(xvenc),"No Se Renueva")
            		   endif
            	   endif
                  if vok
                     xadicional:= 0
                     if tarjetas->dni<>tarjetas->titular
                        xadicional:= tarjetas->dni
                     endif
                     newtarj:= GetTarjeta(tarjetas->titular,if(tarjetas->dni!=tarjetas->titular,tarjetas->dni,0),"D")
                     sol_tarj->(ndbAppend())
                     sol_tarj->nsolic:= xsolic
                     sol_tarj->titular:= xtitular
                     sol_tarj->adicional:= xadicional
                     sol_tarj->fecha:= myDate()
                     sol_tarj->codint:= xcodint
                     sol_tarj->ntarj:= xtarjeta
                     sol_tarj->venc:= lstday(xvenc)
                     sol_tarj->userid:= n_userid()
              	      sol_tarj->autoriza:= wautoriza
                     sol_tarj->(ndbAppend())
                     sol_tarj->nsolic:= xsolic
                     sol_tarj->titular:= xtitular
                     sol_tarj->adicional:= xadicional
                     sol_tarj->fecha:= myDate()
                     if xadicional<>0
                        sol_tarj->codint:= 10
                     else
                        sol_tarj->codint:= 1
                     endif
                     sol_tarj->ntarj:= newtarj
                     sol_tarj->venc:= lstday(xvencnue)
                     sol_tarj->userid:= n_userid()
              	      sol_tarj->autoriza:= wautoriza
            		endif
               endif
            endfor
         endif

      case xcodint==10

         //adicional de tarjeta
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsolic
         sol_tarj->titular:= xtitular
         sol_tarj->adicional:= xadicional
         sol_tarj->fecha:= myDate()
         sol_tarj->codint:= xcodint
         sol_tarj->ntarj:= xtarjeta
         sol_tarj->venc:= lstday(xvenc)
         sol_tarj->userid:= n_userid()
      case xcodint==11
         //envio por correo
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsolic
         sol_tarj->titular:= xtitular
         sol_tarj->adicional:= xadicional
         sol_tarj->fecha:= myDate()
         sol_tarj->codint:= xcodint
         sol_tarj->ntarj:= xtarjeta
         sol_tarj->venc:= lstday(xvenc)
         sol_tarj->obs := xobs
         sol_tarj->userid:= n_userid()
      endcase
   endif
   dbunlockall()
   dbCommitAll()
EndDo

restore screen from scr
Return

Function stcodtar(x)
rta:={"SOLICITUD DE TARJETA ",;
      "PEDIDO DE IMPRESION  ",;
      "RECEPCION DE PLASTICO",;
      "ENVIO A DOMICILIO    ",;
      "RECEPCION DE ENVIO   ",;
      "ENVIO DEVUELTO       ",;
      "ACTIVACION DE TARJETA",;
      "EXTRAVIO             ",;
      "RENOVACION           ",;
      "SOL.DE TARJ.ADICIONAL",;
      "DESTRUCCION DE PLAST."}
return rta[x]


Function ayuCodTarj()
local rta:= 0
if defunc->(dbseek(mae_cli->codigo,.f.))
   //fallecido
    rta:= confirm("Operacion:",{"DESTRUCCION DE PLASTICO"},5,50,"M")//11
    do case
    case rta==1
	rta:= 11
    endcase
else
    rta:= confirm("Operacion:",{"SOLICITUD DE TARJETA",;    //1
	                        "RECEPCION DE PLASTICO",;   //3
    	                	"ENVIO A DOMICILIO",;       //4
                        	"RECEPCION DE ENVIO",;      //5
                        	"ENVIO DEVUELTO",;          //6
                        	"EXTRAVIO",;                //8
                        	"RENOVACION",;              //9
                        	"ADICIONAL",;               //10
                        	"DESTRUCCION DE PLASTICO",; //11
                        	"REACTIVACION DE TARJETA"},5,50,"M")//12

    do case
    case rta==1
	rta:= 1
    case rta==2
	rta:= 3
    case rta==3
	rta:= 4
    case rta==4
	rta:= 5
    case rta==5
	rta:= 6
    case rta==6
	rta:= 8
    case rta==7
	rta:= 9
    case rta==8
	rta:= 10
    case rta==9
	rta:= 11
    case rta==10
	rta:= 7
    endcase
endif
Return rta

Procedure CargaSolIni()
local xtitu:= 0
local xAdic:= 0
local xSolic:= 0
local xFecha:= ctod('')
local xPlas:= " "
local xActi:= " "
local xTarj:= space(17)
local xVenc:= "  /    "
While .t.
   nRecu(4,4,20,70)
   xtitu:= 0
   xAdic:= 0
   xSolic:= 0
   xFecha:= myDate()
   xPlas:= " "
   xActi:= " "
   xTarj:= space(17)
   xVenc:= "  /    "
   @ 5,5 Say "TITULAR..:" Get xTitu Picture "99999999" valid {|| xxx:= ayuCli(@xtitu),if(mae_cli->codigo==xTitu,Say(mae_cli->nombre,5,30),nil),if(xxx,VerMensajes(xTitu),nil),xxx}
   @ 6,5 Say "ADICIONAL:" Get xAdic Picture "99999999" valid {|| xxx:= xAdic==0 .or. ayuCli(@xAdic),if(mae_cli->codigo==xAdic,Say(mae_cli->nombre,6,30),nil),if(xxx,VerMensajes(xAdic),nil),xxx}
   @ 7,5 Say "SOLICITUD:" Get xSolic Picture "9999999999" valid xSolic>0 .or. xSolic==-1
   @11,5 Say "TARJETA:" Get xTarj Picture "99-99-99999999-99" valid valitarj(xTarj,xTitu,xAdic) when whentarj(@xTarj,xTitu,xAdic)
   @12,5 Say "VENCIM.:" Get xVenc Picture "99/9999" valid !empty(ctod("01/"+xvenc))
   READ
   if lastkey()==27
      exit
   endif
   if confirm("Confirma datos",{"Si","No"})==1
      if xAdic==0
         //titular
         sol_tarj->(ndbAppend())
         sol_tarj->nproceso:= -1
         sol_tarj->nsolic:= xSolic
         sol_tarj->titular:= xTitu
         sol_tarj->fecha:= xFecha
         sol_tarj->codint:= 1
         sol_tarj->ntarj:= xtarj
         sol_tarj->venc:= lstday(ctod("01/"+xvenc))
         sol_tarj->(ndbAppend())
         sol_tarj->nproceso:= -1
         sol_tarj->nsolic:= xSolic
         sol_tarj->titular:= xTitu
         sol_tarj->fecha:= xFecha
         sol_tarj->codint:= 2
         sol_tarj->ntarj:= xtarj
         sol_tarj->venc:= lstday(ctod("01/"+xvenc))
         sol_tarj->(ndbAppend())
         sol_tarj->nproceso:= -1
         sol_tarj->nsolic:= xSolic
         sol_tarj->titular:= xTitu
         sol_tarj->fecha:= xFecha
         sol_tarj->codint:= 3
         sol_tarj->ntarj:= xtarj
         sol_tarj->venc:= lstday(ctod("01/"+xvenc))
      else
         //adicional
         sol_tarj->(ndbAppend())
         sol_tarj->nproceso:= -1
         sol_tarj->nsolic:= xSolic
         sol_tarj->titular:= xTitu
         sol_tarj->adicional:= xAdic
         sol_tarj->fecha:= xFecha
         sol_tarj->codint:= 10
         sol_tarj->ntarj:= xtarj
         sol_tarj->venc:= lstday(ctod("01/"+xvenc))
         sol_tarj->(ndbAppend())
         sol_tarj->nproceso:= -1
         sol_tarj->nsolic:= xSolic
         sol_tarj->titular:= xTitu
         sol_tarj->adicional:= xAdic
         sol_tarj->fecha:= xFecha
         sol_tarj->codint:= 2
         sol_tarj->ntarj:= xtarj
         sol_tarj->venc:= lstday(ctod("01/"+xvenc))
         sol_tarj->(ndbAppend())
         sol_tarj->nproceso:= -1
         sol_tarj->nsolic:= xSolic
         sol_tarj->titular:= xTitu
         sol_tarj->adicional:= xAdic
         sol_tarj->fecha:= xFecha
         sol_tarj->codint:= 3
         sol_tarj->ntarj:= xtarj
         sol_tarj->venc:= lstday(ctod("01/"+xvenc))
      endif
   endif

enddo



Function valitarj(xTarj,xTitu,xAdic)
if val(substr(xTarj,7,8))<>xtitu
   return .f.
endif
if !left(xtarj,2)$"^10^25^"
   return .f.
endif
if xadic==0
   if val(right(xtarj,2))<>1
      return .f.
   endif
else
   if val(right(xtarj,2))<=1
      return .f.
   endif
endif
Return .t.

Function whentarj(xTarj,xTitu,xAdic)
if xAdic==0
   xTarj:= "10-00-"+strtran(str(xTitu,8)," ","0")+"-01"
else
   xTarj:= "10-00-"+strtran(str(xTitu,8)," ","0")+"-02"
endif
Return .t.

Function CartaRecep(xdni)
   mae_cli->(cmpreturn(xdni,,1,.f.))
   if mae_cli->nomandardo
      Error("No mandar cartas al domicilio del cliente")
   else
      StartPrint(pLaser,1)
      ?
      ?
      ?
      ?
      ? nEXPANDE('        ESTIMADO CLIENTE')
      ?
      ? nNegrita('     Señores:  '+mae_Cli->nombre)
      ? nNegrita('     Domicilio:'+mae_cli->domicilio)
      ? nNegrita('               Barrio '+Barrios->(CmpReturn(mae_cli->Barrio,{||Descrip})))
      ? nNegrita('               '+Str(mae_cli->CodPost,4)+"-"+mae_cli->Localidad)
      SetTimes(.t.,16)
      SetLpi(4)
      ?
      ?
      ? nNegrita("         Le   informamos   que   su   tarjeta FACIL CARD,   se  encuentra")
      ? nNegrita("         personalizada en nuestras oficinas, por ello le invitamos a retirarla")
      ? nNegrita("         para empezar a contar con beneficios YA!!")
      ?
      ?
      ?
      ? nNegrita("         Le comunicamos a su vez, que  hemos  incorporado  recientemente")
      ? nNegrita("         comercios  para  que  Usted  junto  con  su  tarjeta FACIL CARD,")
      ? nNegrita("         compre en planes faciles de pagar y faciles de obtener.")
      ?
      ?
      ?
      ? nNegrita("         Recuerde,  que   FACIL CARD,  no   cuesta   nada   obtenerla   ni")
      ? nNegrita("         mantenerla, no  le  debita  suma alguna por  resumenes  de  cuenta,")
      ? nNegrita("         gastos de administracion ni seguros de vida.")
      ?
      ?
      ?
      ? nNegrita("         HACELA FACIL!, lo esperamos  pronto  para que el  2000  le  sea")
      ? nNegrita("         un AÑO FACIL.")
      ?
      ?
      ?
      ? nNegrita("         Cordoba, "+str(day(myDate()),2)+" de "+tmes(month(myDate()))+" de "+str(year(myDate()),4))
      ?
      ?
      ?
      ?
      ? nNegrita("                                                  MATILDE BEJAR")
      ? nNegrita("                                                      DIRECTORA")
      SetLpi()
      SetTimes(.f.)
      Eject
      EndPrint()
   endif

Return

Procedure CtrlST()
Local scr:= saveScreen()
Local nSol:= 0
Local aRec
Local i
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Nº Solicitud" get nSol Picture "9999999999" valid !Empty(nsol)
   read
   if lastkey()==27
      exit
   endif
   if sol_anu->(dbSeek(nsol,.f.))
      Error("Solicitud Anulada",sol_anu->obs)
   endif
   aRec:= {}
   select sol_tarj
   dbSetOrder(1)
   dbSeek(str(nsol,10),.f.)
   While !Eof() .and. nsolic==nsol
      aAdd(aRec,recno())
      dbSkip()
   enddo
   if len(aRec)==0
      //buscar archivo de tarjetas
      select tarjetas
      locate for nrosol==nsol
      if !found()
         Error("Solicitud no encontrada")
         Loop
      else
         Error("Solicitud con tarjeta: "+tarjetas->ntarj) 
	 Loop
      endif	 
   endif
   aRec:= aSort(aRec)
   startprn(,1)
   ? "Nº de Solicitud:",str(nsol,10),"       Fecha:",myDate()
   SetComp(.t.)
   ? " Fecha  Cod Operacion              Titular    Adic. Tarjeta             Vencim.  Entrega    Usuario"
    //12345678 12 123456789012345678901 12345678 12345678 1234567890123456789 12345678 1234567890
   for i:= 1 to len(aRec)
      dbgoto(aRec[i])
      ? fecha,codint,stcodtar(codint),titular,adicional,ntarj,venc,entrega,n_whoami(userid)
   endfor
   SetComp(.f.)
   eject
   endprn()
enddo
restore Screen From scr
Return
