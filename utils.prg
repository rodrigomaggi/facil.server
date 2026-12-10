//#include "scope.ch"
#include "print.ch"
#include "inkey.ch"
#include "getmemo.ch"

function rfv(x)
return ''

function comp_int(_compr,_busc)
local _d:= date()
local rr
if _busc
	rr:= cambioch->(recno())
	if cambioch->(cmpreturn(padr(alltrim(_compr),15),,1,.f.))
		if !empty(cambioch->date)
			_d:= cambioch->date
		endif
	endif
	cambioch->(dbgoto(rr))
endif
return if(left(_compr,1)=="A","4","8")+alltrim(substr(_compr,2))+"-"+strzero(day(_d),2)

function arrefoto()
fotos->(dbgotop())
while fotos->(!eof())
	if alltrim(fotos->tipo)=="INFORME COBRADOR"
		fotos->(nrlock())
		fotos->detalle:= getdomi(fotos->dni,fotos->fecha)
		fotos->(dbunlock())
		fotos->(dbcommit())
	endif
	fotos->(dbskip())
enddo


function getdomi(xdni,xfecha)
local rta
local xdomiok:= .f.
//buscar el domicilio que tenia hasta esa fecha
mae_cli->(cmpreturn(xdni,,1,.f.))
domic->(dbsetorder(1))
domic->(dbseek(str(xdni,8),.f.))
while domic->(!eof() .and. codigo==xdni)
	//tengo este domicilio hasta esta fecha... domic fecha
	rta:= domic->(alltrim(domicilio)+"|"+alltrim(getbarrio(barrio))+"|"+alltrim(localidad))
	if domic->fecha>xfecha
		xdomiok:= .t.
		exit
	endif
	domic->(dbskip())
enddo
if !xdomiok
	rta:= mae_cli->(alltrim(domicilio)+"|"+alltrim(getbarrio(barrio))+"|"+alltrim(localidad))
endif
return rta

function cargalimapartirsalario()
select limcre
set order to 1
select salario
set order to 1 //str(dni)+dtos(fecha)
while !eof()
    xdni:= dni
    if dbseek(str(xdni,8),.f.,.t.)
	xsal:= sueldo
	if !limcre->(dbSeek(str(xdni,8),.f.)) .and. xsal>2000 .and. xsal<=99999
	    //sin limite cargado

	    xlimcom:= int((xsal*2)/100)*100
	    xlimcre:= int((xsal*0.30)/100)*100

	    limcre->(ndbappend())
	    limcre->dni:= xdni
	    limcre->limcre:= xlimcre
	    limcre->limcom:= xlimcom
	    limcre->fecha:= myDate()
	    limcre->userid:= "CARGAAUT"
	    limcre->(dbunlock())
	    limcre->(dbcommit())

	endif
    else
	error(str(xdni))
    endif
    @ 1,1 say str(xdni,8)
    dbskip()
enddo
error("fin")
return


function transp2()
//transparencias capitulo 2
local xmc:= 20
local xren:= 0
local xteaf:= 0
local xteaa:= 0
local xsalario:= 5000
local xmeses:= 12
local xedad:= 70
local totaltitu:= 0
xxper:= strzero(month(date()),2)+"/"+strzero(year(date()),4)
while .t.
    totaltitu:= 0
    nRecu(4,5,22,70)
    @ 5,6 Say "Periodo:" Get xxper Picture "99/9999" valid !empty(ctod("01/"+xxper))
    read
    if lastkey()==27
	exit
    endif

/*

INFORMACION VIGENTE MENSUAL ES LA TARIFA MAS ALTA DURANTE EL MES INMEDIATO
SIGUIENTE AL DE LA PRESENTACION

EJEMPLO SI ESTOY PRESENTANDO CON VENCIMIENTO DE LA PRESENTACION DEL UNO AL 10 
DE OCTUBRE... CONTENDRA LAS TARIFAS DEL MES DE NOVIEMBRE (PRESENTACION + 1)

EN EL CASO DE TASAS
LA TASA VIGENTE AL ULTIMO DIA HABIL DEL MES INMEDIATO ANTERIOR AL DE LA PRESENTACION
EN ESTE EJEMPLO LA TASA MAXIMA USADA CON VENCIMIENTO SEPTIEMBRE

cantidad de productos... es la cantidad de tarjetas titulares
en tarifas se debe informar con iva y el importe segun la periodicidad
tasa efectiva anual .. considerar la tasa maxima de interes compensatorio
por financiacion de saldos con 2 decimales

delimitado ;
los porcentages expresarse en tanto% separando los enteros de los decimale con ,

TARIFARIOA.TXT
N6                          N11   N7     N11    C120    N1
1                            2     3      4       5       6
035000|gris      |gris    |gris  |tea |cantprod|observ|moneda
035100|emision   |eventual|tarifa|gris|gris    |gris     0 Pesos
035200|renovacion|anual   |tarifa|gris|gris    |gris
035300|admin mant|mensual |tarifa|gris|gris    |gris
035400|rep robo..|eventual|tarifa|gris|gris    |gris
035500|adicional |Eventual|tarifa|gris|gris    |gris
*/

    xper:= ctod("01/"+xxper)
    cierres->(dbsetorder(1))
    cierres->(dbseek(str(year(xper),4)+str(month(xper),2),.f.))
    xproxcierre:= cierres->feccierre
    cierres->(dbskip(-1))
    xteaf:= round(cierres->tem/1.21,2)*12
    if cierres->tna<>0
	xteaf:= cierres->tna
    endif
    xteaa:= xteaf

    ERROR("CIERRE",dtoc(cierres->fecvenc),"prox cierre"+dtoc(xproxcierre))

    auxntx:= getnomdbfaux("modi",".ntx")
    select modibole
    index on ntarj+dtos(fecmod)+horamod to (auxntx) for fecmod<=xproxcierre

    //total de tarjetas no vencidas y sin boletin
    //cantidad de productos
    tarjetas->(dbgotop())
    while tarjetas->(!eof())
	if tarjetas->titular==tarjetas->dni
	    if tarjetas->fecalta<=xproxcierre .and. !vencida(xproxcierre)
		if modibole->(dbseek(tarjetas->ntarj,.f.,.t.))
		    if !modibole->operacion$"AM"
			totaltitu++
		    endif
		else
		    totaltitu++
        	endif
	    endif
	endif
        tarjetas->(dbskip())
	work()
    enddo

    modibole->(nuse())
    ferase(auxntx)

    //fin de cantidad de productos
    emision:= 0
    renovacion:= 0
    mantenim:= 20
    robo:= 30
    adicional:= 0

    @ 6,6 Say "TASA EFECTIVA ANUAL FINANCIAMIENTO.:" get xteaf      picture "9999.99"
    @ 7,6 Say "TOTAL DE TITULARES DE TARJETA......:" get totaltitu  picture "99999999999"
    @ 8,6 Say "COMISION POR SERVICIO DE EMISION...:" get emision    picture "99999999.99"
    @ 9,6 Say "COMISION POR SERVICIO DE RENOVACION:" get renovacion picture "99999999.99"
    @10,6 Say "COMISION POR ADMIN./MANT. DE CUENTA:" get mantenim   picture "99999999.99"
    @11,6 Say "REPOSICION/REIMPRESION/ROBO/EXTRVIO:" get robo       picture "99999999.99"
    @12,6 Say "COMISION POR TARJETAS ADICIONALES..:" get adicional  picture "99999999.99"
    Read
    if lastkey()==27
	loop
    endif

    rc:= chr(13)+chr(10)
    xreg:= ''
    xreg+= '035000;;'+alltrim(strtran(str(xteaf,7,2),".",","))+';'+alltrim(str(totaltitu,11,0))+';;'+rc
    xreg+= '035100;'+alltrim(strtran(str(emision,11,2),".",","))+';;;;'+rc
    xreg+= '035200;'+alltrim(strtran(str(renovacion,11,2),".",","))+';;;;'+rc
    xreg+= '035300;'+alltrim(strtran(str(mantenim,11,2),".",","))+';;;;'+rc
    xreg+= '035400;'+alltrim(strtran(str(robo,11,2),".",","))+';;;;'+rc
    xreg+= '035500;'+alltrim(strtran(str(adicional,11,2),".",","))+';;;;'
    
    fh:= fCreate('/datos/bcra/TARIFARIOA.TXT')
    fWrite(fh,xreg)
    fclose(fh)
    __run("chmod 777 /datos/bcra/TARIFARIOA.TXT")
    __run("cp /datos/bcra/TARIFARIOA.TXT /datos/bcra/TARIFARIOA.TXT."+dtos(xper))
    __run("chmod 777 /datos/bcra/TARIFARIOA.TXT."+dtos(xper))

    /*
    memowrit('/datos/bcra/TARIFARIOA.TXT',xreg)
    memowrit('/datos/bcra/TARIFARIOA.TXT.'+dtos(xper),xreg)
    */
    error("Archivo armado","\\zeus\datos\bcra\TARIFARIOA.TXT")

enddo
Return

function fdebug(var,val)
local h:= fopen('debug.doc',2)
local buff:= "Llamado por "+ Trim(ProcName(1)) + "(" + AllTrim(Str(ProcLine(1))) + ") "+var+": "+xtos(val)
fseek(h,0,2)
fwrite(h,buff+chr(13)+chr(10))
fclose(h)
return



procedure empleosxcliente(xdni)
local aStr:= {}
local aEmp:= {}
//poner el ultimo empleo
//el nuevo empleo
//sobre los empleos poner un tilde para saber si lo sigue teniendo
//y un casillero nuevo para el nuevo empleo.
//sobre los empleos q no tienen mas hay que verificar con cobrador
//el nuevo empleo tiene que ser verificado
//y la baja de empleos tambien
mae_cli->(cmpreturn(xdni,,1,.f.))
semp:= "^"
cli_emp->(dbsetorder(1))
cli_emp->(dbseek(str(xdni,8),.f.))
while cli_emp->(!eof() .and. codigo==xdni)
   if empresas->(dbseek(cli_emp->emprecod,.f.))
      if !empty(cli_emp->baja)
         status:= "BAJA"
      else
         status:= "ACTIVA"
      endif
      if mae_cli->emprecod==cli_emp->emprecod
         xdef:= ">"
      else
         xdef:= " "
      endif
      aAdd(aStr,xdef+empresas->(nombre+" "+domicilio+" "+telefono)+" "+padr(status,12))
      aAdd(aEmp,{cli_emp->(recno()),empresas->(recno()),status})
      semp+= str(cli_emp->emprecod)+"^"
   endif
   cli_emp->(dbskip())
enddo
if mae_cli->emprecod<>0 .and. !"^"+str(mae_cli->emprecod)+"^"$semp
   empresas->(dbseek(mae_cli->emprecod,.f.))
   status:= "ULT.EMP.REG."
   aAdd(aStr,empresas->(nombre+" "+domicilio+" "+telefono)+" "+status)
   aAdd(aEmp,{0,empresas->(recno()),status})
endif
aAdd(aStr,"NUEVO EMPLEO")
aAdd(aEmp,{0,0,"NUEVO EMPLEO"})
while .t.
   xopc:= confirm("SELECCIONE",aStr,5,5,"M")
   do case
   case xopc==0
      exit
   case xopc==len(aStr)
      //nuevo empleo
      dEmpleo:= mae_cli->emprecod
      nRecu(19,10,21,70)
      @ 20,11 Say "ULTIMO EMPLEO REGIST:" Color nGetColor(6) Get dEmpleo    Picture "999999"      valid {|| xx:= ayuEmpre(@DEmpleo),xx:= if(!xx,xx:=Carga_Empre(@dEmpleo),xx), if(xx,Say(EMPRESAS->NOMBRE,20,40),Say(Space(30),20,40)), xx}
      Read
      if lastkey()<>27 .and. dEmpleo<>0
         mae_cli->(nrlock())
         if mae_cli->emprecod<>dEmpleo 
	    //registrar el nuevo empleo
	    //y dejar archivado el empleo anterior
	    //
	    if mae_cli->emprecod<>0 
	       if !"^"+str(mae_cli->emprecod)+"^"$semp
   	          cli_emp->(ndbappend())
	          cli_emp->codigo:= xdni
	          cli_emp->emprecod:= mae_cli->emprecod
	          cli_emp->fecha:= mydate()
	          cli_emp->userid:= n_userid()
	       else
	          if cli_emp->(dbseek(str(xdni,8)+str(mae_cli->emprecod,6),.f.))
	             cli_emp->(nrlock())
	   	     cli_emp->default:= ctod("")
	          endif
	       endif
	    endif
	    if dempleo<>0 
	       if !"^"+str(dempleo)+"^"$semp
   	          cli_emp->(ndbappend())
	          cli_emp->codigo:= xdni
	          cli_emp->emprecod:= dempleo
	          cli_emp->fecha:= mydate()
	          cli_emp->hora:= time()
	          cli_emp->userid:= n_userid()
   	          cli_emp->default:= mydate()
	       else
	          if cli_emp->(dbseek(str(xdni,8)+str(dempleo,6),.f.))
	             cli_emp->(nrlock())
	      	     cli_emp->default:= mydate()
		     cli_emp->baja:= ctod("")
	          endif
	       endif
	    endif
	    mae_cli->emprecod:= dempleo
	 endif
      endif
   otherwise
      //baja empleo o poner como default
      if aEmp[xopc,1]<>0
         cli_emp->(dbgoto(aEmp[xopc,1]))
      endif
      if aEmp[xopc,2]<>0
         empresas->(dbgoto(aEmp[xopc,2]))
      endif
      if aEmp[xopc,1]==0
         x1:=confirm(empresas->nombre,{"Ya no trabaja mas alli"})
      else
         if empty(cli_emp->baja)
	    if cli_emp->emprecod==mae_cli->emprecod
               x1:=confirm(empresas->nombre,{"Ya no trabaja mas alli"})
	    else
               x1:=confirm(empresas->nombre,{"Ya no trabaja mas alli","Este es el trabajo preferido"})
	    endif
         else
	    x1:= 3
            x2:=confirm(empresas->nombre,{"Volver a Activar esta empresa"})
	 endif
      endif
      do case
      case x1==1
         //dar de baja
	 if aEmp[xopc,1]<>0
	    cli_emp->(nrlock())
	    cli_emp->baja:= mydate()
	    if mae_cli->emprecod==cli_emp->emprecod
	       //buscar el siguiente empleo y ponerlo como default
	       //buscarlo por fecha el ultimo
	       cli_emp->(dbsetorder(1))
	       cli_emp->(dbseek(str(xdni,8),.f.))	       
	       xfecha:= ctod("")
	       xaux:= 0
	       while cli_emp->(!eof() .and. codigo==xdni)
	          if empty(cli_emp->baja)
		     if cli_emp->fecha>=xfecha
      	                xaux:= cli_emp->emprecod
		        xfecha:= cli_emp->fecha
		     endif
		  endif
		  cli_emp->(dbskip())
	       enddo
	       mae_cli->(nrlock())
	       mae_cli->emprecod:= xaux
	    endif
	 else
            cli_emp->(dbsetorder(1))
            cli_emp->(dbseek(str(xdni,8),.f.))	       
            xfecha:= ctod("")
            xaux:= 0
            while cli_emp->(!eof() .and. codigo==xdni)
               if empty(cli_emp->baja)
   	          if cli_emp->fecha>=xfecha
      	             xaux:= cli_emp->emprecod
	             xfecha:= cli_emp->fecha
	          endif
	       endif
	       cli_emp->(dbskip())
	    enddo
	    //dar de alta el empleo en cli_emp
	    //y marcar la baja.
	    cli_emp->(ndbappend())
            cli_emp->codigo:= xdni
            cli_emp->emprecod:= mae_cli->emprecod
            cli_emp->baja:= mydate()
            cli_emp->hora:= time()
            cli_emp->userid:= n_userid()
	    mae_cli->(nrlock())
	    mae_cli->emprecod:= xaux
	 endif	 
      case x1==2
         //poner como preferido
	 dempleo:= cli_emp->emprecod
	 mae_cli->(nrlock())
         mae_cli->emprecod:= dempleo
      case x1==3 .and. x2==1
         //volver a activar esta empresa
	 cli_emp->(nrlock())
	 cli_emp->baja:= ctod("")
	 mae_cli->(nrlock())
         mae_cli->emprecod:= cli_emp->emprecod
      endcase
   endcase
   dbunlockall()
   dbcommitall()   
   exit
enddo
return

function email(_m)
return hb_translate(alltrim(_m),"cp850","UTF8")

function sacarcomillas(x)
   x := strtran( x, '"', "`" )
   x := strtran( x, "'", "`" )
return x

procedure str2html( x )

   //comillas
   x := strtran( x, '"', "&quot;" )
   x := strtran( x, "'", "&apos;" )

   // Vocales con tilde may£sculas
   x := strtran( x, "µ", "&Aacute;" )
   x := strtran( x, "", "&Eacute;" )
   x := strtran( x, "Ö", "&Iacute;" )
   x := strtran( x, "à", "&Oacute;" )
   x := strtran( x, "é", "&Uacute;" )

   // Vocales con tilde min£sculas
   x := strtran( x, " ", "&aacute;" )
   x := strtran( x, "‚", "&eacute;" )
   x := strtran( x, "¡", "&iacute;" )
   x := strtran( x, "¢", "&oacute;" )
   x := strtran( x, "£", "&uacute;" )

   // ¥ y ¤
   x := strtran( x, "¥", "&Ntilde;" )
   x := strtran( x, "¤", "&ntilde;" )

   // š y 
   x := strtran( x, "š", "&Uuml;" )
   x := strtran( x, "", "&uuml;" )

   // Otros s¡mbolos £tiles
   x := strtran( x, "¨", "&iquest;" )
   x := strtran( x, "­", "&iexcl;" )
   x := strtran( x, "®", "&laquo;" )
   x := strtran( x, "¯", "&raquo;" )
   x := strtran( x, "?", "&euro;" )
   x := strtran( x, "¸", "&copy;" )
   x := strtran( x, "©", "&reg;" )
   x := strtran( x, "ø", "&deg;" )
   x := strtran( x, "ñ", "&plusmn;" )

   // Por si hay problemas de codificaci¢n UTF-8 mal interpretada:
   x := strtran( x, "ï¿½", "&ntilde;" )  // ¤
   x := strtran( x, "Ã¡", "&iacute;" )  // ¡
   x := strtran( x, "Ã³", "&oacute;" )  // ¢
   x := strtran( x, "Ã£", "&uacute;" )  // £
   x := strtran( x, "Ãƒ", "&aacute;" )  //  
   x := strtran( x, "Ã‰", "&eacute;" )  // ‚
   x := strtran( x, "Ã¥", "&Ntilde;" )  // ¥

return x


procedure arrectacte()
error("1111")
select cta_cte
dbgotop()
while !eof()
   if alltrim(userid)=="SEG"
      if debe==0 .and. haber==0 .and. (codint==5 .or. codint==2)
         nrlock()
	 dbdelete()
      endif
   endif
   dbskip()
   work()
enddo
dbunlockall()
dbcommitall()
error("122222222222")
return

Procedure puntosxdni()
select winers
index on dni to ppp for !anulado
dbgotop()
while !eof()
   xdni:= dni
   xpuntos:= 0
   while !eof() .and. dni==xdni
      xpuntos+= puntos
      rrr:= recno()
      dbskip()
   enddo
   qqq:= recno()
   dbgoto(rrr)
   nrlock()
   replace acumulado with xpuntos
   dbcommit()
   dbunlock()
   dbgoto(qqq)
enddo
return

function testfifa()
local j
error("testfifa")
for j:= 1 to 3000
   getteams(1,(int(hb_random(0,7))+1)*80,"B"+strzero(j,5),"")
endfor
return

function getteams(ndni,nMonto,crecibo,cresumen)
local rta:= {}
local canteq:= 0
local j
local auxrta
return rta
/*
if !empty(crecibo)
   canteq:= int(nMonto/100) //antes 200
else   
   canteq:= int(nMonto/50) //antes 50
endif
for j:= 1 to canteq
   auxrta:= getteam(ndni,crecibo,cresumen)
   aAdd(rta,aclone(auxrta))    
endfor
return rta
*/

function getteam(ndni,crecibo,cresumen)
local rta:= {0,0,""} //equipo y puesto
local ultsalida
local escandidato:= 0
eqctrl->(dbgotop())
eqctrl->(nrlock())
eqxdni->(dbsetorder(0))
eqxdni->(dbgobottom())
ultsalida:= eqxdni->id
if ultsalida > eqctrl->proxsalida
   //salen todos los equipos
   rta[1]:= int(hb_random(1,33)) //ver si hay q poner un numero de mas
   if rta[1]>32
      rta[1]:=32
   endif
   equipos->(dbseek(rta[1],.f.))
   rta[3]:= equipos->equipo
   if equipos->candidato>0
      //toco un candidato
      eqctrl->proxsalida:= ultsalida+100
      escandidato:= equipos->candidato
   endif
else
   //solo los que no son candidatos
   while .t.
      rta[1]:= int(hb_random(1,33))
      if rta[1]>32
         rta[1]:=32
      endif
      equipos->(dbseek(rta[1],.f.))
      rta[3]:= equipos->equipo
      if equipos->candidato>0
         loop
      else
         exit
      endif
   enddo
endif
if escandidato==9
   //solo pueden sacar el 3 y 4 puesto
   rta[2]:= int(hb_random(3,5))
   if rta[2]>4
      rta[2]:=4
   endif
else
   rta[2]:= int(hb_random(1,5))
   if rta[2]>4
      rta[2]:=4
   endif
endif
eqxdni->(ndbappend())
eqxdni->id:= ultsalida+1
eqxdni->equipo_id:= rta[1]
eqxdni->posicion:= rta[2]
eqxdni->dni:= ndni
eqxdni->recibo:= crecibo
eqxdni->resumen:= cresumen
eqxdni->(dbunlock())
eqxdni->(dbcommit())
eqctrl->(dbunlock())
eqctrl->(dbcommit())
return rta

function mif(v,o)
local i
for i:= 1 to len(o)
   if v==o[i,1]
      return o[i,2]
   endif
endfor
return nil //retorna nil cuando no encuentro nada

Procedure lstProceso()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
XFEC1:= XFEC2:= MYDATE()
while .t.
   nrecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xfec1
   @ 7,6 Say "      hasta:" get xfec2
   read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   ? "Listado de procesos",xfec1,xfec2
   setcomp(.t.)
   ? "Fecha    Hora     Proceso              Usuario Detalle"
   setcomp(.f.)
   select procesos
   procesos->(dbsetorder(1))
   procesos->(dbseek(xfec1,.t.))
   while procesos->(!eof() .and. fecha<=xfec2)
      setcomp(.t.)
      ? fecha,hora,proceso,n_whoami(userid),alltrim(detalle),alltrim(finalidad)
      if empty(horafin)
         ? " ^---- Proceso finalizo antes. ",parcial
      endif
      setcomp(.f.)
      procesos->(dbskip())
   enddo
   eject
   endprn()

enddo
Return


function addProceso(p,d,f)
ifnil(@f,"")
procesos->(ndbappend())
procesos->id:= actrecurso(73)
procesos->fecha:= mydate()
procesos->hora:= time()
procesos->proceso:= p
procesos->detalle:= d
procesos->finalidad:= f
procesos->userid:= n_userid()
procesos->(dbunlock())
procesos->(dbcommit())
return procesos->id

function modiProceso(d,rn)
if rn<>nil
   procesos->(dbgoto(rn))
endif
procesos->(nrlock())
procesos->detalle:= d
procesos->(dbunlock())
procesos->(dbcommit())
return procesos->id


procedure endProceso(m,rn)
if rn<>nil
   procesos->(dbgoto(rn))
endif
procesos->(nrlock())
if m==nil
   procesos->horafin:= time()
else
   procesos->parcial:= time()+" "+m
endif
procesos->(dbunlock())
procesos->(dbcommit())
return

Function MaximoAutorizado(xdni)
local scr:= savescreen()
local getlist:= {}
local xmaximo:= 0
local xvto:= mydate()
local xobs:= Space(50) //antes 15
local lmodi:= .f.
local rta:= .f.
local xsol:= 0
local xfecsol:= ctod("")
local xultreg:= 0
local auxmail:= ""
local auxnombre:= ""
if !n_Login(,,"PARA AUTORIZAR UN MAXIMO")
   Return .f.
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return .f.
endif
nRecu(5,5,12,75)
confdat->(dbsetorder(1))
if confdat->(dbseek(xdni,.f.))
   while confdat->(!Eof() .and. dni==xdni)
      if empty(confdat->codop)
         xultreg:= confdat->(recno())
         xsol:= confdat->capital
         xfecsol:= confdat->fecha
         auxmail:= confdat->email
         auxnombre:= confdat->nombre
      else
         xsol:= 0 //esto es para borrar si ya di un credito nuevo 09/08/2016
         xfecsol:= ctod("")
      endif
      confdat->(dbskip())
   enddo
endif
if mae_cli->(cmpreturn(xdni,,1,.f.))
   auxnombre:= mae_cli->nombre
   auxmail:= mae_cli->email
endif
if xsol<>0
    @ 6,6 Say alltrim(auxnombre)+" Solicito: "+str(xsol,10,2)+" el "+dtoc(xfecsol)
else
    @ 6,6 Say alltrim(auxnombre)
endif

maximo->(dbsetorder(1))
if maximo->(dbseek(xdni,.f.,.t.))
   @10,6 Say "El "+dtoc(maximo->fecha)+" "+n_WhoAmi(maximo->userid)+" Aut.:"+alltrim(str(maximo->maximo,10,0))+" con vto: "+dtoc(maximo->vto)+" Obs: "+alltrim(maximo->obs)
   if maximo->vto>=mydate()
      xmaximo:= maximo->maximo
      xvto:= maximo->vto
      xobs:= maximo->obs
      lmodi:= .t.
   endif      
endif
xmensmail:= space(80)
@ 7,6 Say "Maximo autorizado:" get xmaximo Picture "9999999999" valid xmaximo>=0
@ 8,6 Say "Detalle:" get xobs Picture "@!"
@ 9,6 Say "Mens para mail:" get xmensmail Picture "@!@S43"
@11,6 Say "Mail: "+auxmail
Read
if lastkey()<>27
   if lmodi
      maximo->(nrlock())
   else
      maximo->(ndbappend())
      maximo->dni:= xdni
   endif
   maximo->fecha:= mydate()
   maximo->hora:= time()
   maximo->vto:= mydate()+35
   maximo->maximo:= xmaximo
   maximo->obs:= xobs
   maximo->mens_mail:= xmensmail
   maximo->email:= auxmail
   maximo->userid:= n_userid()
   maximo->(dbunlock())
   maximo->(dbcommit())
   rta:= .t.
   //buscar si hay una confirmacion pendiente y cambiar el maximo
   if xultreg>0
	   confdat->(dbgoto(xultreg))
	   confdat->(nrlock())
	   confdat->capauto:= xmaximo
	   confdat->capuserid:= n_userid()
	   confdat->mens_mail:= xmensmail
      confdat->email:= auxmail
	   confdat->(dbunlock())
      confdat->(dbcommit())
      mailconfirm()
   else
      mailpreaprobado()
   endif
endif
restore screen from scr
Return rta

Procedure vencida(xfc)
//ya esta posicionado el archivo de tarjetas
local rta:= tarjetas->venc<=lstday(xfc)
local auxvenc:= ctod("")
if !rta
   //si no esta vencida
   //ver si antes de xfc estaba vencida
   //controlar con el archivo de sol_tarjetas
   //buscamos la ultima activacion la fecha y si esa fecha es posterior a xfc
   //entonces estaba vencida
   if tarjetas->titular==tarjetas->dni
      sol_tarj->(dbsetorder(3)) //por titular
      sol_tarj->(dbseek(tarjetas->titular,.f.))
      while sol_tarj->(!eof() .and. titular==tarjetas->titular)
         if sol_tarj->codint==7 .and. sol_tarj->fecha <= xfc
	    if auxvenc < sol_tarj->venc
	       auxvenc:= sol_tarj->venc
	    endif
	 endif
         sol_tarj->(dbskip())
      enddo
      if !empty(auxvenc)
         rta:= auxvenc<=lstday(xfc)
      endif
   else
      sol_tarj->(dbsetorder(4)) //por adicional
      sol_tarj->(dbseek(tarjetas->dni,.f.))
      while sol_tarj->(!eof() .and. adicional==tarjetas->dni)
         if sol_tarj->codint==7 .and. sol_tarj->fecha <= xfc
	    if auxvenc < sol_tarj->venc
	       auxvenc:= sol_tarj->venc
	    endif
	 endif
         sol_tarj->(dbskip())
      enddo
      if !empty(auxvenc)
         rta:= auxvenc<=lstday(xfc)
      endif
   endif
endif
return rta

Function TasaTransp()
local xper:= lstday(date())
While .t.
   nRecu(5,5,12,70)
   @ 6,6 Say "Periodo:" Get xPer valid xper==lstday(xper)
   read
   if lastkey()==27
      exit
   endif
   cierres->(dbsetorder(1))
   if cierres->(dbseek(str(year(xper),4)+str(month(xper),2),.f.))
	if cierres->tna==0
    	    @ 7,6 Say "TASA INT: "+str(round(cierres->tem/1.21,2)*12,6,2)
    	    @ 8,6 Say "TASA PUN: "+str(round(cierres->tem/1.21,2)*6,6,2)
	else
    	    @ 7,6 Say "TASA INT: (TNA) "+str(round(cierres->tna,2),6,2)
    	    @ 8,6 Say "TASA PUN: (TNA) "+str(round(cierres->tna,2)/2,6,2)
	endif
      @ 9,6 Say "TEM: "+str(round(cierres->tem/1.21,2),6,2)+" C/IVA: "+str(cierres->tem,10,4)
      @10,6 Say "COM. BCRA B:"+str(cierres->combcra)+" "+dtoc(cierres->fectasa)+" %"+str(tasabcra)
      @11,6 Say "USUARIO: "+n_whoami(cierres->usertasa)
   else
      @8,6 Say "ERROR"
   endif
   ninkey(20)
enddo
Return

Function Transparencias()
local xmc:= 20
local xren:= 0
local xteaf:= 0
local xteaa:= 0
local xsalario:= 5000
local xmeses:= 12
local xedad:= 70
xxper:= strzero(month(date()),2)+"/"+strzero(year(date()),4)
while .t.
    nRecu(4,5,22,70)
    @ 5,6 Say "Periodo:" Get xxper Picture "99/9999" valid !empty(ctod("01/"+xxper))
    read
    if lastkey()==27
	exit
    endif
    xper:= ctod("01/"+xxper)
    cierres->(dbsetorder(1))
    cierres->(dbseek(str(year(xper),4)+str(month(xper),2),.f.))
    cierres->(dbskip(-1))
    xteaf:= round(cierres->tem/1.21,2)*12
    if cierres->tna<>0
	xteaf:= cierres->tna
    endif
    xteaa:= xteaf
    @ 6,6 Say "Comision Maxima Mant.Cta:" get xmc  picture "999999.99"
    @ 7,6 Say "Comision Maxima Renovac.:" get xren picture "999999.99"
    @ 8,6 Say "Tasa Efec.Anual Int.Fin.:" get xteaf picture "999.99"
    @ 9,6 Say "Tasa Efec.Anual Int.Adel:" get xteaa picture "999.99"
    @10,6 Say "Salario Minimo Mensual..:" get xsalario picture "999999"
    @11,6 Say "Antiguedad Laboral meses:" get xmeses picture "99"
    @12,6 Say "Edad maxima solicitada..:" get xedad picture "999"
    Read
    if lastkey()==27
	loop
    endif
    buff:= "FACIL CARD;FACIL CARD;"
    buff+= strtran(alltrim(str(xmc,9,2)),".",",")+";"
    buff+= strtran(alltrim(str(xren,9,2)),".",",")+";"
    buff+= strtran(alltrim(str(xteaf,6,2)),".",",")+";"
    buff+= strtran(alltrim(str(xteaa,6,2)),".",",")+";"
    buff+= alltrim(str(xsalario,6,0))+";"
    buff+= alltrim(str(xmeses,2,0))+";"
    buff+= alltrim(str(xedad,2,0))+";"
    buff+= "1;4;"
    fh:= fcreate('/datos/bcra/TARJETAS.TXT')
    if fh>0
	fwrite(fh,buff)
	fclose(fh)
	run("chmod 777 /datos/bcra/TARJETAS.TXT")
	run("cp /datos/bcra/TARJETAS.TXT /datos/bcra/TARJETAS."+strtran(dtoc(xper),"/","."))
        Error("ARCHIVO /datos/bcra/TARJETAS.TXT","CREADO")
    else
	Error("Error creando archivo /datos/bcra/TARJETAS.TXT")
    endif
enddo
Return

Function FTC()
//financiamiento con tarjetas de credito
local cup:= ""
local xper:= fstday(date())-1
local pres:= ""
local xTP:= "N"
while .t.
   xNR:= "N"
   nRecu(5,5,22,70)
   @ 6,6 Say "Periodo:" Get xPer valid xper==lstday(xper)
   @ 7,6 Say "Normal/Rectificativa:" Get xNR Picture "!" valid xNR$"NR"
   read
   if lastkey()==27
      exit
   endif
   //startprn(.f.,1)
   /*
   cup:= getcup(xFE,"I")
   etiqueta:= substr(cup,6,8)
   */
   /*
   ritxxxx11000 - titulares
   ritxxxx12000 - adicionales
   ritxxxx13100 - activadas
   ritxxxx13200 - semiactiva
   ritxxxx13300 - inactiva
   ritxxxx14100 - credito
   ritxxxx14200 - compra
   ritxxxx15100 - preferenciales
   ritxxxx15200 - estandar
   ritxxxx16100 - nacionales
   ritxxxx16200 - internacionales
   reglas 15100+15200 = 11000+12000
          13100+13200+13300 = 11000
	  16100+16200 = 11000
	  14100+14200 ???? pero si incluyen las boletinadas y etc... deberan ser mayores que
	                   11000+12000
   para obtener tarjetas titulares
   buscar en archivo de tarjetas y excluir las que estan en boletin y las vencidas
   idem para las adicionales
   por cada tarjeta titular verificar su estado de cuenta
   si tuvo liquidacion en el mes del informe (en este caso periodo junio, tomar
   el resumen que vencio el 10 de junio.
   entonces tarjeta activa.
   sino... buscar 6 meses atras, es decir diciembre 2007 a mayo 2008) si tuvo liq
   entonces semiactiva
   sino inactiva.   
   las que estan en boletin o vencidas, sumarlas aparte, incluye adicionales.
   */
  
   cta_tarj->(dbsetorder(1))
   Cupones->(ordSetFocus(2))
   Cup_Item->(ordSetFocus(3))

   cierres->(dbsetorder(1))
   cierres->(dbseek(str(year(xper),4)+str(month(xper),2),.f.))
   xper1:= lstday(xper)+1
   xper2:= lstday(xper1)+1
   cierres->(dbskip(-1)) //cambiado el 28/09/2016 luego de la inspeccion
   xtasaint:= round(cierres->tem/1.21,2)*12
    if cierres->tna<>0
	xtasaint:= cierres->tna
    endif
   cierres->(dbskip(1)) //cambiado el 28/09/2016 luego de la inspeccion
   xproxcierre:= cierres->feccierre
   cierres->(dbskip(-1))
   xcierreant:= cierres->feccierre
   cierres->(dbskip(1))
   
   auxntx:= getnomdbfaux("modi",".ntx")
   select modibole
   index on ntarj+dtos(fecmod)+horamod to (auxntx) for fecmod<=xproxcierre

   totaltitu:= 0
   totalacti:= 0
   totalsemi:= 0
   totalinac:= 0
   totaltarj:= 0
   totaladi:= 0
   tconsfact:= 0
   tconsafact:= 0
   tsdeud:= 0
   xdife:= 0
   xdife2:= 0
   tori:= 0
   tpag:= 0
   tdes:= 0
   taju:= 0
   _tpag:= 0
   _tdes:= 0
   _taju:= 0
   
   liquida->(dbsetorder(2))
   tarjetas->(dbgotop())
   while tarjetas->(!eof())
      if tarjetas->fecalta<=xproxcierre
         totaltarj++
         xok:= .t.
	 if modibole->(dbseek(tarjetas->ntarj,.f.,.t.))
	    xok:= !modibole->operacion$"AM"
         endif      
         if vencida(xproxcierre) //tarjetas->venc <= xPer
            xok:= .f.
         endif
         if xok
            if tarjetas->titular==tarjetas->dni
   	       totaltitu++
               if liquida->(dbseek(str(tarjetas->titular)+str(year(xper1),4)+str(month(xper1),2),.f.))
	          totalacti++
  	       else
	          xsa:= .f.
	          auxper:= lstday(xper1-35)
	          for xx:= 1 to 6
                     if liquida->(dbseek(str(tarjetas->titular)+str(year(auxper),4)+str(month(auxper),2),.f.))
                        xsa:= .t.
		        exit		   
	             endif
   	             auxper:= lstday(auxper-35)	       
	          endfor
	          if xsa
	             totalsemi++
	          else
	             totalinac++
	          endif	       
	       endif	    
	    else
	       totaladi++
	    endif
	 endif    
      endif
      xconsfact:= 0
      xconsafact:= 0
      xsaldodeud:= 0
      //cuadro 2
      if tarjetas->titular==tarjetas->dni
         xconsfact:= 0
	 xconsafact:= 0
	 xsaldodeud:= 0
         xpag:= 0
         xdes:= 0
         xaju:= 0
	 xdeuda:= 0
	 xdeudaori:= 0
	 
         if liquida->(dbseek(str(tarjetas->titular)+str(year(xper1),4)+str(month(xper1),2),.f.))
  	    xdeuda:= liquida->(sald_ant+dsald_ant) 
	    xdeudaori:= xdeuda
	 endif
	 xpag:= 0
	 xdes:= 0
	 xaju:= 0
	 //entrar en la cuenta corriente y sumar el saldo hasta el proximo cierre
	 cta_tarj->(dbseek(str(tarjetas->titular)+dtos(xcierreant+1),.t.))
	 while cta_tarj->(!eof() .and. titular==tarjetas->titular .and. fecmov<=xproxcierre)
	    if str(cta_tarj->codint,2)$"^ 2^10^12^13^"
	       xdeuda+= cta_tarj->(debe-haber)
	    endif	 
	    if cta_tarj->codint==2 .or. cta_tarj->codint==10
	       xpag+= cta_tarj->(haber-debe)
	    endif
	    if cta_tarj->codint==12
	       xdes+= cta_tarj->(haber-debe)
	    endif	  
   	    if cta_tarj->codint==13
	       xaju+= cta_tarj->(haber-debe)
	    endif	 
	    cta_tarj->(dbskip())
	 enddo
	 if xdeuda>0
	    xsaldodeud:= xdeuda
	 endif 
         tori+= xdeudaori
         tpag+= xpag
         tdes+= xdes
         taju+= xaju
	 if xdeudaori-(xpag+xdes+xaju)>0
	    xdife+= xdeudaori-(xpag+xdes+xaju)
	    //? tarjetas->titular,str(xdeudaori,10,2),str(xpag,10,2),str(xdes,10,2),str(xaju,10,2),str(xsaldodeud,10,2)
	    if liquida->titular<>tarjetas->titular
	       //?? "*****"
               _tpag+= xpag
               _tdes+= xdes
               _taju+= xaju
	    endif
	    if round(liquida->pagos,2)<>round(xpag,2)
	       //?? "P",str(liquida->pagos)
	       xdife2+= liquida->pagos-xpag
	    endif 
	 endif
         if liquida->(dbseek(str(tarjetas->titular)+str(year(xper1),4)+str(month(xper1),2),.f.))
	    xconsfact:= liquida->compras
	 endif         
         Cup_Item->(dbseek(Str(tarjetas->titular,8)+Str(year(xper2),4)+Str(month(xper2),2),.t.))
         While Cup_Item->(!Eof() .and. titular==tarjetas->titular)
	    xxxok:= .f.
            if left(cup_item->nroliq,2)<>"TJ"
	       if empty(cup_item->anoliq)
	          xxxok:= .t.
	       else
	          if cup_item->(Str(anoliq,4)+Str(mesliq,2))>=Str(year(xper2),4)+Str(month(xper2),2)
		     xxxok:= .t.
	          endif
	       endif
	    else
	       if ctod(alltrim(substr(cup_item->nroliq,3)))>xproxcierre
	          xxxok:= .t.
	       endif
	    endif
	    if xxxok
               Cupones->(dbseek(cup_item->nroCupon,.f.))
               if cupones->fecalt<=xproxcierre
    	          xconsafact+= impcuota(cup_item->cuota)
               endif      
	    endif 
            Cup_Item->(dbSkip())
         EndDo
         tconsfact+= xconsfact
         tconsafact+= xconsafact
         tsdeud+= xsaldodeud
	 
      endif	    

      tarjetas->(dbskip())
      work()
   enddo

   //eject
   //EndPrn(, ,,,,,.t.)

   _tasaint:= round(xtasaint,2)
   _tasapun:= round(_tasaint/2,2)
   _tasaadel:= _tasaint
   _tasasv:= 0
   _gestcob:= 0
   _gastos:= 0
   
   //buscar la tasa de interes en el archivo de cierres.
   

   @ 8,6 Say "Titulares: (sin boletin, ni vencidos)       " Get totaltitu Picture "9999999999"
   @ 9,6 Say "Adicionales: (sin boletin, ni vencidos)     " Get totaladi  Picture "9999999999"
   @10,6 Say "   Activada: (titulares con liquidacion)    " Get totalacti Picture "9999999999"
   @11,6 Say "   SemiActi: (titulares con liq.ult.6 meses)" Get totalsemi Picture "9999999999"
   @13,6 Say "   Inactiva: (los otros titulares)          " Get totalinac Picture "9999999999"
   @14,6 Say "Consumos Facturados:" Get tconsfact  Picture "9999999.99"
   @15,6 Say "Consumos a Facturar:" Get tconsafact Picture "9999999.99"
   @16,6 Say "Importes Financiados:" Get tsdeud    Picture "9999999.99"
   @17,6 Say "Tasa de Interes:" Get _tasaint                Picture "999.99" valid _tasaint>0
   @18,6 Say "Tasa de Punitorios:" Get _tasapun             Picture "999.99" valid _tasapun>0 when {|| _tasapun:= round(_tasaint/2,2),.t.}
   @19,6 Say "Tasa de Interes por Adelantos:" Get _tasaadel Picture "999.99" valid _tasaadel>0
   @20,6 Say "Tasa Seguro de Vida:" Get _tasasv             Picture "9999999.99" valid _tasasv>=0
   @21,6 Say "Gastos Administrativos:" Get _gastos          Picture "9999999.99" valid _gastos>0
   @22,6 Say "Gestion de Cobranza:" Get _gestcob            Picture "9999999.99" valid _gestcob>0
   read
   if lastkey()==27
      exit
   endif
   startprn(.f.,1)
   ? "Periodo:",xPer
   ? "Fecha de Emision:",date()
   ? 
   ? "  Titulares: "+str(totaltitu,10,0)
   ? "Adicionales: "+str(totaladi,10,0)
   ? "   Activada: "+str(totalacti,10,0)
   ? " Semiactiva: "+str(totalsemi,10,0)
   ? "   Inactiva: "+str(totalinac,10,0)
   ? "Total Tarj.: "+str(totaltarj,10,0)
   ?   
   ? "  Consumos Fact: "+str(tconsfact,10,2)
   ? "Consumos a Fact: "+str(tconsafact,10,2)
   ? "Importe Financ.: "+str(tsdeud,10,2)
   ?
   ? "Tasa de Interes: "+str(_tasaint,10,2)
   ? "Tasa de Punitorios: "+str(_tasapun,10,2)
   ? "Tasa de Interes por Adelantos: "+str(_tasaadel,10,2)
   ? "Tasa Seguro de Vida: "+str(_tasasv,10,2)
   ? "Gastos Administrativos: "+str(_gastos,10,2)
   ? "Gestion de Cobranza: "+str(_gestcob,10,2)

   ?
   ? "para el control"
   ? "deuda orig: "+str(tori,10,2)
   ? "     pagos: "+str(tpag,10,2)
   ? "descuentos: "+str(tdes,10,2)
   ? "   ajustes: "+str(taju,10,2)
   ? " negativos: "+str(xdife,10,2)
   
   eject
   EndPrn(, ,,,,,.t.)
   
   
   rc:= chr(13)+chr(10)
   _per:= strzero(year(xper),4)+strzero(month(xper),2)
   xreg:= ''
   xreg+= '320870425'+_per+'RIT016211000'+strzero(totaltitu,10)+xNR+'          '+rc
   xreg+= '320870425'+_per+'RIT016212000'+strzero(totaladi,10) +xNR+'          '+rc
   xreg+= '320870425'+_per+'RIT016213100'+strzero(totalacti,10)+xNR+'          '+rc
   xreg+= '320870425'+_per+'RIT016213200'+strzero(totalsemi,10)+xNR+'          '+rc
   xreg+= '320870425'+_per+'RIT016213300'+strzero(totalinac,10)+xNR+'          '+rc
   xreg+= '320870425'+_per+'RIT016214100'+strzero(totaltarj,10)+xNR+'          '+rc
   xreg+= '320870425'+_per+'RIT016215200'+strzero(totaltitu+totaladi,10)+xNR+'          '+rc
   xreg+= '320870425'+_per+'RIT016216100'+strzero(totaltitu,10)+xNR+'          '+rc
   xreg+= '320970425'+_per+'RIT016221100'+strzero(round(tconsfact,0),12)+xNR+'        '+rc
   xreg+= '320970425'+_per+'RIT016222100'+strzero(round(tconsafact,0),12)+xNR+'        '+rc
   xreg+= '320970425'+_per+'RIT016223100'+strzero(round(tsdeud,0),12)+xNR+'        '+rc
   xreg+= '321070425'+_per+'RIT000032000'+strzero(round(_tasaint*100,0),5)+xNR+'               '+rc
   xreg+= '321070425'+_per+'RIT000033000'+strzero(round(_tasapun*100,0),5)+xNR+'               '+rc
   xreg+= '321070425'+_per+'RIT000034000'+strzero(round(_tasaadel*100,0),5)+xNR+'               '+rc
   xreg+= '321170425'+_per+'RIT01624120099999999990000000000'+xNR+rc
    if _tasasv>0
	xreg+= '321170425'+_per+'RIT016242100'+strzero(round(_tasasv*100,0),10)+strzero(round(_tasasv*100,0),10)+xNR+rc
    endif
    if _gastos>0
	xreg+= '321170425'+_per+'RIT016243100'+strzero(round(_gastos,0),10)+strzero(round(_gastos,0),10)+xNR+rc
    endif
    if _gestcob>0
	xreg+= '321170425'+_per+'RIT016243300'+strzero(round(_gestcob,0),10)+'0000000000'+xNR+rc
    endif
   memowrit('/datos/sistema/tarjcred.txt',xreg)
   __run('/datos/sistema/ftc.sh')
   error("Archivo armado","\\zeus\datos\sistema\tarjadmar.zip")
   exit
enddo
Return

Function getCUP(xFE,ICD)
local rta:= 0
local codent:= "70425"
local porcd:= if(icd=="CD","1","0") //por internet=0 / por cd=1
local numero:= strzero(actrecurso(69),7)
local s:= codent+porcd+numero+dtos(xFE)
local d:= 0
local f:= 2
local da:= ""
local mda:= 0
local x:= 0
local aprod:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
for d:= 1 to len(s)
   aprod[d]:= val(substr(s,d,1))*f
   if f==1
      f:= 2
   else
      f:= 1
   endif
endfor
mda:= 0
for d:= 1 to len(s)
   da:= alltrim(str(aprod[d]))
   for x:= 1 to len(da)
      mda+= val(substr(da,x,1))
   endfor
   //? substr(s,d,1),da,str(mda,4)
endfor
rta:= 0
while val(substr(str(mda,10),10,1))<>0
   mda++
   rta++
enddo
s+= str(rta,1)
Return s

Procedure armarcd()
local cup:= ""
local xper:= fstday(date())-1
local pres:= ""
local xTP:= "N"
while .t.
   xFE:= date()
   nRecu(5,5,10,70)
   @ 6,6 Say "Periodo:" Get xPer valid xper==lstday(xper)
   @ 7,6 Say "Fecha de Entrega:" Get xFE valid xFE>xper //.and. fstday(xFE)==xper+1
   @ 8,6 Say "Normal/Rectificativa:" Get xTP Picture "!" valid xTP$"NR"
   read
   if lastkey()==27
      exit
   endif
   cup:= getcup(xFE,"CD")
   etiqueta:= substr(cup,6,8)
   dd:= "/datos/bcra/"+etiqueta
   mkdir(dd)
   memowrit(dd+"/ID_CD.TXT",cup)
   pres:= "0000200001"+dtos(xper)+"1"+xTP
   memowrit(dd+"/ID_PRES.TXT",pres)
   dd+= "/"+dtos(xper)
   mkdir(dd)    
   adsf:= dsf(xper,xtp,dd)
   //adsf_cr:= dsf_cr(xper,xtp,dd)
   __run("chmod 777 "+dd+"/*")
   startprn(.f.,1)
   ? "Periodo:",xPer
   ? "Fecha de Emision:",date()
   ? "Fecha de Entrega:",xFE
   ? "Normal/Rectificativa:",xTP
   ? "Total de Registros:",str(adsf[2],10)
   ? "Total de Deudas:",str(adsf[1],10)
   //? "Total de Creditos:",str(adsf_cr[2],10)
   //? "Total de Deudas Creditos:",str(adsf_cr[1],10)
   ? "CUP:",cup
   ? "Etiqueta:",etiqueta
   ? "Carpeta: \\zeus\datos\bcra\"+etiqueta+"\"
   eject
   EndPrn(, ,,,,,.t.)   
    ziptransferencia(etiqueta,xPer,xTP)
   Error("Grabar en CD la carpeta que se encuentra en","\\zeus\datos\bcra\"+etiqueta+"\","CUP: "+cup)
   exit
enddo
Return

Function ziptransferencia(etiqueta,xPer,xTP)
local fh
local buff:= ""
local rc:= chr(10)
local dir:= '/srv/bcra/'+etiqueta+'/'+dtos(xper)+'/'
buff+= '<?xml version="1.0"?>'+rc
buff+= '<PRESENTACION>'+rc
buff+= '	<INFORMACION tipo="RI">'+rc
buff+= '		<ESPECIFICACION>'+rc
buff+= '			<REGIMEN codigo="2">'+rc
buff+= '				<REQUERIMIENTO codigo="1">'+rc
buff+= '					<DETALLE opera="true" tipo="'+if(xTP=='N','NORMAL','RECTIFICATIVA')+'" periodo="'+str(year(xper),4)+'-'+strzero(month(xper),2)+'-'+strzero(day(xper),2)+'">'+rc
buff+= '						<ARCHIVO ruta="/IMPORTES.TXT"/>'+rc
buff+= '						<ARCHIVO ruta="/PROVEEDORES.TXT"/>'+rc
buff+= '					</DETALLE>'+rc
buff+= '				</REQUERIMIENTO>'+rc
buff+= '			</REGIMEN>'+rc
buff+= '		</ESPECIFICACION>'+rc
buff+= '	</INFORMACION>'+rc
buff+= '</PRESENTACION>'+rc

while file(dir+'detalle.xml')
    ferase(dir+'detalle.xml')
    if file(dir+'detalle.xml')
	Error("no se puede borrar archivo detalle.xml")
    endif
enddo
fh:= fCreate(dir+'detalle.xml')
if fh>0
    fWrite(fh,buff)
    fclose(fh)
    hb_run('chmod 777 '+dir+'*.*')

    hb_run('/srv/sistema/zipbcra.sh '+dir+' info'+dtos(xper)+'.zip')
    hb_run('chmod 777 '+dir+'*.*')
    Error('Archivo '+dir+'info'+dtos(xper)+'.zip',"Armado","Enviar desde la pagina https://www3.bcra.gov.ar")
else
    Error("No se pudo generar el archivo detalle.xml")
endif

Return


function dsf(xper,xtp,dd)
local fh2:= fcreate(dd+"/IMPORTES.TXT")
local fh:= fcreate(dd+"/PROVEEDORES.TXT")
local aDatos:= {}
local aRta:= {0,0,0,0,0}
/*
el periodo informado es el resumen que se vencio en el period xper....
el archivo liquida ano y mes coincide con el vencimiento
*/
Mae_cli->(dbsetorder(1))
cta_tarj->(dbsetorder(1))
Cupones->(ordSetFocus(2))
Cup_Item->(ordSetFocus(3))
cierres->(dbsetorder(1))
cierres->(dbseek(str(year(xper),4)+str(month(xper),2),.f.))
xper1:= lstday(xper)+1
xproxcierre:= cierres->feccierre
xminimo:= 200
xminimo:= 500
if date()>=ctod("01/08/2017")
    xminimo:= 1000
endif
liquida->(dbsetorder(2))
select tarjetas
dbgotop()
while tarjetas->(!eof())
   if tarjetas->dni==tarjetas->titular
      mae_cli->(dbseek(tarjetas->titular,.f.))
      if mae_cli->dni<>0
         xxdni:= mae_cli->dni
      else
         xxdni:= mae_cli->codigo
      endif
      xcuil:= 0
      xnomb:= ""

      if mae_cli->sexo$"MF"
         getcuil2(tarjetas->titular,mae_cli->sexo,@xcuil,@xnomb)
      else
         getcuil2(tarjetas->titular,"M",@xcuil,@xnomb)
	 if xcuil==0
            getcuil2(tarjetas->titular,"F",@xcuil,@xnomb)
	 endif
      endif 
      Rj:= 0
      Tj:= 0
      xmora:= 0
      xultvto:= ctod("")
      xdiasatrazo:= 0
      xsitjuridica:= .f.
      xcanc:= .f.      
      xdeuda:= 0
      aCupones:= {}
      if liquida->(dbseek(str(tarjetas->titular)+str(year(xper),4)+str(month(xper),2),.f.))
         //hasta aca tengo una persona con una liquidacion
	 //tengo que sumar las compras futuras
	 fin:= .f.
	 xresu:= 0
	 primdeuda:= 0
	 xmora:= 0
	 xultvto:= ctod("")
	 lrn:= liquida->(recno())
	 xpc:= xproxcierre
	 while !fin
  	    xdeuda:= liquida->(sald_act+dsald_act) 
	    xsaldoimp:= xdeuda
	    if xsaldoimp>0 
	       if liquida->fecvenc<ctod("10/12/2007")
                  xsaldoimp:= xsaldoimp/2
	       else
	          xsaldoimp:= xsaldoimp*(liquida->pagomin/100)
	       endif
	    endif
	    //entrar en la cuenta corriente y sumar el saldo hasta el proximo cierre
	    cta_tarj->(dbseek(str(tarjetas->titular)+dtos(liquida->feccierre+1),.t.))
	    while cta_tarj->(!eof() .and. titular==tarjetas->titular .and. fecmov<=xpc)
	       if str(cta_tarj->codint,2)$"^ 2^12^13^"
	          xsaldoimp+= cta_tarj->(debe-haber)
	       endif	 
	       if !(str(cta_tarj->codint,2)$"^ 1^11^")
	          xdeuda+= cta_tarj->(debe-haber)
	       endif
	       cta_tarj->(dbskip())
	    enddo	 
	    xresu++
	    if xresu==1
	       primdeuda:= xdeuda
	    endif  
	    if xsaldoimp<=10
	       exit
	    endif
	    xpc:= liquida->feccierre
    	    xultvto:= liquida->fecvenc
	    xmora++
	    liquida->(dbskip(-1)) //me voy al mes anterior
	    if liquida->titular<>tarjetas->titular
	       exit
	    endif
	 enddo
	 liquida->(dbgoto(lrn))
	 xdeuda:= primdeuda
	 //error(str(xdeuda,10,2),str(liquida->tasaint))
	 xdiasatrazo:= 0
	 if !empty(xultvto)
	    xdiasatrazo:= xproxcierre-xultvto
	 endif
	 if xdeuda>0
	    aAdd(aCupones,{0,xdeuda,1,liquida->tasaint/1.21})
	 endif
	 xcompfut:= .t.
      else
         //si no hubo liquidacion considerar que la persona puede no tener deudas o bien
	 //estar en judiciales
	 xcompfut:= .t.
	 if caj_tarj->(dbseek(tarjetas->titular))
	    if caj_tarj->fecha<=xproxcierre
  	       //esta en judiciales
	       xdeuda:= 0
	       xcompfut:= .f.
   	       if !empty(caj_tarj->cancela)
	          if caj_tarj->cancela<=xproxcierre
	             //tarjeta cancelada
		     xcanc:= .t.
		     xdeuda:= 0
	          endif
	       endif    
	       if !xcanc
	          //considerar una tarjeta en judiciales
		  //para ver su deuda... buscar en las liquidaciones... la ultima que haya tenido
		  //pagada y luego buscar el siguiente vencimiento para saber el atrazo
		  //y la deuda es el monto del pase 
		  xmontopase:= 0
		  xultvto:= ctod("")
		  xsitjuridica:= .t.
                  if liquida->(dbseek(str(tarjetas->titular),.f.,.t.))
		     //aca es la ultima
       	             fin:= .f.
  	             xpc:= xproxcierre
	             while !fin
   	                xdeuda:= liquida->(sald_act+dsald_act) 
			xsaldoimp:= xdeuda
                        if xsaldoimp>0 
			   if liquida->fecvenc<ctod("10/12/2007")
                              xsaldoimp:= xsaldoimp/2
			   else
			      xsaldoimp:= xsaldoimp*(liquida->pagomin/100)
			   endif
                        endif
                        //entrar en la cuenta corriente y sumar el saldo hasta el proximo cierre
                        cta_tarj->(dbseek(str(tarjetas->titular)+dtos(liquida->feccierre+1),.t.))
                        while cta_tarj->(!eof() .and. titular==tarjetas->titular .and. fecmov<=xpc)
 	                  if str(cta_tarj->codint,2)$"^ 2^12^13^"
                             xsaldoimp+= cta_tarj->(debe-haber)
                          endif	 
                          if !(cta_tarj->codint==1 .or. cta_tarj->codint==11)
                             xdeuda+= cta_tarj->(debe-haber)
                          endif
                          if cta_tarj->codint==11
			     xmontopase+= cta_tarj->(haber-debe)
			  endif     
                          cta_tarj->(dbskip())
                        enddo	 
                        if xsaldoimp<=10
                           exit
                        endif
                        xpc:= liquida->feccierre
                        xultvto:= liquida->fecvenc
                        liquida->(dbskip(-1)) //me voy al mes anterior
                        if liquida->titular<>tarjetas->titular
                           exit
                        endif
  	             enddo
	             xdeuda:= xmontopase
 	             xdiasatrazo:= 0
  	             if !empty(xultvto)
	                xdiasatrazo:= xproxcierre-xultvto
 	             endif
		     //calcular el monto de iniciacion de juicio
                     aDatos:= {}
		     mSaldo:=0
                     mSaldo:= Saldo_AJT(tarjetas->titular,caj_tarj->ntarj,@aDatos)
                     xmontopase:= aDatos[12] 		     
	             xdeuda:= xmontopase		     
		     //fin calculo de juicio
		  endif    
	       endif
	    else
	       //no esta en judiciales todavia
	       //la deuda es 0 por que si no tuvo liquidacion y paso a legales en 
	       //el futuro, quiere decir que en este periodo no tenia deudas
	       //pero si puede tener compras futuras
	       xdeuda:= 0   
	       xcompfut:= .t.
	    endif	 
	 else
            //no esta en judiciales 
            //la deuda es 0 por que si no tuvo liquidacion  
	    //quiere decir que en este periodo no tenia deudas
	    //pero si puede tener compras futuras
	    xdeuda:= 0   
	    xcompfut:= .t.
	 endif
      endif	 
      
      if xcompfut
         //aca controlo compras futuras
	 Ctj:= 0   //esto es igual a Ctj en la formula para calcular la 
	           //tasa promedio ponderada
	 SumCijxRij:= 0
	 SumCijxTij:= 0
         Cup_Item->(dbseek(Str(tarjetas->titular,8)+Str(year(xper1),4)+Str(month(xper1),2),.t.))
         While Cup_Item->(!Eof() .and. titular==tarjetas->titular)
             Cupones->(dbseek(cup_item->nroCupon,.f.))
             if cupones->fecalt<=xproxcierre
	        xxpos:= ascan(aCupones,{|x| x[1]==cup_item->nrocupon})
		if xxpos==0
		   tem:= GetTem()/1.21
		   aAdd(aCupones,{cup_item->nrocupon,0,0,tem})
		   xxpos:= len(aCupones)
  	           //error(str(cup_item->nrocupon,10),str(tem,10,4))		   
		endif
	        Cij:= impcuota(cup_item->cuota)
		aCupones[xxpos,2]+= Cij //sumo el capital
		aCupones[xxpos,3]++     //sumo los meses
                Ctj+= Cij
             endif      
             Cup_Item->(dbSkip())
         EndDo
	 xCtj:= 0
	 For i:= 1 to len(aCupones)
	    SumCijxRij+= aCupones[i,2]*aCupones[i,4]
	    SumCijxTij+= aCupones[i,2]*aCupones[i,3]
	    xCtj+= aCupones[i,2]
	 EndFor
	 //Error(str(xctj))
	 Rj:= SumCijxRij/xCtj
	 Tj:= SumCijxTij/xCtj
	 //Error(str(Rj),str(Tj))
	 xdeuda+= Ctj
      endif
      if xdeuda>xminimo //500 ... 200 cambiado por rodrigo normativa Comunicacion A 5455 
                    //esto se cambio el 16 de Julio y el ultimo cd se armo el 1 de Julio.
	 if round(RJ,2)<=0.01 
	    Rj:= 0.01
	 endif
	 if round(TJ,2)<=1
	    Tj:= 1
	 endif
         xsituacion:= "01"
         if xdiasatrazo>31 .and. xdiasatrazo<=90
	    xsituacion:= "21"
	 endif
         if xdiasatrazo>90 .and. xdiasatrazo<=180
	    xsituacion:= "03"
	 endif
         if xdiasatrazo>180 .and. xdiasatrazo<=365
	    xsituacion:= "04"
	 endif
	 if xsitjuridica
	    xsituacion:= "04"
	 endif
         if xdiasatrazo>365
	    xsituacion:= "05"
	 endif
	 	        
         if ctrlcuit(xxdni,@xcuil,mae_cli->sexo,mae_cli->nombre,tarjetas->titular)

	    ro:= recatoblig(xcuil,xdeuda,xsituacion)
	    if ro[1]
		xsituacion:= ro[2]
		if xsituacion=="02"
	    	    xsituacion:= "21"
		endif
	    endif
	 
	    arta[1]+= round(xdeuda,0)
	    arta[2]++	 
	 
	    if date()>=ctod("01/08/2017")
		xdeuda:= round(xdeuda/1000,0)
	    endif

            reng:= "4304"                   //diseno
            reng+= "70425"                  //entidad
            reng+= left(dtos(xper),6)       //aaaamm periodo
            reng+= "11"                     //cuil tipo 02 ???
            reng+= str(xcuil,11)            //cuil
            reng+= padr(alltrim(mae_cli->nombre),55) 
            reng+= xsituacion                     //situacion
            reng+= strzero(round(xdeuda,0),14,0) //total de la deuda antes tenia 10 digitos
	    if xdiasatrazo>=365*5
        	reng+= "1"                      //deudor encuadrado art 26 inc 4 ley 25326
	    else
        	reng+= "0"                      //deudor encuadrado art 26 inc 4 ley 25326
	    endif
            reng+= "0"			   //refinanciaciones
	    if ro[1]
        	reng+= "1"			   //recategorizacion obligatoria
	    else
        	reng+= "0"			   //recategorizacion obligatoria
	    endif
            reng+= if(xsitjuridica,"1","0")   //situacion juridica
            reng+= "0"			   //irrecuperables por disp tecnica
	    reng+= if(xsitjuridica .or. ro[1],strzero(xdiasatrazo,4),"0000")   //dias de atrazo en el pago
            reng+= "00000000"		   //fecha ultima refinanciacion
            reng+= xtp                      //normal o rectificativa
            fwrite(fh,reng+chr(13)+chr(10))

////
            reng:= "4314"                   //diseno
            reng+= "70425"                  //entidad
            reng+= left(dtos(xper),6)       //aaaamm periodo
            reng+= "11"                     //cuil tipo 02 ???
            reng+= str(xcuil,11)            //cuil
            reng+= "10"                    //asistencia crediticia
            reng+= strzero(round(xdeuda,0),12,0) //total de la deuda antes tenia 10 digitos
            reng+= xtp                      //normal o rectificativa
            fwrite(fh2,reng+chr(13)+chr(10))

////
	 endif
      endif 	 
   endif
   tarjetas->(dbskip())
   @ 1,1 say str(tarjetas->titular)
   work()
enddo
fclose(fh)
fclose(fh2)
Return arta

function recatoblig(xcuil,xdeuda,xsituacion)
local rta:= xsituacion
local td:= 0
local totdife:= 0
local acredife:= 0
local endeuda:= 0
local ro:= .f.
if deudores->(dbseek(str(xcuil,11),.f.))
   while deudores->(!eof() .and. iden==str(xcuil,11))
      if deudores->codigo_ent<>"70425"
         if deudores->rec_oblig==0
            xd:= deudores->(prestamos+particip+garotor+o_cptos)*1000
	    //+garprefa+garprefb+singarpref+cgarprefa+cgarprefb+sincgarpre+previ)
	    td+= xd
	    if _nivel(deudores->situacion)-_nivel(xsituacion)>1
	       if xd>endeuda
	          rta:= deudores->situacion
	          endeuda:= xd
	       endif
	       totdife++
	       acredife+= xd
               //error("Dife",str(xcuil),str(xd))
	    endif
         else
            xd:= deudores->(prestamos+particip+garotor+o_cptos)*1000
   	    td+= xd
         endif	 
      endif
      deudores->(dbskip())
   enddo
   if totdife>=2
      if (td+xdeuda)*.40 <= acredife
          ro:= .t.
	  rta:= strzero(_nivel(rta)-1,2)	  
      endif
   endif
endif
return {ro,rta}

Function _nivel(x)
local rta:= val(x)
if rta>=20
   rta:= 2
endif
return rta

function vercuitbcra(xxdni,xcuil,xnombre)
local rta:= .f.
local strparecido:= {}
local vcuilorig:= xcuil
local ini
local res:= .f.
local ca:= select()
local pos
xactividad:= ""
if xxdni>0
   rta:= .f.
   cuits->(dbsetorder(2)) //dni
   if cuits->(dbseek(strzero(xxdni,8),.f.))
      //hay resulado
      while cuits->(!eof() .and. substr(cuit,3,8)==strzero(xxdni,8))
	      __cuit:= cuits->cuit
	      __nombre:= cuits->nombre
	      __act:= cuits->actividad
	      xcuil:= val(__cuit)
	      xactividad:= codact->(cmpreturn(__act,{|| descri},1,.f.))
	      if empty(xactividad)
	         xactividad:= "Act: "+__act
	      endif
         if vcuilorig<>0
    	      if xcuil==vcuilorig
	            strparecido:= {}
	         endif
         else
            if xnombre<>nil
               if alltrim(__nombre)==alltrim(xnombre)
                  strparecido:= {}
               else
                  pos:= at(" ",alltrim(xnombre))
                  if pos>0
                     if alltrim(__nombre)==left(alltrim(xnombre),pos-1)
                        strparecido:= {}
                     endif
                  endif
               endif
            endif
         endif
    	   aAdd(strparecido,str(xcuil,11)+" "+alltrim(__nombre)+" "+alltrim(xactividad))
    	   if xcuil==vcuilorig
	         exit
	      endif
	      cuits->(dbskip())
	   enddo
   endif
   cuits->(dbsetorder(1))
endif
select (ca)
return strparecido

function old2017vercuitbcra(xxdni,xcuil)
local rta:= .f.
local xnombre:= ""
local strparecido:= {}
local vcuilorig:= xcuil
local ini
local res:= .f.
local ca:= select()
xactividad:= ""
if xxdni>0
	tmp:= '/tmp/b'+dtos(date())+time()
	memowrit(tmp+'.sql',"select * from cuits where dni='"+strzero(xxdni,8)+"';")
	__run('mysql -u root -prm1403 facilsa < '+tmp+'.sql > '+tmp+'.res')
	query:= memoread(tmp+'.res')
	ferase(tmp+'.sql')
	ferase(tmp+'.res')
	rta:= .f.
	if !empty(query)
	    t:= chr(9)
	    n:= chr(10)
	    //descarto el titulo
	    xpos:= at(n,query)
	    query:= substr(query,xpos+1)
	    while !empty(query)
		   xpos:= at(n,query)
		   if xpos>0
		      reng:= left(query,xpos-1)
		      query:= substr(query,xpos+1)

		      xpos:= at(t,reng)
		      if xpos>0
			      __cuit:= left(reng,xpos-1)
			      reng:= substr(reng,xpos+1)

			xpos:= at(t,reng)
			if xpos>0
			    __nombre:= left(reng,xpos-1)
			    reng:= substr(reng,xpos+1)

			    xpos:= at(t,reng)
			    if xpos>0
				__act:= left(reng,xpos-1)

    				xcuil:= val(__cuit)
    				xactividad:= codact->(cmpreturn(__act,{|| descri},1,.f.))
				if empty(xactividad)
				    xactividad:= "Act: "+__act
				endif
        			if xcuil==vcuilorig
				    strparecido:= {}
				endif
    				aAdd(strparecido,str(xcuil,11)+" "+alltrim(__nombre)+" "+alltrim(xactividad))
        			if xcuil==vcuilorig
				    exit
				endif
			    else
				exit
			    endif
			else
			    exit
			endif
		    else
			exit
		    endif
		else
		    exit
		endif
	    enddo
	endif
endif
select (ca)
return strparecido

function oldvercuitbcra(xxdni,xcuil)
local rta:= .f.
local xnombre:= ""
local strparecido:= {}
local vcuilorig:= xcuil
local ini
local res:= .f.
local ca:= select()
xactividad:= ""
xcuil:= val("20"+strzero(xxdni,8)+"0")
if xcuil>0
   for xl:= 1 to 4
      rta:= .f.
      rcuil->(dbgotop())
      rcuil->(dbseek(str(xcuil,11),.t.))
      if rcuil->(!eof())
         _alias:= alltrim(rcuil->base)
	 if file("/srv/cuits/"+_alias+".dbf")
	    select (_alias)
            rta:= (_alias)->(dbseek(left(str(xcuil,11),10),.f.))
            if rta
        	xcuil:= val((_alias)->cuit)
        	xactividad:= codact->(cmpreturn((_alias)->actividad,{|| descri},1,.f.))
        	aAdd(strparecido,str(xcuil,11)+" "+alltrim((_alias)->nombre)+" "+alltrim(xactividad))
            endif
	 endif
      endif	 
      if rta
         if xcuil==vcuilorig
	    strparecido:= {}
            aAdd(strparecido,str(xcuil,11)+" "+alltrim((_alias)->nombre)+" "+alltrim(xactividad))
	    exit	 
	 endif
      endif
      if left(str(xcuil,11),2)=="20"
         xcuil:= val("23"+substr(str(xcuil,11),3,8)+"0")
      else
         if left(str(xcuil,11),2)=="23"
  	    xcuil:= val("24"+substr(str(xcuil,11),3,8)+"0")
	 else
            if left(str(xcuil,11),2)=="24"
   	       xcuil:= val("27"+substr(str(xcuil,11),3,8)+"0")
	    endif    	  
	 endif
      endif
   endfor
endif
select (ca)
return strparecido

function ctrlcuit(xxdni,xcuil,xsexo,pnombre,xtitu)
local rta:= .f.
local xnombre:= ""
local xcuitorig:= xcuil
local ctrlcuil:= {}
local masparecido:= {}
local strparecido:= {}
local nombrespare:= {}
local xxxnombre:= alltrim(pnombre)
local xops
local vcuilorig:= xcuil
local ini
local res:= .f.
local ca:= select()
pnombre:= sololetras(pnombre)
/*
00000000000 - 20-24852264-0 cuita
20-24852264-1 - 27-00000000-2 cuitb
27-0000000-3 - 27-2222222-2 cuitc
27-2222222-3 - 34-99925770-6 cuitd 

00-00000000-0   20-24000000-0 cuita
20-24000000-1   23-00000000-0 cuitb
23-00000000-1   27-11111111-1 cuitc
27-11111111-2   27-33333333-3 cuitd
27-33333333-4   34-99925770-6 cuite
*/

if !empty(xsexo)
   if cuil->(dbSeek(str(xxdni,8)+xsexo,.f.)) .and. cuil->validado=="S"
      xcuil:= val(cuil->cuil)
      rta:= .t.
      return rta
   endif      
endif      

aquery:= {}

cuits->(dbsetorder(2)) //dni
if cuits->(dbseek(strzero(xxdni,8),.f.))
    //hay resulado
    while cuits->(!eof() .and. substr(cuit,3,8)==strzero(xxdni,8))

        __cuit:= cuits->cuit
        __nombre:= cuits->nombre
        __act:= cuits->actividad

	aAdd(aQuery,{__cuit,__nombre,__act})

        xcuil:= val(__cuit)

	xnombre:= sololetras(__nombre)
	aAdd(masparecido,xcuil)
	aAdd(nombrespare,xnombre)
	aAdd(strparecido,str(xcuil,11)+" "+alltrim(__nombre))
	if xcuil==vcuilorig
	    //este esta ok
	    res:= .t.
	    exit	 
	endif
	cuits->(dbskip())
    enddo
endif
cuits->(dbsetorder(1))

////

if !res
   rta:= .f.
   if len(strparecido)==0
      xcuil:= xcuitorig
      Error(xxxnombre,"NO EXISTE CUIL PARA DNI:"+str(xxdni,8),"EN EL PADRON DE BCRA")
      nRecu(5,5,10,70)
      @ 6,6 Say xxxnombre+" CUIL EN FACIL "+str(xcuitorig,11)
      @ 7,6 Say "DNI: "+str(xxdni)
      @ 8,6 Say "CUIL:" Get xcuil Picture "99999999999" valid len(alltrim(str(xcuil,11)))==11 .and. substr(str(xcuil,11),3,8)==strzero(xxdni,8) .and. left(str(xcuil,11),2)$"^20^23^24^27^"
      @ 9,6 Say "Sexo:" Get xSexo Picture "!" valid xsexo$"FM"      
      read
      if lastkey()==13
         rta:= .t.
	 if mae_cli->(dbseek(xtitu,.f.))
	    mae_cli->(nrlock())
	    mae_cli->sexo:= xsexo
            mae_cli->(dbunlock())
	    mae_cli->(dbcommit())
	 endif
	 if cuil->(dbseek(str(xxdni,8)+xsexo,.f.))
            cuil->(nrlock())
            cuil->cuil:= str(xcuil,11)
            cuil->validado:= "N"
            cuil->(dbunlock())
            cuil->(dbcommit())
	 else
	    cuil->(ndbappend())
	    cuil->dni:= xxdni
	    cuil->sexo:= xsexo
	    cuil->cuil:= str(xcuil,11)
	    cuil->nombre:= xxxnombre
	    cuil->fecha:= mydate()
	    cuil->hora:= time()	 
            cuil->validado:= "N"
            cuil->(dbunlock())
            cuil->(dbcommit())
	 endif
      endif
   else
      xops:= 0
      primops:= 0
      for i:= 1 to len(nombrespare)
          if nombrespare[i]==pnombre
	     xops:= i
	  endif
	  if left(nombrespare[i],3)==left(pnombre,3) .and. primops==0
	     primops:= i
	  endif
      endfor
      if xops==0
         while .t.
            xops:= confirm(xxxnombre,strparecido,5,5,"M",,primops)
	    if xops>0
  	       if left(nombrespare[xops],3)<>left(pnombre,3)
	          if confirm("atencion "+alltrim(nombrespare[xops])+" "+alltrim(pnombre),{"Volver","Continuar"})==2
		     exit
		  endif
	       else
	          exit
	       endif
	    else
	       exit  
	    endif
	 enddo    
      endif	 
      if xops=0
         xcuil:= xcuitorig
         nRecu(5,5,10,70)
	 @ 6,6 Say xxxnombre+" CUIL EN FACIL "+str(xcuitorig,11)
	 @ 7,6 Say "DNI: "+str(xxdni)
	 @ 8,6 Say "CUIL:" Get xcuil Picture "99999999999" valid len(alltrim(str(xcuil,11)))==11 .and. substr(str(xcuil,11),3,8)==strzero(xxdni,8) .and. left(str(xcuil,11),2)$"^20^23^24^27^"
         @ 9,6 Say "Sexo:" Get xSexo Picture "!" valid xsexo$"FM"      
	 read
	 if lastkey()==13
            rta:= .t.
  	    if mae_cli->(dbseek(xtitu,.f.))
	       mae_cli->(nrlock())
	       mae_cli->sexo:= xsexo
               mae_cli->(dbunlock())
	       mae_cli->(dbcommit())
	    endif
  	    if cuil->(dbseek(str(xxdni,8)+xsexo,.f.))
               cuil->(nrlock())
               cuil->cuil:= str(xcuil,11)
               cuil->validado:= "N"
               cuil->(dbunlock())
               cuil->(dbcommit())
	    else
	       cuil->(ndbappend())
	       cuil->dni:= xxdni
	       cuil->sexo:= xsexo
	       cuil->cuil:= str(xcuil,11)
	       cuil->nombre:= xxxnombre
	       cuil->fecha:= mydate()
	       cuil->hora:= time()	 
               cuil->validado:= "N"
               cuil->(dbunlock())
               cuil->(dbcommit())
	    endif
         endif
      else
         xcuil:= masparecido[xops]
         if empty(xsexo)
            nRecu(5,5,10,70)
   	    @ 6,6 Say xxxnombre+" CUIL EN FACIL "+str(xcuitorig,11)
	    @ 7,6 Say "DNI: "+str(xxdni)
	    @ 8,6 Say "CUIL: "+str(xcuil)
	    @ 9,6 Say "Sexo:" Get xsexo Picture "!" valid xsexo$"FM"
  	    read
	 endif
         if !empty(xsexo)	 
	    rta:= .t.
	    if mae_cli->(dbseek(xtitu,.f.))
	       mae_cli->(nrlock())
	       mae_cli->sexo:= xsexo
               mae_cli->(dbunlock())
	       mae_cli->(dbcommit())
	    endif
            if cuil->(dbseek(str(xxdni,8)+xsexo,.f.))
               cuil->(nrlock())
               cuil->cuil:= str(xcuil,11)
               cuil->validado:= "S"
               cuil->(dbunlock())
               cuil->(dbcommit())
	    else
	       cuil->(ndbappend())
	       cuil->dni:= xxdni
	       cuil->sexo:= xsexo
	       cuil->cuil:= str(xcuil,11)
	       cuil->nombre:= xxxnombre
	       cuil->fecha:= mydate()
	       cuil->hora:= time()	 
               cuil->validado:= "S"
               cuil->(dbunlock())
               cuil->(dbcommit())
	    endif
	 endif    
      endif
   endif
else
   if empty(xsexo)
      nRecu(5,5,10,70)
      @ 6,6 Say xxxnombre+" CUIL EN FACIL "+str(xcuil,11)
      @ 7,6 Say "DNI: "+str(xxdni)
      @ 8,6 Say "CUIL: "+str(xcuil)
      @ 9,6 Say "Sexo:" Get xsexo Picture "!" valid xsexo$"FM"
      read
   endif
   if !empty(xsexo)	 
      if mae_cli->(dbseek(xtitu,.f.))
         mae_cli->(nrlock())
         mae_cli->sexo:= xsexo
         mae_cli->(dbunlock())
         mae_cli->(dbcommit())
      endif
      if cuil->(dbseek(str(xxdni,8)+xsexo,.f.))
         cuil->(nrlock())
         cuil->cuil:= str(xcuil,11)
         cuil->validado:= "S"
         cuil->(dbunlock())
         cuil->(dbcommit())
      else
         cuil->(ndbappend())
         cuil->dni:= xxdni
         cuil->sexo:= xsexo
         cuil->cuil:= str(xcuil,11)
         cuil->nombre:= xxxnombre
         cuil->fecha:= mydate()
         cuil->hora:= time()	 
         cuil->validado:= "S"
         cuil->(dbunlock())
         cuil->(dbcommit())
      endif
   endif    
   rta:= .t.
endif
Return rta

function oldctrlcuit(xxdni,xcuil,xsexo,pnombre,xtitu)
local rta:= .f.
local xnombre:= ""
local xcuitorig:= xcuil
local ctrlcuil:= {}
local masparecido:= {}
local strparecido:= {}
local nombrespare:= {}
local xxxnombre:= alltrim(pnombre)
local xops
local vcuilorig:= xcuil
local ini
local res:= .f.
local ca:= select()
pnombre:= sololetras(pnombre)
/*
00000000000 - 20-24852264-0 cuita
20-24852264-1 - 27-00000000-2 cuitb
27-0000000-3 - 27-2222222-2 cuitc
27-2222222-3 - 34-99925770-6 cuitd 

00-00000000-0   20-24000000-0 cuita
20-24000000-1   23-00000000-0 cuitb
23-00000000-1   27-11111111-1 cuitc
27-11111111-2   27-33333333-3 cuitd
27-33333333-4   34-99925770-6 cuite
*/

if !empty(xsexo)
   if cuil->(dbSeek(str(xxdni,8)+xsexo,.f.)) .and. cuil->validado=="S"
      xcuil:= val(cuil->cuil)
      rta:= .t.
      return rta
   endif      
endif      


ini:= left(str(xcuil,11),2)
xcuil:= val("20"+strzero(xxdni,8)+"0")
if xcuil>0
   for xl:= 1 to 4
      rta:= .f.
      rcuil->(dbgotop())
      rcuil->(dbseek(str(xcuil,11),.t.))
      if rcuil->(!eof())
         _alias:= alltrim(rcuil->base)
	 select (_alias)
         rta:= (_alias)->(dbseek(left(str(xcuil,11),10),.f.))
	 select (ca)
         if rta
            xcuil:= val((_alias)->cuit)
            xnombre:= sololetras((_alias)->nombre)
            aAdd(masparecido,xcuil)
            aAdd(nombrespare,xnombre)
            aAdd(strparecido,str(xcuil,11)+" "+alltrim((_alias)->nombre))
         endif
      endif	 
      if rta
         if xcuil==vcuilorig
	    //este esta ok
	    res:= .t.
	    exit	 
	 endif
      endif
      if left(str(xcuil,11),2)=="20"
         xcuil:= val("23"+substr(str(xcuil,11),3,8)+"0")
      else
         if left(str(xcuil,11),2)=="23"
  	    xcuil:= val("24"+substr(str(xcuil,11),3,8)+"0")
	 else
            if left(str(xcuil,11),2)=="24"
   	       xcuil:= val("27"+substr(str(xcuil,11),3,8)+"0")
	    endif    	  
	 endif
      endif
   endfor
endif
if !res
   rta:= .f.
   /*
   if !empty(xsexo)
      if cuil->(dbSeek(str(xxdni,8)+xsexo,.f.))
         xcuil:= val(cuil->cuil)
         rta:= .t.
      endif      
   endif      
   */
   if len(strparecido)==0
      xcuil:= xcuitorig
      Error(xxxnombre,"NO EXISTE CUIL PARA DNI:"+str(xxdni,8),"EN EL PADRON DE BCRA")
      nRecu(5,5,10,70)
      @ 6,6 Say xxxnombre+" CUIL EN FACIL "+str(xcuitorig,11)
      @ 7,6 Say "DNI: "+str(xxdni)
      @ 8,6 Say "CUIL:" Get xcuil Picture "99999999999" valid len(alltrim(str(xcuil,11)))==11 .and. substr(str(xcuil,11),3,8)==strzero(xxdni,8) .and. left(str(xcuil,11),2)$"^20^23^24^27^"
      @ 9,6 Say "Sexo:" Get xSexo Picture "!" valid xsexo$"FM"      
      read
      if lastkey()==13
         rta:= .t.
	 if mae_cli->(dbseek(xtitu,.f.))
	    mae_cli->(nrlock())
	    mae_cli->sexo:= xsexo
            mae_cli->(dbunlock())
	    mae_cli->(dbcommit())
	 endif
	 if cuil->(dbseek(str(xxdni,8)+xsexo,.f.))
            cuil->(nrlock())
            cuil->cuil:= str(xcuil,11)
            cuil->validado:= "N"
            cuil->(dbunlock())
            cuil->(dbcommit())
	 else
	    cuil->(ndbappend())
	    cuil->dni:= xxdni
	    cuil->sexo:= xsexo
	    cuil->cuil:= str(xcuil,11)
	    cuil->nombre:= xxxnombre
	    cuil->fecha:= mydate()
	    cuil->hora:= time()	 
            cuil->validado:= "N"
            cuil->(dbunlock())
            cuil->(dbcommit())
	 endif
      endif
   else
      xops:= 0
      primops:= 0
      for i:= 1 to len(nombrespare)
          if nombrespare[i]==pnombre
	     xops:= i
	  endif
	  if left(nombrespare[i],3)==left(pnombre,3) .and. primops==0
	     primops:= i
	  endif
      endfor
      if xops==0
         while .t.
            xops:= confirm(xxxnombre,strparecido,5,5,"M",,primops)
	    if xops>0
  	       if left(nombrespare[xops],3)<>left(pnombre,3)
	          if confirm("atencion "+alltrim(nombrespare[xops])+" "+alltrim(pnombre),{"Volver","Continuar"})==2
		     exit
		  endif
	       else
	          exit
	       endif
	    else
	       exit  
	    endif
	 enddo    
      endif	 
      if xops=0
         xcuil:= xcuitorig
         nRecu(5,5,10,70)
	 @ 6,6 Say xxxnombre+" CUIL EN FACIL "+str(xcuitorig,11)
	 @ 7,6 Say "DNI: "+str(xxdni)
	 @ 8,6 Say "CUIL:" Get xcuil Picture "99999999999" valid len(alltrim(str(xcuil,11)))==11 .and. substr(str(xcuil,11),3,8)==strzero(xxdni,8) .and. left(str(xcuil,11),2)$"^20^23^24^27^"
         @ 9,6 Say "Sexo:" Get xSexo Picture "!" valid xsexo$"FM"      
	 read
	 if lastkey()==13
            rta:= .t.
  	    if mae_cli->(dbseek(xtitu,.f.))
	       mae_cli->(nrlock())
	       mae_cli->sexo:= xsexo
               mae_cli->(dbunlock())
	       mae_cli->(dbcommit())
	    endif
  	    if cuil->(dbseek(str(xxdni,8)+xsexo,.f.))
               cuil->(nrlock())
               cuil->cuil:= str(xcuil,11)
               cuil->validado:= "N"
               cuil->(dbunlock())
               cuil->(dbcommit())
	    else
	       cuil->(ndbappend())
	       cuil->dni:= xxdni
	       cuil->sexo:= xsexo
	       cuil->cuil:= str(xcuil,11)
	       cuil->nombre:= xxxnombre
	       cuil->fecha:= mydate()
	       cuil->hora:= time()	 
               cuil->validado:= "N"
               cuil->(dbunlock())
               cuil->(dbcommit())
	    endif
         endif
      else
         xcuil:= masparecido[xops]
         if empty(xsexo)
            nRecu(5,5,10,70)
   	    @ 6,6 Say xxxnombre+" CUIL EN FACIL "+str(xcuitorig,11)
	    @ 7,6 Say "DNI: "+str(xxdni)
	    @ 8,6 Say "CUIL: "+str(xcuil)
	    @ 9,6 Say "Sexo:" Get xsexo Picture "!" valid xsexo$"FM"
  	    read
	 endif
         if !empty(xsexo)	 
	    rta:= .t.
	    if mae_cli->(dbseek(xtitu,.f.))
	       mae_cli->(nrlock())
	       mae_cli->sexo:= xsexo
               mae_cli->(dbunlock())
	       mae_cli->(dbcommit())
	    endif
            if cuil->(dbseek(str(xxdni,8)+xsexo,.f.))
               cuil->(nrlock())
               cuil->cuil:= str(xcuil,11)
               cuil->validado:= "S"
               cuil->(dbunlock())
               cuil->(dbcommit())
	    else
	       cuil->(ndbappend())
	       cuil->dni:= xxdni
	       cuil->sexo:= xsexo
	       cuil->cuil:= str(xcuil,11)
	       cuil->nombre:= xxxnombre
	       cuil->fecha:= mydate()
	       cuil->hora:= time()	 
               cuil->validado:= "S"
               cuil->(dbunlock())
               cuil->(dbcommit())
	    endif
	 endif    
      endif
   endif
else
   if empty(xsexo)
      nRecu(5,5,10,70)
      @ 6,6 Say xxxnombre+" CUIL EN FACIL "+str(xcuil,11)
      @ 7,6 Say "DNI: "+str(xxdni)
      @ 8,6 Say "CUIL: "+str(xcuil)
      @ 9,6 Say "Sexo:" Get xsexo Picture "!" valid xsexo$"FM"
      read
   endif
   if !empty(xsexo)	 
      if mae_cli->(dbseek(xtitu,.f.))
         mae_cli->(nrlock())
         mae_cli->sexo:= xsexo
         mae_cli->(dbunlock())
         mae_cli->(dbcommit())
      endif
      if cuil->(dbseek(str(xxdni,8)+xsexo,.f.))
         cuil->(nrlock())
         cuil->cuil:= str(xcuil,11)
         cuil->validado:= "S"
         cuil->(dbunlock())
         cuil->(dbcommit())
      else
         cuil->(ndbappend())
         cuil->dni:= xxdni
         cuil->sexo:= xsexo
         cuil->cuil:= str(xcuil,11)
         cuil->nombre:= xxxnombre
         cuil->fecha:= mydate()
         cuil->hora:= time()	 
         cuil->validado:= "S"
         cuil->(dbunlock())
         cuil->(dbcommit())
      endif
   endif    
   rta:= .t.
endif
Return rta


function sololetras(x)
local rta:= ""
local i
x:= strtran(alltrim(x)," ","")
for i:= 1 to len(x)
   if isalpha(substr(x,i,1))
      rta+= substr(x,i,1)
   endif
endfor      
return rta


Procedure getTEM()
local rta:= 0 //funcion para sacar la TEM de un cupon. presume q. cupones ya esta posicionado 
local msubtot
local mtotal
local mcomision
local manticli
local auxi
local xsuma

   do case
   case "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^103^106^"
      msubtot:=cupones->total
      mtotal=msubtot/(1+(cupones->comision/100))
      mcomision=msubtot-mtotal
   case cupones->comercio==3000 .or. cupones->comercio==3001
      if cupones->plan<>"MAR"
         if cupones->fecalt>ctod("21/01/2005")
            msubtot=cupones->total
            mtotal=msubtot/(1+cupones->comision)
            mcomision=round((msubtot-mtotal),2)
            manticli:= mcomision
            if cupones->fecalt>ctod("12/11/2007")
               mtotal:= int(cupones->total-(mcomision*0.70))
	    else   
               mtotal:= int(cupones->total-(mcomision/2))
	    endif   
            if cupones->fecalt>=ctod("26/09/2006")
               //redondear el capital de 5 en 5
               auxi:= val(substr(str(mtotal,10,2),7,1))
               do case
               case auxi==0
                  xsuma:= 0
               case auxi==1
                  xsuma:= -1
               case auxi==2
                  xsuma:= -2
               case auxi==3
                  xsuma:= 2
               case auxi==4
                  xsuma:= 1
               case auxi==5
                  xsuma:= 0
               case auxi==6
                  xsuma:= -1
               case auxi==7
                  xsuma:= -2
               case auxi==8
                  xsuma:= 2
               case auxi==9
                  xsuma:= 1
               endcase
            else
               xsuma:= 0
            endif
            mtotal+= xsuma
            mcomision= round(msubtot-mtotal,2)
         else
            msubtot=cupones->total
            mtotal=msubtot/(1+cupones->comision)
            mcomision=msubtot-mtotal
         endif
      else
         msubtot=cupones->total
         mtotal=0
         mcomision=msubtot
      endif
   otherwise
      mcomision:= cupones->total-cupones->montobase
      mtotal:= cupones->montobase
   endcase
   /*
   ? "       Capital:",str(mtotal,10,2)
   ? "       Interes:",str(mcomision,10,2)
   */
   
   rta:= ((((mtotal+mcomision)/mtotal)-1)/cupones->cuotas)*100

return rta


function mkdir(d)
__run("mkdir "+d)
__run("chmod 777 "+d)
return

Function getmoramutuo()
local rta:= 0 //es la mora expresada en la unidad de medida que tiene el credito
//ej: si el credito es quincenal son las quincenas de atrazo
if alltrim(credpren->periodo)=="VARIABLE"	      
   GetDatosM2(,,,,,@rta)   
else
   if credpren->ti==0
      //son creditos que tienen un capital que se liquida todos los meses
      GetDatosM(,,,,,@rta)   
   else
      //son creditos que vencen cuota por cuota
      GetDatosM2(,,,,,@rta)   
   endif
endif
Return rta

Function GetDatosM(aCuotas,xsaldocap,xsaldoint,xsaldogto,xsaldopun,xmora)
Local xpvto
local i
local auxd
local auxint
local xdias
local auxpuni

xmora:= 0
xcred:= credpren->id

acuotas:= {}

xpvto:= credpren->pvto
for i:= 1 to credpren->plazo

              // ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 1 cuota
              // ï¿½ ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 2 saldo intereses
              // ï¿½ ï¿½ ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 3 saldo gastos
              // ï¿½ ï¿½ ï¿½ ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 4 saldo punitorios
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 5 ultimo pago
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 6 vencimiento
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 7 punitorios generados
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½  ï¿½ï¿½ï¿½ï¿½ï¿½ 8 Liquidada
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½  ï¿½
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½  ï¿½
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½  ï¿½
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½  ï¿½
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½  ï¿½
              aAdd(aCuotas,{i,0,0,0,ctod(''),xpvto,0,"N",{},0})

   auxd:= (xpvto-day(xpvto)+35)     ///con esto sumamos un mes
   xpvto:= auxd-day(auxd)+day(xpvto)
endfor

xsaldocap:= 0
xsaldoint:= 0
xsaldogto:= 0
xsaldopun:= 0

ctactecp->(dbSetOrder(1))
ctactecp->(dbSeek(str(xcred,10),.f.))
while ctactecp->(!eof() .and. cred_id==xcred)

   do case
   case ctactecp->codint=="CAPIT" .or. ctactecp->codint=="PAGOC"
      xsaldocap+= ctactecp->debe-ctactecp->haber
   case ctactecp->codint=="INTER"

      xsaldoint+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,2]+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,8]:= "S"

   case ctactecp->codint=="PAGOI"

      xsaldoint+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,2]+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,5]:= ctactecp->fecha

   case ctactecp->codint=="GTOAD"

      xsaldogto+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,3]+= ctactecp->debe-ctactecp->haber

   case ctactecp->codint=="PAGOG"

      xsaldogto+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,3]+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,5]:= ctactecp->fecha

   case ctactecp->codint=="PUNIT"

      xsaldopun+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,4]+= ctactecp->debe-ctactecp->haber

   case ctactecp->codint=="PAGOP"

      xsaldopun+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,4]+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,5]:= ctactecp->fecha

   endcase
   ctactecp->(dbSkip())
enddo
xsenmora:= .t.

for i:= 1 to len(aCuotas)
   if acuotas[i,8]=="N"
      //cuota no liquidada
      if aCuotas[i,6]<=mydate()
         
         //es una cuota vencida
         //calcular los intereses y gastos de la misma

         if mydate() > acuotas[i,6] .and. xsenmora
	    xsenmora:= .f.
	    //cuota vencida y con saldo
	    //calcular cuantos periodos lleva vencida
	    xpvto:= aCuotas[i,6]
            while .t.
               xmora++
               auxd:= (xpvto-day(xpvto)+35)     ///con esto sumamos un mes
               xpvto:= auxd-day(auxd)+day(xpvto)
   	       if xpvto>=mydate()
	          exit
	       endif
	    enddo
	 endif       
	 
         if credpren->bcra==0
            auxint:= CalcInteres(xsaldocap,credpren->tav,1)
	 else
            auxint:= CalcInteres(xsaldocap,credpren->tav,cpparam->bcram/credpren->bcra)
	 endif

         xsaldoint+= auxint
         aCuotas[i,2]+= auxint
         aCuotas[i,8]:= "X"

         xsaldogto+= credpren->gastosadm*1.21
         aCuotas[i,3]+= credpren->gastosadm*1.21

         //calculo punitorios sobre el saldo del interes + gastos
         xdias:= mydate()-acuotas[i,6]
	 if xdias>0 .and. round(auxint+credpren->gastosadm,2)>0
            auxpuni:= round((auxint+(credpren->gastosadm*1.21))*(((credpren->tpm/30)*xdias)/100),2)
	 else
	    auxpuni:= 0
	 endif
         acuotas[i,4]:= auxpuni
         acuotas[i,7]+= auxpuni
         xsaldopun+= auxpuni

      else
         //primer cuota a vencer
         //si no hay saldo interes ni gastos ni punitorios
         //agregar cuota
         if xsaldoint+xsaldogto+xsaldopun<=0
	    if credpren->bcra==0
               auxint:= CalcInteres(xsaldocap,credpren->tav,1)
            else
               auxint:= CalcInteres(xsaldocap,credpren->tav,cpparam->bcram/credpren->bcra)
	    endif
            xsaldoint+= auxint
            aCuotas[i,2]+= auxint
            aCuotas[i,8]:= "X"

            xsaldogto+= credpren->gastosadm*1.21
            aCuotas[i,3]+= credpren->gastosadm*1.21

         endif
         exit

      endif
   else
      //cuota liquidada
      xsaldocta:= round(aCuotas[i,2]+aCuotas[i,3]+aCuotas[i,4],2)
      if xsaldocta>0 //con saldo
         if mydate() > acuotas[i,6] .and. xsenmora
	    xsenmora:= .f.
	    //cuota vencida y con saldo
	    //calcular cuantos periodos lleva vencida
	    xpvto:= aCuotas[i,6]
            while .t.
               xmora++
               auxd:= (xpvto-day(xpvto)+35)     ///con esto sumamos un mes
               xpvto:= auxd-day(auxd)+day(xpvto)
   	       if xpvto>=mydate()
	          exit
	       endif
	    enddo
	 endif       
	 
         xdias:= mydate()-max(acuotas[i,6],acuotas[i,5])
	 if xdias>0
            acuotas[i,4]+= round(xsaldocta*(((credpren->tpm/30)*xdias)/100),2)
            acuotas[i,7]+= round(xsaldocta*(((credpren->tpm/30)*xdias)/100),2)
            xsaldopun+= acuotas[i,4]
	 endif
      endif
   endif
endfor

Function CalcInteres(cap,t,v)
local rta:= 0
local sac:= 0
v:= round(v,2)
if v<1
   v:= 1
endif
t:= t*v
rta:= (cap*((t/12)/100))*1.21
Return round(rta,2)


Function GetDatosM2(aCuotas,xsaldocap,xsaldoint,xsaldogto,xsaldopun,xmora)
Local xpvto
local i
local auxd
local auxint
local xdias
local auxpuni
local mdocum:= 0
local mcuota:= 0
local mcuotc:= 0
local mcuoti:= 0
local xcred

xmora:= 0

acuotas:= {}
mdocum:= credpren->(capital*(1+(ti/100)))
mcuota:= mdocum/credpren->plazo
mcuotc:= credpren->(capital/plazo)
mcuoti:= mcuota-mcuotc
saldocc:= mdocum
xcred:= credpren->id

xpvto:= credpren->pvto
for i:= 1 to credpren->plazo

              // ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 1 cuota
              // ï¿½ ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 2 saldo intereses
              // ï¿½ ï¿½ ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 3 saldo gastos
              // ï¿½ ï¿½ ï¿½ ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 4 saldo punitorios
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 5 ultimo pago
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 6 vencimiento
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ï¿½ 7 punitorios generados
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½  ï¿½ï¿½ï¿½ï¿½ï¿½ 8 Liquidada
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½  ï¿½     9 Movimientos en la ctacte
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½  ï¿½    10 saldo de capital
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½  ï¿½
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½  ï¿½
              // ï¿½ ï¿½ ï¿½ ï¿½        ï¿½     ï¿½ ï¿½  ï¿½
   if alltrim(credpren->periodo)=="VARIABLE"	      
      if cpcuotas->(dbseek(str(credpren->id)+str(i,3),.f.))
         mcuota:= cpcuotas->monto
         mcuotc:= round(mcuota/credpren->(1+(ti/100)),2)
         mcuoti:= round(mcuota-mcuotc,2)
         xpvto:= cpcuotas->vto
      endif          
   endif

   aAdd(aCuotas,{i,mcuoti,0,0,ctod(''),xpvto,0,"S",{},mcuotc})

   do case
   case alltrim(credpren->PERIODO)=="MENSUAL"
      auxd:= (xpvto-day(xpvto)+35)     ///con esto sumamos un mes
      xpvto:= auxd-day(auxd)+day(xpvto)
   case alltrim(credpren->PERIODO)=="QUINCENAL"
      if xpvto<15
         xpvto+= 15
      else
         xpvto-= 15
         auxd:= (xpvto-day(xpvto)+35)     ///con esto sumamos un mes
         xpvto:= auxd-day(auxd)+day(xpvto)
      endif	 
   case alltrim(credpren->PERIODO)=="SEMANAL"
      xpvto+= 7
   endcase
endfor

xsaldocap:= credpren->capital
xsaldoint:= mdocum-credpren->capital
xsaldogto:= 0
xsaldopun:= 0

ctactecp->(dbSetOrder(1))
ctactecp->(dbSeek(str(xcred,10),.f.))
while ctactecp->(!eof() .and. cred_id==xcred)

   do case
   case ctactecp->codint=="PAGOC"
      xsaldocap+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,10]+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,5]:= ctactecp->fecha
      aAdd(aCuotas[ctactecp->cuota,9],ctactecp->(recno()))

   case ctactecp->codint=="PAGOI"

      xsaldoint+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,2]+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,5]:= ctactecp->fecha
      aAdd(aCuotas[ctactecp->cuota,9],ctactecp->(recno()))

   case ctactecp->codint=="GTOAD"

      xsaldogto+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,3]+= ctactecp->debe-ctactecp->haber
      aAdd(aCuotas[ctactecp->cuota,9],ctactecp->(recno()))

   case ctactecp->codint=="PAGOG"

      xsaldogto+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,3]+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,5]:= ctactecp->fecha
      aAdd(aCuotas[ctactecp->cuota,9],ctactecp->(recno()))

   case ctactecp->codint=="PUNIT"

      xsaldopun+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,4]+= ctactecp->debe-ctactecp->haber
      aAdd(aCuotas[ctactecp->cuota,9],ctactecp->(recno()))

   case ctactecp->codint=="PAGOP"

      xsaldopun+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,4]+= ctactecp->debe-ctactecp->haber
      aCuotas[ctactecp->cuota,5]:= ctactecp->fecha
      aAdd(aCuotas[ctactecp->cuota,9],ctactecp->(recno()))

   endcase
   ctactecp->(dbSkip())
enddo

xsenmora:= .t.

for i:= 1 to len(aCuotas)
      //cuota liquidada
      if alltrim(credpren->periodo)=="VARIABLE"	      
         if cpcuotas->(dbseek(str(credpren->id)+str(i,3),.f.))
            mcuota:= cpcuotas->monto
	 endif
      endif
      xsaldocta:= round(aCuotas[i,2]+aCuotas[i,3]+aCuotas[i,4]+aCuotas[i,10],2)
      scuota:= mcuota
      for c:= 1 to len(aCuotas[i,9])       
	 ctactecp->(dbgoto(aCuotas[i,9,c]))
	 scuota+= ctactecp->(debe-haber)
	 saldocc+= ctactecp->(debe-haber)
      endfor

      if xsaldocta>0 //con saldo
         if mydate() > acuotas[i,6] .and. xsenmora
	    xsenmora:= .f.
	    //cuota vencida y con saldo
	    //calcular cuantos periodos lleva vencida
	    xpvto:= aCuotas[i,6]
	    do case
            case alltrim(credpren->PERIODO)=="VARIABLE"
	       while .t.
	          xmora++
                  auxd:= (xpvto-day(xpvto)+35)     ///con esto sumamos un mes
                  xpvto:= auxd-day(auxd)+day(xpvto)
		  if xpvto>=mydate()
		     exit
		  endif
	       enddo	    
            case alltrim(credpren->PERIODO)=="MENSUAL"
	       while .t.
	          xmora++
                  auxd:= (xpvto-day(xpvto)+35)     ///con esto sumamos un mes
                  xpvto:= auxd-day(auxd)+day(xpvto)
		  if xpvto>=mydate()
		     exit
		  endif
	       enddo
            case alltrim(credpren->PERIODO)=="QUINCENAL"
	       while .t.
	          xmora++
                  if xpvto<15
                     xpvto+= 15
                  else
                     xpvto-= 15
                     auxd:= (xpvto-day(xpvto)+35)     ///con esto sumamos un mes
                     xpvto:= auxd-day(auxd)+day(xpvto)
                  endif	 
		  if xpvto>=mydate()
		     exit
		  endif
	       enddo	  
            case alltrim(credpren->PERIODO)=="SEMANAL"
	       while .t.
	          xmora++
                  xpvto+= 7
		  if xpvto>=mydate()
		     exit
		  endif
	       enddo	  
            endcase
	 endif
         xdias:= mydate()-max(acuotas[i,6],acuotas[i,5])
	 if xdias>0
	    xxpuni:= round(xsaldocta*(((credpren->tpm/30)*xdias)/100),2)
            acuotas[i,4]+= xxpuni
            acuotas[i,7]+= xxpuni
            xsaldopun+= xxpuni
	    xsaldocta+= xxpuni
	    scuota+= xxpuni
   	    saldocc+= xxpuni
	 endif
      else    	 
         acuotas[i,8]:= "N"
      endif
endfor
return


Function sendsms(xdni)

   scr:= saveScreen()

   nComp:= 1
   lComp:= {"Todas     ",;
            "Movistar  ",;
            "ex Unifon ",;
	    "ex Movicom",;
	    "Personal  ",;
	    "CTI GSM   ",;
	    "CTI CDMA  ",;
	    "Nextel    "}

   cComp:= {"Todas",;
            "sms.movistar.net.ar",;
            "emocion.net.ar",;
            "movimensaje.com.ar",;
            "personal-net.com.ar",;
            "sms.ctimovil.com.ar",;
            "infotext.cti.com.ar",;
            "nextel.net.ar"}

   nPref:= 351
   nCelu:= 0
   cTitu:= Space(10)
   cMensaje:= Space(120)
   if xdni<>nil
      if mae_cli->(cmpreturn(xdni,,1,.f.))
         xte:= alltrim(mae_cli->telefono)
	 xte2:= ""
	 for c:= 1 to len(xte)
	    if isdigit(substr(xte,c,1))
	       xte2+= substr(xte,c,1)
	    endif   
	 endfor    
	 if left(xte2,1)=="0"
	    nPref:= val(left(xte2,4))
	    if val(substr(xte2,5,2))==15
  	       nCelu:= val(substr(xte2,7))
	    else   
  	       nCelu:= val(substr(xte2,5))
	    endif  
	 else    
	    if val(substr(xte2,1,2))==15
  	       nCelu:= val(substr(xte2,3))
	    else   
  	       nCelu:= val(substr(xte2,1))
	    endif  
	 endif
      endif
   endif
   
   nRecu(4,5,18,70)
   if xdni<>nil
      @ 5,6 Say "Telefono Original: "+xte
   endif      
   @ 6,6 Say "Prefijo (sin el 0):" Get nPref Picture "9999"
   @ 7,6 Say "Numero (sin el 15):" Get nCelu Picture "99999999"

   @ 8,24,15,52 Get nComp  LISTBOX lComp  CAPTION "Empresa:" 
   
   @16,6 Say "Titulo:" Get cTitu Picture "@!"
   @17,6 Say "Mensaje:" Get cMensaje Picture "@!@S40"
   Read

   if nComp>1
      smail:= alltrim(str(nPref))+alltrim(str(nCelu))+"@"+alltrim(cComp[nComp])
   
      to:= '"to='
      to+= "'"+alltrim(smail)+"'"
      to+= '"'
   else

      to:= '"to='
      to+= "'"
      
      For c:= 2 to len(cComp)

          smail:= alltrim(str(nPref))+alltrim(str(nCelu))+"@"+alltrim(cComp[c])
   
          to+= alltrim(smail)
	  if c<len(cComp)
  	     to+= ", "
	  endif     
      endfor
      to+= "'"
      to+= '"'
   
   endif      
   
   sj:= alltrim(cTitu)
   
   _mail:= '/usr/bin/thunderbird '

   __run(_mail+" -compose "+to+",subject='"+sj+"',body="+alltrim(cMensaje))

   restore screen from scr

Return

Procedure GraboDepCE()
//buscar el primer dia que no tengo el deposito echo
local ar1:= 0
local rrr:= 5
local xerror:= .f.
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xfec1:= ctod("26/07/2007")
nRecu(5,5,20,70)
While .t.
   xerror:= .t.
   arqueos->(dbsetorder(2))
   arqueos->(dbseek(dtos(xfec1),.f.))   
   while arqueos->(!eof())
      if empty(arqueos->fdepce)
         xfec1:= arqueos->fecha  
	 xerror:= .f.
	 exit
      endif      
      arqueos->(dbskip())
   enddo
   if xerror
      Error("No Hay Depositos Pendientes")
      exit
   endif
   arqueos->(dbseek(dtos(xfec1),.f.))   
   while arqueos->(!eof() .and. fecha==xfec1)
      if empty(arqueos->fdepce)
         ximporte:= 0
	 rrr++
         @ rrr,6 Say "Caja: "+str(arqueos->caja,2)+" Fecha "+dtoc(xfec1)+":" Get ximporte Picture "9999999.99" Valid ximporte==arqueos->cobexp
         read
	 if lastkey()==13
	    arqueos->(nrlock())
	    arqueos->fdepce:= mydate()
	    arqueos->(dbunlock())
	    arqueos->(dbcommit())
	 endif
	 if lastkey()==27
	    exit
         endif
      endif	 
      arqueos->(dbskip())
   enddo   
   if lastkey()==27
      exit
   endif
   xfec1:= arqueos->fecha
   if arqueos->(eof())
      exit
   endif
EndDo
Return

Procedure ListarDepCE()
//buscar el primer dia que no tengo el deposito echo
local ar1:= 0
local rrr:= 5
local xerror:= .f.
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xfec1:= fstday(mydate())
xfec2:= mydate()
while .t.
   nrecu(5,5,10,70)
   @ 6,6 Say "Desde:" Get xFec1 valid xFec1>=ctod("26/07/2007")
   @ 7,6 Say "Hasta:" Get xFec2 valid xFec2>=xFec1
   Read
   if lastkey()==27
      exit
   endif
   //xfec1:= ctod("26/07/2007")
   startprn(,1)
   ? "Listado de Cobranza de Cobro Express"
   ? "Periodo:",xFec1,xFec2
   ? "Fecha      Caja 1   Fec.Dep.   Caja 2   Fec.Dep."
   xtot:= {0,0}
   aFechas:= {}
   arqueos->(dbsetorder(2))
   arqueos->(dbseek(dtos(xfec1),.t.))
   while arqueos->(!eof() .and. fecha<=xfec2)
     xpos:= aScan(aFechas,{|x| x[1]==arqueos->fecha})
     if xpos==0
        aAdd(aFechas,{arqueos->fecha,{0,ctod("")},{0,ctod("")}})
	xpos:= len(aFechas)
     endif
     aFechas[xpos,arqueos->caja+1,1]+= arqueos->cobexp
     aFechas[xpos,arqueos->caja+1,2]+= arqueos->fdepce
     xtot[arqueos->caja]+= arqueos->cobexp
     arqueos->(dbskip())
   EndDo
   arqueos->(dbsetorder(1))
   for xpos:= 1 to len(aFechas)
      ? aFechas[xpos,1],str(aFechas[xpos,2,1],10,2),aFechas[xpos,2,2],str(aFechas[xpos,3,1],10,2),aFechas[xpos,3,2]
   endfor
   ? "Total   ",str(xtot[1],10,2),"        ",str(xtot[2],10,2)
   eject
   endprn()
enddo
Return

Function GetTotalPE(c,f)
/* c es el numero de caja
si c esta en cero retorna un array con los valores
si no retorna un array con un solo registro con el valor
por otra parte registra en una base de datos los valores registrados
*/
local rta:= {}
local i
if f==nil .or. f==mydate()
   if c==0
      aadd(rta,{2,tpe(2)})
      aadd(rta,{4,tpe(4)})
   else
      aadd(rta,{c,tpe(c)})
   endif
   for i:= 1 to len(rta)
       if rta[i,2,4]<>nil
          //sin error
          if !reg_pe->(dbseek(dtos(rta[i,2,2])+str(rta[i,1],4)+rta[i,2,3],.f.))
             reg_pe->(ndbappend())
	     reg_pe->suc:= rta[i,1]
	     reg_pe->boca:= rta[i,2,1]
	     reg_pe->fecha:= rta[i,2,2]
	     reg_pe->hora:= rta[i,2,3]
   	     reg_pe->total:= rta[i,2,4]
   	     reg_pe->carga:= rta[i,2,5]
          endif	
       endif   
   endfor
else
   if c==0
      if reg_pe->(dbseek(dtos(f)+str(2,4),.f.,.t.))
         reg_pe->(aadd(rta,{2,{boca,fecha,hora,total,carga}}))
      else	 
         aadd(rta,{2,{0,ctod(""),"",nil,nil}})
      endif	 
      if reg_pe->(dbseek(dtos(f)+str(4,4),.f.,.t.))
         reg_pe->(aadd(rta,{4,{boca,fecha,hora,total,carga}}))
      else	 
         aadd(rta,{4,{0,ctod(""),"",nil,nil}})
      endif
   else
      if reg_pe->(dbseek(dtos(f)+str(c,4),.f.,.t.))
         reg_pe->(aadd(rta,{c,{boca,fecha,hora,total,carga}}))
      else	 
         aadd(rta,{c,{0,ctod(""),"",nil,nil}})
      endif	 
   endif
endif
Return rta

Function tpe(c)
local buff
local xpos:= 0
local rta:= {}
local xfecha:= ""
local xhora:= ""
local xboca:= 0
local xtotal
local auxbuff
local auxhora
local auxampm
local xcarga
if c==2
   /*
   if !file('/mnt/pe'+str(c,1)+'/ResumenTran.txt')
      __run('mount /mnt/pe'+str(c,1))
   endif
   buff:= memoread('/mnt/pe'+str(c,1)+'/ResumenTran.txt')
   */
   buff:= memoread('/datos/sistema/res1.txt')
else
   buff:= memoread('/datos/sistema/resumentran.txt')
endif
xpos:= at('BOCA:',buff)
if xpos>0
   xboca:= val(substr(buff,xpos+6,4))
endif
xpos:= at('FECHA:',buff)
if xpos>0
   xfecha:= ctod(substr(buff,xpos+7,8))
   xhora := substr(buff,xpos+16,13)
   auxampm:= substr(xhora,10,4)
   auxhora:= val(left(xhora,2))
   if auxampm=="a.m."
      if auxhora==12
         auxhora:= 0
      endif
   else
      if auxampm=="p.m."
         if auxhora<>12
            auxhora+= 12
         endif
      endif
   endif
   xhora:= strzero(auxhora,2)+substr(xhora,3,6)
endif
xpos:= at('TOTALES',buff)
if xpos>0
   auxbuff:= substr(buff,xpos+7)
   xpos:= at('$',auxbuff)
   if xpos>0
      auxbuff:= substr(auxbuff,xpos+1)
      xpos:= at('.',auxbuff)
      if xpos>0
         xtotal:= val(substr(auxbuff,1,xpos+2))
      endif
   endif
else
   //posiblemente si no hay transacciones
   xpos:= at('No se realizaron transacciones',buff)
   if xpos>0
      xtotal:= 0
      xcarga:= 0
   endif
endif

xcarga:= 0
xpos:= at('CARGA EXPRESS',buff)
if xpos>0
   auxbuff:= substr(buff,xpos+13)
   xpos:= at('$',auxbuff)
   if xpos>0
      auxbuff:= substr(auxbuff,xpos+1)
      xpos:= at('.',auxbuff)
      if xpos>0
         xcarga:= val(substr(auxbuff,1,xpos+2))
      endif
   endif
endif

Return {xboca,xfecha,xhora,xtotal,xcarga}

Procedure LstSegVida()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
startprn(,1)
segvida->(dbsetorder(2))
segvida->(dbgotop())
while segvida->(!eof())
    ? segvida->id,segvida->titular,mae_cli->(cmpreturn(segvida->titular,{|| nombre},1,.f.))
    segvida->(dbskip())
enddo
segvida->(dbsetorder(1))
eject()
endprn()

Return

Function versegvida(x)
local rta:= .f.

if defunc->(cmpreturn(x,,1,.f.))
   rta:= .t.
   sv1:= ""
   do case
   case defunc->segvida=="A"
      sv1:= "Seguro Tarj Activo" 
   case defunc->segvida=="R"
      sv1:= "Seguro Tarj Rechazado" 
   case defunc->segvida=="N"
      sv1:= "Sin Tarj Seguro" 
   endCase
   do case
   case defunc->Pagado=="S"
      sv1+= "-Pagado ("+alltrim(str(defunc->(ajuste+dajuste),10,2))+")"
   case defunc->Pagado=="N"
      sv1+= "-No Pagado."
   endcase
   sv2:= alltrim(defunc->obs)+"-"+n_whoami(defunc->userid)+"-"+dtoc(defunc->fecha)
   Error("Cliente Fallecio el "+dtoc(defunc->fallecio),sv1,sv2)
   if !empty(defunc->codop)
      Error("Credito con seguro de vida",defunc->(codop+str(nrocred)))
   endif
else
   //agregado 16 nov 2022
   if mae_cli->(cmpreturn(x,,1,.f.)) .and. !empty(mae_cli->fecdef)
      Error("Cliente Fallecio el "+dtoc(mae_cli->fecdef))
   endif
endif
Return rta

Procedure CargaFallecido()
local pcre:= ""
if !n_Login()
   Return
endif
xxdni:= _ultdni
xff:= ctod("")
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "DNI:" Get xxdni Picture "99999999" valid ayucli(@xxdni) .and. empty(mae_cli->fecdef)
   @ 7,6 Say "FALLECIO EL:" get xff valid !empty(xff) .and. xff<=mydate() 
   Read
   if lastkey()==27
      exit
   endif
   @ 7,6 Say "Cliente: "+mae_cli->nombre
   if xff<mydate()-365
      if confirm("Fecha de defuncion ("+dtoc(xff)+") demasiado antigï¿½a.",{"Volver","Continuar"})<>2
         loop
      endif
   endif
   if versegvida(xxdni)
      Loop
   endif
   mae_cli->(nrlock())
   mae_cli->fecdef:= xff
   mae_cli->(dbcommit())
   mae_cli->(dbunlock())
enddo
return

Procedure SegVidaFallecido()
local pcre:= ""
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif


xxdni:= _ultdni
xff:= ctod("")
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "DNI:" Get xxdni Picture "99999999" valid ayucli(@xxdni)
   @ 7,6 Say "FALLECIO EL:" get xff valid !empty(xff) .and. xff<=mydate()
   Read
   if lastkey()==27
      exit
   endif
   @ 7,6 Say "Cliente: "+mae_cli->nombre
   if xff<mydate()-365
      if confirm("Fecha de defuncion ("+dtoc(xff)+") demasiado antigï¿½a.",{"Volver","Continuar"})<>2
         loop
      endif
   endif
   if versegvida(xxdni)
      Loop
   endif
   mae_cli->(nrlock())
   mae_cli->fecdef:= xff
   defunc->(ndbappend())
   defunc->userid:= N_USERID()
   defunc->fecha:= mydate()
   defunc->dni:= xxdni
   defunc->fallecio:= xff
   ///boletin por fallecido
   ///y si es titular bloquear los adicionales
   if tarjetas->(cmpreturn(xxdni,,1,.f.))
      boleAutom(14,xxdni,tarjetas->dni<>tarjetas->titular,tarjetas->ntarj) //por fallecido //tambien se bloquean los adicionales si es un titular
   endif	 
   
   ///ver si este dni tiene credito con seguro de vida
   xcreditook:= .f.
   mae_cred->(dbsetorder(1))
   mae_cred->(dbseek(xxdni,.f.))
   while mae_cred->(!eof() .and. mae_cred->codsolic==xxdni)
      if mae_cred->seguro<>0
         xerror:= .f.
	 xcreditook:= .f.
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
	    if caj_cred->fecha>=xff
	       xactivo:= .t.
	    else
	       xactivo:= .f.
	    endif 
	 else
	    xactivo:= .t.
	 endif    
	 if xactivo
	    if mae_cred->cuotadeu>0
	       //es un credito no cancelado
	       //ver si tiene el credito al dia y el seguro al dia antes del fallecimiento
	       for ccc:= 1 to mae_cred->cuotas
	           //ver el vencimiento
		   if mae_cred->fecalta>=ctod("13/03/2013")
		      __xok:= VencimCuot(ccc)<xff
		   else
		      __xok:= ccc==1 .or. VencimCuot(ccc)<xff
		   endif
		   if __xok
		      //si es la primer cuota o si la cuota esta vencida
		      //en el momento de la defuncion entonces tiene que estar paga
		      //antes de la defuncion
 	              xsaldocta:= mae_cred->impcuota
		      if ccc<mae_cred->cuotas
  		         xseguro:= mae_cred->seguro
		      else
		         xseguro:= 0
		      endif
		      cta_cte->(dbseek(mae_cred->(codop+str(nrocred))+str(ccc,2),.f.))
		      while cta_cte->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred .and. cuota==ccc)
                         if cta_cte->fecalt<xff		   
		            if alltrim(cta_cte->userid)=="SEG"
		               if cta_cte->codint==2
  		                  xseguro-= cta_cte->haber
		               endif	    
		            else
  		               xsaldocta+= cta_cte->(debe-haber)
		            endif
		         endif
		         cta_cte->(dbskip())
		      enddo
		      xerror:= .f.
		      if round(xsaldocta,2)>=0.01
		         Error("Cuota "+str(ccc,2),"No esta cancelada al momento de la defuncion")
			 xerror:= .t.
			 exit
		      endif
		      if round(xseguro,2)>=0.01
		         Error("Cuota del seguro "+str(ccc,2),"No esta cancelada al momento de la defuncion")
                         xerror:= .t.			 
			 exit
		      endif
		   endif
	       endfor      
	       if !xError
     	          xcreditook:= .t.
		  Error("Credito "+mae_cred->(codop+str(nrocred)),"Con seguro de vida ok","emitir recibo de cancelacion")
		  exit
	       endif
	    else
	       //Credito cancelado
	       xerror:= .t.   
	    endif	    
	 else
	    //Credito no esta en cartera activa
	    xerror:= .t.    
	 endif
      endif
      mae_cred->(dbskip())
   enddo
   if xcreditook
      defunc->codop:= mae_cred->codop
      defunc->nrocred:= mae_cred->nrocred
      pcre:= mae_cred->(codop+str(nrocred))
   endif
   /// fin de ver el credito
   if !(tarjetas->(cmpreturn(xxdni,,1,.f.)) .and. tarjetas->titular==tarjetas->dni)
      defunc->segvida:= "N" 
      defunc->PAGADO:= "N"
      defunc->OBS:= "CLIENTE NO ES TITULAR DE UNA TARJETA."
      dbunlockall()
      dbcommitall()
      Error("Cliente no es titular de una tarjeta")
      loop
   endif   
   
   lcontinuar:= .f.
   xgestion:= 0
   afechas:= {}
   segvida->(dbsetorder(2))
   if segvida->(dbseek(xxdni,.f.))
      xgestion:= segvida->id
      //fecha que entro en el seguro de vida
      aAdd(aFechas,{dtos(segvida->fecha)+"."+space(6),dtos(mydate())+"."+space(6)})
      movsv->(dbsetorder(1))
      movsv->(dbseek(xgestion,.f.))
      while movsv->(!eof() .and. id==xgestion)
         aFechas[len(aFechas),2]:= movsv->fh
         aAdd(aFechas,{dtos(movsv->fecha)+"."+strtran(movsv->hora,":",""),dtos(mydate())+"."+space(6)})
         movsv->(dbskip())
      enddo
      if !empty(segvida->fh)
         aFechas[len(aFechas),2]:= segvida->fh
      endif

      xpos:= ascan(aFechas,{|x| left(x[1],8) < dtos(xff) .and. left(x[2],8) > dtos(xff) })
      for iii:= 1 to len(aFechas)
          Error("Seguro de Vida","Desde:"+s2d(left(aFechas[iii,1],8)),"Hasta"+s2d(left(aFechas[iii,2],8)))
      endfor      
      if xpos>0
         //entonces en ese periodo estaba asegurado
	 defunc->segvida:= "A" //ACTIVO
         Error("Persona con seguro de vida activo","Ver si pago el resumen de ese mes")
         lcontinuar:= .t.
      else
         //no estaba asegurado
	 defunc->segvida:= "R" //RECHAZADO
         Error("Persona con seguro de vida rechazado en ese periodo")
         lcontinuar:= .f.
      endif
   else
      defunc->segvida:= "N" //NO TIENE SEGURO DE VIDA
      Error("Persona no tiene seguro de vida")
   endif
   segvida->(dbsetorder(1))

   if lcontinuar
      //ver si esta pago el resmuen que vencio cuando fallecio
      lajustar:= .f.
      cierres->(dbsetorder(2))
      cierres->(dbseek(xff,.t.))
      pmes:= cierres->mes
      pano:= cierres->ano
      proxcierre:= cierres->feccierre
      cierres->(dbsetorder(1))
      liquida->(dbsetorder(2))
      if liquida->(dbseek(str(xxdni,8)+str(pano,4)+str(pmes,2),.f.))
         //este es el ultimo resumen que se emitio antes de fallecer la persona
         //ver si esta pago el 100% (*1)
         //si no esta pago
         //ver si en la fecha de fallecimiento el resumen estaba vencido
         //si no estaba vencido
         //ver si esta pago el 100% del resumen anterior (*2)
         //(*1)
         if liquida->(sald_act+dsald_act)>0
            _xp:= liquida->((pagomin-5)/100)
            xsaldores:= liquida->(sald_act+dsald_act)*_xp
            cta_tarj->(dbSetOrder(1))
            cta_tarj->(dbSeek(str(xxdni,8)+dtos(liquida->feccierre+1),.t.))
            while cta_tarj->(!Eof() .and. titular==xxdni .and. fecmov<=proxcierre)
               if str(cta_tarj->codint,2)$"^ 2^ 6^10^12^13^" //ver aca
                  xsaldores+= cta_tarj->(debe-haber)
               endif
               cta_tarj->(dbSkip())
            endDo
            if xsaldores>0
               //quiere decir que no puso el saldo en cero
               //entonces ver si el monto estaba vencido en el monento en que
               //la persona fallecio
	       if xff > liquida->fecvenc
	          //cuando la persona fallecio el resumen estaba vencido y con saldo
		  lajustar:= .f.
                  defunc->PAGADO:= "N"
		  defunc->RESVENC:= liquida->fecvenc 		  
		  defunc->OBS:= "RESUMEN VENCIDO CUANDO FALLECIO"
		  error("Cuando la persona fallecio","el resumen estaba vencido y con saldo")
	       else
	          //cuando la persona fallecio el resumen no estaba vencido
		  //buscar en el resumen anterior
		  proxcierre:= liquida->feccierre
		  liquida->(dbskip(-1))	  
                  _xp:= liquida->((pagomin-5)/100)
                  if liquida->titular==xxdni .and. liquida->(sald_act+dsald_act)>0
                     xsaldores:= liquida->(sald_act+dsald_act)*_xp
                     cta_tarj->(dbSetOrder(1))
                     cta_tarj->(dbSeek(str(xxdni,8)+dtos(liquida->feccierre+1),.t.))
                     while cta_tarj->(!Eof() .and. titular==xxdni .and. fecmov<=proxcierre)
                        if str(cta_tarj->codint,2)$"^ 2^ 6^10^12^13^" //ver aca
                           xsaldores+= cta_tarj->(debe-haber)
                        endif
                        cta_tarj->(dbSkip())
                     endDo
                     if xsaldores>0
                        defunc->PAGADO:= "N"
		        defunc->RESVENC:= liquida->fecvenc 		  
		        defunc->OBS:= "RESUMEN ANTERIOR NO SE PAGO"
		        error("el resumen vencido","no se pago")
			lajustar:= .f.
		     else
		        lajustar:= .t.
		     endif
		  else
		     //error el resuen anterior estaba pagado
		     lajustar:= .t.
		  endif
	       endif
	    else
	       lajustar:= .t.
	       //resumen pagado   
            endif
         else
            //si tiene saldo menor o igual que cero entonces esta pagado
            lajustar:= .t.
         endif
      else
         //si no hay liquidacion se asume que esta pagado
         lajustar:= .t.
      endif

      if lajustar
	 xdsaldotarj:= 0
	 xpsaldotarj:= 0
         cta_tarj->(dbSetOrder(1))
         cta_tarj->(dbSeek(str(xxdni),.f.))
         while cta_tarj->(!Eof() .and. titular==xxdni)
            if cta_tarj->moneda=="D"
               xDSaldoTarj+= cta_tarj->(debe-haber)
            else
               xPSaldoTarj+= cta_tarj->(debe-haber)
            endif
            cta_tarj->(dbSkip())
         endDo

         xsellaFut:= 0 //SellaFut(xxdni) //quitado el 2/09/2010 
         xAjuste:= -(xPSaldoTarj+xsellafut)
         xDAjuste:= -xDSaldoTarj
         if round(xAjuste,2)<>0
            cta_tarj->(ndbAppend())
            replace cta_Tarj->USERID  with "SEGURO"
            replace cta_Tarj->TITULAR with xxdni
            replace cta_Tarj->DNI     with xxdni
            replace cta_Tarj->NTARJ   with tarjetas->ntarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 13
            if xAjuste>0
               replace cta_Tarj->DEBE    with xAjuste
            else
               replace cta_Tarj->HABER   with abs(xAjuste)
            endif
            replace cta_Tarj->MONEDA  with "P"
            imputarj->(ndbappend())
            imputarj->titular := xxdni
            imputarj->ntarj := tarjetas->ntarj
            imputarj->codint:= 7
            imputarj->fecha:= myDate()
            imputarj->venc:= myDate()
            imputarj->ajustes:= -xAjuste
            ImputaMov(xxdni,tarjetas->ntarj,0,"","",0)
         endif
         if round(xDAjuste,2)<>0
            cta_tarj->(ndbAppend())
            replace cta_Tarj->USERID  with "SEGURO"
            replace cta_Tarj->TITULAR with xxdni
            replace cta_Tarj->DNI     with xxdni
            replace cta_Tarj->NTARJ   with tarjetas->ntarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 13
            replace cta_Tarj->MONEDA  with "D"
            if xDAjuste>0
               replace cta_Tarj->DEBE    with xDAjuste
            else
               replace cta_Tarj->HABER   with abs(xDAjuste)
            endif
            imputarj->(ndbappend())
            imputarj->titular := xxdni
            imputarj->ntarj := tarjetas->ntarj
            imputarj->codint:= 7
            imputarj->fecha:= myDate()
            imputarj->venc:= myDate()
            imputarj->ajustes:= -xDAjuste
            imputarj->moneda:= "D"
            ImputaMov(xxdni,tarjetas->ntarj,0,"","",0,," ",,"D")
         endif
         defunc->PAGADO:= "S"
	 defunc->OBS:= "SEGURO DE VIDA PAGADO"
	 defunc->AJUSTE:= xAjuste
	 defunc->DAJUSTE:= xDAjuste
	 defunc->BOLETIN:= "S"
         mae_cli->(nrlock())
         mae_cli->nomandardo:= .t.
         mae_cli->nomandartr:= .t.
         //boleAutom(14,xxdni,.t.,tarjetas->ntarj) //por fallecido
         dbunlockall()
         dbcommitall()
	 Error("SEGURO DE VIDA PAGADO","SALDO AJUSTADO:"+str(xAjuste+xDAjuste,10,2))
      endif
   endif
   if xcreditook
      //emitir recibo por el credito
      consulta(pcre,.t.)
   endif
   exit
enddo
Return

Procedure ConsSegVida()
if !n_Login()
   Return
endif

xxdni:= _ultdni
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "DNI:" Get xxdni Picture "99999999" valid ayucli(@xxdni) //.and. tarjetas->(cmpreturn(xxdni,,1,.f.)) .and. tarjetas->titular==tarjetas->dni
   Read
   if lastkey()==27
      exit
   endif
   @ 7,6 Say "Cliente: "+mae_cli->nombre
   xgestion:= 0
   segvida->(dbsetorder(2))
   if segvida->(dbseek(xxdni,.f.))
      xgestion:= segvida->id
      if empty(segvida->fh)   
         Error("Persona con seguro de vida activo")
      else
         Error("Persona con seguro de vida Rechazado",s2d(left(segvida->fh,8))+" "+h2h(substr(segvida->fh,10))+" x "+n_whoami(segvida->userid))
      endif
   else
      Error("Persona no fue notificada")
   endif
   segvida->(dbsetorder(1))
enddo 
Return


Procedure SegVida()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

xPer:= GetCAnt()

dfeccierre:= cierres->feccierre
dfecvencim:= cierres->fecvenc
cierres->(ordSetFocus(1))
cierres->(dbSkip(-1))
if cierres->(!bof())
   xCierreAnt:= cierres->FECCIERRE
   xVencAnt:=   cierres->FECVENC
   cierres->(dbSkip())
else
   xCierreAnt:= ctod('')
   xVencAnt:=   ctod('')
endif

xxdni:= _ultdni
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "DNI:" Get xxdni Picture "99999999" valid ayucli(@xxdni) //.and. tarjetas->(cmpreturn(xxdni,,1,.f.)) .and. tarjetas->titular==tarjetas->dni
   Read
   if lastkey()==27
      exit
   endif
   @ 7,6 Say "Cliente: "+mae_cli->nombre
   xgestion:= 0
   segvida->(dbsetorder(2))
   if segvida->(dbseek(xxdni,.f.))
      xgestion:= segvida->id
   else
      xop:= confirm("Persona no fue notificada",{"No hago nada","Acepta","Rechaza"})
      if xop==0 .or. xop==1
         Loop
      endif
      xgestion:= 0
      segvida->(dbsetorder(1))   
      segvida->(dbgobottom())
      xgestion:= segvida->id+1
      segvida->(ndbappend())
      segvida->dni:= xxdni
      segvida->titular:= xxdni
      segvida->id:= xgestion
      segvida->fecha:= mydate()
      segvida->notificado:= mydate()
      segvida->useridnoti:= n_userid()
      if xop==3
	 segvida->fh:= dtos(mydate())+"."+strtran(time(),":","")
	 segvida->userid:= n_userid()      
      endif
      segvida->(dbunlock())
      segvida->(dbcommit())
      startprint(pLaser,1)
      ?
      ?
      ? nExpande(empresa)
      ? nNegrita("Prï¿½stamos personales")
      ? "---------------------------------------------------------------------------"
      ? nExpande(direcc+" - "+telef)
      ?
      ?
      ? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
 
      ?
      ?
      ? nNegrita('                                              Nro de Gestion:'+str(xgestion,8,0))
      ?
      ? nNegrita('    Seï¿½or/a: '+mae_Cli->nombre)
      ?
      ?   
      if xop==3
         PrnPlantilla('segnotin.txt')          
      else
         PrnPlantilla('segnotis.txt')          
      endif
      EndPrint()
      Loop
   endif
   if empty(segvida->fh)   
      if confirm("Confirma Rechazo Seguro de Vida",{"Si","No"})==1
         xsv:= 0
         if tarjetas->(cmpreturn(xxdni,,1,.f.))
            /*
            esto sirve para descontar el seguro de vida
  	    xsv:= 0
	    cta_tarj->(dbsetorder(1))
	    cta_tarj->(dbseek(str(tarjetas->titular)+dtos(xCierreAnt+1),.t.))
	    while cta_tarj->(!eof() .and. titular==tarjetas->titular .and. fecmov<=dfeccierre)
               if alltrim(Cta_tarj->userid)=="SGV" .and. cta_tarj->codint==8
                  xsv+= cta_tarj->(debe-haber)
               endif
	       cta_tarj->(dbskip())
	       work()
	    enddo
	    if xsv<>0
               cta_Tarj->(ndbAppend())
               replace cta_Tarj->USERID  with "ASGV"
               replace cta_Tarj->TITULAR with tarjetas->titular
               replace cta_Tarj->DNI     with tarjetas->titular
               replace cta_Tarj->NTARJ   with tarjetas->nTarj
               replace cta_Tarj->FECALT  with myDate()
               replace cta_Tarj->FECMOV  with myDate()
               replace cta_Tarj->CODINT  with 12
               replace cta_Tarj->DEBE    with -xsv
               replace cta_Tarj->HABER   with 0
               replace cta_tarj->MONEDA  With "P"
	       cta_tarj->(dbunlock())
	       cta_tarj->(dbcommit())
               imputarj->(ndbappend())
               imputarj->titular := tarjetas->titular
               imputarj->ntarj := tarjetas->ntarj
               imputarj->codint:= 6
               imputarj->fecha:= myDate()
               imputarj->venc:= myDate()
               imputarj->gastos:= -xsv
               imputarj->moneda:= "P"
	       imputarj->(dbunlock())
	       imputarj->(dbcommit())
	    endif
	    */
	 endif 
         segvida->(nrlock())
         segvida->fh:= dtos(mydate())+"."+strtran(time(),":","")
         segvida->userid:= n_userid()
	 segvida->(dbunlock())
	 segvida->(dbcommit())
	    //imprimir la nota
            startprint(pLaser,1)
            ? nExpande(EMPRESA)
            ? PadR(Direcc,45)
            ? nComprime("Te."+Telef+" Email:"+mEmail)
	 
            ?
            ?
            ?
            ?
            ?
            ? nNegrita('                                              CORDOBA, '+strfec)
            ?
            ? nNegrita('    Estimado Cliente de Tarjeta Facil Card.   Nro de Gestion:'+str(xgestion,8,0))
            ?
            ? nNegrita('    Seï¿½or/a: '+mae_Cli->nombre)
	    if tarjetas->(cmpreturn(xxdni,,1,.f.))
               ? nNegrita('                                              USUARIO Nï¿½ '+tarjetas->ntarj)
	    else
	       ?
	    endif     
	    if xsv<>0
               ? nNegrita('                                           Monto Descontado: '+str(xsv,10,2))
	    endif
            ?
            ?   
            PrnPlantilla('nosegvid.txt')
            EndPrint()
      endif
   else
      if Confirm("S.V. rechazado "+s2d(left(segvida->fh,8))+" "+h2h(substr(segvida->fh,10))+" x "+n_whoami(segvida->userid),{"Continuar","Reactivar"})==2
         //registrar seguimiento
	 movsv->(ndbappend())
	 movsv->fecha:= mydate()
	 movsv->hora:= time()
	 movsv->id := segvida->id
	 movsv->fh:= segvida->fh
	 movsv->uid:= segvida->userid	 
	 movsv->userid:= n_userid()
         segvida->(nrlock())
         segvida->fh:= ""
         segvida->userid:= ""
	 segvida->(dbunlock())
	 segvida->(dbcommit())
         //imprimir la nota
         startprint(pLaser,1)
         ? nExpande(EMPRESA)
         ? PadR(Direcc,45)
         ? nComprime("Te."+Telef+" Email:"+mEmail)
	 
         ?
         ?
         ?
         ?
         ?
         ? nNegrita('                                              CORDOBA, '+strfec)
         ?
         ? nNegrita('    Estimado Cliente de Tarjeta Facil Card.   Nro de Gestion:'+str(xgestion,8,0))
         ?
         ? nNegrita('    Seï¿½or/a: '+mae_Cli->nombre)
         if tarjetas->(cmpreturn(xxdni,,1,.f.))
            ? nNegrita('                                              USUARIO Nï¿½ '+tarjetas->ntarj)
         else
            ?
         endif     
         ?
         ?   
         PrnPlantilla('segnotis.txt')
         EndPrint()

      endif
   endif
enddo 
Return

Function h2h(h)
return substr(h,1,2)+":"+substr(h,3,2)+":"+substr(h,5,2)

Function s2d(f)
return substr(f,7,2)+"/"+substr(f,5,2)+"/"+substr(f,1,4)


Procedure BorraCaja()
select tab_banc
set order to 2
select car_caja
set order to 3
dbGoTop()
While !Eof()
   xcod:= codigo
   esbanco:= xcod==810 //tab_banc->(dbseek(str(xcod,3),.f.))
   xsaldo:= 0
   while !Eof() .and. xcod==codigo .and. fecha<=ctod("30/06/2005")
      if esbanco
         xok:= concilia=="S"
      else
         xok:= .t.
      endif
      if xok
         xsaldo+= debe-haber
         nrlock()
         dbDelete()
      endif
      dbskip()
   enddo
   xinterno:= 1
   if xsaldo > 0
      xxActuCaja(xcod,ctod("30/06/2005"),xsaldo,0  ,"ASIENTO RESUMEN",0,0,.F.,,,xInterno)
   else
      xxActuCaja(xcod,ctod("30/06/2005"),0,-xsaldo  ,"ASIENTO RESUMEN",0,0,.F.,,,xInterno)
   endif
   select car_caja
   set order to 3
   dbSeek(str(xcod+1,3),.t.)
enddo
return

FUNCTION xxActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
local ca:= select()
if !(codi==0 .or. de+ha==0)
   aActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
   select (ca)
endif
return xInterno

**********

* Funcion para actualizar movimentos de caja
* Codi....: Cï¿½digo de la cuenta
* Fechas..: Fecha del movimiento
* de,ha...: Crï¿½ditos y/o dï¿½bitos del movimento
* mNota...: Nota Explicativa del movimiento
* mNro_op.: Nï¿½mero de orden de pago involucrada
* mNro_Rec: Nï¿½mero de recibo involucrado
* Modif...: Si es una modificaciï¿½n o un Alta de movimiento de caja

Function aActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)

**********

Local vDE:= vHA:= 0, codi2:= codi, fec2:= fechas, I,vFec

** Automa no su usa
ifnil(@xinterno,0)

If Modif
   vDE:= Car_Caja->Debe
   vHA:= Car_Caja->Haber
   codi2:= Car_Caja->codigo
   fec2:= Car_Caja->fecha
   xInterno:= car_caja->interno
EndIf
/*
SELE ing_egr
SET ORDER TO 1
if valtype(codi2)=="N"
   codaux2:= STR(codi2,3)
else
   codaux2:= codi2
endif
if valtype(codi)=="N"
   codaux:= STR(codi,3)
else
   codaux:= codi
endif
if dbSEEK(codaux2+DTOS(fec2),.F.)
   nRLOCK()
Else
   ndbAppend()
EndIf
REPLA ingresos WITH ingresos-vDE,;
      egresos  WITH egresos-vHA,;
      codigo   With Codi2,;
      fecha    With Fec2
ndbUNLOCK()
if dbSEEK(codaux+DTOS(fechas),.F.)
   nRLOCK()
Else
   ndbAppend()
EndIf
REPLA ingresos WITH ingresos+DE,;
      egresos  WITH egresos+HA,;
      codigo   With Codi,;
      fecha    With Fechas
ndbUNLOCK()
*/
/*
SELE tot_caja
SET ORDER TO 1
If dbSEEK(DTOS(fec2),.F.)
   nRLOCK()
Else
   ndbAppend()
EndIf
REPLA impdebe  WITH impdebe-vDE,;
      imphaber WITH imphaber-vHA,;
      fecha    WITH fec2
ndbUNLOCK()
If dbSEEK(DTOS(fechas),.F.)
   nRLOCK()
Else
   ndbAppend()
EndIf
REPLA impdebe  WITH impdebe+de,;
      imphaber WITH imphaber+ha,;
      fecha    WITH fechas
ndbUNLOCK()
*/
SELE car_caja
If Modif
   nRLOCK()
Else
   ndbAppend()
EndIf
Repla Interno   With xInterno
REPLA debe      WITH de
REPLA haber     WITH ha
REPLA codigo    WITH codi
REPLA fecha     WITH fechas
REPLA Nota      With mNota
REPLA Nro_Op    With mNro_op
Replace Nro_Rec   With Str(mNro_Rec,8)
If fechaA<>Nil
  Replace fechaAcre WITH fechaA
Endif
ndbUNLOCK()
/*
For I:= 1 To 2
   vfec:= if(i==1,fechas,fec2)
   SELE car_caja
   SET ORDER TO 2
   dbSEEK(DTOS(vfec),.F.)
   STORE 0 TO sumad,sumah
   DO WHILE !Eof() .and. fecha==vFec
       sumad=sumad+debe
       sumah=sumah+haber
       SKIP
   ENDDO
   SELE tot_caja
   SET ORDER TO 1
   dbSEEK(DTOS(vFec),.T.)
   If Eof()
      SKIP-1
      salaldi=saldoaldia
      nDBAPPEND()
      REPLA fecha WITH vFec,impdebe WITH sumad,imphaber WITH sumah,;
            saldoaldia WITH (salaldi+sumad-sumah)
      ndbUnLock()
   ELSE
      If fecha==vFec
         nRLOCK()
      Else
         ndbAppend()
      EndIf
      REPLA fecha With vFec,;
            impdebe WITH sumad,imphaber WITH sumah
       ndbUNLOCK()
       SKIP-1
       salll=saldoaldia
       SKIP
       DO WHILE !EOF()
           nRLOCK()
           REPLA saldoaldia WITH (salll+impdebe-imphaber)
           ndbunLock()
           salll=saldoaldia
           SKIP
       ENDDO
   ENDIF
   if Fechas==fec2
      exit
   endif
EndFor
*/
COMMIT
Return

Procedure PrnPlantilla(x)
local h
local xl
local buff
local fin:= .f.
local xlinea:= ""
local xpos

if x==nil
   hfile:= "test.txt"
else
   hfile:= x
endif
h:= fopen(hfile,0)
if h>0
   xl:= fseek(h,0,2)
   fseek(h,0,0)
   buff:= space(xl)
   fread(h,@buff,xl)
   fclose(h)
   //comenzar el bucle de buff
   //startprn(,1)
   while !fin
      xpos:= at(chr(10),buff)
      if xpos>0
         xlinea:= left(buff,xpos-1)
	 buff:= substr(buff,xpos+1)
      else
         xlinea:= buff
	 buff:= ""
	 fin:= .t.
      endif
      prnline(xlinea)
   enddo
   eject()
   //endprn()
endif
Return

Function prnline(l)
local cmd
local fin:= .f.
?
while !fin
   cmd:= seekcmd(l)
   if iscmd(cmd[1])
      ?? left(l,cmd[2]-1)
      do case
      case cmd[1]=="SP"
         eject()
      case cmd[1]=="N+"
         setnegrita(.t.)
      case cmd[1]=="N-"
         setnegrita(.f.)
      case cmd[1]=="I+"
         setItalico(.t.)
      case cmd[1]=="I-"
         setItalico(.f.)
      case cmd[1]=="S+"
         setSubrraya(.t.)
      case cmd[1]=="S-"
         setSubrraya(.f.)
      case left(cmd[1],1)=="!"
         //letra y tamanio poner tamanio
	 _l:= substr(cmd[1],2,1)
	 _t:= val(substr(cmd[1],3,2))
	 do case
	 case _l=="T"
	    setTimes(.t.,_t)
	 case _l=="O"
	    setOmega(.t.,_t)
	 case _l=="C"
	    setCourier(.t.,_t)
	 case _l=="U"
	    setUnivers(.t.,_t)
	 case _l=="A"
	    setAntique(.t.,_t)
	 case _l=="L"
	    setlpi(_t)
	 endcase    	
      endcase
      l:= substr(l,cmd[3]+1)
   else
      ?? l
      fin:= .t.
   endif
enddo

Function iscmd(c)
local acmd:= {"N+","N-","I+","I-","S+","S-","SP","!"}
if empty(c)
   return .f.
endif
if upper(Left(c,1))=="!"
   c:= "!"
endif
return ascan(acmd,upper(c))>0

Function seekcmd(l)
local xpos:= 0
local xpos2:= 0
local xcmd:= ""
xpos:= at("#",l)
if xpos>0
   xpos2:= at("#",substr(l,xpos+1))
   if xpos2>0
      xcmd:= upper(substr(l,xpos+1,xpos2-1))
   endif
endif
return {xcmd,xpos,xpos+xpos2}

Function ConsuNaipes(xDni)
local aN:= {}
local i:= 0
local m:= 0
local n:= 0
local mz:= ""
aN:= GetNaipeDNI(xDni)
startprn(,1)
? Mae_cli->(cmpreturn(xdni,{|| nombre },1,.f.)),"Usted ya obtuvo:"
? "--------------------------------------------------------"
? " bastos|  1|  2|  3|  4|  5|  6|  7|  8|  9| 10| 11| 12|"
? "-------|---|---|---|---|---|---|---|---|---|---|---|---|"
For m:= 1 to 4
   do case
   case m==1
      ? " Bastos|"
      mz:= "B"
   case m==2
      ? "  Copas|"
      mz:= "C"
   case m==3
      ? "Espadas|"
      mz:= "E"
   case m==4
      ? "   Oros|"
      mz:= "O"
   endcase
   For n:= 1 to 12
      i:= ascan(aN,{|x| x[1]==mz .and. x[2]==n})
      if i>0
         ?? str(aN[i,3],3)+"|"
      else
         ?? "   |"	
      endif
   endfor
endfor
? "--------------------------------------------------------"
i:= ascan(aN,{|x| x[1]=="J"})
if i>0
   ? "y tambien saco el comodin"
   if aN[i,3]>1
      ?? "",alltrim(str(aN[i,3],2)),"veces."
   endif
endif
/*
For i:= 1 to len(aN)
   if aN[i,1]=="J"
      ? "EL comodin "
   else
      ? "El",alltrim(str(aN[i,2],2)),""
   endif
   do Case
   case aN[i,1]=="B"
      ?? "Bastos "
   case aN[i,1]=="C"
      ?? "Copas "
   case aN[i,1]=="E"
      ?? "Espadas "
   case aN[i,1]=="O"
      ?? "Oro "
   endcase
   if aN[i,3]>1
      ?? alltrim(str(aN[i,3],2)),"veces."
   endif
Endfor
*/
Eject
endprn()
Return

Function GetNaipeDNI(xdni)
local aNaipes:= {} //pinta numero
mazocli->(dbsetorder(3)) //por str(dni,8)+str(jugada)
if mazocli->(dbseek(str(xdni,8),.f.))
   while mazocli->(!eof() .and. dni==xdni)
       //voy armando un array de cartas y viendo si completa el mazo
       xpos:= mazocli->(aScan(aNaipes,{|x| x[1]==pinta .and. x[2]==numero}))
       if xpos==0
          mazocli->(aAdd(aNaipes,{pinta,numero,1}))
       else
          aNaipes[xpos,3]++
       endif
       mazocli->(dbskip())
   enddo
endif
mazocli->(dbsetorder(1))
aNaipes:= aSort(aNaipes,,,{|x,y| x[1]+str(x[2],2) < y[1]+str(y[2],2)})
Return aNaipes

Function SaveNaipe(xdni,xrecibo,ximporte,ximportet,xcadi)
local rta
local ultjugada
local aNaipes:= {}
ifnil(@xcadi,0)
if !gtores->(dbSeek(str(xdni,8),.f.,.t.))
   for j:= 1 to int(ximporte/50)+xcadi
      rta:= naipealazar(@ultjugada,xdni)
      mazocli->(ndbappend())
      mazocli->fecha := mydate()
      mazocli->dni   := xdni
      mazocli->recibo:= xrecibo
      mazocli->pinta := rta[1]
      mazocli->numero:= rta[2]
      mazocli->jugada:= ultjugada+1
      aAdd(aNaipes,{mazocli->pinta,mazocli->numero})
      mazocli->(dbunlock())
      mazocli->(dbcommit())
   endfor
   //por las tarjetas reciben 2 cartas
   for j:= 1 to int(ximportet/50)*2
      rta:= naipealazar(@ultjugada,xdni)
      mazocli->(ndbappend())
      mazocli->fecha := mydate()
      mazocli->dni   := xdni
      mazocli->recibo:= xrecibo
      mazocli->pinta := rta[1]
      mazocli->numero:= rta[2]
      mazocli->jugada:= ultjugada+1
      aAdd(aNaipes,{mazocli->pinta,mazocli->numero})
      mazocli->(dbunlock())
      mazocli->(dbcommit())
   endfor
endif
Return aNaipes

Function PremioNaipe()
//buscar los naipes que ya tiene el cliente y ver si gano algun premio
//por mazo completo
//por comodin
StartPrn(,1)
aPalos:= {{"B",12,"BASTOS"},;
          {"C",12,"COPAS"},;
          {"E",12,"ESPADAS"},;
          {"J",1,"COMODIN"},;
          {"O",12,"OROS"}}
aMazo:= {}
mazocli->(dbsetorder(3)) //por str(dni,8)+str(jugada)
mazocli->(dbgotop())
While mazocli->(!eof())
   xdni:= mazocli->dni
   aMazo:= {}
   while mazocli->(!eof() .and. dni==xdni)
       //voy armando un array de cartas y viendo si completa el mazo
       xpos:= mazocli->(aScan(aMazo,{|x| x[1]==pinta .and. x[2]==numero}))
       if xpos==0
          mazocli->(aAdd(aMazo,{pinta,numero,1,""}))
       else
          aMazo[xpos,3]++
       endif
       mazocli->(dbskip())
   enddo
   //aMazo:= aSort(aMazo,{|x,y| x[1]+str(x[2],2) <= y[1]+str(y[2],2)})
   for p:= 1 to len(aPalos)
      xx:= 0
      for i:= 1 to len(aMazo)
         if aMazo[i,1] == aPalos[p,1]
	    xx++
         endif
      endfor
      if aPalos[p,2] == xx
         ? aPalos[p,3],"Completo",xdni
      endif	 	
   endfor
enddo
eject
endprn()
Return

Function testnaipe()
local rta
local ultjugada
local xtope:= mazocli->(lastrec())+5000
while .t.
   rta:= naipealazar(@ultjugada,0)
   mazocli->(ndbappend())
   mazocli->pinta:= rta[1]
   mazocli->numero:= rta[2]
   mazocli->jugada:= ultjugada+1
   ? ultjugada,mazocli->pinta,mazocli->numero
   if ultjugada>xtope
      exit
   endif
enddo
startprn(,1)
mazocli->(dbsetorder(2))
mazocli->(dbgotop())
while mazocli->(!eof())
   xcarta:= mazocli->(pinta+str(numero))
   xcant:= 0
   while mazocli->(!eof() .and. xcarta==pinta+str(numero))
      xcant++
      mazocli->(dbskip())
   enddo
   ? xcarta,mazocli->((100/lastrec())*xcant),"%"
enddo
eject
endprn()
Return

Function NaipeAlAzar(ultjugada,xdni)
local rta
local cuj
local xok
local xcc
local aJuega:= {}
//tomar todo el mazo
mazocli->(dbsetorder(1)) //ordenado por jugada
mazocli->(dbgobottom())
ultjugada:= mazocli->jugada
mazocli->(dbsetorder(2)) //ordenado por carta + jugada
mazoprob->(dbgotop())
While mazoprob->(!eof())
   xok:= .f.
   if !empty(mazoprob->fdesde)
      xok:= mazoprob->fdesde <= mydate()
   else
      xok:= .t.
   endif
   if xok
      //esta carta ahora juega
      //ver cuando salio por ultima vez
      if mazocli->(dbseek(mazoprob->(pinta+str(numero)),.f.,.t.))
         cuj:= mazocli->jugada
      else
         cuj:= 0
      endif
      if cuj==0 .or. (cuj + mazoprob->prob <= ultjugada)
         //si no jugo nunca o si desde la ultima vez + las probabilidades da
	 //que puede volver a salir
	 //ojo aca hay que ver si el cliente puede recibir esta carta
         if mazoprob->desde>0
            //contar cuantas cartas ya recibio el cliente
	    xcc:= 0
            mazocli->(dbsetorder(3)) //por str(dni,8)+str(jugada)
            if mazocli->(dbseek(str(xdni,8),.f.))
	       while mazocli->(!eof() .and. dni==xdni)
	          xcc++
	          mazocli->(dbskip())
	       enddo
	    endif
            mazocli->(dbsetorder(2)) //ordenado por carta + jugada	
	    if xcc<mazoprob->desde
	       xok:= .f.
	    endif
	    //
	 endif
	 if xok
            aAdd(aJuega,{mazoprob->pinta,mazoprob->numero})
	 endif
      endif
   endif
   mazoprob->(dbskip())
EndDo
//tomar al azar un numero del 1 al len(aJuega)
rta:= hb_random(1,len(aJuega)+1)
Return aJuega[rta]


FUNCTION menuTit(Str)
nRecu(00,00,3,maxCol())
Say(PadC("ï¿½"+Str+"ï¿½",maxCol()-2,"ï¿½"),00,01,nGetColor(1))
@ 01,01 Say empresa                    color nGetColor(6)
@ 01,40 Say lnetname()                  color nGetColor(6)
@ 01,65 Say 'SUCURSAL:'                color nGetColor(6)
@ 01,75 Say ' '+GetEnv('SUC')+' '      color nGetColor(12)
@ 02,01 Say direcc+' '+telef           color nGetColor(6)
@ 0,63 SAY DTOC(myDate())+" "+TIME() COLOR "I"
showmodocasa()
Return



Procedure PieResumen()
local Scr:= SaveScreen()
nRecu(5,5,20,70,"Pie del Resumen de Tarjeta Facil Card")
promo:= memoRead("promo.txt")

@ 8,6 Say "" MEMO promo TOP 8 LEFT 5 BOTTOM 19 RIGHT 31 EDIT .T. LONG 25
read
memowrit("promo.txt",promo)

restore Screen From Scr
Return


Function ClubPref(x)
local rta:= .f.
//RETURN .F.
if clubpref->(cmpreturn(x,,1,.f.))
   rta:= !empty(clubpref->facti)
endif
return rta

function actrecurso2()
return 

*********************
Function ActRecurso(x,lpt,tprn)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),lpt:= pLaser,tprn:= 1,Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
//chequear si hay que saltear numeracion
if anurecu->(dbseek(x,.f.))
   recursos->(nrlock())
   while anurecu->(!eof() .and. recurso==x)
      if rta>anurecu->hasta
         //esto es un error
		 //borrar registro
		 anurecu->(nrlock())
		 anurecu->(dbdelete())
		 anurecu->(dbunlock())
		 anurecu->(dbcommit())
      endif	 
      if rta>=anurecu->desde .and. rta<=anurecu->hasta
         rta:= anurecu->hasta+1
		 recursos->NUMERO:= rta
		 anurecu->(nrlock())
		 anurecu->(dbdelete())
		 anurecu->(dbunlock())
		 anurecu->(dbcommit())
		 Error("Numerador Salteado","Continua en numero"+str(rta,10),"Verifique!")
		 exit
      endif
      anurecu->(dbskip())
   enddo
   recursos->(ndbunlock())
   recursos->(dbcommit())
endif
Return Rta

*********************
Function GetRecurso(x)
Local rta:= {}
if recursos->(cmpReturn(x,,1,.f.))
   Rta:= {Recursos->Numero,pLaser,1}
endif
Return Rta

*********************
Function SetRecurso(x,nv)
Local rta:= {}
if recursos->(cmpReturn(x,,1,.f.))
   recursos->(nrlock())
   recursos->numero:= nv
   Rta:= {Recursos->Numero,pLaser,1}
   recursos->(dbunlock())
   recursos->(dbCommit())
endif
Return Rta

********************
Function DNI()
local xdni:= 0, scr:= saveScreen()
k7Pressed:= .f.
nRecu(10,10,15,70)
xdni:= _UltDni
_xok7:= SetKey(K_F7,{|| confDomi(xdni)})
_xok5:= SetKey(K_F5,{|| prnTiraAbo(xdni)})
@ 12,12 Say "DNI (0 -> ayuda): " color nGetColor(6) get xdni picture "99999999" valid {|| ayucli(@xdni), ctrldni(xdni,.f.) ,.f.}
read
setKey(K_F7,_xok7)
setKey(K_F5,_xok5)
restore screen from scr
Return

Function cargaAdrianaBlanco(xdni)
local xtarj:= " "
local xcred:= " "
local sen:= .f.
local top:= 0
local _tmonto:= 0
local _cmonto:= 0
local getlist:= {}
local scr:= savescreen()
local ca:= select()
//buscar creditos o tarjetas en kaplan
if xdni==0
   return
endif
if !n_Login()
   select (ca)
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   select (ca)
   Return
endif

if en_ajt(xdni)
   if caj_tarj->abogado==2 
      //kaplan
      adriblan->(dbsetorder(1)) //ordenados por dni
      if adriblan->(dbseek(xdni,.f.,.t.))
         if empty(adriblan->fecout)
	    top:= confirm("Tarjeta en Adriana Blanco",{"Dejar","Sacar"})
	    if top==2
	       xtarj:= "N"
	    endif
	 else
            top:= confirm("Pasar Tarjeta a Adriana Blanco",{"Si","No"})	 
	    if top==1
	       xtarj:= "S"
	       nRecu(5,5,7,50)
	       @ 6,6 Say "Monto a Cobrar en Tarjeta:" Get _tmonto Picture "9999999.99" valid _tmonto>=0
	       Read
	       if lastkey()==27
	          xtarj:= " "
	       endif
	    endif
         endif
      else	
         top:= confirm("Pasar Tarjeta a Adriana Blanco",{"Si","No"})	 
         if top==1
            xtarj:= "S"
            nRecu(5,5,7,50)
            @ 6,6 Say "Monto a Cobrar en Tarjeta:" Get _tmonto Picture "9999999.99" valid _tmonto>=0
            Read
            if lastkey()==27
               xtarj:= " "
            endif
         endif
      endif
      sen:= .t.
   endif
endif
if mae_cred->(cmpReturn(xdni,,1,.f.))
   mae_cred->(ordSetFocus(1))
   While mae_cred->(!Eof() .and. codsolic==xdni)
      if mae_cred->propio$" S" .and. en_ajc(mae_cred->codop,mae_cred->nrocred)
         if caj_cred->abogado==2 
            adriblan->(dbsetorder(2)) //ordenados por credito
            if adriblan->(dbseek(mae_cred->(codop+str(nrocred)),.f.,.t.))
               if empty(adriblan->fecout)
                  top:= confirm("Credito en Adriana Blanco",{"Dejar","Sacar"})
      	          if top==2
	             xcred:= "N"
	          endif
	       else
                  top:= confirm("Pasar Credito a Adriana Blanco",{"Si","No"})	 
	          if top==1
	             xcred:= "S"
		     nRecu(5,5,7,50)
	             @ 6,6 Say "Monto a Cobrar en Credito:" Get _cmonto Picture "9999999.99" valid _cmonto>=0
	             Read
	             if lastkey()==27
	                xcred:= " "
	             endif
	          endif
               endif
            else	
               top:= confirm("Pasar Credito a Adriana Blanco",{"Si","No"})	 
               if top==1
                  xcred:= "S"
		  nRecu(5,5,7,50)
	          @ 6,6 Say "Monto a Cobrar en Credito:" Get _cmonto Picture "9999999.99" valid _cmonto>=0
	          Read
	          if lastkey()==27
	             xcred:= " "
	          endif
               endif
            endif
            sen:= .t.
	    exit
	 endif
      endif
      mae_cred->(dbSkip())
   EndDo
endif
if sen
      if xtarj$"SN"
         if xtarj=="S"
	    adriblan->(ndbappend())
	    adriblan->titular:= xdni
	    adriblan->fecha:= mydate()
	    adriblan->fecout:= ctod("")
	    adriblan->userid:= n_userid()
	    adriblan->tmonto:= _tmonto
	 else
	    adriblan->(dbsetorder(1))
	    if adriblan->(dbseek(xdni,.f.,.t.))
	       adriblan->(nrlock())
	       adriblan->fecout:= mydate()
  	       adriblan->useridout:= n_userid()
	    endif
	 endif
      endif
      if xcred$"SN"
         if xcred=="S"
	    adriblan->(ndbappend())
	    adriblan->codop:= mae_cred->codop
	    adriblan->nrocred:= mae_cred->nrocred
	    adriblan->codsolic:= mae_cred->codsolic
	    adriblan->fecha:= mydate()
	    adriblan->fecout:= ctod("")
	    adriblan->userid:= n_userid()
	    adriblan->cmonto:= _cmonto
	 else
	    adriblan->(dbsetorder(2))
            if adriblan->(dbseek(mae_cred->(codop+str(nrocred)),.f.,.t.))
	       adriblan->(nrlock())
	       adriblan->fecout:= mydate()
  	       adriblan->useridout:= n_userid()
	    endif
	 endif
      endif
endif
restore Screen from scr
select (ca)
Return

********************
Function ConsultaDNI()
local xdni:= 0, scr:= saveScreen()
nRecu(10,10,15,70)
xDni:= _UltDni
@ 12,12 Say "DNI (0 -> ayuda): " color nGetColor(6) get xdni picture "99999999" valid {|| xxx:= ayucli(@xdni),if(!xxx .and. xdni<>0,Carga_Cli(@xdni,"BASE DE DATOS"),nil),DispDNI(xdni) ,.f.}
read
restore screen from scr
Return

Function DispDNI(xDNI)
if !empty(xdni) .and. mae_cli->(cmpReturn(xDni,,1,.f.))
   StartPrn(,1)
   ? "DNI:",mae_cli->CODIGO
   ? "CUIT:",mae_cli->cuit
   ? "NOMBRE:",mae_cli->NOMBRE
   ? "DOMICILIO:",mae_cli->DOMICILIO
   ? "BARRIO:",mae_cli->BARRIO,BARRIOS(mae_cli->BARRIO)
   ? "COD.POST.:"mae_cli->CODPOST
   ? "TELEFONO:",mae_cli->TELEFONO
   if mae_cli->celular<>0
      ? "CELULAR: +"+alltrim(str(mae_cli->pais))+" "+alltrim(str(mae_cli->celular))
   endif
   ? "LOCALIDAD:",mae_cli->LOCALIDAD
   if !empty(mae_cli->email) .and. alltrim(mae_cli->email)<>"SIN MAIL"
      ? "EMAIL:",mae_cli->email
   endif
   if mae_cred->(cmpReturn(MAE_CLI->CODIGO,,1,.f.))
      ? ">>> CREDITOS <<<"
      mae_cred->(ordSetFocus(1))
      While mae_cred->(!Eof() .and. codsolic==mae_cli->codigo)
         SetComp(.t.)
         ? "CREDITO:",mae_cred->codop,mae_cred->nrocred,;
           "FECHA:",mae_cred->fecalta,"FACTURA:",mae_Cred->factura,;
           "CAPITAL:",mae_Cred->capital,"M.CUOTA:",mae_Cred->impcuota,;
           "CUOTAS:",mae_Cred->cuotas,"M.DOCUM.:",str(mae_cred->(impcuota*cuotas),10,2),;
           "GARANTE:",mae_cred->codgara
         SetComp(.f.)
         if !empty(mae_cred->emprecod)
            empresas->(cmpReturn(mae_cred->emprecod,,1,.f.))
            ? "   EMPRESA..:",empresas->CODIGO,empresas->nombre
            ? "   DOMICILIO:",empresas->domicilio
            ? "   BARRIO...:",Barrios(empresas->barrio)
            ? "   CODPOST..:",empresas->codpost
            ? "   TELEFONO.:",empresas->telefono
            ? "   LOCALIDAD:",empresas->localidad
            EmpCont(xdni,mae_cred->emprecod)
         endif
         if !empty(mae_cred->empre2)
            empresas->(cmpReturn(mae_cred->empre2,,1,.f.))
            ? "   EMPRESA..:",empresas->CODIGO,empresas->nombre
            ? "   DOMICILIO:",empresas->domicilio
            ? "   BARRIO...:",Barrios(empresas->barrio)
            ? "   CODPOST..:",empresas->codpost
            ? "   TELEFONO.:",empresas->telefono
            ? "   LOCALIDAD:",empresas->localidad
            EmpCont(xdni,mae_cred->empre2)
         endif
         mae_cred->(dbSkip())
      EndDo
   endif
   if tarjetas->(cmpReturn(mae_cli->codigo,,1,.f.))
      ? "TARJETA DE CREDITO:",tarjetas->ntarj
   endif
   if !empty(mae_cli->emprecod)
      ? "ULTIMO TRABAJO REGISTRADO"
      empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
      ? "   EMPRESA..:",empresas->CODIGO,empresas->nombre
      ? "   DOMICILIO:",empresas->domicilio
      ? "   BARRIO...:",Barrios(empresas->barrio)
      ? "   CODPOST..:",empresas->codpost
      ? "   TELEFONO.:",empresas->telefono
      ? "   LOCALIDAD:",empresas->localidad
      EmpCont(xdni,mae_cli->emprecod)
   else
      if !Empty(mae_cli->Trab)
         ? "   EMPRESA..:",mae_cli->TRAB
         ? "   DIRECCION:",mae_cli->DIRT
         ? "   COD.POST.:",mae_cli->CODT
         ? "   TELEFONO.:",mae_cli->TELT
      EndIf
   endif
   if !empty(mae_cli->emprecod2)
      ? "ULTIMO TRABAJO REGISTRADO (2DO)"
      empresas->(cmpReturn(mae_cli->emprecod2,,1,.f.))
      ? "   EMPRESA..:",empresas->CODIGO,empresas->nombre
      ? "   DOMICILIO:",empresas->domicilio
      ? "   BARRIO...:",Barrios(empresas->barrio)
      ? "   CODPOST..:",empresas->codpost
      ? "   TELEFONO.:",empresas->telefono
      ? "   LOCALIDAD:",empresas->localidad
      EmpCont(xdni,mae_cli->emprecod2)
   endif
   EmpCont(xdni,0)
   confdat->(dbsetorder(1))
   if confdat->(dbSeek(xdni,.f.))
      ? " ****  CONFIRMACION DE DATOS DE EMPRESA ****"
      while confdat->(!eof() .and. dni==xdni)
         if confdat->datosokemp=="S"
            ? "   EMPRESA..:",confdat->empresa
            ? "   DIRECCION:",confdat->DOMIEMP
            ? "   BARRIO...:",confdat->BARRIOEMP
            ? "   TELEFONO.:",confdat->TELEEMP
            ? "   COD.POST.:",confdat->LOCAEMP
            ? "   FEC.CONF.:",confdat->FECCONFEMP
            if !empty(confdat->OBS1EMP)
               ? "   OBS.:",confdat->OBS1EMP
            endif
            if !empty(confdat->OBS2EMP)
               ? "        ",confdat->OBS2EMP
            endif
            if !empty(confdat->OBS3EMP)
               ? "        ",confdat->OBS3EMP
            endif
         endif
         confdat->(dbSkip())
      enddo
   endif
   if salario->(dbSeek(str(xdni,8),.f.))
      while salario->(!eof() .and. dni==xdni)
         ? "SALARIO AL:",salario->fecha,salario->sueldo
         if salario->userid<>"CARGAINI"
            ?? "",n_whoami(salario->userid)
         endif
         salario->(dbSkip())
      enddo
   endif
   if limcre->(dbSeek(str(xdni,8),.f.))
      while limcre->(!eof() .and. dni==xdni)
         ? "LIMITES AL:",limcre->fecha,limcre->limcre,limcre->limcom
         if limcre->userid<>"CARGAINI"
            ?? "",n_whoami(limcre->userid)
         endif
         limcre->(dbSkip())
      enddo
   endif
   Eject
   EndPrn()
endif
Return

Function EmpCont(xdni,xemp)

perscont->(dbSetOrder(3))
if perscont->(dbSeek(str(xdni,8)+str(xemp,5),.f.))
   while perscont->(!eof() .and. dni==xdni .and. empresa==xemp)
      if empty(perscont->venc) 
         ? "  ",perscont->fecha,"--- anulacion del vencimiento del contrato"
      else
         ? "  ",perscont->fecha,"--- Vencimiento del contrato:",perscont->venc
      endif
      perscont->(dbskip())
   enddo
endif
perscont->(dbSetOrder(1))
return

*********************
function actuEstadist(pcod,pmes,pano,liq,pcobcuot,punit,gast,descu)

ifnil(@liq,0)
ifnil(@pcobcuot,0)
ifnil(@punit,0)
ifnil(@gast,0)
ifnil(@descu,0)


if estadist->(cmpreturn(pcod+str(pano,4)+str(pmes,2),,1,.f.))
   estadist->(nrlock())
else
   estadist->(ndbAppend())
endif

replace estadist->codop      with pcod
replace estadist->mes        with pmes
replace estadist->ano        with pano
replace estadist->acobrar    with liq+estadist->acobrar
replace estadist->cobrocuota with pcobcuot+estadist->cobrocuota
replace estadist->cobropunit with punit+estadist->cobropunit
replace estadist->cobrogasto with gast+estadist->cobrogasto
replace estadist->descuentos with descu+estadist->descuentos

estadist->(ndbunlock())
estadist->(dbcommit())

Return nil

***************************
Function Dolares(pesos)
Return Round(Pesos*param->dolar_comp,2)

***************************
Function Pesos(dolares)
Return Round(Dolares*param->dolar_vend,2)

Function Captura(pj,lpt)
While .t.
   if SwpRunCmd("CAPTURE NA J="+pj+" L="+lpt+" >NUL",0,"","") .and. SwpErrLev()==0
      exit
   else
      save screen to scr
      errorz("ESPERE UN MOMENTO","ERROR EN CAPTURA DE IMPRESORA")
      inkey(2)
      restore screen from scr
   endif
endDo
Return

Function EndCap(lpt)
While .t.
   if SwpRunCmd("CAPTURE EC L="+lpt+" >NUL",0,"","") .and. SwpErrLev()==0
      exit
   else
      save screen to scr
      errorz("ESPERE UN MOMENTO","ERROR EN FIN DE CAPTURA")
      inkey(2)
      restore screen from scr
   endif
endDo
Set Print To
Set Print Off
Return

FUNCTION Auditor(cClave,cMensaje,cComprob,codi,credi,titu)
if cComprob==Nil
   cComprob:= ""
endif
if codi==nil
   codi:= ""
endif
if credi==nil
   credi:= 0
endif
if titu==nil
   titu:= 0
endif
audit->(ndbAppend())
audit->Fecha  := myDate()
audit->Hora   := time()
audit->Clave  := cClave
audit->Mensaje:= cMensaje
audit->Comprob:= cComprob
audit->CodOp  := codi
audit->NroCred:= credi
audit->Titular:= titu
audit->Operador:= n_WhoAmi()
audit->(ndbunlock())
audit->(dbCommit())
Return

Function verfirma(xdni)
   local scr:= savescreen()
   local subd:= ''
   local f1:= f2:= .f.
   local fok:= 0
   local xsubd:= ""
   if xdni==nil
      nRecu(5,5,10,70)
      xdni:= 0
      @ 6,6 Say "DNI:" get xdni Picture "99999999" valid ayucli(@xdni)
      Read
      if lastkey()==27
         restore screen from scr
         return .t.
      endif
      aTar:= {}
      tarjetas->(dbSetOrder(2))
      if tarjetas->(dbSeek(xdni,.f.))
         while tarjetas->(!eof() .and. titular==xdni)
            aAdd(aTar,str(tarjetas->dni)+"-"+mae_cli->(cmpreturn(tarjetas->dni,{|| nombre },1,.f.)))
            tarjetas->(dbSkip())
         enddo
      endif
      if len(aTar)>1
         xop:= confirm("Seleccione",aTar,7,7,"M")
         if xop>0
            xdni:= val(left(aTar[xop],8))
         endif
      endif
   endif
   subd:= right(alltrim(Str(xdni)),2)+"/"
   f1:= file("/datos/firmas/"+subd+alltrim(Str(xdni)))
   if f1
      fok:= 1
      xsubd:= subd
   else
      f2:= file("/datos/firmas/"+alltrim(Str(xdni)))
      if f2
         fok:= 2
      endif
   endif
   if fok>0
      __run(browser+" /datos/firmas/"+xsubd+alltrim(str(xdni)))
   endif
   restore screen from scr
Return .t.

Function verfotos(pdni,foto_ind)
   local scr:= savescreen()
   local xfin:= .f.
   xdni:= 0
   while .t.
      if pdni==nil
         nRecu(5,5,10,70)
         xfoto:= 0
         fotos->(dbsetorder(2))
         fotos->(dbseek(str(xdni),.f.))
         @ 6,6 Say "Foto: (-1 - Busca por detalle)" Get xfoto Picture "9999999" valid ayuverfoto(@xfoto)
         @ 7,6 Say "DNI:" get xdni Picture "99999999" valid ayucli(@xdni) .or. fotos->(dbseek(str(xdni),.f.)) when xfoto==0
         Read
         if lastkey()==27
            restore screen from scr
            return .t.
         endif
         xfin:= .f.
      else
         xfoto:= 0
         xdni:= pdni
         xfin:= .t.
      endif
      if xfoto>0
         if xfoto<10000
            _foto:= "100_"+strzero(xfoto,4)+".jpg"+space(8)
         else
		      sfoto:= alltrim(str(xfoto))
            do case
            case len(sfoto)==5
    	         _foto:= "10"+left(sfoto,1)+"_"+substr(sfoto,2)+".jpg"+space(8)
		      case len(sfoto)==6
    	         _foto:= "1"+left(sfoto,2)+"_"+substr(sfoto,3)+".jpg"+space(8)
		      case len(sfoto)==7
    	         _foto:= left(sfoto,3)+"_"+substr(sfoto,4)+".jpg"+space(8)
		      end case
         endif
         if file("/datos/fotos/"+alltrim(_foto))
            __run(browser+" /datos/fotos/"+alltrim(_foto))
            restore screen from scr
         else
            Error("Foto no registrada")
         endif
         fotos->(dbsetorder(1))
         if !fotos->(dbseek(_foto,.f.))
            if select("FCLI")==0
               FACIL:= "/datos/sistema/facil/"
               nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
            endif
            aCtrl:= {}
            xOC:= " "
	         xDeta:= space(50)
         	xCli:= 0
	         xFec:= mydate()
	         nRecu(5,5,12,70,"Foto no registrada en ningun cliente")
	         @ 8,6 Say "[O]bra / [C]heques" get xOC Picture "!" valid xOC$"OC"
            @ 9,6 Say "Cliente:" Get xCli Picture "99999999" when xOC=="C" Valid FAyuCliCarga(@xCli,"LIBRADOR")
	         @10,6 Say "Detalles:" Get xDeta Picture "@!" 
	         @11,6 Say "Fecha:" get xfec valid !empty(xfec)
	         read
	         if lastkey()==13
               if !n_Login()
                  Return
               endif
	            fotos->(ndbappend())
               fotos->foto:= _foto
               fotos->fecha:= xfec
               if xOC=="O"
                  fotos->tipo:= "OBRA"
               else
                  fotos->tipo:= "CHEQUES"
                  fotos->dni:= xcli
               endif
               fotos->detalle:= xdeta
               fotos->userid:= n_userid()
               fotos->(dbunlock())
               fotos->(dbcommit())
	            if xOC=="O"
		            //copiar a album de obra
    		         if file("/datos/fotos/"+alltrim(_foto))
		               copy file ("/datos/fotos/"+alltrim(_foto)) to ("/datos/fotos/obra_al/"+alltrim(_foto))
		            endif
	            endif
	         endif	 
         else
            do case
	         case alltrim(fotos->tipo)=="OBRA"
    	         if file("/datos/fotos/"+alltrim(_foto))
		            copy file ("/datos/fotos/"+alltrim(_foto)) to ("/datos/fotos/obra_al/"+alltrim(_foto))
	            endif
               error("foto pertenece a la obra",dtoc(fotos->fecha)+" "+fotos->detalle)
	         case alltrim(fotos->tipo)=="CHEQUES"
               if select("FCLI")==0
                  FACIL:= "/datos/sistema/facil/"
                  nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
               endif
               fcli->(dbseek(fotos->dni,.f.))
               error("(CHEQUES) foto pertenece a "+str(fotos->dni),fcli->nombre,dtoc(fotos->fecha)+" "+fotos->detalle)
	         otherwise
               mae_cli->(dbseek(fotos->dni,.f.))
               error("foto pertenece a dni "+str(fotos->dni),mae_cli->nombre,dtoc(fotos->fecha)+" "+fotos->tipo)
   	         xdni:= fotos->dni
	         endcase
         endif
      else
         fotos->(dbsetorder(2))
         if fotos->(dbseek(str(xdni),.f.))
		      _html:= "<title>"+str(xdni)+" "+alltrim(mae_cli->nombre)+"</title><table><tr>"
		      _f:= 0
            while fotos->(!eof() .and. dni==xdni)
               if foto_ind==nil .or. alltrim(fotos->foto)==foto_ind
                  if _f==3
                     _html+= "</tr>"
                  endif
                  if file("/datos/fotos/"+alltrim(fotos->foto))
                     /*
                     Error("Foto "+alltrim(fotos->foto),"Tomada el "+dtoc(fotos->fecha),alltrim(fotos->tipo)+" "+alltrim(fotos->detalle))
                        __run(browser+" /datos/fotos/"+alltrim(fotos->foto))
                        restore screen from scr
                     */
                     _deta:= "Foto "+alltrim(fotos->foto)+" "+dtoc(fotos->fecha)+"<br>"+alltrim(fotos->tipo)+"<br>"+alltrim(fotos->detalle)
                     _html+= '<td><img src="/datos/fotos/'+alltrim(fotos->foto)+'" alt="" width="400px"><br>'+_deta+'</td>'
                  else
                     /*
                     Error("Foto "+alltrim(fotos->foto)+" No se encuentra","Tomada el "+dtoc(fotos->fecha),alltrim(fotos->tipo)+" "+alltrim(fotos->detalle))
                     */
                     _deta:= "Foto "+alltrim(fotos->foto)+""+dtoc(fotos->fecha)+"<br>"+alltrim(fotos->tipo)+"<br>"+alltrim(fotos->detalle)
                     _html+= '<td><img src="/datos/fotos/'+alltrim(fotos->foto)+'" alt="" width="400px"><br>'+_deta+'</td>'
                  endif
                  _f++
               endif
               fotos->(dbskip())
            enddo
		      _html+= "</tr></table>"
		      memowrit("fotos_"+alltrim(str(xdni))+".html",_html)
            __run(browser+" fotos_"+alltrim(str(xdni))+".html")
            hb_idlesleep(3)
		      ferase("fotos_"+alltrim(str(xdni))+".html")
         else
            error("Cliente no tiene fotos")   
         endif
      endif
      fotos->(dbsetorder(1))
      restore screen from scr
      if xfin
         exit
      endif
   enddo
return .t.

function ayuverfoto(xfoto)
local ca
local rta
if xfoto==-1
    ca:= select()
    select fotos
    set filter to !empty(detalle)
    dbgotop()
    if ayuda2("DETALLE      FOTO   FECHA DNI","DETALLE+'ï¿½'+substr(fotos->foto,5,4)+'ï¿½'+DTOC(FECHA)+'ï¿½'+STR(DNI)",,"FOTOS",{{"FOTO:",1}})
        xfoto:= val(strtran(substr(fotos->foto,1,8),"_",""))
	rta:= .t.
    else
	rta:= .f.
    endif
    set filter to
    select (ca)
    return rta
endif
return xfoto>=0

Function ReparteFirm()
Local aDir:= Directory("*.")
aEval(aDir,{|aFile| FErase(aFile[1]) })
Return

Function borramens()
Local Scr:= SaveScreen()
local tmpntx
Local aDatos:= {}, aIndices:= {}
Local aRec:= {}

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

aAdd(aDatos,{"APELLIDO Y NOMBRE(S)","V","getnomcli(codigo)"          ,"@!"        ,".f.",".f."               ,Nil   })
aAdd(aDatos,{"MENSAJE"             ,"V","MENSAJE"                    ,"@!"        ,".f.",".f."               ,Nil   })
aAdd(aDatos,{"FECHA"               ,"V","FECHA"                      ,"@!"        ,".f.",".f."               ,Nil   })
aAdd(aDatos,{"*"                   ,"V","IF(CODINT==99,'*',' ')"     ,"@!"        ,".f.",".f."               ,Nil   })
aAdd(aDatos,{"BORRAR"              ,"F","'ENTER'"                    ,"@!"        ,"BorMens()",".T."         ,Nil   })

aAdd(aIndices,{"DNI:"   ,1,'',.f.,.f.})

select mensajes
mensajes->(dbSetOrder(1))
h:= 1
dbgotop()

abmTabla(,,,,aDatos,2,{|| .f.},aIndices,{|| .f.})

dbgotop()
StartPrn(,1)
while !Eof()
   if codint==99
      if h==1 .or. prow()>55
         if h>1
            eject
         endif
         ? nNegrita(empresa)
         ? "Fecha:",myDate()
         ? "Listado de bajas sin fecha de promesa de pago"
         ? "                                          Hoja Nï¿½",Str(h++,3)
         ?
      endif
      SetComp(.t.)
      ? mensajes->codigo,mae_cli->(cmpreturn(mensajes->codigo,{|| nombre},1,.f.)),mensajes->MENSAJE,n_WhoAmi(mensajes->userid),mensajes->FECHA
      SetComp(.f.)
      arec:= mensajes->(getAField2())
      oldmsg->(PUTAFIELD2(arec,1))
      oldmsg->(nrlock())
      oldmsg->fechabaja:= myDate()
      oldmsg->horabaja:= time()
      oldmsg->useridbaja:= n_UserID()
      oldmsg->(dbunlock())
      oldmsg->(dbcommit())
      mensajes->(nrlock())
      mensajes->(dbDelete())
      mensajes->(dbunlock())
   endif
   mensajes->(dbSkip())
   work()
EndDo
eject
EndPrn()
Restore Screen From Scr
Return

Function BorMens()
mensajes->(nrlock())
if mensajes->codint==99
   mensajes->codint:= 0
else
   if mensajes->codint==0
      mensajes->codint:= 99
   endif
endif
mensajes->(dbunlock())
Return

Function getnomcli(xcod)
return mae_cli->(cmpreturn(xcod,{|| left(nombre,15)},1,.f.))

Function consuImpu()

while .t.
   cls
   xcod:= "   "
   xcre:= 0
   nRecu(5,5,10,70)
   @ 6,6 Say "Codigo.:" Get xcod Picture "@!"
   @ 7,6 Say "Credito:" Get xcre Picture "9999999999"
   read
   if lastkey()==27
      exit
   endif
   pCre:= xcod+str(xcre,10)
   if !mae_cred->(cmpreturn(pCre,,3,.f.))
      Error("Credito no encontrado")
      Loop
   endif
   if mae_cred->Propio$NOPROPIO
      Error("El credito no es propio")
      Loop
   endif
   if !impupago->(cmpreturn(pCre,,1,.f.))
      Error("Error en archivo de imputaciones")
      Loop
   endif
   CAJ_Cred->(cmpReturn(pCre,,1,.f.))
   xFec:= caj_cred->fecha
   xFecj:= caj_cred->fec2
   select impupago
   auxdbf:= getnomdbfaux("IMPU")
   copy to (auxdbf) while codop+str(nrocred) == pCre
   nuse(auxdbf,{},.f.,.t.,,"IMPUTMP")
   select imputmp
   auxntx:= getnomdbfaux("IMPU",".TXT")
   index on dtos(fecha)+recibo+str(cuota) to (auxntx)
   dbgotop()
   startprn(,1)
   setcomp(.t.)
   ? '   Credito   Cta. Fecha      Recibo       Capital  Inte. Cta. Punitorios Descuentos Gastos Jud'
//   123 1234567890 12 12345678 1234567890124 1234567890 1234567890 1234567890 1234567890 1234567890
   while !Eof()
      xpunitor:= punitorios
      xintex:= 0
      xintgr:= 0
      xgastex:= 0
      xgastgr:= 0
      xdescuentos:= descuentos
      if str(year(Fecha),4)+str(month(Fecha),2)<xPuniMax
         if !empty(xFecJ) .and. Fecha>xFecJ
            xgastex:= gastosrec
         else
            xgastgr:= gastosrec
         endif
      else
         if !empty(xFec) .and. Fecha>xFec
            xgastex:= gastosrec
         else
            xgastgr:= gastosrec
         endif
      endif
      if Empty(xFec) .or. fstDay(VencimCuot(Cuota))+13 > xFec
         xintgr:= Interes
      else
         xintex:= Interes
      endif
      if !empty(xFec)
         if lstDay(VencimCuot(Cuota))+14 > xFec .and. xFec >= fstDay(VencimCuot(Cuota))+13
            xdescuentos+= Interes
            xgastex+= Interes
         endif
      endif
      if left(recibo,1)=="X"
         xRecibo:= substr(recibo,2,1)
      else
         xRecibo:= recibo
      endif
      ? codop,nrocred,cuota,fecha,Recibo,capital,str(xintgr+xintex,10,2),str(xpunitor,10,2),str(xdescuentos,10,2),str(xgastex+xgastgr,10,2)
      dbSkip()
   enddo
   setcomp(.f.)
   eject
   Endprn()
   nuse()
   ferase(auxdbf)
   ferase(auxntx)
enddo
Return

Function CambioClave()
xnew:= xnew2:= space(48)
nRecu(4,4,10,70)
if !n_Login()
   return
endif
while .t.
   xnew:= xnew2:= space(48)
   @ 5,5 Say "Usuario:" + n_whoami()
   @ 6,5 Say "Nueva Clave..:" Get xnew  Picture "@!" color "X" valid !empty(xnew) when {|| say(">",6,19),say(" ",7,19),.t.}
   @ 7,5 Say "Repetir Clave:" Get xnew2  Picture "@!" color "X" valid xnew==xnew2 when {|| say(" ",6,19),say(">",7,19),.t.}
   read
   if lastkey()==27
      return
   endif

   lu:= n_UserID()
   SetOpenIndex(.f.)
   nuse("/datos/login/seg/N_User",{"/datos/login/seg/n_user1","/datos/login/seg/n_user2"},.t.,.t.,,"N_User")
   SetOpenIndex(.t.)
   //primero buscar si no hay otro con esa clave
   xerror:= .f.
   n_user->(dbgotop())
   while n_user->(!eof())
      if n_user->usuario<>lu
         if alltrim(n_user->password)==crip(alltrim(xnew))
	    xerror:= .t.
	    exit
	 endif
      endif
      n_user->(dbskip())
   enddo
   //fin de buscar
   if N_User->(CmpReturn(lu,,1))
      if !xerror
         n_user->(nrlock())
         n_user->password:= crip(alltrim(xnew))
         n_user->(dbUnLock())
         n_user->(dbcommit())
	 Error("Clave Cambiada con exito")
	 exit
      else
         Error("La clave es insegura","Elija otra clave")
         n_user->(dbclosearea())
      endif
   else
      exit
   endif
enddo
n_user->(dbclosearea())
Return

Function valiquiebra(x)
local rta:= .t.
if !empty(x)
   filtroemp2(x)   
else
   rta:= .f.
endif
return rta



Function ConfDomi(xdni)
   local getlist:= {}
   local scr:= saveScreen()
   local xnombre:= space(30)
   local xsexo:= " "
   local xdomicilio:= space(30)
   local xbarrio:= space(30)
   local xloc:= 0
   local xlocalidad:= space(30)
   local xtelefono:= space(20)
   local dcelular:= 0
   local dpais:= 54
   local xempresa:= space(30)
   local xdomiemp:= space(30)
   local xbarrioemp:= space(30)
   local xloce:= 0
   local xlocaemp:= space(30)
   local xteleemp:= space(20)
   local xrecno
   local xop
   local xcuil:= 0
   local xic:= " "
   local comerc:= 0
   local ca:= select()
   local salario:= 0
   Local xLegajo:= 0
   Local xSeccion:= space(15)
   Local xCargo:= space(15)
   Local xTurno:= space(15)
   Local xFecIng:= ctod('')
   Local xNJub:= space(15)
   Local xMotinfo:= space(30)
   Local esCli:= .f.
   Local xTel:= " "
   Local xWNTel:= Space(40)
   Local xGaranteDE:= 0
   if !k7Pressed
      k7pressed:= .t.
      if !n_Login()
         k7pressed:= .f.
         select (ca)
         return
      endif
      xop:= confirm("Pedir confirmacion",{"de domicilio y trabajo","de domicilio","de trabajo","de dom.y trab. GESER","de dom. GESER","de trab. GESER","Solo InfoCome"},10,40,"M")
      if xop==0
         k7pressed:= .f.
         restore Screen From scr
         select (ca)
         return
      endif
      xrecno:= mae_cli->(recno())
      if mae_cli->(cmpreturn(xdni,,1,.f.))
         xmail:= mae_cli->email
         xnombre:= padr(mae_cli->nombre,30)
         xdomicilio:= padr(mae_cli->domicilio,30)
         xbarrio:= padr(BARRIOS(mae_cli->BARRIO),30)
         xlocalidad:= padr(mae_cli->localidad,30)
         xtelefono:= padr(mae_cli->telefono,20)
	 dpais:= mae_cli->pais
	 dcelular:= mae_cli->celular
         xsexo:= mae_cli->sexo
         if mae_cli->emprecod<>0
            if empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
               xempresa:= padr(empresas->nombre,30)
               xdomiemp:= padr(empresas->domicilio,30)
               xbarrioemp:= padr(BARRIOS(Empresas->Barrio),30)
               xlocaemp:= padr(empresas->localidad,30)
               //xteleemp:= padr(empresas->telefono,20)
            endif
         endif
      else
         xmail:= space(40)
         if !getcuil2(xdni,"M",@xcuil,@xnombre)
            xnombre:= left(xnombre,30)
            xsexo:= "M"
            xcuil2:= 0
            xnombre2:= space(30)
            if !getcuil2(xdni,"F",@xcuil2,@xnombre2)
               //estan los dos elija
               xnombre2:= left(xnombre2,30)
               if confirm("Seleccione:",{"M - "+xnombre,"F - "+xnombre2},10,40,"M")==2
                  xsexo:= "F"
                  xcuil:= xcuil2
                  xnombre:= xnombre2
               endif
            endif
         else
            if !getcuil2(xdni,"F",@xcuil,@xnombre)
               xsexo:= "F"
               xnombre:= left(xnombre,30)
            endif
         endif
      endif
      xnombre:= left(xnombre+space(30),30)
      escli:= escliente(xdni)
      mae_cli->(dbGoto(xrecno))
      While .t.
         comerc:= -1
         COD:= "   "
         xCLe:= xCLd:= 0
         xCL:= 0
         auxcap:= 0
         auxcuot:= 0
         estarj:= " "
         nRecu(1,5,24,70)
         @ 2,6 Say "ES PARA [T]arjeta/[C]redito/[A]lquiler?" Color nGetColor(6) Get esTarj Picture "!" valid esTarj$"TCA" //SN
         @ 3,6 Say "COMERCIO:" Color nGetColor(6) Get COMERC  Picture "99999" valid {|| xx:= comerc==-1 .or. ayuComercios(@COMERC),Say(if(comerc==-1,space(30),COMERCIO->NOMBRE),3,30),xx} when estarj=="C"
         @ 4,6 Say "CODIGO..:" Color nGetColor(6) Get COD     Picture "@!"         when  {|| xx:= comerc>0 .and. whenOperComercio(COMERC,@COD), Say(if(comerc>0,MAE_OPER->DESCRIP,space(30)),4,30) ,xx } ;
                                                                                  valid {|| xx:= ayuOperComercio(COMERC,COD), Say(MAE_OPER->DESCRIP,4,30) ,xx }
         @ 5, 6 Say "CAPITAL:" Color nGetColor(6) Get auxcap Picture "9999999.99" valid if(comerc>0,auxcap==0 .or. valiCapi(auxcap,COD),auxcap>0) when estarj=="C"
         @ 5,30 Say "CUOTAS.:" Color nGetColor(6) Get auxcuot Picture "99" valid {|| xx:= ValiCuot(COD,auxCUOT),if(!xx,Error("Cantidad de cuotas no registradas"),nil),xmcuot:= if(xx,GetCuota(auxcap,cod,auxcuot),0) ,Say(xmcuot,5,45) ,xx} when comerc>0 .and. auxcap>0

         @ 6,6 Say "DNI......: "+str(xdni,8) color nGetColor(6)
         @ 5,50 Say "GARANTE DE:" Get xGaranteDe Picture "99999999" valid {|| xx:= getGarantede(xGaranteDe),Say("Gar.De: "+xx,4,30),xGaranteDE==0 .or. !empty(xx)}
         @ 7,6 Say "NOMBRE...:" color nGetColor(6) Get xnombre          color nGetColor(11)  Picture "@!" valid valiquiebra(xnombre)
         if xop==7
            xic:= "S"
         else
            @ 6,27 Say "PIDE INFOCOME:" color nGetColor(6) Get xic color nGetColor(11)  Picture "@!" valid xic$"SN"
            if !(xop==3 .or. xop==6)
               @ 8,6 Say "DOMICILIO:" color nGetColor(6) Get xdomicilio       color nGetColor(11) Picture "@!"
               @ 9,6 Say "BARRIO...:" color nGetColor(6) Get xbarrio          color nGetColor(11) Picture "@!"
               @10,6 Say "LOCALIDAD:" color nGetColor(6) Get xloc color nGetColor(11) Picture "9999999" valid ayulocalidad(@xloc)
               @10,28 Get xlocalidad when {|| xCLd:= if(xloc>0,localida->informe,0),xlocalidad:= if(xloc>0,localida->nombre,xlocalidad),.f.}
               @11,6 Say "TELEFONO.:" color nGetColor(6) Get xtelefono        color nGetColor(11) Picture "@!"
	       @11,49 Say "CELULAR: +"
	       @11,59 Get dpais Picture "9999" valid dpais >= 0
	       @11,63 Get dcelular Picture "9999999999" valid lastkey()==K_UP .or. len(alltrim(str(dcelular)))==10 when dpais>0
            endif
            if !(xop==2 .or. xop==5)
               @12,6 Say "EMPRESA..:" color nGetColor(6) Get xempresa         color nGetColor(11) Picture "@!" valid valiquiebra(xempresa)
               @13,6 Say "DOMICILIO:" color nGetColor(6) Get xdomiemp         color nGetColor(11) Picture "@!"
               @14,6 Say "BARRIO...:" color nGetColor(6) Get xbarrioemp       color nGetColor(11) Picture "@!"
               @15,6 Say "LOCALIDAD:" color nGetColor(6) Get xloce color nGetColor(11) Picture "9999999" valid ayulocalidad(@xloce)
               @15,28 Get xlocaemp when {|| xCLe:= if(xloce>0,localida->informe,0),xlocaemp:= if(xloce>0,localida->nombre,xlocaemp),.f.}
            endif
         endif
	 @16, 6 Say "Mail...:" Color nGetColor(6) Get xmail valid alltrim(xmail)=="SIN MAIL" .or. ("@"$xmail .and. "."$xmail)
         @17, 6 Say "SALARIO:" Color nGetColor(6) Get SALARIO Picture "9999999.99" valid salario>=0
         @18, 6 Say "LEGAJO.:" Color nGetColor(6) Get xLegajo  Picture "9999999999" when salario<>0
         @19, 6 Say "SECCION:" Color nGetColor(6) Get xSeccion Picture "@!" when salario<>0
         @20, 6 Say "CARGO..:" Color nGetColor(6) Get xCargo   Picture "@!" when salario<>0
         @21, 6 Say "TURNO..:" Color nGetColor(6) Get xTurno   Picture "@!" when salario<>0
         @22, 6 Say "F.INGR.:" Color nGetColor(6) Get xFecIng               when salario<>0
         @23, 6 Say "Nï¿½JUB..:" Color nGetColor(6) Get xNJub    Picture "@!" when salario<>0
         lwhencuil:= .t.
         @17,35 Say "SEXO:" color nGetColor(6) Get xSexo color nGetColor(11)  Picture "@!" valid {|| xx:= xSexo$"MF",lwhencuil:= if(xx,getcuil2(xdni,xsexo,@xcuil),.t.),xx}
         @18,35 Say "CUIL...:" color nGetColor(6) Get xcuil color nGetColor(11)  Picture "99999999999" valid len(alltrim(str(xcuil,11,0)))==11 .and. val(substr(str(xcuil,11,0),3,8))==xdni when lwhencuil
         @19,35 Say "POR TELEFONO:" color nGetColor(6) Get xTel Picture "!" valid xTel$"SN" when {|| xTel:= if(escli,"S","N"),escli}
         @20,35 Say "OBS.:" color nGetColor(6) Get xWNTel Picture "@!@S20" valid !empty(xWNTel) when xTel=="N" .and. escli
         @21,35 Say "CARGO POR LOCALIDAD:" color nGetColor(6) Get xCL Picture "9999999.99" valid xCL>=0 when {|| xCL:= if(xTel=="N",if(xLoc==xLoce,xCLd,xCLd+xCLe),0),Autorizado({"SUPER","SUPLENTE"})}
         read
         dabonainfo:= 0
         eabonainfo:= 0
         if lastkey()==K_ENTER
            if confirm("Confirma Datos:",{"Si","No"})==1
               if xop<>7
                  xerror:= .f.
                  confdat->(dbSetOrder(1))
                  if confdat->(dbSeek(xdni,.f.,.t.))
                     xsendomi:= .t.
                     xsenemp:= .t.
                     while confdat->(!bof() .and. dni==xdni)
                        if !str(xop,1)$"36" .and. xsendomi
                           if !str(confdat->opcion,1)$"36" .and. confdat->fecha>=myDate()-180
                              xsendomi:= .f.
                              if confdat->datosok == "N"
                                 dabonainfo:= param->domseginf //poner en parametros
                              endif
                              if confdat->datosok == "S"
                                 dabonainfo:= 0
                              endif
                              if confdat->datosok == " "
                                 xerror:= .t.
                                 dabonainfo:= 0
                                 exit
                              endif
                           endif
                        endif
                        if !str(xop,1)$"25" .and. xsenemp
                           if !str(confdat->opcion,1)$"25" .and. confdat->fecha>=myDate()-180
                              xsenemp:= .f.
                              if confdat->datosokemp == "N"
                                 eabonainfo:= param->empseginf
                              endif
                              if confdat->datosokemp == "S"
                                 eabonainfo:= 0
                              endif
                              if confdat->datosokemp == " "
                                 xerror:= .t.
                                 eabonainfo:= 0
                                 exit
                              endif
                           endif
                        endif
                        if !xsenemp .and. !xsendomi
                           exit
                        endif
                        confdat->(dbskip(-1))
                     enddo
                  endif
                  abonainfo:= dabonainfo+eabonainfo //antes era el max de los dos 12/09/2017
                  if abonainfo>0
                     @ 20,35 Say "Tiene cargo por segundo informe;"
                     @ 21,35 Say "Motivo:" get xmotinfo Picture "@!@S15" valid !empty(xmotinfo)
                     read
                  endif
                  if xerror
                     Error("El cliente tiene una confirmacion pendiente")
                     Loop
                  endif
                  xid:= ActRecurso(62)
                  confdat->(ndbappend())
                  confdat->sucursal := val(__GESUC)
                  confdat->id       := xid
                  confdat->opcion   := xop    //opciones "1 de domicilio y trabajo","2 de domicilio","3 de trabajo","4 a GESER"
                  confdat->fecha    := myDate()
                  confdat->hora     := time()
                  confdat->dni      := xdni
                  confdat->sexo     := xsexo
                  confdat->nombre   := upper(xnombre)
                  confdat->garantede:= xgarantede
                  confdat->domicilio:= upper(xdomicilio)
                  confdat->barrio   := upper(xbarrio)
                  confdat->localidad:= upper(xlocalidad)
                  confdat->telefono := xtelefono
                  confdat->pais := dpais
                  confdat->celular := dcelular
                  confdat->empresa  := upper(xempresa)
                  confdat->domiemp  := upper(xdomiemp)
                  confdat->barrioemp:= upper(xbarrioemp)
                  confdat->locaemp  := upper(xlocaemp)
                  //confdat->teleemp  := xteleemp
                  confdat->peduserid:= n_UserId()
                  confdat->comercio := comerc
                  confdat->C_Codop  := cod
                  confdat->Capital  := auxcap
                  confdat->capauto  := -1
                  confdat->Cuotas   := auxcuot
                  confdat->status   := "V"
                  confdat->porTel   := xTel
                  confdat->obstel   := xWNTel
		  confdat->email    := alltrim(xmail)
		  confdat->tipoconf := estarj
		  auxrec:= mae_cli->(recno())
                  if mae_cli->(cmpreturn(xdni,,1,.f.))
		     mae_cli->(nrlock())
                     mae_cli->email:= alltrim(xmail)
		  endif
		  mae_cli->(dbgoto(auxrec))
		  maximo->(dbsetorder(1))
		  if maximo->(dbseek(xdni,.f.,.t.))
		     if maximo->vto>=mydate()
		        confdat->capauto:= maximo->maximo
				confdat->capuserid:= maximo->userid
		     endif
		  endif
                  if salario<>0
                     confsue->(ndbappend())
                     confsue->id       :=  confdat->id
                     confsue->sueldo   :=  salario
                     confsue->legajo   :=  xLegajo
                     confsue->seccion  :=  xSeccion
                     confsue->cargo    :=  xCargo
                     confsue->turno    :=  xTurno
                     confsue->FecIng   :=  xFecIng
                     confsue->NJub     :=  xNJub
                     confsue->cuil     :=  xcuil
                     confsue->saluserid:=  n_userid()
                     confsue->(dbunlock())
                     confsue->(dbCommit())
                     addsalario(xdni,salario)
                  endif
                  if abonainfo<>0 .or. xCL>0
                     movid:= ActRecurso(42)
                     cobinfo->(ndbAppend())
                     cobinfo->id:= confdat->id
                     cobinfo->fecha:= myDate()
                     cobinfo->userid:= n_userid()
                     cobinfo->importe:= abonainfo+xCL
                     cobinfo->cargo:= xCL
                     cobinfo->motinfo:= xmotinfo
                     cobinfo->movim:= movid
                     movcaja->(ndbAppend())
                     movcaja->ID         := movid
                     movcaja->CAJA       := __caja
                     movcaja->TIPOGAS    := 680
                     movcaja->FECHA      := myDate()
                     movcaja->HORA       := time()
                     movcaja->INGEGR     := "I"
                     movcaja->NROCOMP    := alltrim(str(confdat->id))
                     movcaja->DESCRIP    := "INFO: "+upper(xnombre)
                     movcaja->MONTO      := abonainfo+xCL
                     movcaja->pesos := abonainfo+xCL
                     movcaja->userid:= n_userid()
                     aFP:= {abonainfo+xCL,0,abonainfo+xCL,0,0,0,0,0,0,0,0,0,0,0,0}
                     movcaja->numtira:= prntira(aFP,alltrim(str(movcaja->id)),movcaja->fecha,"INFO: "+alltrim(upper(xnombre)),,.t.,n_whoami())
                     cobinfo->(dbunlock())
                     cobinfo->(dbCommit())
                     movcaja->(dbunlock())
                     movcaja->(dbCommit())
                  endif
                  confdat->(dbunlock())
                  confdat->(dbCommit())
                  prnCobr(abonainfo+xCL<>0 .or. xTel=="N",estarj)
               endif
               if xic=="S"
                  infocome->(ndbappend())
                  infocome->fecha    := myDate()
                  infocome->hora     := time()
                  infocome->dni      := xdni
                  infocome->sexo     := xsexo
                  infocome->nombre   := upper(xnombre)
                  infocome->cuil     := xcuil
                  infocome->peduserid:= n_UserId()
                  infocome->status   := "V"
                  infocome->comercio := comerc
                  infocome->(dbunlock())
                  infocome->(dbCommit())
               endif
            else
               Loop
            endif
         endif
         exit
      enddo
      k7pressed:= .f.
   endif
   restore Screen From scr
   select (ca)
Return

Function esCliente(xdni)
local rn:= mae_cli->(recno())
local xes:= .f.
if mae_cli->(cmpreturn(xdni,,1,.f.))
   xes:= .f.
   mae_Cred->(dbSetOrder(1))
   if mae_cred->(dbSeek(xdni,.f.))
      xes:= .t.
   endif
   if !xes
      mae_Cred->(dbSetOrder(2))
      if mae_cred->(dbSeek(xdni,.f.))
         xes:= .t.
      endif
   endif
   if !xes
      tarjetas->(dbSetOrder(1))
      if tarjetas->(dbSeek(xdni,.f.))
         xes:= .t.
      endif
   endif
   if !xes
      tarjetas->(dbSetOrder(4))
      if tarjetas->(dbSeek(xdni,.f.))
         xes:= .t.
      endif
   endif
endif
mae_cli->(dbgoto(rn))
return xes


Function ayulocalidad(xloc)
if empty(xloc)
   if ayuda2(" CODIGO LOCALIDAD                      CARGO   KM","STR(ID)+'ï¿½'+NOMBRE+'ï¿½'+if(informe<0,'   NO VA  ',STR(INFORME))+'ï¿½'+STR(KM)",,"LOCALIDA",{{"Nombre:",2},{"Cï¿½digo:",1}})
      if localida->informe>=0
         xloc:= localida->id
         return .t.
      else
         return .f.
      endif	
   else
      return .f.
   endif
else
   if localida->(cmpReturn(xloc,,1,.f.))
      if localida->informe>=0
         return .t.
      else
         return .f.
     endif	
   else
      return .f.
   endif
endif
return .f.


function getcuil2(xdni,xsexo,xcuil,xnomb)
local rta:= .t.
local xrn:= 0
local or:= mae_cred->(indexord())
local rn:= mae_cred->(recno())
if cuil->(dbSeek(str(xdni,8)+xsexo,.f.))
   xcuil:= val(cuil->cuil)
   xnomb:= cuil->nombre
   rta:= .f.
else
   //busco en las bases de datos
   if mae_cli->(cmpReturn(xDni,,1,.f.))
      //busco en el archivo de creditos
      mae_cred->(ordSetFocus(1))
      mae_cred->(dbSeek(xdni,.f.))
      While mae_cred->(!Eof() .and. codsolic==xdni)
         if mae_cred->(recno())>xrn
            xrn:= mae_cred->(recno())
            auxcuit:= mae_cred->njub
            auxcuit:= alltrim(auxcuit)
            if len(auxcuit)==11 .and. val(substr(auxcuit,3,8))==xdni
               xcuil:= val(auxcuit)
               rta:= .f.
            endif
         endif
         mae_cred->(dbSkip())
      Enddo
      mae_cred->(ordSetFocus(2))
      mae_cred->(dbSeek(xdni,.f.))
      While mae_cred->(!Eof() .and. codgara==xdni)
         if mae_cred->(recno())>xrn
            xrn:= mae_cred->(recno())
            auxcuit:= mae_cred->gnjub
            auxcuit:= alltrim(auxcuit)
            if len(auxcuit)==11 .and. val(substr(auxcuit,3,8))==xdni
               xcuil:= val(auxcuit)
               rta:= .f.
            endif
         endif
         mae_cred->(dbSkip())
      Enddo
      mae_cred->(ordSetFocus(or))
      mae_cred->(dbGoto(rn))
   endif
endif
return rta

Function Papeleria(confid)
Local aStru:= {}
Local auxdbf
Local aDatos:= {}
local ca:= select()
aAdd(aStru,{"ID"     ,"N", 3,0})
aAdd(aStru,{"PAPEL"  ,"C",15,0})
aAdd(aStru,{"ESTADO" ,"C", 1,0})
aAdd(aStru,{"OBS"    ,"C",50,0})
aAdd(aStru,{"AESTADO","C", 1,0})
aAdd(aStru,{"AOBS"   ,"C",50,0})
aAdd(aStru,{"USERID" ,"C", 8,0})
auxdbf:= getnomdbfaux("PAP")
dbcreate(auxdbf,aStru)
nuse(auxdbf,{},.f.,.t.,,"PAPELTMP")
papeles->(dbgoTop())
While papeles->(!Eof())
   PAPELTMP->(ndbappend())
   PAPELTMP->ID   := papeles->ID
   PAPELTMP->PAPEL:= papeles->PAPEL
   if PAPELCD->(dbSeek(str(confid,10)+str(papeles->id),.f.,.t.))
      PAPELTMP->ESTADO:= papelcd->ESTADO
      PAPELTMP->AESTADO:= papelcd->ESTADO
      PAPELTMP->OBS:= papelcd->OBS
      PAPELTMP->AOBS:= papelcd->OBS
      PAPELTMP->USERID:= papelcd->USERID
   endif
   papeles->(dbSkip())
Enddo

xconfid:= confid

aAdd(aDatos,{"PAPEL"               ,"V","PAPEL"           ,"@!"        ,".F.",".F."               ,Nil   })
aAdd(aDatos,{"ESTADO"              ,"M","ESTADO"          ,"@!"        ,".T.","ESTADO$'SN'"       ,Nil   })
aAdd(aDatos,{"OBS"                 ,"M","OBS"             ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"CARGADO.."           ,"V","n_whoami(USERID)","@!"        ,".F.",".F."               ,Nil   })
aAdd(aDatos,{"VER..."              ,"F","'ENTER'"         ,"@!"        ,"VerPapel(xconfid,ID)",".T."     ,Nil   })


Papeltmp->(dbGoTop())
Papeltmp->(abmTabla(,,,,aDatos,2,{|| .f.},,{|| .f.}))
Papeltmp->(dbGoTop())
xhora:= time()
While papeltmp->(!eof())
   if papeltmp->estado<>papeltmp->aestado .or. papeltmp->obs<>papeltmp->aobs
      papelcd->(ndbappend())
      papelcd->conf_id  := confid
      papelcd->papel_id := papeltmp->id
      papelcd->estado   := papeltmp->estado
      papelcd->obs      := papeltmp->obs
      papelcd->fecha    := myDate()
      papelcd->hora     := xhora
      papelcd->userid   := n_userid()
   endif
   papeltmp->(dbSkip())
enddo
dbunlockall()
dbcommitall()
papeltmp->(dbclosearea())
ferase(auxdbf)
select (ca)
Return .t.

Function VerPapel(xconfid,xID)
if PAPELCD->(dbSeek(str(xconfid,10)+str(xid),.f.))
   Startprn(,1)
   while papelcd->(!eof() .and. conf_id==xconfid .and. papel_id==xid)
      setcomp(.t.)
      ? papelcd->fecha,papelcd->hora,papelcd->estado,papelcd->obs,n_whoami(papelcd->userid)
      setcomp(.f.)
      papelcd->(dbSkip())
   enddo
   Eject
   EndPrn()
Endif
Return .t.

Function AgregaDatos()
Local salario:= 0
Local xLegajo:= 0
Local xSeccion:= space(15)
Local xCargo:= space(15)
Local xTurno:= space(15)
Local xFecIng:= ctod('')
Local xNJub:= space(15)
local xcuil:= 0
Local xsexo:= " "
local scr:= saveScreen()

   xmodi:= .t.

   if confsue->(cmpreturn(confdat->id,,1,.f.))
      if !Autorizado("EXTRASUP")
         xmodi:= .f.
      else
         xmodi:= Confirm("Datos ya cargados",{"Ver","Modifica"})==2
      endif
   endif

   salario := confsue->sueldo
   xLegajo := confsue->legajo
   xSeccion:= confsue->seccion
   xCargo  := confsue->cargo
   xTurno  := confsue->turno
   xFecIng := confsue->FecIng
   xNJub   := confsue->NJub
   xcuil   := confsue->cuil
   xsexo   := confdat->sexo
   xdni    := confdat->dni
   nRecu(16,5,25,75)
   @17, 6 Say "SALARIO:" Color nGetColor(6) Get SALARIO  Picture "9999999.99" valid Salario>0
   @18, 6 Say "LEGAJO.:" Color nGetColor(6) Get xLegajo  Picture "9999999999"
   @19, 6 Say "SECCION:" Color nGetColor(6) Get xSeccion Picture "@!"
   @20, 6 Say "CARGO..:" Color nGetColor(6) Get xCargo   Picture "@!"
   @21, 6 Say "TURNO..:" Color nGetColor(6) Get xTurno   Picture "@!"
   @22, 6 Say "F.INGR.:" Color nGetColor(6) Get xFecIng
   @23, 6 Say "Nï¿½JUB..:" Color nGetColor(6) Get xNJub    Picture "@!"
   lwhencuil:= .t.
   @17,35 Say "SEXO:" color nGetColor(6) Get xSexo color nGetColor(11)  Picture "@!" valid {|| xx:= xSexo$"MF",lwhencuil:= if(xx,getcuil2(xdni,xsexo,@xcuil),.t.),xx}
   @18,35 Say "CUIL...:" color nGetColor(6) Get xcuil color nGetColor(11)  Picture "99999999999" valid len(alltrim(str(xcuil,11,0)))==11 .and. val(substr(str(xcuil,11,0),3,8))==xdni when lwhencuil
   if xmodi
      Read
   else
      @ 23,50 Say n_whoami(confsue->saluserid)
      Clear Gets
      nInkey(0)
   endif

   if lastkey()==27
      restore screen from scr
      return
   endif

   if xmodi .and. confirm("Confirma datos",{"Si","No"})==1

      if confsue->(cmpreturn(confdat->id,,1,.f.))
         confsue->(nrlock())
      else
         confsue->(ndbappend())
         confsue->id := confdat->id
      endif
      confsue->sueldo   :=  salario
      confsue->legajo   :=  xLegajo
      confsue->seccion  :=  xSeccion
      confsue->cargo    :=  xCargo
      confsue->turno    :=  xTurno
      confsue->FecIng   :=  xFecIng
      confsue->NJub     :=  xNJub
      confsue->cuil     := xcuil
      confsue->saluserid:=  n_userid()
      addsalario(confdat->dni,salario)

      confsue->(dbunlock())
      confsue->(dbCommit())

   endif
   restore screen from scr


Return .T.


Function ConfDatos()

Local aDatos:= {}, aIndices:= {}
if !n_Login()
   Return
endif

aAdd(aDatos,{"DNI"                 ,"V","DNI"          ,"99999999"    ,".T.",".F."               ,Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","NOMBRE"       ,"@!"          ,".T.",".F."               ,Nil   })
aAdd(aDatos,{"OPCION"              ,"V","VEROPCION()"  ,"@!"          ,".T.",".F."               ,Nil   })
if Autorizado("EXTRASUP")
   aAdd(aDatos,{"AUTORIZADO $"        ,"M","CAPAUTO"      ,"9999999.99"  ,".T.","valicapauto(CAPAUTO)"    ,Nil   })
else
   if Autorizado({"SUPER","SUPLENTE"}) .and. confdat->capauto<=0
      aAdd(aDatos,{"AUTORIZADO $"        ,"M","CAPAUTO"      ,"9999999.99"  ,".T.","valicapauto(CAPAUTO)"    ,Nil   })
   else
      aAdd(aDatos,{"AUTORIZADO $"        ,"V","CAPAUTO"      ,"9999999.99"  ,".T.",".F."    ,Nil   })
   endif
endif
aAdd(aDatos,{"SUELDO"              ,"F","'ENTER'"      ,"@!"          ,"AgregaDatos()",".T."     ,Nil   })
aAdd(aDatos,{"PAPELERIA"           ,"F","'ENTER'"      ,"@!"          ,"Papeleria(ID)",".T."     ,Nil   })
aAdd(aDatos,{"CONFIRMACION:"       ,"F","'ENTER'"      ,"@!"          ,"Confdat()",".T."         ,Nil   })
aAdd(aDatos,{"TIRA"                ,"F","'ENTER'"      ,"@!"          ,"TiraPend()",".T."         ,Nil   })
if Autorizado("EXTRASUP")
   aAdd(aDatos,{"COBRADOR"            ,"F","'ENTER'"      ,"@!"          ,"prnCobr(.t.)",".T."    ,Nil   })
endif

aAdd(aIndices,{"FECHA:",4,'',.f.,.f.})


select confdat
//set filter to filtroconf()
dbSetOrder(4)
dbSeek("V")
//scope set scope to 'V'
ordscope(0,'V')
ordscope(1,'V')
bloq:= {|| verDatos()}
confdat->(abmTabla(8,,,,aDatos,2,{|| .f.},aIndices,{|| .f.},,bloq))
//scope set scope to
ordscope(0,nil)
ordscope(1,nil)
dbSetOrder(1)
//set filter to
Return

Function TiraPend()
Local Scr:= saveScreen()
Local GetList:= {}
Local xObs:= Space(40)

if confdat->portel=="N"
   Error("Esto es solo para","verificaciones por telefono")
   return .t.
endif
xObs:= confdat->pendiente
nRecu(5,5,10,70,"QUEDA PENDIENTE POR/INSTRUCCIONES")
@ 8,6 Say "OBS:" Get xObs Picture "@!" Valid !empty(xObs)
Read
if Lastkey()==13
   confdat->(nrlock())
   confdat->pendiente:= xObs
   confdat->(dbunlock())
   dbcommitall()
   while file(__tira)
   enddo
   fh:= fCreate(__tira)
   fWrite(fh,"SOLICITUD DE CREDITO "+alltrim(str(confdat->id))+""+chr(13)+chr(10))
   fWrite(fh,"DNI:"+str(confdat->dni,8)+""+chr(13)+chr(10))
   fWrite(fh,"CLIENTE: "+confdat->nombre+""+chr(13)+chr(10))
   fWrite(fh,"TEL: "+confdat->telefono+""+chr(13)+chr(10))
   fWrite(fh,"CONFIRMACION PENDIENTE POR"+chr(13)+chr(10))
   fWrite(fh,alltrim(confdat->pendiente)+""+chr(13)+chr(10))
   fWrite(fh,""+chr(13)+chr(10))
   fWrite(fh,""+chr(13)+chr(10))
   fWrite(fh,""+chr(13)+chr(10))
   fWrite(fh,"-------------------------"+chr(13)+chr(10))
   fWrite(fh,"   FIRMA DEL CLIENTE"+chr(13)+chr(10))
   fWrite(fh,"FECHA: "+Dtoc(confdat->fecha)+" - "+confdat->hora+""+chr(13)+chr(10))
   fWrite(fh,"USUARIO: "+n_whoami(confdat->peduserid)+""+chr(13)+chr(10))
   fClose(fh)
endif
Restore Screen From Scr
Return .t.

Function valicapauto(x)
if x>=0
   confdat->capuserid:= n_userid()
else
   confdat->capuserid:= ""
endif
Return x>=-1



Function VerOpcion()
local rta:= ""
//opciones "1 de domicilio y trabajo"
//        ,"2 de domicilio"
//        ,"3 de trabajo"
//        ,"4 a GESER"
//        ,"5 YA PEDIDO a GESER"
do case
case opcion==1
   rta := "DOMICILIO Y TRABAJO "
case opcion==2
   rta := "DOMICILIO           "
case opcion==3
   rta := "TRABAJO             "
case opcion==4
   rta := "PEDIR DOM.Y TR.GESER"
case opcion==5
   rta := "PEDIR DOMICILIO GES."
case opcion==6
   rta := "PEDIR TRABAJO GESER "
case opcion==7
   rta := "DOM.Y TR.PEDIDO GES."
case opcion==8
   rta := "DOMICILIO PEDIDO GES"
case opcion==9
   rta := "TRABAJO PEDIDO GESER"
endcase
return rta


Function FiltroConf()
local rta:= .f.
//opciones "1 de domicilio y trabajo"
//        ,"2 de domicilio"
//        ,"3 de trabajo"
//        ,"4 a GESER"
//        ,"5 YA PEDIDO a GESER"
do case
case opcion==1
   rta := empty(userid) .or. empty(useridemp)
case opcion==2
   rta := empty(userid)
case opcion==3
   rta := empty(useridemp)
case opcion==4
   rta := empty(userid) .or. empty(useridemp)
case opcion==5
   rta := empty(userid)
case opcion==6
   rta := empty(useridemp)
case opcion==7
   rta := empty(userid) .or. empty(useridemp)
case opcion==8
   rta := empty(userid)
case opcion==9
   rta := empty(useridemp)
endcase
return rta


Function verDATOS()
cr:= row()
cc:= col()
nRecu(0,0,7,75)
@ 1,49 Say "FECHA: "+Dtoc(fecha)+" - "+hora
@ 1,1 Say "CLIENTE..: "+nombre
@ 2,1 Say "DOMICILIO: "+alltrim(domicilio)+"/"+alltrim(barrio)+"/"+alltrim(localidad)+" TE "+alltrim(telefono)+if(celular<>0," Cel:"+alltrim(str(celular)),"")
@ 3,1 Say "EMPRESA..: "+empresa
if comercio>0
   comercio->(cmpreturn(confdat->comercio,,1,.f.))
   @ 3,45 Say "COM.: "+comercio->nombre
endif
@ 4,1 Say "DOMICILIO: "+alltrim(domiemp)+"/"+alltrim(barrioemp)+"/"+alltrim(locaemp)
@ 5,45 Say "CAP.SOL.: "+str(confdat->capital,10,2)
@ 6,1 Say "USUARIO: "+n_whoami(peduserid)+" SUC:"+str(confdat->sucursal,1)
if mae_cli->(cmpreturn(confdat->dni,,1,.f.))
   xes:= .f.
   mae_Cred->(dbSetOrder(1))
   if mae_cred->(dbSeek(confdat->dni,.f.))
      xes:= .t.
   endif
   if !xes
      mae_Cred->(dbSetOrder(2))
      if mae_cred->(dbSeek(confdat->dni,.f.))
         xes:= .t.
      endif
   endif
   if !xes
      tarjetas->(dbSetOrder(1))
      if tarjetas->(dbSeek(confdat->dni,.f.))
         xes:= .t.
      endif
   endif
   if !xes
      tarjetas->(dbSetOrder(4))
      if tarjetas->(dbSeek(confdat->dni,.f.))
         xes:= .t.
      endif
   endif
   if xes
      @ 6,30 Say "Ya es cliente"
   else
      @ 6,30 Say "Cliente nuevo"
   endif
else
   @ 6,30 Say "Cliente nuevo"
endif
@ 6,45 Say "Pedido de Informe: "+dtoc(confdat->fecimp)
if !empty(confdat->obstel)
   @ 7,1 say "ES CLIENTE PERO VERIFICAR IGUAL. "+alltrim(confdat->obstel)
endif
setpos(cr,cc)
return


Function Confdat()
local scr:= saveScreen()
local xfoto:= 0
local xobs1:= space(30)
local xobs2:= space(30)
local xobs3:= space(30)
local xeobs1:= space(30)
local xeobs2:= space(30)
local xeobs3:= space(30)
local xdatook:= space(1)
local xedatook:= space(1)
select confdat
if rlock()
   nRecu(4,5,24,70)
   if !(confdat->opcion==3 .or. confdat->opcion==6 .or. confdat->opcion==9)
      @ 5,6 Say "DNI......: "+str(confdat->dni,8)      color nGetColor(6)
      @ 6,6 Say "NOMBRE...: "+confdat->nombre          color nGetColor(6)
      @ 7,6 Say "DOMICILIO: "+confdat->domicilio       color nGetColor(6)
      @ 8,6 Say "BARRIO...: "+confdat->barrio          color nGetColor(6)
      @ 9,6 Say "LOCALIDAD: "+confdat->localidad       color nGetColor(6)
      @10,6 Say "TELEFONO.: "+confdat->telefono        color nGetColor(6)
      if confdat->celular<>0
    	    @10,45 Say "CEL: "+str(confdat->celular)        color nGetColor(6)
      endif    
      if !(confdat->opcion>=4 .and. confdat->opcion<=6)
         if empty(userid)
            @11,6 Say "DATOS OK.:" color nGetColor(6) Get xdatook color nGetColor(11) Picture "@!" valid xdatook$"SN "
   	    	@11,30 Say "FOTO NRO:" color nGetColor(6) Get xfoto color nGetColor(11) Picture "9999999" 
            @12,6 Say "OBSERVAC.:" color nGetColor(6) Get xobs1 color nGetColor(11) Picture "@!" when xdatook$"SN"
            @13,6 Say "          " color nGetColor(6) Get xobs2 color nGetColor(11) Picture "@!" when xdatook$"SN"
            @14,6 Say "          " color nGetColor(6) Get xobs3 color nGetColor(11) Picture "@!" when xdatook$"SN"
         else
            @11,6 Say "DOMICILIO YA CONFIRMADO"
         endif
      endif
   endif
   if !(confdat->opcion==2 .or. confdat->opcion==5 .or. confdat->opcion==8)
      @15,6 Say "EMPRESA..:"+confdat->empresa         color nGetColor(6)
      @16,6 Say "DOMICILIO:"+confdat->domiemp         color nGetColor(6)
      @17,6 Say "BARRIO...:"+confdat->barrioemp       color nGetColor(6)
      @18,6 Say "LOCALIDAD:"+confdat->locaemp         color nGetColor(6)
      @19,6 Say "TELEFONO.:"+confdat->teleemp         color nGetColor(6)
      if !(confdat->opcion>=4 .and. confdat->opcion<=6)
         if empty(useridemp)
            xteleemp:= confdat->teleemp
            @19,6 Say "TELEFONO.:" color nGetColor(6) Get xteleemp color nGetColor(11) Picture "@!"
            @20,6 Say "DATOS OK.:" color nGetColor(6) Get xedatook color nGetColor(11) Picture "@!" valid xedatook$"SN "
            @21,6 Say "OBSERVAC.:" color nGetColor(6) Get xeobs1 color nGetColor(11) Picture "@!" when xedatook$"SN"
            @22,6 Say "          " color nGetColor(6) Get xeobs2 color nGetColor(11) Picture "@!" when xedatook$"SN"
            @23,6 Say "          " color nGetColor(6) Get xeobs3 color nGetColor(11) Picture "@!" when xedatook$"SN"
         else
            @20,6 Say "TRABAJO YA CONFIRMADO"
         endif
      endif
   endif
   if !(confdat->opcion>=4 .and. confdat->opcion<=6)
      read
   else
      clear gets
   endif
   if (lastkey()==K_ENTER .and. !empty(xdatook+xedatook)) .or. (confdat->opcion>=4 .and. confdat->opcion<=6)
      if confirm("Confirma datos:",{"Si","No"})==1
         if confdat->opcion>=4 .and. confdat->opcion<=6
            confdat->opcion:= confdat->opcion+3
         else
            if !empty(xdatook)
               replace confdat->obs1 with xobs1
               replace confdat->obs2 with xobs2
               replace confdat->obs3 with xobs3
               replace confdat->datosok with xdatook
               replace confdat->userid with n_UserId()
               replace confdat->fecconf with myDate()
               replace confdat->horaconf with time()
            endif
            if xfoto<>0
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
                  fotos->dni:= confdat->dni
                  fotos->foto:= _foto
                  fotos->fecha:= mydate()
                  fotos->tipo:= "CONF. DE DOMICILIO"
                  fotos->userid:= n_userid()	       
                  fotos->detalle:= confdat->(alltrim(domicilio)+"|"+alltrim(barrio)+"|"+alltrim(localidad)) //23/04/2019
                  fotos->(dbunlock())
                  fotos->(dbcommit())
               endif
            endif
            if !empty(xedatook)
               replace confdat->teleemp with xteleemp
               replace confdat->obs1emp with xeobs1
               replace confdat->obs2emp with xeobs2
               replace confdat->obs3emp with xeobs3
               replace confdat->datosokemp with xedatook
               replace confdat->useridemp with n_UserId()
               replace confdat->fecconfemp with myDate()
               replace confdat->horaconfem with time()
            endif
            if !filtroconf()
               replace confdat->status with "C"
            endif
         endif
         if confdat->dni<>0 .and. mae_cli->(cmpreturn(confdat->dni,,1,.f.))
            confdat->email:= mae_cli->email
         endif
         mailconfirm()
      endif
   endif
   dbunlock()
else
   Error("Registro esta siendo confirmado en otra pantalla")
endif
restore screen from scr
return

function mailpreaprobado()
   if "@"$maximo->email .and. "."$maximo->email
   
      Error("Enviando mail a",alltrim(maximo->email))

      lf:= chr(10)
      datos:= "<?php"+lf
      datos+= "$dni = '"+alltrim(str(maximo->dni))+"';"+lf
      datos+= "$nombre = '"+alltrim(mae_cli->nombre)+"';"+lf
      datos+= "$htmlnombre = '"+alltrim(str2html(mae_cli->nombre))+"';"+lf
      datos+= "$email  = '"+alltrim(maximo->email)+"';"+lf
      datos+= "$tema   = 'Credito preaprobado';"+lf
      datos+= "$autorizado = '"+alltrim(str(maximo->maximo))+"';"+lf
      datos+= "$mensaje = '"+alltrim(maximo->mens_mail)+"';"+lf

      ctrlcart->(ndbappend())
      ctrlcart->fecha:= mydate()
      ctrlcart->hora:= time()
      ctrlcart->dni:= maximo->dni
      ctrlcart->tipocart:= "PREAPROBADO"
      ctrlcart->email:= maximo->email
      ctrlcart->adj:= 'preaprob.html'
      ccrn:= ctrlcart->(recno())
      ctrlcart->respuesta:= "sin respuesta"
      
      datos+= "$ccrn = '"+alltrim(str(ccrn))+"';"+lf
      datos+= "$recno = '"+alltrim(str(ccrn))+"';"+lf

      _respuesta := '/srv/sistema/mails/'+dtos(mydate())+strtran(ctrlcart->hora,':','')+strzero(ctrlcart->dni,8)+'.rta'
      datos+= "$respuesta = '"+_respuesta+"';"+lf
   
      datos+= "$body = file_get_contents('/var/www/phpmailer/preaprob.html', dirname(__FILE__));"+lf

      datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
      datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
      datos+= "$body = str_replace('%dni%',$dni,$body);"+lf
      datos+= "$body = str_replace('%email%',$email,$body);"+lf
      datos+= "$body = str_replace('%autorizado%',$autorizado,$body);"+lf
      datos+= "$body = str_replace('%mensaje%',$mensaje,$body);"+lf
      datos+= "$body = str_replace('%ccrn%',$ccrn,$body);"+lf
           
      datos+= "?>"

      memowrit('/datos/sistema/datos.php',datos)
   
      __run('php -f /var/www/phpmailer/enviar.php')

      while !file(_respuesta)
      enddo
      buff:= memoread(_respuesta)
      _mailok:= "mail enviado ok"$buff

      ctrlcart->respfile:= strtran(_respuesta,"/srv/sistema/mails/","")
      ctrlcart->respuesta:= buff
      ctrlcart->(dbunlock())
      ctrlcart->(dbcommit())
      if _mailok
         ferase(_respuesta) //si esta ok la borro
         Error("OK")	       
      else
         Error("Error",alltrim(buff))
      endif    


   endif
return

function mailconfirm()
   //veo de enviar el mail
   if "@"$confdat->email .and. "."$confdat->email
      xenviamail:= .f.
      do case
         case confdat->opcion==1
            //de domicilio y trabajo
            xenviamail:= confdat->datosok=="S" .and. confdat->datosokemp=="S"
         case confdat->opcion==2
            //de domicilio
            xenviamail:= confdat->datosok=="S" 
         case confdat->opcion==3
            //de trabajo
            xenviamail:= confdat->datosokemp=="S"
      endcase
      
      if xenviamail .and. confdat->capauto>0

         Error("Enviando mail a",alltrim(confdat->email))

         lf:= chr(10)
         datos:= "<?php"+lf
         datos+= "$dni = '"+alltrim(str(confdat->dni))+"';"+lf
         datos+= "$nombre = '"+alltrim(confdat->nombre)+"';"+lf
         datos+= "$htmlnombre = '"+alltrim(str2html(confdat->nombre))+"';"+lf
         datos+= "$email  = '"+alltrim(confdat->email)+"';"+lf
         datos+= "$tema   = 'Aprobacion de credito';"+lf
         datos+= "$autorizado = '"+alltrim(str(confdat->capauto))+"';"+lf
         datos+= "$mensaje = '"+alltrim(confdat->mens_mail)+"';"+lf

         ppp:= 0
         papelcd->(dbSetOrder(1))
         papelcd->(dbSeek(str(confdat->id),.f.))
         while papelcd->(!eof() .and. conf_id==confdat->id)
            if papelcd->estado=="N"
               ppp++
               datos+= "$papel"+strzero(ppp,2)+" = '"+papeles->(cmpreturn(papelcd->papel_id,{|| alltrim(papeles->papel)+": " },1,.f.))+alltrim(papelcd->obs)+"';"+lf
            endif
            papelcd->(dbSkip())
         enddo

         ctrlcart->(ndbappend())
         ctrlcart->fecha:= mydate()
         ctrlcart->hora:= time()
         ctrlcart->dni:= confdat->dni
         ctrlcart->tipocart:= "APROB.CRED"
         ctrlcart->email:= confdat->email
         ctrlcart->adj:= 'credito.html'
         ccrn:= ctrlcart->(recno())
         ctrlcart->respuesta:= "sin respuesta"
         
         datos+= "$ccrn = '"+alltrim(str(ccrn))+"';"+lf
         datos+= "$recno = '"+alltrim(str(ccrn))+"';"+lf
         
         _respuesta := '/srv/sistema/mails/'+dtos(mydate())+strtran(ctrlcart->hora,':','')+strzero(ctrlcart->dni,8)+'.rta'
         datos+= "$respuesta = '"+_respuesta+"';"+lf
   
         datos+= "$body = file_get_contents('/var/www/phpmailer/credito.html', dirname(__FILE__));"+lf

         datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
         datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
         datos+= "$body = str_replace('%dni%',$dni,$body);"+lf
         datos+= "$body = str_replace('%email%',$email,$body);"+lf
         datos+= "$body = str_replace('%autorizado%',$autorizado,$body);"+lf
         datos+= "$body = str_replace('%mensaje%',$mensaje,$body);"+lf
         datos+= "$body = str_replace('%ccrn%',$ccrn,$body);"+lf
         
         for q:= 1 to ppp
            datos+= "$body = str_replace('%papel"+strzero(q,2)+"%',$papel"+strzero(q,2)+",$body);"+lf
         endfor
         
         datos+= "?>"

         memowrit('/datos/sistema/datos.php',datos)
      
         __run('php -f /var/www/phpmailer/enviar.php')

         while !file(_respuesta)
         enddo
         buff:= memoread(_respuesta)
         _mailok:= "mail enviado ok"$buff

         ctrlcart->respfile:= strtran(_respuesta,"/srv/sistema/mails/","")
         ctrlcart->respuesta:= buff
         ctrlcart->(dbunlock())
         ctrlcart->(dbcommit())
         if _mailok
            ferase(_respuesta) //si esta ok la borro
            Error("OK")	       
         else
            Error("Error",alltrim(buff))
         endif    

      endif
      
   endif
   //fin de enviar el mail
return

//email del cliente en la pantalla de monto maximo autorizado (VERSICONFIRMA)
Static Function VCMailIni(xdni)
local xmail:= space(50)
local nrec:= mae_cli->(recno())
if mae_cli->(cmpreturn(xdni,,1,.f.))
   xmail:= padr(alltrim(mae_cli->email),len(mae_cli->email))
endif
mae_cli->(dbGoto(nrec))
Return xmail

Static Function VCMailOk(xmail)
Return alltrim(xmail)=="SIN MAIL" .or. empty(xmail) .or. (len(alltrim(xmail))>7 .and. "@"$xmail .and. "."$xmail)

Static Function VCMailGraba(xdni,xmail)
local nrec:= mae_cli->(recno())
if !empty(xmail) .and. mae_cli->(cmpreturn(xdni,,1,.f.))
   if upper(alltrim(xmail))<>upper(alltrim(mae_cli->email))
      mae_cli->(nrlock())
      if Select("MAILHIST")>0
         mailhist->(ndbappend())
         mailhist->fecha:= mydate()
         mailhist->hora:= time()
         mailhist->dni:= mae_cli->codigo
         mailhist->mailant:= mae_cli->email
         mailhist->mailnue:= alltrim(xmail)
         mailhist->(dbunlock())
         mailhist->(dbcommit())
      endif
      mae_cli->email:= alltrim(xmail)
      mae_cli->(dbunlock())
      mae_cli->(dbcommit())
   endif
endif
mae_cli->(dbGoto(nrec))
Return nil

Function VERSICONFIRMA(XDNI,XCOM,XCOD,XCAP,XCTAS,VERCOMERCIO,datosaux,XCAPAUTO,xuserauto,xcapsol)
local aConf:= {}
local rta:= .t.
local xpv
local rtarechazo:= .t.
local aComercios:= {}
local auxstr:= {}
local qw
local getlist:= {}
local scr:= savescreen()
local xMA:= 0
local userant
local usernew
local ultinfo:= 0
local ultconf:= 0
local auxconf:= {}
local xmailaux:= ""
xcapsol:= 0
xcom:= 0
xcap:= 0
xcapauto:= 0
xrecauto:= 0
xrecauto2:= 0
xuserauto:= "NA"
xctas:= 0
xcod:= "   "
datosaux:= {0,0,space(15),space(15),space(15),ctod(""),SPACE(15),0,space(8)}
ifnil(@vercomercio,.f.)
if xdni<>0
   infocome->(dbSetOrder(1))
   if infocome->(dbSeek(xdni,.f.))
      xpv:= .t.
      while infocome->(!Eof() .and. dni==xdni)
         if infocome->(empty(codop) .and. fecha>=myDate()-30)
            if xpv
               infocome->(aAdd(aConf,"INFOCOME: "+Nombre))
               if infocome->comercio>0
                  comercio->(cmpreturn(infocome->comercio,,1,.f.))
                  infocome->(aAdd(aConf,"COMERCIO: "+str(infocome->comercio)+" "+comercio->nombre))
                  xcom:= infocome->comercio
               endif
               xpv:= .t.
            endif
            infocome->(aAdd(aConf,"PEDIDO: "+dtoc(fecha)+" - "+hora+" x "+n_whoami(peduserid)))
            if infocome->status=="V"
               infocome->(aAdd(aConf,"SIN VERIFICAR"))
               rta:= .f.
            else
               infocome->(aAdd(aConf,if(DATOSOK=="S","DATOS OK","RECHAZADO")))
               infocome->(aAdd(aConf,if(IMPRESO=="S","PAPELERIA IMPRESA","SIN IMPRIMIR")))
               infocome->(aAdd(aConf,"OBS:"+Alltrim(Observ)))
               infocome->(aAdd(aConf," confirmado x "+n_whoami(userid)))
               if infocome->DATOSOK=="N" //nota de esta forma queda la ultima opcion
                  rta:= .f.
               else
                  rta:= .t.
               endif
            endif
            aAdd(aConf,"----------------------------------")
	    if ultinfo<infocome->(recno())
	       ultinfo:= infocome->(recno())
	    endif
         endif
         infocome->(dbSkip())
      enddo
   endif
   uok:= 0
   uokemp:= 0
   Confdat->(dbSetOrder(1))
   if confdat->(dbSeek(xdni,.f.))
      while confdat->(!Eof() .and. dni==xdni)
         //if confdat->(empty(codop))
	    if confdat->datosok == "S" 
	       uok:= confdat->(recno())
	    endif
	    if confdat->datosokemp == "S" 
	       uokemp:= confdat->(recno())
	    endif
	 //endif
         confdat->(dbSkip())
      enddo
   endif

   Confdat->(dbSetOrder(1))
   if confdat->(dbSeek(xdni,.f.))
      while confdat->(!Eof() .and. dni==xdni)
         if empty(confdat->codop)
            xcapsol:= confdat->capital
		 else
		    xcapsol:= 0 //esto es para borrar si ya di un credito nuevo 09/08/2016
         endif
         if confdat->(empty(codop) .and. (fecha>=myDate()-30 .or. (confdat->datosok == "N" .and. confdat->(recno()) > uok) .or. (confdat->datosokemp == "N" .and. confdat->(recno()) > uokemp)))
            //opciones "1 de domicilio y trabajo"
            //        ,"2 de domicilio"
            //        ,"3 de trabajo"
            //        ,"4 a GESER"
            //        ,"5 YA PEDIDO a GESER"
			if !empty(confdat->frechazo)
	            confdat->(aAdd(aConf,"RECH.X CLI: "+dtoc(confdat->frechazo)+" - "+confdat->hrechazo+" "+n_whoami(confdat->urechazo)))
			endif
            confdat->(aAdd(aConf,"PEDIDO: "+dtoc(fecha)+" - "+hora+if(!empty(peduserid)," x "+n_whoami(peduserid),"")))
            confdat->(aAdd(aConf,"CLIENTE: "+Nombre))
		    do case
		    case confdat->tipoconf=="A"
        		confdat->(aAdd(aConf,"PARA ALQUILER"))
		    case confdat->tipoconf=="T"
    	    	confdat->(aAdd(aConf,"PARA TARJETA"))
		    otherwise
				confdat->(aAdd(aConf,"CAPITAL SOLICITADO: "+alltrim(str(capital,10,2))))
	    	endcase
            if confdat->comercio>0
               comercio->(cmpreturn(confdat->comercio,,1,.f.))
               confdat->(aAdd(aConf,"COMERCIO: "+str(confdat->comercio)+" "+comercio->nombre))
               confdat->(aAdd(aConf,"COD: "+C_CODOP+" CAP:"+alltrim(str(capital,10,2))+" CT:"+alltrim(str(cuotas,2,0))))
	       		if !(confdat->datosok == "N" .or. confdat->datosokemp == "N")
                  xcom:= confdat->comercio
                  xcap:= confdat->capital
                  xctas:= confdat->cuotas
                  xcod:= confdat->c_codop
                  if aScan(aComercios,{|x| x[1]==xcom .and. x[2]==xcod})==0
                     aAdd(aComercios,{xcom,xcod,comercio->nombre})
                  endif
		       endif	
            endif
            xcapauto:= confdat->capauto
            if !empty(confdat->capuserid)
               xuserauto:= confdat->capuserid
            endif
            if xcapauto==-1
				if !confdat->tipoconf$"AT"
            	    xrecauto:= confdat->(recno())
            	    xMA:= 0
				endif
            else
               if confdat->(recno()) > xrecauto2
                  xrecauto2:= confdat->(recno())
                  xMA:= len(aConf)+1
               endif
               xrecauto:= 0
            endif
		    if !confdat->tipoconf$"AT"
    	    	aAdd(aConf,"MAXIMO AUTORIZADO $"+alltrim(str(confdat->capauto,10,0))+" "+alltrim(n_whoami(confdat->capuserid)))
		    endif
            if confsue->(cmpreturn(confdat->id,,1,.f.))
               aAdd(aConf,"RECIBO DE SUELDO $"+alltrim(str(confsue->sueldo,10,2))+" "+alltrim(n_whoami(confsue->saluserid)))
               aAdd(aConf,"LEGAJO: "+alltrim(str(confsue->legajo)))
               aAdd(aConf,"SECCION: "+alltrim(confsue->seccion))
               aAdd(aConf,"CARGO: "+alltrim(confsue->cargo))
               aAdd(aConf,"TURNO: "+alltrim(confsue->turno))
               aAdd(aConf,"FEC.ING: "+dtoc(confsue->FecIng))
               aAdd(aConf,"Nï¿½JUB: "+alltrim(confsue->NJUB))
               aAdd(aConf,"CUIL: "+alltrim(str(confsue->cuil)))
               datosaux:= confsue->({sueldo,legajo,seccion,cargo,turno,fecing,njub,cuil,saluserid})
            endif
            //ver papeleria
            papelcd->(dbSetOrder(1))
            papelcd->(dbSeek(str(confdat->id),.f.))
            while papelcd->(!eof() .and. conf_id==confdat->id)
               aAdd(aConf,papeles->(cmpreturn(papelcd->papel_id,{|| alltrim(papeles->papel)+": " },1,.f.))+papelcd->estado+" "+alltrim(papelcd->obs)+" "+dtoc(papelcd->fecha)+" "+papelcd->hora+" "+n_whoami(papelcd->userid))
               papelcd->(dbSkip())
            enddo
            //
            do case
            case confdat->opcion==1
               aAdd(aConf,"----------------------------------")
               if empty(confdat->userid)
                  aAdd(aConf,"SIN CONF. DOMICILIO")
                  rta:= .f.
               else
                  confdat->(aAdd(aConf,"CONFIRM: "+dtoc(fecconf)+" - "+horaconf+" : "+n_whoami(userid)))
                  if confdat->datosok=="S"
                     aAdd(aConf,"DOMICILIO OK")
                  else
                     aAdd(aConf,"ERROR EN DOMICILIO")
                     rta:= .f.
                  endif
                  aAdd(aConf,alltrim(confdat->domicilio))
                  aAdd(aConf,alltrim(confdat->barrio))
                  aAdd(aConf,alltrim(confdat->localidad))
                  aAdd(aConf,alltrim(confdat->telefono))
                  if !empty(alltrim(confdat->obs1))
                     aAdd(aConf,alltrim(confdat->obs1))
                  endif
                  if !empty(alltrim(confdat->obs2))
                     aAdd(aConf,alltrim(confdat->obs2))
                  endif
                  if !empty(alltrim(confdat->obs3))
                     aAdd(aConf,alltrim(confdat->obs3))
                  endif
               endif
               aAdd(aConf,"----------------------------------")
               if empty(confdat->useridemp)
                  aAdd(aConf,"SIN CONF. TRABAJO")
                  rta:= .f.
               else
                  confdat->(aAdd(aConf,"CONFIRM: "+dtoc(fecconfemp)+" - "+horaconfem+" : "+n_whoami(useridemp)))
                  if confdat->datosokemp=="S"
                     aAdd(aConf,"TRABAJO OK")
                  else
                     aAdd(aConf,"ERROR EN TRABAJO")
                     rta:= .f.
                  endif
                  aAdd(aConf,alltrim(confdat->empresa))
                  aAdd(aConf,alltrim(confdat->domiemp))
                  aAdd(aConf,alltrim(confdat->barrioemp))
                  aAdd(aConf,alltrim(confdat->locaemp))
                  aAdd(aConf,alltrim(confdat->teleemp))
                  if !empty(alltrim(confdat->obs1emp))
                     aAdd(aConf,alltrim(confdat->obs1emp))
                  endif
                  if !empty(alltrim(confdat->obs2emp))
                     aAdd(aConf,alltrim(confdat->obs2emp))
                  endif
                  if !empty(alltrim(confdat->obs3emp))
                     aAdd(aConf,alltrim(confdat->obs3emp))
                  endif
               endif
            case confdat->opcion==2
               aAdd(aConf,"----------------------------------")
               if empty(confdat->userid)
                  aAdd(aConf,"SIN CONF. DOMICILIO")
                  rta:= .f.
               else
                  confdat->(aAdd(aConf,"CONFIRM: "+dtoc(fecconf)+" - "+horaconf+" : "+n_whoami(userid)))
                  if confdat->datosok=="S"
                     aAdd(aConf,"DOMICILIO OK")
                  else
                     aAdd(aConf,"ERROR EN DOMICILIO")
                     rta:= .f.
                  endif
                  aAdd(aConf,alltrim(confdat->domicilio))
                  aAdd(aConf,alltrim(confdat->barrio))
                  aAdd(aConf,alltrim(confdat->localidad))
                  aAdd(aConf,alltrim(confdat->telefono))
                  if !empty(alltrim(confdat->obs1))
                     aAdd(aConf,alltrim(confdat->obs1))
                  endif
                  if !empty(alltrim(confdat->obs2))
                     aAdd(aConf,alltrim(confdat->obs2))
                  endif
                  if !empty(alltrim(confdat->obs3))
                     aAdd(aConf,alltrim(confdat->obs3))
                  endif
               endif
            case confdat->opcion==3
               aAdd(aConf,"----------------------------------")
               if empty(confdat->useridemp)
                  aAdd(aConf,"SIN CONF. TRABAJO")
                  rta:= .f.
               else
                  confdat->(aAdd(aConf,"CONFIRM: "+dtoc(fecconfemp)+" - "+horaconfem+" : "+n_whoami(useridemp)))
                  if confdat->datosokemp=="S"
                     aAdd(aConf,"TRABAJO OK")
                  else
                     aAdd(aConf,"ERROR EN TRABAJO")
                     rta:= .f.
                  endif
                  aAdd(aConf,alltrim(confdat->empresa))
                  aAdd(aConf,alltrim(confdat->domiemp))
                  aAdd(aConf,alltrim(confdat->barrioemp))
                  aAdd(aConf,alltrim(confdat->locaemp))
                  aAdd(aConf,alltrim(confdat->teleemp))
                  if !empty(alltrim(confdat->obs1emp))
                     aAdd(aConf,alltrim(confdat->obs1emp))
                  endif
                  if !empty(alltrim(confdat->obs2emp))
                     aAdd(aConf,alltrim(confdat->obs2emp))
                  endif
                  if !empty(alltrim(confdat->obs3emp))
                     aAdd(aConf,alltrim(confdat->obs3emp))
                  endif
               endif
            case confdat->opcion==4
               aAdd(aConf,"----------------------------------")
               aAdd(aConf,"PEDIDO A GESER NO REALIZADO (TRABAJO Y DOMICILIO)")
               rta:= .f.
            case confdat->opcion==5
               aAdd(aConf,"----------------------------------")
               aAdd(aConf,"PEDIDO A GESER NO REALIZADO (DOMICILIO)")
               rta:= .f.
            case confdat->opcion==6
               aAdd(aConf,"----------------------------------")
               aAdd(aConf,"PEDIDO A GESER NO REALIZADO (TRABAJO)")
               rta:= .f.
            case confdat->opcion==7
               aAdd(aConf,"----------------------------------")
               if empty(confdat->userid)
                  aAdd(aConf,"SIN CONF. DOMICILIO (GESER)")
                  rta:= .f.
               else
                  confdat->(aAdd(aConf,"CONFIRM: "+dtoc(fecconf)+" - "+horaconf+" : "+n_whoami(userid)))
                  if confdat->datosok=="S"
                     aAdd(aConf,"DOMICILIO OK (GESER)")
                  else
                     aAdd(aConf,"ERROR EN DOMICILIO (GESER)")
                     rta:= .f.
                  endif
                  aAdd(aConf,alltrim(confdat->domicilio))
                  aAdd(aConf,alltrim(confdat->barrio))
                  aAdd(aConf,alltrim(confdat->localidad))
                  aAdd(aConf,alltrim(confdat->telefono))
                  if !empty(alltrim(confdat->obs1))
                     aAdd(aConf,alltrim(confdat->obs1))
                  endif
                  if !empty(alltrim(confdat->obs2))
                     aAdd(aConf,alltrim(confdat->obs2))
                  endif
                  if !empty(alltrim(confdat->obs3))
                     aAdd(aConf,alltrim(confdat->obs3))
                  endif
               endif
               aAdd(aConf,"----------------------------------")
               if empty(confdat->useridemp)
                  aAdd(aConf,"SIN CONF. TRABAJO (GESER)")
                  rta:= .f.
               else
                  confdat->(aAdd(aConf,"CONFIRM: "+dtoc(fecconfemp)+" - "+horaconfem+" : "+n_whoami(useridemp) ))
                  if confdat->datosokemp=="S"
                     aAdd(aConf,"TRABAJO OK (GESER)")
                  else
                     aAdd(aConf,"ERROR EN TRABAJO (GESER)")
                     rta:= .f.
                  endif
                  aAdd(aConf,alltrim(confdat->empresa))
                  aAdd(aConf,alltrim(confdat->domiemp))
                  aAdd(aConf,alltrim(confdat->barrioemp))
                  aAdd(aConf,alltrim(confdat->locaemp))
                  aAdd(aConf,alltrim(confdat->teleemp))
                  if !empty(alltrim(confdat->obs1emp))
                     aAdd(aConf,alltrim(confdat->obs1emp))
                  endif
                  if !empty(alltrim(confdat->obs2emp))
                     aAdd(aConf,alltrim(confdat->obs2emp))
                  endif
                  if !empty(alltrim(confdat->obs3emp))
                     aAdd(aConf,alltrim(confdat->obs3emp))
                  endif
               endif
            case confdat->opcion==8
               aAdd(aConf,"----------------------------------")
               if empty(confdat->userid)
                  aAdd(aConf,"SIN CONF. DOMICILIO (GESER)")
                  rta:= .f.
               else
                  confdat->(aAdd(aConf,"CONFIRM: "+dtoc(fecconf)+" - "+horaconf+" : "+n_whoami(userid)))
                  if confdat->datosok=="S"
                     aAdd(aConf,"DOMICILIO OK (GESER)")
                  else
                     aAdd(aConf,"ERROR EN DOMICILIO (GESER)")
                     rta:= .f.
                  endif
                  aAdd(aConf,alltrim(confdat->domicilio))
                  aAdd(aConf,alltrim(confdat->barrio))
                  aAdd(aConf,alltrim(confdat->localidad))
                  aAdd(aConf,alltrim(confdat->telefono))
                  if !empty(alltrim(confdat->obs1))
                     aAdd(aConf,alltrim(confdat->obs1))
                  endif
                  if !empty(alltrim(confdat->obs2))
                     aAdd(aConf,alltrim(confdat->obs2))
                  endif
                  if !empty(alltrim(confdat->obs3))
                     aAdd(aConf,alltrim(confdat->obs3))
                  endif
               endif
            case confdat->opcion==9
               aAdd(aConf,"----------------------------------")
               if empty(confdat->useridemp)
                  aAdd(aConf,"SIN CONF. TRABAJO (GESER)")
                  rta:= .f.
               else
                  confdat->(aAdd(aConf,"CONFIRM: "+dtoc(fecconfemp)+" - "+horaconfem+" : "+n_whoami(useridemp) ))
                  if confdat->datosokemp=="S"
                     aAdd(aConf,"TRABAJO OK (GESER)")
                  else
                     aAdd(aConf,"ERROR EN TRABAJO (GESER)")
                     rta:= .f.
                  endif
                  aAdd(aConf,alltrim(confdat->empresa))
                  aAdd(aConf,alltrim(confdat->domiemp))
                  aAdd(aConf,alltrim(confdat->barrioemp))
                  aAdd(aConf,alltrim(confdat->locaemp))
                  aAdd(aConf,alltrim(confdat->teleemp))
                  if !empty(alltrim(confdat->obs1emp))
                     aAdd(aConf,alltrim(confdat->obs1emp))
                  endif
                  if !empty(alltrim(confdat->obs2emp))
                     aAdd(aConf,alltrim(confdat->obs2emp))
                  endif
                  if !empty(alltrim(confdat->obs3emp))
                     aAdd(aConf,alltrim(confdat->obs3emp))
                  endif
               endif
            endcase
            if ultconf<confdat->(recno())
				if empty(confdat->frechazo)
			       ultconf:= confdat->(recno())
				endif
		    endif
         endif
         confdat->(dbSkip())
      enddo
   endif
   if len(aConf)>0
      for ac:= 1 to len(aConf)
         aConf[ac]:= padr(aConf[ac],55)
      endfor
		if ultconf>0
	      okrechaza:= SetKey(K_ALT_R,{|| rechazacredito(ultinfo,ultconf)})
		endif
      okalta:= SetKey(K_ALT_A,{|| anulaconf(ultinfo,ultconf)})
      xopc:= Confirm("CONFIRMACION DE DATOS (ALT_A: Anula)"+if(ultconf>0,"(ALT_R: Rechazo Cli)",""),aConf,0,5,"M")
      SetKey(K_ALT_A,okalta)
		if ultconf>0
	      SetKey(K_ALT_R,okrechaza)
		endif
      if xopc>0 .and. xopc==xMA
         confdat->(dbGoto(xrecauto2))
         Error("Maximo Autorizado: "+alltrim(Str(confdat->capauto,10,0)))
         userant:= n_userid()
         usernew:= userant
         xcargaauto:= .f.
         if n_login()
            if Autorizado({"EXTRASUP","SUPER","SUPLENTE"})
               xcargaauto:= .t.
            endif
            usernew:= n_userid()
         endif
         n_ReLogin(userant)
         if xcargaauto
            xcapaux:= confdat->capauto
            xmailaux:= VCMailIni(xdni)
            nRecu(5,5,10,70)
            @ 6,6 Say "MONTO MAXIMO AUTORIZADO:" get xcapaux Picture "9999999999" valid xcapaux >= 0 .or. xcapaux==-1
            @ 7,6 Say "EMAIL CLIENTE..........:" get xmailaux Picture "@S38" valid VCMailOk(xmailaux)
            Read
            if lastkey()<>27
               VCMailGraba(xdni,xmailaux)
               if (xcapaux>=0 .or. xcapaux==-1) .and. xcapaux<>confdat->capauto
                  confdat->(nrlock())
                  confdat->capauto:= xcapaux
                  confdat->capuserid:= usernew
                  confdat->(dbunlock())
                  confdat->(dbCommit())
                  xcapauto:= confdat->capauto
                  if !empty(confdat->capuserid)
                     xuserauto:= confdat->capuserid
                  endif
               endif
            endif
         endif
      endif
   endif
   if xrecauto>0
      Error("Monto de Capital sin autorizar")
      userant:= n_userid()
      usernew:= userant
      xcargaauto:= .f.
      if n_login()
         if Autorizado({"EXTRASUP","SUPER","SUPLENTE"})
            xcargaauto:= .t.
         endif
         usernew:= n_userid()
      endif
      n_ReLogin(userant)
      if xcargaauto
         xcapaux:= -1
         xmailaux:= VCMailIni(xdni)
         nRecu(5,5,10,70)
         @ 6,6 Say "MONTO MAXIMO AUTORIZADO:" get xcapaux Picture "9999999999" valid xcapaux >= 0
         @ 7,6 Say "EMAIL CLIENTE..........:" get xmailaux Picture "@S38" valid VCMailOk(xmailaux)
         Read
         if lastkey()<>27
            VCMailGraba(xdni,xmailaux)
            if xcapaux>=0
               confdat->(dbGoto(xrecauto))
               confdat->(nrlock())
               confdat->capauto:= xcapaux
               confdat->capuserid:= usernew
               confdat->(dbunlock())
               confdat->(dbCommit())
               xcapauto:= confdat->capauto
               if !empty(confdat->capuserid)
                  xuserauto:= confdat->capuserid
               endif
            endif
         endif
      endif
   endif
endif
if !rtarechazo
   rta:= .f.
endif
if vercomercio
   if len(aComercios)>0
      //debo elegir cual comercio/codigo uso
      for qw:= 1 to len(aComercios)
         aAdd(auxstr,alltrim(str(aComercios[qw,1],10,0))+" "+aComercios[qw,3]+" Cod:"+aComercios[qw,2])
      endfor
      aAdd(auxstr,"OTRO COMERCIO...")
      aAdd(auxstr,"CREDITO PERSONAL")
      qw:= confirm("Seleccione:",auxstr,5,5,"M")
      if qw>0
         if qw<=len(aComercios)
            xcom:= aComercios[qw,1]
            xcod:= aComercios[qw,2]
         else
	    //estas opciones requieren clave....
            userant:= n_userid()
            usernew:= userant
            xxxok:= .f.
            if n_login()
               if Autorizado({"EXTRASUP","SUPER","SUPLENTE"})
                  xxxok:= .t.
               endif
               usernew:= n_userid()
            endif
            n_ReLogin(userant)
	    if xxxok
	     if qw==len(aComercios)+1
	       //otro comercio
	       /*
	       auxcap:= 0
	       auxcuot:= 0
               xcap:=
               xctas:=
	       */
	
	       nRecu(2,5,5,70)
               @ 3,6 Say "COMERCIO:" Color nGetColor(6) Get xcom Picture "99999" valid {|| xx:= ayuComercios(@xCOM),Say(COMERCIO->NOMBRE,3,30),xx}
               @ 4,6 Say "CODIGO..:" Color nGetColor(6) Get xCOD     Picture "@!"         when  {|| xx:= xcom>0 .and. whenOperComercio(xCOM,@xCOD), Say(MAE_OPER->DESCRIP,4,30) ,xx } ;
                                                                                  valid {|| xx:= ayuOperComercio(xCOM,xCOD), Say(MAE_OPER->DESCRIP,4,30) ,xx }
               read										
	       /*									
               @ 5, 6 Say "CAPITAL:" Color nGetColor(6) Get auxcap Picture "9999999.99" valid auxcap==0 .or. valiCapi(auxcap,xCOD)
               @ 5,30 Say "CUOTAS.:" Color nGetColor(6) Get auxcuot Picture "99" valid {|| xx:= ValiCuot(xCOD,auxCUOT),if(!xx,Error("Cantidad de cuotas no registradas"),nil),xmcuot:= if(xx,GetCuota(auxcap,xcod,auxcuot),0) ,Say(xmcuot,5,45) ,xx} when xcom>0 .and. auxcap>0
	       */


	
	     else
	       //en facil
	       xcom:= 0
	       xcod:= "   "
 	     endif    	
	    endif
	 endif
      endif
   endif
endif
restore screen From scr
Return rta

Function rechazacredito(ultinfo,ultconf)
local xopc:= 0
if !n_Login()
   return
endif
if ultconf>0
	xopc:= Confirm("Motivo del rechazo por parte del cliente (Esc Cancela accion)",aMotRechazo(),5,5,"M")
	if xopc>0
      confdat->(dbgoto(ultconf))
      confdat->(nrlock())
      confdat->frechazo:= date()
	  confdat->hrechazo:= time()
	  confdat->urechazo:= n_userid()
	  confdat->mrechazo:= xopc
      confdat->(dbunlock())
      confdat->(dbcommit())
	  Error("Credito Rechazado por el cliente","Motivo "+getMotRechazo(xopc))
	endif
else
	Error("Error solo tiene infocome")
endif
Return

function getmotrechazo(x)
aRechazo:= aMotRechazo()
if x>0 .and. x<=len(aRechazo)
	return aRechazo[x]
else
	return ""
endif

function aMotRechazo()
aRechazos:= {"No da motivos",;
			 "Ya consegui el dinero",;
			 "Quiere que lo llamemos en 30 dias",;
			 "Necesito mas Efectivo",;
			 "Necesito mas cuotas",;
			 "Cuota muy alta",;
			 "No Consigo Garantia"}
return aRechazos


Function anulaconf(ultinfo,ultconf)
if !n_Login()
   return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if Confirm("Confirma Anulacion de Confirmacion de Datos",{"Si","No"})==1
   if ultinfo>0
      infocome->(dbgoto(ultinfo))
      infocome->(nrlock())
      infocome->(dbdelete())
      infocome->(dbunlock())
      infocome->(dbcommit())
   endif
   if ultconf>0
      confdat->(dbgoto(ultconf))
      //ver si hay papeleria
      papelcd->(dbSetOrder(1))
      if papelcd->(dbSeek(str(confdat->id),.f.))
         while papelcd->(!eof() .and. conf_id==confdat->id)
            papelcd->(nrlock())
            papelcd->(dbdelete())
            papelcd->(dbunlock())
            papelcd->(dbcommit())
            papelcd->(dbSkip())
         enddo
      endif
      //anula conf sueldos
      if confsue->(cmpreturn(confdat->id,,1,.f.))
         while confsue->(!eof() .and. id==confdat->id)
            confsue->(nrlock())
            confsue->(dbdelete())
            confsue->(dbunlock())
            confsue->(dbcommit())
            confsue->(dbSkip())
         enddo

      endif
      //ver si hay gastos
      if cobinfo->(cmpreturn(confdat->id,,1,.f.))
         if cobinfo->fecha == myDate()
            movcaja->(dbSetOrder(1)) //DTOS(Fecha)+str(id)
            if movcaja->(dbSeek(DTOS(cobinfo->fecha)+str(cobinfo->movim,7),.f.))
               movcaja->(nrlock())
               movcaja->(dbDelete())
               movcaja->(dbunlock())
               movcaja->(dbcommit())
	    endif
	 endif
      endif	

      confdat->(nrlock())
      confdat->(dbdelete())
      confdat->(dbunlock())
      confdat->(dbcommit())
   endif
   Error("Anulacion realizada")
endif
Return


Function RELACRED(XDNI,COD,NRO)
local aConf:= {}
local rta:= .t.
if xdni<>0
   Confdat->(dbSetOrder(1))
   if confdat->(dbSeek(xdni,.f.))
      while confdat->(!Eof() .and. dni==xdni)
         if confdat->(empty(codop) .and. (fecha>=myDate()-30 .or. datosok=="N" .or. datosokemp=="N"))
            confdat->(nrlock())
            confdat->codop:= cod
            confdat->nrocred:= nro
            confdat->fecotor:= myDate()
            confdat->horaotor:= time()
            confdat->useridotor:= n_userid()
         endif
         confdat->(dbSkip())
      enddo
   endif
   confdat->(dbunlockall())
   confdat->(dbCommit())
   infocome->(dbSetOrder(1))
   if infocome->(dbSeek(xdni,.f.))
      while infocome->(!Eof() .and. dni==xdni)
         if infocome->(empty(codop) .and. (fecha>=myDate()-30 .or. datosok=="N"))
            infocome->(nrlock())
            infocome->codop:= cod
            infocome->nrocred:= nro
            infocome->fecotor:= myDate()
            infocome->horaotor:= time()
            infocome->useridotor:= n_userid()
         endif
         infocome->(dbSkip())
      enddo
   endif
   infocome->(dbunlockall())
   infocome->(dbCommit())
endif
Return rta

Function verDIC()
nRecu(0,0,6,75)
@ 0,1 Say nombre+"CUIT/CUIL:"+str(cuil)+if(mae_cli->(cmpreturn(infocome->dni,,1,.f.))," /CLIENTE REGIS."," /NO ES CLIENTE ")
confdat->(dbSetOrder(1))
if confdat->(dbSeek(infocome->dni,.f.,.t.))
   if empty(confdat->empresa)
      if mae_cli->codigo==infocome->dni
         empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
         @ 1,1 Say "EMPRESA..: "+empresas->nombre
         @ 2,1 Say "DOMICILIO: "+empresas->domicilio //+" TE: "+empresas->telefono
      endif
   else
      @ 1,1 Say "EMPRESA..: "+confdat->empresa
      @ 2,1 Say "DOMICILIO: "+confdat->domiemp //+" TE: "+confdat->teleemp
   endif
   if empty(confdat->domicilio)
      if mae_cli->codigo==infocome->dni
         @ 3,1 Say "DOMICILIO: "+mae_cli->domicilio+" TE: "+mae_cli->telefono
      endif
   else
      @ 3,1 Say "DOMICILIO: "+confdat->domicilio+" TE: "+confdat->telefono
   endif
   @ 4,1 Say "FECHA: "+Dtoc(fecha)+" - "+hora+" USUARIO: "+n_whoami(peduserid)
else
   if mae_cli->codigo==infocome->dni
      empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
      @ 1,1 Say "TRABAJA EN:"+Alltrim(empresas->nombre)+" DOM."+Alltrim(empresas->domicilio)
      @ 2,1 Say "FECHA: "+Dtoc(fecha)+" - "+hora+" USUARIO: "+n_whoami(peduserid)
   else
      @ 2,1 Say "FECHA: "+Dtoc(fecha)+" - "+hora+" USUARIO: "+n_whoami(peduserid)
   endif
endif
return

Procedure ConfInfoCome()

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"DNI"                 ,"V","DNI"          ,"99999999"    ,".T.",".F."               ,Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","NOMBRE"       ,"@!"          ,".T.",".F."               ,Nil   })
aAdd(aDatos,{"CUIL/CUIT"           ,"V","CUIL"         ,"99999999999" ,".T.",".F."               ,Nil   })
aAdd(aDatos,{"CONFIRMACION:"       ,"F","'ENTER'"      ,"@!"          ,"ConfIC()",".T."    ,Nil   })
aAdd(aDatos,{"VER BCRA:"           ,"F","'ENTER'"      ,"@!"          ,"VerBCRA(CUIL,DNI)",".T."    ,Nil   })

aAdd(aIndices,{"FECHA:",3,'',.f.,.f.})


select InfoCome
dbSetOrder(3)
dbSeek("V")
//scope set scope to 'V'
ordscope(0,'V')
ordscope(1,'V')
bloq:= {|| verDIC()}
InfoCome->(abmTabla(8,,,,aDatos,2,{|| .f.},aIndices,{|| .f.},,bloq))
//scope set scope to
ordscope(0,nil)
ordscope(1,nil)
dbSetOrder(1)
Return

Function versevhist(x,xarch,xfec)
local idir
local adir
local aArch
local auxArch
local i
local j
local xpos
local aSubDir
local xdia
local ultdia:= ctod('')
local posdia:= 0
local xsexo:= ""
local xdni

xfec:= ctod("")
xarch:= ""

xdni:= val(rdni(x,@xsexo))
if xsexo==nil
   return
endif

//ver si hay informes guardados del seven
idir:= "/datos/sistema/html/"+lower(xsexo)+"/"
aDir := Directory(idir,"HSD")
aArch:= {}
auxArch:= {}
For i:= 1 to len(aDir)
    aSubDir:= Directory(idir+aDir[i,1]+"/"+strzero(xdni,8)+".*","HSD")
    for j:= 1 to len(aSubDir)
      xpos:= at(".",aSubDir[j,1])
      if xpos>0
         xdia:= ctod("01/01/"+aDir[i,1])+val(substr(aSubDir[j,1],xpos+1))
         aAdd(aArch,dtoc(xdia))
         aAdd(auxArch,idir+aDir[i,1]+"/"+aSubDir[j,1])
         if xdia>ultdia
            ultdia:= xdia
            posdia:= len(aArch)
         endif
      endif
    endfor
endfor
if len(aArch)>0
   //ver archivos historicos del seven
   xarch:= auxarch[posdia]
   xfec:= ultdia
endif
Return

Function verSev(xarch,xdni)
local scr:= saveScreen()
  //copy file (xarch) to ("/datos/tmphtml/"+alltrim(str(xdni))+".htm")
  //SwpRunCmd("html "+alltrim(str(xdni)),0,"","")
  svnrta:= svnResu(xarch)
  //error(xarch)
  __run(browser+" "+xarch)
  //error(svnrta)
  //__run(browser+" "+svnrta)
  ferase(svnrta)
restore screen from scr
Return

Procedure svnResu(xarch)
local rta:= ''
local buff
local xpos
local xpos1
local xpos2
buff:= memoread(xarch)
xpos:= at("<hr><font face='Arial' size=1>La informac",buff)
if xpos>0
   xpos2:= at('<div id="DivPiePagina" name="DivPiePagina">',buff)
   if xpos2>0
      buff:= substr(buff,1,xpos-1)+substr(buff,xpos2)
   else
      buff:= substr(buff,1,xpos-1)
   endif
endif
xpos:= at('NO REGISTRA MOROSIDAD HISTORICA',buff)
if xpos>0                              //size=3
   //xpos1:= at('<br><LI><FONT color=black size=2><STRONG><FONT face="Arial" color=#000080>ANTECEDENTES HISTORICOS DE MOROSIDAD',buff)
   xpos1:= at('<br><br><img src="images/vineta.gif" border="0" hspace="0"><font color="black" size="2"><strong><font face="Arial" color="black"> ANTECEDENTES HISTORICOS DE MOROSIDAD</strong>',buff)
   xpos2:= at('</TABLE>',substr(upper(buff),xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+8)
endif
xpos:= at('SIN REGISTROS PENDIENTES DE VERIFICACION',buff)
if xpos>0
   //xpos1:= at('<LI><FONT color=black size=2><STRONG><FONT face="Arial" color=#000080>PENDIENTES DE VERIFICACION',buff)
   xpos1:= at('<img src="images/vineta.gif" border="0" hspace="0"><font color="black" size="2"><strong><font face="Arial" color="black"> PENDIENTES DE VERIFICACION</strong>',buff)
   xpos2:= at('</TABLE>',substr(upper(buff),xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+8)
endif

xpos:= at('NO REGISTRA CHEQUES RECHAZADOS BANCO CENTRAL',buff)
if xpos>0
   xpos1:= at('CHEQUES RECHAZADOS BANCO CENTRAL',buff)-108
   xpos2:= at('<BR>',substr(upper(buff),xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+5)
endif

xpos:= at('NO REGISTRA MOROSIDAD VIGENTE',buff)
if xpos>0
   //xpos1:= at('<LI><FONT color=black><STRONG><FONT face="Arial" size=2 color=#000080>MOROSIDAD VIGENTE',buff)
   xpos1:= at('<img src="images/vineta.gif" border="0" hspace="0"><font color="black"><strong><font face="Arial" size="2" color="black"> MOROSIDAD VIGENTE</strong>',buff)
   xpos2:= at('<BR><BR>',substr(upper(buff),xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+5)
endif

xpos:= at('NO REGISTRA DATOS ACTUALES EN BANCO CENTRAL',buff)
if xpos>0
   xpos1:= at('<img src="images/vineta.gif" border="0" hspace="0"><font color="black"><strong><font face="Arial" size="2" color="black"> DATOS BANCO CENTRAL</strong>',buff)
   xpos2:= at('</BLOCKQUOTE>',substr(upper(buff),xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+21)
endif

xpos:= at('NO REGISTRA DATOS HISTORICOS EN LA CENTRAL DE DEUDORES DEL SISTEMA FINANCIERO BCRA',buff)
if xpos>0
   xpos1:= at('<img src="images/vineta.gif" border="0" hspace="0"><font color="black"><strong><font face="Arial" size="2" color="black"> DATOS HISTORICOS EN LA CENTRAL DE DEUDORES DEL SISTEMA FINANCIERO BANCO CENTRAL</strong>',buff)
   xpos2:= at('</BLOCKQUOTE>',substr(buff,xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+21)
endif

xpos:= at('NO REGISTRA DATOS ACTUALES ENTIDADES EN LIQUIDACION (BCRA)',buff)
if xpos>0
   xpos1:= at('<LI><FONT color=black size=2><STRONG><FONT face="Arial" color=#000080>DATOS ACTUALES ENTIDADES EN LIQUIDACION (BCRA)',buff)
   xpos2:= at('<BR>',substr(buff,xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+5)
endif

xpos:= at('NO REGISTRA DATOS ACTUALES EN DEUDORES MOROSOS DE EX-ENTIDADES FINANCIERA (BCRA)',buff)
if xpos>0
   xpos1:= at('<LI><FONT color=black size=2><STRONG><FONT face="Arial" color=#000080>DEUDORES MOROSOS DE EX-ENTIDADES FINANCIERA (BCRA)',buff)
   xpos2:= at('<BR>',substr(buff,xpos1))
   buff:= substr(buff,1,xpos1-1)+substr(buff,xpos1+xpos2+5)
endif

rta:= '/datos/sistema/'+time()+'.html'
memowrit(rta,buff)
Return rta

Function mat(s,b,d)
local rta
if d==nil
   return at(s,b)
else
   rta:= at(s,substr(b,d))
   rta:= rta + d -1
endif
return rta

Function consubcra()
local screen:= savescreen()
fbrowser := '/usr/bin/firefox '
__run(fbrowser+" http://www.bcra.gov.ar/cenries/cr010000.asp")
__run(fbrowser+" https://servicios1.afip.gov.ar/tramites_con_clave_fiscal/misAportes/pcc1AFIP.asp?cuilDES=0&logon=1")
restore screen from screen
return

Function verBcra(xcuit,xdni)
   local scr:= savescreen()
   local xsexo:= " "
   local hfile
   local h
   if xcuit==nil
      nRecu(5,5,10,70)
      xcuit:= 0
      xsexo:= " "
      @ 6,6 Say "CUIT:" get xcuit Picture "99999999999" valid (len(allTrim(str(xcuit)))==11 .and. ValiCuit(allTrim(str(xcuit)))) .or. len(allTrim(str(xcuit)))<=8
      @ 7,6 Say "SEXO:" get xsexo Picture "!" valid xsexo$"FM"
      Read
      if lastkey()==27
         restore screen from scr
         return .t.
      endif
      if len(alltrim(str(xcuit)))==11 .and. val(left(alltrim(str(xcuit)),2))>=30

	      hfile:= "/datos/iseven/hout/"+str(xcuit,11)+".html"

         ferase(hfile)

	      __run("/srv/sistema/sevenjd.sh "+str(xcuit,11))

         __run(browser+" "+hfile)
	 
         restore screen from scr
	      return .t.
         
      endif
      if len(allTrim(str(xcuit)))<=8
         xdni:= xcuit
         if GetCuil2(xdni,xSexo,@xcuit)
            xcuit:= val(GetCuit(xcuit,xSexo))
            auxCuit:= allTrim(str(xcuit))
         endif
      endif
      xdni:= val(substr(alltrim(str(xcuit)),3,8))
   else
      if mae_cli->(cmpreturn(xdni,,1,.f.))
         xsexo:= mae_cli->sexo
      endif
      if !xsexo$"MF"
         if confirm("SEXO",{"M","F"})==2
            xsexo:= "F"
         else
            xsexo:= "M"
         endif
      endif
      if GetCuil2(xdni,xSexo,@xcuit)
         xcuit:= val(GetCuit(xcuit,xSexo))
         auxCuit:= allTrim(str(xcuit))
      endif
   endif
   if len(allTrim(str(xcuit)))<>11
      xcuit:= val(GetCuit(xcuit,xSexo))
   endif
   /*
   if len(allTrim(str(xcuit)))==11
      //ver si hay informes guardados del seven
      idir:= "/datos/sistema/html/"+lower(XSEXO)+"/"
      aDir := Directory(idir,"HSD")
      aArch:= {}
      auxArch:= {}
      For i:= 1 to len(aDir)
          aSubDir:= Directory(idir+aDir[i,1]+"/"+strzero(xdni,8)+".*","HSD")
          for j:= 1 to len(aSubDir)
            xpos:= at(".",aSubDir[j,1])
            if xpos>0
               xdia:= ctod("01/01/"+aDir[i,1])+val(substr(aSubDir[j,1],xpos+1))
               aAdd(aArch,dtoc(xdia))
               aAdd(auxArch,idir+aDir[i,1]+"/"+aSubDir[j,1])
            endif
          endfor
      endfor
      if len(aArch)>0
         //ver archivos historicos del seven
         xpos:= confirm("Seven Historico",aArch,5,5,"M")
         if xpos>0
            //copy file (auxarch[xpos]) to ("/datos/tmphtml/"+alltrim(str(xdni))+".htm")
            //SwpRunCmd("html "+alltrim(str(xdni)),0,"","")
	         //svnrta:= svnResu(auxarch[xpos])
            __run(browser+" "+auxarch[xpos])
            //__run(browser+" "+svnrta)
            //ferase(svnrta)
            xshow:= .f.
         else
            xshow:= .t.
         endif
      else
         xshow:= .t.
      endif
      if xshow

	      hfile:= "/datos/iseven/hout/"+strzero(xdni,8)+lower(xsexo)+".txt.html"

         ferase(hfile)

	      __run("/srv/sistema/sevenfd.sh "+strzero(xdni,8)+" "+lower(xsexo))

         __run(browser+" "+hfile)

	      ///obtener el cuit
	      xcuil:= ""
         h:= fopen(hfile,0)
         if h>0
            xl:= fseek(h,0,2)
            fseek(h,0,0)
            buff:= space(xl)
            fread(h,@buff,xl)
            fclose(h)
            if strzero(xdni,8)$buff .and. ">"+upper(xsexo)+"<"$buff
               poscuit:= at("Cuit:",buff)
               if poscuit>0
                  xcuil:= substr(buff,poscuit+56,11)
                  if val(substr(xcuil,3,8))<>xdni
                     xcuil:= ""
                  endif
               endif
               posnomb:= at("lblApellidoNombre>",buff)
               if posnomb>0
                  xnombre:= substr(buff,posnomb+18)
                  posnomb:= at("</SPAN>",xnombre)
                  if posnomb==0
                     xnombre:= ""
                  else
                     xnombre:= left(xnombre,posnomb-1)
                  endif
               endif
            endif
         endif
	
	      ///copiar a un historico
         xdia:= mydate()-ctod("01/01/"+str(year(mydate()),4))
         copy file (hfile) to ("/datos/sistema/html/"+lower(xsexo)+"/"+str(year(mydate()),4)+"/"+strzero(xdni,8)+"."+strzero(xdia,3))
         if !empty(xcuil)
            if !cuil->(dbSeek(str(xdni,8)+xsexo,.f.))
               cuil->(ndbappend())
               cuil->dni:= xdni
               cuil->sexo:= xsexo
               cuil->cuil:= xcuil
            else
               cuil->(nrlock())
            endif
            if empty(cuil->nombre)
               cuil->nombre:= xnombre
            endif
            cuil->fecha:= date()
            cuil->hora:= time()
            cuil->html:= "/datos/sistema/html/"+lower(xsexo)+"/"+str(year(mydate()),4)+"/"+strzero(xdni,8)+"."+strzero(xdia,3)
            cuil->(dbunlock())
            cuil->(dbcommit())
         endif
      endif
   endif
   */
   restore screen from scr
Return .t.

Procedure totprnCobr()
if confirm("Imprime Pedido de Informes",{"Si","No"})==1
   select confdat
   dbSetOrder(4)
   dbSeek("V")
   //scope set scope to 'V'
   ordscope(0,'V')
   ordscope(1,'V')
   While !Eof()
      prnCobr(.f.)
      work()
      dbSkip()
   Enddo
   //scope set scope to
   ordscope(0,nil)
   ordscope(1,nil)
   dbSetOrder(1)
endif

return

Function GetGaranteDE(xdni)
local rta:= space(40)
local mcrn:= 0
if xdni>0
   mcrn:= mae_cli->(recno())
   if mae_cli->(cmpreturn(xdni,,1,.f.))
      rta:= mae_cli->nombre
   else
      cdrn:= confdat->(recno())
      if confdat->(cmpreturn(xdni,,1,.f.))
         rta:= confdat->nombre
      endif
      confdat->(dbgoto(cdrn))
   endif
   mae_cli->(dbgoto(mcrn))
endif
Return rta

Function prnCobr(forzado,esparatarj)
   local scr:= savescreen()
   MARG:= "    "
   ifnil(@esparatarj,"C")
   if !forzado
      xes:= .f.
      if mae_cli->(cmpreturn(confdat->dni,,1,.f.))
         mae_Cred->(dbSetOrder(1))
         if mae_cred->(dbSeek(confdat->dni,.f.))
            xes:= .t.
         endif
         if !xes
            mae_Cred->(dbSetOrder(2))
            if mae_cred->(dbSeek(confdat->dni,.f.))
               xes:= .t.
            endif
         endif
         if !xes
            tarjetas->(dbSetOrder(1))
            if tarjetas->(dbSeek(confdat->dni,.f.))
               xes:= .t.
            endif
         endif
         if !xes
            tarjetas->(dbSetOrder(4))
            if tarjetas->(dbSeek(confdat->dni,.f.))
               xes:= .t.
            endif
         endif
      endif
   endif
   if forzado .or. (confdat->status == "V" .and. empty(confdat->fecimp) .and. !xes)
      xtrabajo:= .f.
      xdomicilio:= .f.
      do case
      case confdat->opcion==1
         xtrabajo:= .t.
         xdomicilio:= .t.
      case confdat->opcion==2
         xdomicilio:= .t.
      case confdat->opcion==3
         xtrabajo:= .t.
      case confdat->opcion==4
         xtrabajo:= .t.
         xdomicilio:= .t.
      case confdat->opcion==5
         xdomicilio:= .t.
      case confdat->opcion==6
         xtrabajo:= .t.
      case confdat->opcion==7
         xtrabajo:= .t.
         xdomicilio:= .t.
      case confdat->opcion==8
         xdomicilio:= .t.
      case confdat->opcion==9
         xtrabajo:= .t.
      endcase
      if __rpv
         startprn(.f.,2)
      else
         startprint(pFacturas,1)
      endif
      ?
      ?
      
      xxsuc:= "CENTRAL"
      if confdat->sucursal==4
         xxsuc:= "RIVERA INDARTE"
      endif	
      ? nExpande("Facil S.A.                                              SUC.: "+xxsuc)
      ? nNegrita("Pr‚stamos personales")
      ? "---------------------------------------------------------------------------"
      ? nComprime(direcc+" - "+telef),"       N§",alltrim(str(confdat->id))
      ?
      if confdat->comercio>0
         comercio->(cmpreturn(confdat->comercio,,1,.f.))
         ? marg,nNegrita("COMERCIO: "+str(confdat->comercio)+" "+alltrim(COMERCIO->NOMBRE))
      endif
      if esparatarj=="T"
         ? marg,Space(35),"*** PARA FACIL CARD ***"
      endif
      if esparatarj=="A"
         ? marg,Space(35),"*** PARA ALQUILER ***"
      endif
      if confdat->capital>0
         ? marg,Space(35),"CAPITAL SOLICITADO:",nNegrita(AllTrim(Str(confdat->capital,10,2)))
      endif
      ? marg,nExpande("DNI:"+str(confdat->dni,8)+" "+alltrim(confdat->nombre))
      if confdat->garantede>0
         gnombre:= getGaranteDe(confdat->garantede)
         ? marg,nExpande("GARANTE DE DNI:"+str(confdat->garantede,8)+" "+alltrim(gnombre))
      endif
      if confdat->capital>0
         ? marg,Space(35),"CAPITAL AUTORIZADO: ______________"
      endif
      if xdomicilio
         ? marg,nNegrita("INFORME DOMICILIARIO")
         ?
         ? marg,"DOMICILIO: "+confdat->domicilio
         ? marg,"BARRIO...: "+confdat->barrio
         ? marg,"LOCALIDAD: "+confdat->localidad
         ? marg,"                                            ÚÄÄ¿   ÚÄÄ¿"
         ? marg,"VERIFICO DOMICILIO Y NUMERACION CORRECTA: SI³  ³ NO³  ³"
         ? marg,"                                            ÀÄÄÙ   ÀÄÄÙ"
         ? marg,"LADO IZQUIERDO:                                                "
         ? marg,"               ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"LADO DERECHO..:                                                "
         ? marg,"               ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"FACHADA.......:                                                "
         ? marg,"               ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"CON QUIEN VIVE:                                                "
         ? marg,"               ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"TIPO DE CONSTRUCCION:                                          "
         ? marg,"                     ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"DESDE CUANDO HABITA.:                                          "
         ? marg,"                     ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"                  ÚÄÄ¿   ÚÄÄ¿                                  "
         ? marg,"ES PROPIETARIO: SI³  ³ NO³  ³    NRO FOTO:    _            .JPG"
         ? marg,"                  ÀÄÄÙ   ÀÄÄÙ              ÄÄÄ ÄÄÄÄÄÄÄÄÄÄÄÄ    "
         ? marg,"VERIFICADO POR:                                                "
         ? marg,"               ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ?
      endif
      if xtrabajo
         ?
         ? marg,nNegrita("VERIFICACION LABORAL")
         ?
         ? marg,"EMPRESA..: "+confdat->empresa
         ? marg,"DOMICILIO: "+confdat->domiemp
         ? marg,"BARRIO...: "+confdat->barrioemp
         ? marg,"LOCALIDAD: "+confdat->locaemp
         ? marg,"                           ÚÄÄ¿          ÚÄÄ¿      ÚÄÄÄÄÄÄÄÄÄÄ¿"
         ? marg,"TIPO DE ACTIVIDAD: COMERCIO³  ³ INDUSTRIA³  ³ OTROS³          ³"
         ? marg,"                           ÀÄÄÙ          ÀÄÄÙ      ÀÄÄÄÄÄÄÄÄÄÄÙ"
         ? marg,"ANTIGUEDAD...:"             
         ? marg,"              ÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"POSEE EMBARGO:"
         ? marg,"              ÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"CANTIDAD DE EMPLEADOS EN EL ESTABLECIMIENTO:"
         ? marg,"                                            ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"CONFIRMO DATOS:                                                "
         ? marg,"               ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"VERIFICADO POR:                                                "
         ? marg,"               ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"OBSERVACIONES.:                                                "
         ? marg,"               ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ?
      endif
      if !empty(confdat->obstel)
         ? marg,"ES CLIENTE PERO VERIFICAR IGUAL.",nNegrita(confdat->obstel)
         ?
      endif
      ? marg,"FECHA: "+Dtoc(confdat->fecha)+" - "+confdat->hora+" USUARIO: "+n_whoami(confdat->peduserid)
      /// ver si se imprime recibo de 10 mangos
      if cobinfo->(cmpreturn(confdat->id,,1,.f.))
         ? marg,"Informe "
	 if !empty(cobinfo->motinfo)
	    ?? "Motivo:",alltrim(cobinfo->motinfo)+" "
	 endif
	 ?? "$"+alltrim(str(cobinfo->importe,10,2))+".-"
         ? marg,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"C¢rdoba,",strfec,"          N§",alltrim(str(cobinfo->movim)),"- Copia"
         ?
         ? marg,"Recibi de: ",ncomprime(alltrim(confdat->nombre))," la suma de $"+alltrim(str(cobinfo->importe,10,2))+".-"
         ? marg,"En concepto de Gastos por informes."
	 if !empty(cobinfo->motinfo)
	    ?? "  Obs:",alltrim(cobinfo->motinfo)
	 endif
         ?
         ?
         ? marg,"                                       Sello de Caja."
         ?
         ? marg,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? marg,"C¢rdoba,",strfec,"          N§",alltrim(str(cobinfo->movim)),"- Original"
         ?
         ? marg,"Recibi de: ",ncomprime(alltrim(confdat->nombre))," la suma de $"+alltrim(str(cobinfo->importe,10,2))+".-"
         ? marg,"En concepto de Gastos por informes."
	 if !empty(cobinfo->motinfo)
	    ?? "  Obs:",alltrim(cobinfo->motinfo)
	 endif
         ?
         ?
         ? marg,"                                       Sello de Caja."
      endif
      eject
      if __rpv
         endprn(1,.f.,,,,'/datos/sistema/splaser/info')
      else
         endprint()
      endif
      confdat->(nrlock())
      confdat->fecimp:= myDate()
      confdat->(ndbunlock())
      confdat->(dbcommit())
   endif
   restore screen from scr
Return .t.

Function ConfIC()
local scr:= saveScreen()
local xdatosok:= " "
local ximpreso:= " "
local xobs:= space(50)
select InfoCome
if rlock()
   nRecu(4,5,8,70)
   @5,6 Say "DATOS OK:" color nGetColor(6) Get xdatosok color nGetColor(11) Picture "@!" valid xdatosok$"SN"
   @6,6 Say "IMPRESO.:" color nGetColor(6) Get ximpreso color nGetColor(11) Picture "@!" valid ximpreso$"SN"
   @7,6 Say "OBSERVAC:" color nGetColor(6) Get xobs     color nGetColor(11) Picture "@!"
   read
   if lastkey()==K_ENTER
      if !n_Login()
         restore screen from scr
         Return
      endif
      if !Autorizado("FACTURACION")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         restore screen from scr
         Return
      endif
      if confirm("Confirma datos:",{"Si","No"})==1
         replace infocome->datosok with xdatosok
         replace infocome->impreso with ximpreso
         replace infocome->observ  with xobs
         replace infocome->status  with "C"
         replace infocome->fecconf with myDate()
         replace infocome->horaconf with time()
         replace infocome->userid with n_userid()
      endif
   endif
   select InfoCome
   dbunlock()
else
   Error("Registro esta siendo confirmado en otra pantalla")
endif
restore screen from scr
return

Procedure DevCarta()
local scr:= saveScreen()
local xdni:= 0
local xmot:= 0
local xtc:= 0
local xdt:= " "
if !n_Login()
   Return
endif
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "DNI.................:" get xdni Picture "99999999" valid {|| x:= ayucli(@xdni),if(x,verCartas(xdni),nil),say(mae_cli->nombre,6,37),x}
   @ 7,6 Say "MOTIVO DE DEVOLUCION:" get xmot Picture "99" valid {|| x:= ayumotdev(@xmot),say(motdev->nombre,7,37),x}
   @ 8,6 Say "TIPO DE CARTA.......:" get xtc Picture "99" valid {|| x:= ayutipocarta(@xtc),say(tipocar->nombre,8,37),x}
   @ 9,6 Say "[D]OMIC./[T]RABAJO..:" get xdt Picture "!" valid xdt$"DT"
   read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma datos",{"Si","No"})==1
      if mae_cli->(cmpreturn(xdni,,1,.f.))
         mae_cli->(nrlock())
         if xdt=="D"
            mae_cli->nomandardo:= .t.
         else
            mae_cli->nomandartr:= .t.
         endif
         devcarta->(ndbAppend())
         devcarta->userid:= n_UserId()
         devcarta->codigo:= xmot
         devcarta->dni:= xdni
         devcarta->fecha:= myDate()
         devcarta->hora:= time()
         devcarta->tipocarta:= xtc
         devcarta->nomandar:= xdt
         dbunlockall()
         dbcommitall()
      endif
   endif
enddo
restore screen from scr
Return

Procedure ReactCarta()
local scr:= saveScreen()
local xdni:= 0
local xmot:= 0
local xtc:= 0
local xdt:= " "
if !n_Login()
   Return
endif
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "DNI.................:" get xdni Picture "99999999" valid {|| x:= ayucli(@xdni),if(x,verCartas(xdni),nil),say(mae_cli->nombre,6,37),x}
   @ 9,6 Say "[D]OMIC./[T]RABAJO..:" get xdt Picture "!" valid xdt$"DT"
   read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma datos",{"Si","No"})==1
      if mae_cli->(cmpreturn(xdni,,1,.f.))
         mae_cli->(nrlock())
         if xdt=="D"
            mae_cli->nomandardo:= .f.
         else
            mae_cli->nomandartr:= .f.
         endif
         devcarta->(ndbAppend())
         devcarta->userid:= n_UserId()
         devcarta->codigo:= -1
         devcarta->dni:= xdni
         devcarta->fecha:= myDate()
         devcarta->hora:= time()
         devcarta->tipocarta:= -1
         devcarta->nomandar:= xdt
         dbunlockall()
         dbcommitall()
      endif
   endif
enddo
restore screen from scr
Return


Function verCartas(xdni)
local getlist:= {}
local sen:= .f.
local i
local arec:= {}
ctrlcart->(dbSetOrder(3))
devcarta->(dbSetOrder(1))
if devcarta->(dbSeek(str(xdni,8),.f.))
   sen:= .t.
   startprn(.t.,1)
   ? "Listado de cartas devueltas por el correo"
   ? "Cliente:",xdni,mae_cli->nombre
   ? "Fecha Motivo Dev.               Tipo de Carta            D/T  Usuario"
   ? "---------------------------------------------------------------------"
   while devcarta->(!Eof() .and. dni==xdni)
      if devcarta->codigo==-1
         ? devcarta->fecha,;
           "REACTIVAR ENVIO DE CARTAS                          ",;
           devcarta->nomandar,;
           n_whoami(devcarta->userid)
      else
         ? devcarta->fecha,;
           motdev->(cmpReturn(devcarta->codigo,{|| nombre},1,.f.)),;
           tipocar->(cmpReturn(devcarta->tipocarta,{|| nombre},1,.f.)),;
           devcarta->nomandar,;
           n_whoami(devcarta->userid)
      endif
      devcarta->(dbSkip())
   enddo
endif
if ctrlcart->(dbSeek(str(xdni,8),.f.))
   if !sen
      startprn(.t.,1)
   endif
   ? "Listado de cartas enviadas"
   ? "Cliente:",xdni,mae_cli->nombre
   ? "Fecha Tipo Carta Nï¿½Carta"
   ? "---------------------------------------------------------------------"
   arec:= {}
   while ctrlcart->(!Eof() .and. dni==xdni)
      ctrlcart->(aAdd(arec,recno()))
      ctrlcart->(dbSkip())
   enddo
   aSort(aRec)
   for i:= 1 to len(aRec)
      ctrlcart->(dbgoto(aRec[i]))
      xref:= ""
      if !empty(ctrlcart->codop)
         xref:= ctrlcart->(alltrim(codop)+"/"+alltrim(str(nrocred)))+" "
      endif
      if !empty(ctrlcart->titular)
         tarjetas->(cmpreturn(ctrlcart->titular,{|| ntarj},1,.f.))
         xref+= "TARJ. "
      endif
      if !empty(ctrlcart->email)
         xent:= "EMAIL  "
      else
      do case
      case ctrlcart->entregada=="S"
         xent:= "ENTREG."
      case ctrlcart->entregada=="N"
         xent:= "NO ENT."
      case ctrlcart->entregada==" "
         xent:= "PEND.  "
      endcase
      endif
      xtipocarta:= alltrim(ctrlcart->tipocart)
      if ctrlcart->cartanum>0
         //buscar en cartas/clientes.dbf
	 if clientes->(dbseek(ctrlcart->cartanum,.f.))
	    if !alltrim(clientes->dpto)$xtipocarta
     	       xtipocarta+= " "+alltrim(clientes->dpto)
	    endif
	    if !alltrim(clientes->motivo)$xtipocarta
     	       xtipocarta+= " "+alltrim(clientes->motivo)
	    endif
	 endif
      endif
      esmail:= .f.
      if xtipocarta=="RES.TARJ"
         xtipocarta:= "RESUMEN POR MAIL"
         esmail:= .t.
      else
         if !empty(ctrlcart->email)
            esmail:= .t.
	 endif
      endif
      espromo:= .f.
      if esmail
	    //ver si es promo o no
	    espromo:= !("^"+alltrim(ctrlcart->tipocart)+"^"$"^AVISO VT^AVISO RE^RES.TARJ^APROB.CR^M1-CREDI^M3-AJ^M3-ACT^M2-ACT^M2-AJ^")
      endif
      xtipocarta:= padr(xtipocarta,50)
      if !espromo
      if esmail
        ? ctrlcart->fecha,PADR(xtipocarta,16),;
    	    "E-Mail:",;
    	    alltrim(ctrlcart->email)
      else
        ? ctrlcart->fecha,xtipocarta,ctrlcart->cartanum,padr(xref,12),;
    	    xent,;
    	    alltrim(ctrlcart->obs),;
    	    "Domic.:",;
    	    alltrim(ctrlcart->domicilio),;
    	    alltrim(barrios->(cmpReturn(ctrlcart->barrio,{|| descrip+" Z:"+str(zona) },1,.f.))),;
    	    alltrim(ctrlcart->localidad),;
    	    alltrim(str(ctrlcart->codpost)),;
    	    alltrim(ctrlcart->empresa),;
    	    dtoc(ctrlcart->fecrecep)
      endif
      endif
   endfor
   eject
   endprn()
else
   if sen
      eject
      endprn()
   endif
endif

return

Function ayumotdev(xmot)
if empty(xmot)
   if ayuda2("CODIGO DESCRIPCION","STR(CODIGO)+'ï¿½'+NOMBRE",,"MOTDEV",{{"Cï¿½digo:",1}})
      xmot:= motdev->codigo
      return .t.
   else
      return .f.
   endif
else
   return motdev->(cmpReturn(xmot,,1,.f.))
endif
return .f.

Function ayutipocarta(xtc)
if empty(xtc)
   if ayuda2("CODIGO DESCRIPCION","STR(CODIGO)+'ï¿½'+NOMBRE",,"TIPOCAR",{{"Cï¿½digo:",1}})
      xtc:= TIPOCAR->codigo
      return .t.
   else
      return .f.
   endif
else
   return TIPOCAR->(cmpReturn(xtc,,1,.f.))
endif
return .f.

Procedure PrnSemaforo(xprinter,xcolor)
local xstart:= seconds()
local scr:= saveScreen()
xprinter:= PADR(xprinter,10)
do case
case UPPER(xcolor)=="ROJO"
   if semaforo->(dbSeek(xprinter,.f.))
      while !semaforo->(rlock())
         xsecond:= seconds()
         while seconds()<xsecond+1
         enddo
         if xstart+10<seconds()
            Errorz("Espere un momento","Impresora Bloqueada")
         endif
      enddo
   endif
case UPPER(xcolor)=="VERDE"
   if semaforo->(dbSeek(xprinter,.f.))
      xsecond:= seconds()
      while seconds()<xsecond+5
      enddo
      semaforo->(dbunlock())
   endif
endcase
Restore Screen From scr
return

Function mSaldoCuota(x,ufec)
local xdebe:= xhaber:= 0,xsen:= .f.
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.f.))
While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. cta_cte->cuota==x
   if uFec<cta_Cte->FecAlt
      uFec:= cta_Cte->fecalt
   endif
   xdebe+=  cta_cte->debe
   xhaber+= cta_cte->haber
   cta_cte->(dbSkip())
EndDo
Return Round(Mae_cred->impCuota+(xDebe-xHaber),2)

Function CancCred()
Local Scr:= SaveScreen(),Cod:= '   ',Cre:= 0,oldColor:= SetColor(nGetColor(6))
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   SetPos(0,0)
Text
ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿
³CODIGO:    CREDITO:                 DESCRIPCION:                           ³
ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´
³SOLICITANTE:                                         TE:                   ³
³GARANTE....:                                         TE:                   ³
ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´
EndText
   @ 2,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 2,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   Cod:= mae_cred->codop
   @ 2,10 Say Cod Picture "@!"
   @ 2,22 Say Cre Picture "9999999999"
   @ 2,51 Say Mae_oper->(cmpReturn(Cod,{|| descrip },1,.f.)) Picture "@!"
   if mae_cred->comercio>0
      @ 3,30 Say " COMERCIO: "+Comercio->(cmpReturn(mae_cred->comercio,{|| nombre },1,.f.))
   endif
   @ 4,15 Say Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| str(codigo)+' '+left(nombre,30)},1,.f.)) Picture "@!"
   @ 4,59 Say Mae_Cli->Telefono
   @ 5,15 Say Mae_Cli->(cmpreturn(Mae_cred->codgara ,{|| str(codigo)+' '+left(nombre,30)},1,.f.)) Picture "@!"
   @ 5,59 Say Mae_Cli->Telefono
   //Saldo de cuenta corriente a Cero Cuota por cuota
   if cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+Str(0,2),.f.))
      if cta_cte->codint!=1
         //error
         Error("Error en archivo de cta.cte","llamar analista")
         Loop
      else
         if Abs(Mae_Cred->(ImpCuota*Cuotas)-cta_cte->debe)>0.02
            Error("Error en archivo de cta.cte","llamar analista")
            Loop
         else
            cta_cte->(nrLock())
            replace cta_cte->debe with mae_Cred->(ImpCuota*Cuotas)
            cta_cte->(ndbunlock())
         endif
      endif
   endif
   For Cta:= 1 to mae_cred->Cuotas
       uFec:= ctod('')
       sCta:= mSaldoCuota(Cta,@uFec)
       if Empty(uFec)
          uFec:= myDate()
       endif
       if Abs(sCta)>0.00
          //arreglar saldo
          Cta_cte->(dbAppend())
          Replace cta_cte->CODIGO with mae_Cred->codsolic
          if sCta>0
             Replace cta_cte->HABER with sCta
          Else
             Replace cta_cte->DEBE  with Abs(sCta)
          endif
          Replace cta_cte->CODOP with mae_Cred->codop
          Replace cta_cte->NROCRED with mae_Cred->nroCred
          Replace cta_cte->CUOTA with cta
          Replace cta_cte->FECALT with ufec
          Replace cta_cte->FECMOV with ufec
          Replace cta_cte->CODINT with 6
          Replace cta_cte->FACTURA with mae_Cred->factura
          cta_cte->(ndbunlock())
          //falta ver la imputacion del arreglo
       endif
   EndFor
EndDo
Restore Screen From Scr
Return

Function FmtDay(f,auxstr)
Local rta:= Str(Day(f),2)+' de '+AllTrim(tMes(Month(f)))+' de '+Str(year(f),4)+'.'
if auxstr<>nil
   rta:= auxstr+" "+rta
endif
Return rta

Procedure RegistraRechazos()
Local scr:= saveScreen()
Local xcodigo:= 0
Local xnombre:= Space(40)
Local xobs1:= Space(50)
Local xobs2:= Space(50)
Local xobs3:= Space(50)
Local xobs4:= Space(50)
Local xobs5:= Space(50)
Local xinfocome:= " "
Local xseven:= " "
Local xdomicilio:= " "
Local xtrabajo:= " "
Local xafip:= " "
Local xanses:= " "
Local xbcra:= " "
if !n_Login()
   Return
endif
While .t.
   xcodigo:= 0
   xnombre:= Space(40)
   xobs1:= Space(50)
   xobs2:= Space(50)
   xobs3:= Space(50)
   xobs4:= Space(50)
   xobs5:= Space(50)
   xinfocome:= " "
   xseven:= " "
   xdomicilio:= " "
   xtrabajo:= " "
   xafip:= " "
   xanses:= " "
   xbcra:= " "
   nRecu(5,5,23,70,"REGISTRAR RECHAZOS DE CREDITOS")
   @ 8,6 Say "DNI/CUIT:" Get xcodigo Picture "99999999999" valid !Empty(xcodigo)
   read
   if lastkey()==27
      exit
   endif
   VERSICONFIRMA(xcodigo)
   mae_cli->(cmpreturn(xcodigo,,1,.f.))
   xnombre:= mae_cli->nombre
   if rechazos->(cmpreturn(str(xcodigo,11),,1,.f.))
      if confirm("Cliente presenta rechazos anteriores",{"Volver atras","Continuar"})<>2
         Loop
      endif
      if empty(xnombre)
         xnombre:= rechazos->nombre
      endif
   endif
   ///verificacion automatica
   infocome->(dbSetOrder(1))
   if infocome->(dbSeek(xcodigo,.f.))
      while infocome->(!Eof() .and. dni==xcodigo)
         if infocome->(empty(codop))
            if infocome->status<>"V"
               if infocome->DATOSOK=="N"
                  xinfocome:= "M"
               else
                  xinfocome:= "B"
               endif
            endif
         endif
         infocome->(dbSkip())
      enddo
   endif
   Confdat->(dbSetOrder(1))
   if confdat->(dbSeek(xcodigo,.f.))
      while confdat->(!Eof() .and. dni==xcodigo)
         if confdat->(empty(codop) .and. fecha>=myDate()-30)
            //opciones "1 de domicilio y trabajo"
            //        ,"2 de domicilio"
            //        ,"3 de trabajo"
            //        ,"4 a GESER"
            //        ,"5 YA PEDIDO a GESER"
            do case
            case confdat->opcion==1
               if empty(confdat->userid)
                  xdomicilio:= " "
               else
                  if confdat->datosok=="S"
                     xdomicilio:= "B"
                  else
                     xdomicilio:= "M"
                  endif
               endif
               if empty(confdat->useridemp)
                  xtrabajo:= " "
               else
                  if confdat->datosokemp=="S"
                     xtrabajo:= "B"
                  else
                     xtrabajo:= "M"
                  endif
               endif
            case confdat->opcion==2
               if empty(confdat->userid)
                  xdomicilio:= " "
               else
                  if confdat->datosok=="S"
                     xdomicilio:= "B"
                  else
                     xdomicilio:= "M"
                  endif
               endif
            case confdat->opcion==3
               if empty(confdat->useridemp)
                  xtrabajo:= " "
               else
                  if confdat->datosokemp=="S"
                     xtrabajo:= "B"
                  else
                     xtrabajo:= "M"
                  endif
               endif
            case confdat->opcion==4
            case confdat->opcion==5
            case confdat->opcion==6
            case confdat->opcion==7
               if empty(confdat->userid)
                  xdomicilio:= " "
               else
                  if confdat->datosok=="S"
                     xdomicilio:= "B"
                  else
                     xdomicilio:= "M"
                  endif
               endif
               if empty(confdat->useridemp)
                  xtrabajo:= " "
               else
                  if confdat->datosokemp=="S"
                     xtrabajo:= "B"
                  else
                     xtrabajo:= "M"
                  endif
               endif
            case confdat->opcion==8
               if empty(confdat->userid)
                  xdomicilio:= " "
               else
                  if confdat->datosok=="S"
                     xdomicilio:= "B"
                  else
                     xdomicilio:= "M"
                  endif
               endif
            case confdat->opcion==9
               if empty(confdat->useridemp)
                  xtrabajo:= " "
               else
                  if confdat->datosokemp=="S"
                     xtrabajo:= "B"
                  else
                     xtrabajo:= "M"
                  endif
               endif
            endcase
         endif
         confdat->(dbSkip())
      enddo
   endif
   xseven:= "B"
   ///fin verificacion automatica
   @ 9,6 Say "NOMBRE:" Get xnombre Picture "@!" valid !Empty(xnombre)
   @10,6 Say "OBSERVACIONES"
   @11,6 Get xobs1 Picture "@!"
   @12,6 Get xobs2 Picture "@!"
   @13,6 Get xobs3 Picture "@!"
   @14,6 Get xobs4 Picture "@!"
   @15,6 Get xobs5 Picture "@!"
   @16,6 SAY "                (B->Bien M->Mal Enter->No verificado)"
   @16,6 Say "x INFOCOME:" Get xinfocome  Picture "!" valid xinfocome$"BM "
   //@17,6 Say "x SEVEN...:" Get xseven     Picture "!" valid xseven$"BM "
   @18,6 Say "x DOMICIL.:" Get xdomicilio Picture "!" valid xdomicilio$"BM "
   @19,6 Say "x TRABAJO.:" Get xtrabajo   Picture "!" valid xtrabajo$"BM "
   @20,6 Say "x AFIP....:" Get xafip      Picture "!" valid xafip$"BM "
   @21,6 Say "x ANSES...:" Get xanses     Picture "!" valid xanses$"BM "
   @22,6 Say "x BCRA....:" Get xbcra      Picture "!" valid xbcra$"BM "
   Read
   if lastkey()==27
      Loop
   endif
   if confirm("Confirma datos:",{"Si","No"})==1
      rechazos->(ndbAppend())
      rechazos->fecha     := myDate()
      rechazos->hora      := time()
      rechazos->codigo    := xcodigo
      rechazos->nombre    := xnombre
      rechazos->obs1      := xobs1
      rechazos->obs2      := xobs2
      rechazos->obs3      := xobs3
      rechazos->obs4      := xobs4
      rechazos->obs5      := xobs5
      rechazos->infocome  := xinfocome
      rechazos->seven     := xseven
      rechazos->domicilio := xdomicilio
      rechazos->trabajo   := xtrabajo
      rechazos->afip      := xafip
      rechazos->anses     := xanses
      rechazos->bcra      := xbcra
      rechazos->userid    := n_UserId()
      rechazos->(dbunlock())
      rechazos->(dbCommit())
   endif
enddo
restore Screen From Scr
Return

Function VerCheques(xdni,lmuestra)
Local aRta:= {}
local facil
local xcuenta
local tieneop:= .f.
local ca:= select()
//if !file("/mnt/pd/sistema/cheq_ter.dbf")
//   return aRta
//endif
ifnil(@lmuestra,.t.)
cheq_ter->(dbSetOrder(1))
cheq_ter->(dbSeek(str(xdni,8),.f.))
while cheq_Ter->(!Eof() .and. cliente==xdni)
   if cheq_ter->nrodeop==1
      if cheq_Ter->dev_che
         aAdd(aRta,"CH.DEV.Nï¿½"+Cheq_ter->nrocheque+" vto:"+dtoc(cheq_Ter->vtocheque)+"/Para ser aplicado a: "+alltrim(cheq_Ter->comentario)+"/Obs.: "+alltrim(cheq_Ter->observ))
      else
         if cheq_ter->(empty(egreso_che))
            aAdd(aRta,"CH.Nï¿½"+Cheq_ter->nrocheque+" vto:"+dtoc(cheq_Ter->vtocheque)+"/Para ser aplicado a: "+alltrim(cheq_Ter->comentario))
         endif
      endif
   else
      if cheq_Ter->dev_che
         //aAdd(aRta,"CH.DEV.Nï¿½"+Cheq_ter->nrocheque+" vto:"+dtoc(cheq_Ter->vtocheque)+" "+str(cheq_ter->importe_ch,10,2)+" /Cheque ingresado por operacion" )
	 tieneop:= .t.
      else
         if cheq_ter->(empty(egreso_che))
            //aAdd(aRta,"CH.Nï¿½"+Cheq_ter->nrocheque+" vto:"+dtoc(cheq_Ter->vtocheque)+" "+str(cheq_ter->importe_ch,10,2)+" /Cheque ingresado por operacion" )
  	    tieneop:= .t.
         endif
      endif
   endif
   cheq_Ter->(dbSkip())
enddo
//buscar tambien por la cuenta 
if select("FCLI")==0
   FACIL:= "/datos/sistema/facil/"
   nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
endif
select fcli
locate for dni == xdni
if found()
   xcuenta:= fcli->codigo
   cheq_ter->(dbSetOrder(1))
   cheq_ter->(dbSeek(str(xcuenta,8),.f.))
   while cheq_Ter->(!Eof() .and. cliente==xcuenta)
      if cheq_ter->nrodeop<>1
         if cheq_Ter->dev_che
            //aAdd(aRta,"CH.DEV.Nï¿½"+Cheq_ter->nrocheque+" vto:"+dtoc(cheq_Ter->vtocheque)+" "+str(cheq_ter->importe_ch,10,2)+" /Cheque ingresado por operacion" )
            tieneop:= .t.
         else
            if cheq_ter->(empty(egreso_che))
               //aAdd(aRta,"CH.Nï¿½"+Cheq_ter->nrocheque+" vto:"+dtoc(cheq_Ter->vtocheque)+" "+str(cheq_ter->importe_ch,10,2)+" /Cheque ingresado por operacion" )
 	       tieneop:= .t.
            endif
         endif
      endif
      cheq_Ter->(dbSkip())
   enddo
   cheq_ter->(dbSetOrder(7))
   cheq_ter->(dbSeek(str(xcuenta,8),.f.))
   while cheq_Ter->(!Eof() .and. cli2==xcuenta)
      if cheq_ter->cliente<>xcuenta
         if cheq_ter->nrodeop<>1
            if cheq_Ter->dev_che
	       tieneop:= .t.
               //aAdd(aRta,"CH.DEV.Nï¿½"+Cheq_ter->nrocheque+" vto:"+dtoc(cheq_Ter->vtocheque)+" "+str(cheq_ter->importe_ch,10,2)+" /Cheque ingresado por operacion" )
            else
               if cheq_ter->(empty(egreso_che))
 	          tieneop:= .t.
                  //aAdd(aRta,"CH.Nï¿½"+Cheq_ter->nrocheque+" vto:"+dtoc(cheq_Ter->vtocheque)+" "+str(cheq_ter->importe_ch,10,2)+" /Cheque ingresado por operacion" )
               endif
            endif
         endif
      endif
      cheq_Ter->(dbSkip())
   enddo
   cheq_ter->(dbSetOrder(1))
endif
if tieneop
  aAdd(aRta,"Cliente con operaciones de cheques de terceros..." )
  aAdd(aRta,"Consultar Estado de Cuenta con la Gerencia" )
endif
if !empty(facil)
   nuse()
endif
select (ca)
if len(aRta)>0
   if lmuestra
      Confirm("Cheques de Terceros:",aRta,3,3,"M")
   endif
endif
Return aRta

/*
                 VERIFICACION DE CUIT/CUIL (generico)
El CUIL  consta de  11 numeros.   Los  10 primeros  (2 +  8)
constituyen  el  codigo  de  identificacion  y el ultimo, el
digito de verificacion.   Para obtener esta verificacion  se
procede de la siguiente forma:  A cada digito del codigo, se
lo multiplica por los siguientes numeros  (respectivamente)
5, 4, 3, 2, 7, 6, 5, 4, 3, 2 y cada valor obtenido, se  suma
para obtener  una expresion  (que llamaremos  "valor 1".   A
este "valor 1", se le  saca el resto de  la division
entera a 11.  Se obtiene de esta forma un numero (del 0  al
10) (que llamamos "valor 2").  Sacamos la  diferencia entre
11 y el "valor 2", y obtenemos un valor comprendido entre 1
y 11  (llamemosle "valor 3").   Si "valor 3"=11, el  codigo
verificador es cero.  Si "valor 3"=10, el codigo verificador
es 9.  En cualquier otro  caso, el  codigo verificador  es
"valor 3".
Ejemplo numerico con un numero de CUIT, que es 20-17254359-7.
      2    7    2    5    7    6    1    0    4    2  5
    x
      5    4    3    2    7    6    5    4    3    2
     10 + 28  + 6 + 10 + 49 + 36 +  5  + 0 + 12 +  4 = 160 / 11
          12                                            50   14
                                                         6




      2    0    1    7    2    5    4    3    5    9
    x
      5    4    3    2    7    6    5    4    3    2
     ------------------------------------------------
     10 + 00 + 03 + 14 + 14 + 30 + 20 + 12 + 15 + 18 = 136
v1 = 136
     136 mod 11 = 4
v2 = 4
     11 - 4 = 7
v3 = 7 => Codigo de verificacion es siete.
*/

/*
Function ValiCuit(cCuit)
local rta:= .f.
local x
local v1:= 0
cCuit:= alltrim(cCuit)
cCuit:= strtran(cCuit,"-","")
cCuit:= strtran(cCuit,".","")
if len(cCuit)==11
   v1+= val(substr(cCuit, 1,1))*5
   v1+= val(substr(cCuit, 2,1))*4
   v1+= val(substr(cCuit, 3,1))*3
   v1+= val(substr(cCuit, 4,1))*2
   v1+= val(substr(cCuit, 5,1))*7
   v1+= val(substr(cCuit, 6,1))*6
   v1+= val(substr(cCuit, 7,1))*5
   v1+= val(substr(cCuit, 8,1))*4
   v1+= val(substr(cCuit, 9,1))*3
   v1+= val(substr(cCuit,10,1))*2
   v1:= v1 % 11
   do case
   case v1==10
      v1:= 9
   case v1==11
      v1:= 0
   endcase
   rta:= val(substr(cCuit,11,1))==v1
   if !rta
      Error("Error en digito verificador","deberia ser "+str(v1,1),"verifique")
      //cCuit:= substr(cCuit,1,10)+str(v1,1)
      rta:= .t.
   endif
endif
return rta
*/

Function GetCuit(nDni,cSexo)
local rta:= .f.
local x
local v1:= 0
local cCuit
if cSexo=="M"
   cCuit:= "20"+strzero(nDni,8)
else
   cCuit:= "27"+strzero(nDni,8)
endif
v1+= val(substr(cCuit, 1,1))*5
v1+= val(substr(cCuit, 2,1))*4
v1+= val(substr(cCuit, 3,1))*3
v1+= val(substr(cCuit, 4,1))*2
v1+= val(substr(cCuit, 5,1))*7
v1+= val(substr(cCuit, 6,1))*6
v1+= val(substr(cCuit, 7,1))*5
v1+= val(substr(cCuit, 8,1))*4
v1+= val(substr(cCuit, 9,1))*3
v1+= val(substr(cCuit,10,1))*2
v1:= v1 % 11
do case
case v1==10
   v1:= 9
case v1==11
   v1:= 0
endcase
cCuit:= cCuit + str(v1,1)
return cCuit


Function GetCVS(xFecha)
//OJO VER ABOGADO.PRG
local rta:= 1
local ca:= select()
cvs->(dbgotop())
while cvs->(!eof())
   if cvs->fecha<=xfecha
      rta:= rta*cvs->coef
   endif
   cvs->(dbSkip())
enddo
rta:= rta - 1
select (ca)
return rta

Function GetCer(xfecha)
if xfecha==nil
   return 0.0223
else
   if CER->(DBSeek(xFecha,.f.))
      return CER->CER
   else
      if xFecha>=ctod("07/01/2002") .and. xFecha<=ctod("05/03/2002")
         return 0.0223
      else
         if xFecha>=ctod("01/01/2003")
           CER->(DBGoBottom())
           return CER->CER
         else
            return 0
         endif
      endif
   endif
endif

Procedure AddSalario(xdni,xsalario)
local xok
if xsalario<>0
   salario->(dbSetOrder(1))
   if salario->(dbSeek(str(xdni,8)+dtos(myDate()),.f.,.t.))
      xok:= salario->sueldo<>xsalario
   else
      xok:= .t.
   endif
   if xok
      salario->(ndbappend())
      salario->dni:= xdni
      salario->sueldo:= xsalario
      salario->fecha:= myDate()
      salario->userid:= n_userid()
   endif
endif
return

Procedure addlimite(xdni,xlimcre,xlimcom)
local xok
local trn:= tarjetas->(recno())
local tor:= tarjetas->(indexord())
if xlimcre<>0 .or. xlimcom<>0
   limcre->(dbSetOrder(1))
   if limcre->(dbSeek(str(xdni,8)+dtos(myDate()),.f.,.t.)) //cambiado por last el 14/12/04
      xok:= limcre->limcre<>xlimcre .or. limcre->limcom<>xlimcom
   else
      xok:= .t.
   endif
   if xok
      limcre->(ndbappend())
      limcre->dni:= xdni
      limcre->limcre:= xlimcre
      limcre->limcom:= xlimcom
      limcre->fecha:= myDate()
      limcre->userid:= n_userid()
      //chequear boletin
      if tarjetas->(cmpreturn(xdni,,1,.f.))
         xcod:= ""
         enbole:= .f.
         xerror:= chkboletin(xdni,tarjetas->titular,tarjetas->ntarj,@xcod,@enbole)
         if enbole
            if xerror==0
               //dar de baja
               bajaAutom(xdni)
            endif
         endif
      endif	
   endif
endif
tarjetas->(dbsetorder(tor))
tarjetas->(dbgoto(trn))
return

Function GetLimCre(xdni)
local aRta:= {0,0,ctod(""),""}
local rn:= 0
if limcre->(dbSeek(str(xdni,8),.f.))
    aRta:= {limcre->limcre,limcre->limcom,limcre->fecha,limcre->userid}
    rn:= limcre->(recno())
    while limcre->(!eof() .and. xdni==dni)
	if limcre->limcre<>aRta[1] .or. limcre->limcom<>aRta[2]
	    aRta:= {limcre->limcre,limcre->limcom,limcre->fecha,limcre->userid}
	    rn:= limcre->(recno())
	endif
	limcre->(dbskip())
    enddo
    limcre->(dbgoto(rn))
endif
Return aRta

Function GetSalario(xdni,xfecha,xtopelimite)
local aRta:= 0
xfecha:= ctod("")
if xtopelimite<>nil
   if salario->(dbSeek(str(xdni,8),.f.,.t.))
      while salario->(!bof() .and. dni==xdni)
         if salario->fecha<=xtopelimite
            aRta:= salario->sueldo
            xfecha:= salario->fecha
            exit
         endif
         salario->(dbskip(-1))
      enddo
   endif
else
   if salario->(dbSeek(str(xdni,8),.f.,.t.))
      aRta:= salario->sueldo
      xfecha:= salario->fecha
   endif
endif
Return aRta

Procedure ArreSue()
Select mae_cli
dbGoTop()
while !Eof()
   xsueldo:= 0
   if mae_Cred->(dbSeek(mae_cli->codigo,.f.,.t.))
      xsueldo:= mae_cred->sueldo
   else
      if confdat->(dbSeek(mae_cli->codigo,.f.,.t.))
         while confdat->(!bof() .and. dni==mae_cli->codigo)
            if confsue->(cmpreturn(confdat->id,,1,.f.))
               if confsue->sueldo>0
                  xsueldo:= confsue->sueldo
                  exit
               endif
            endif
            confdat->(dbSkip(-1))
         enddo
      endif
   endif
   if xsueldo<>0
      mae_cli->(nrlock())
      mae_cli->sueldo:= xsueldo
   endif
   mae_cli->(dbSkip())
   work()
enddo


