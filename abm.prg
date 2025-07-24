#include "print.ch"
#include "inkey.ch"

Procedure ABM_preguntasfrecuentes()
   Local aDatos:= {}, aIndices:= {}
   
   if !n_Login()
      Return
   endif 
  
   aAdd(aDatos,{"EDITAR"    ,"F","'Editar'"        ,"@!"        ,"Editar(id)",".T."        ,Nil   })
   aAdd(aDatos,{"PREGUNTA"  ,"V","left(PREGUNTA,80)"  ,"" ,".T.",".T.",Nil   })
   
   
   pf->(abmTabla(,,maxrow()-3,,aDatos,,,,{|oB| Alta_PF(oB)}))
   
   Return
   
Procedure Alta_pf(oB)
   Editar(0)
return .f.


Procedure Editar(x)
   local getlist:= {}
   local scr:= savescreen()
   local newid
   if x==0
      _pregunta:= space(100)
      _respuesta:= space(600)
   else
      _pregunta:= pf->pregunta
      _respuesta:= pf->respuesta
   endif
   nRecu(maxrow()-3,4,maxrow(),86)
   @ maxrow()-2,5 Say " Pregunta:" Get _pregunta Picture "@S70"
   @ maxrow()-1,5 Say "Respuesta:" Get _respuesta Picture "@S70"
   Read
   if lastkey()==13
      if x==0
         pf->(dbGoBottom())
         newid:= pf->id+1
         pf->(ndbappend())
         pf->id:= newid
      else
         pf->(nrlock())
      endif
      pf->pregunta:= _pregunta
      pf->respuesta:= _respuesta
      pf->(dbunlock())
      pf->(dbcommit())
   endif
   restore Screen from scr
return .f.

Procedure ABM_mails()
Local aDatos:= {}, aIndices:= {}

if !n_Login()
   Return
endif 

aAdd(aDatos,{"NOMBRE/R.S.","M","RAZONSOC" ,"@!@S20",".T.",".T.",Nil   })
aAdd(aDatos,{"DNI","M","DNI" ,"99999999",".T.",".T.",Nil   })
aAdd(aDatos,{"CUIT","M","CUIT" ,"99999999999",".T.","validacuit(cuit,dni)",Nil   })
aAdd(aDatos,{"NOMBRE FANTASIA","M","FANTASIA" ,"@!@S20",".T.",".T.",Nil   })
aAdd(aDatos,{"MAIL","M","MAIL" ,"@!@S20",".T.",".T.",Nil   })
aAdd(aDatos,{"FECHA NAC.","M","FECNAC" ,"",".T.",".T.",Nil   })
aAdd(aDatos,{"DOMICILIO","M","DOMICILIO" ,"@!@S20",".T.",".T.",Nil   })
aAdd(aDatos,{"LOCALIDAD","M","LOCALIDAD" ,"@!@S20",".T.",".T.",Nil   })
aAdd(aDatos,{"CP","M","CP" ,"@!",".T.",".T.",Nil   })
aAdd(aDatos,{"TEL.FIJO.","M","TELEFONO" ,"9999999999",".T.",".T.",Nil   })
aAdd(aDatos,{"TEL.MOVIL","M","CELULAR" ,"9999999999",".T.",".T.",Nil   })
aAdd(aDatos,{"TEL.OTRO","M","OTRO" ,"9999999999",".T.",".T.",Nil   })

aAdd(aIndices,{"NOMBRE:",3,'',.f.,.f.})
aAdd(aIndices,{"DNI:",1,'',.f.,.f.})
aAdd(aIndices,{"CUIT:",2,'',.f.,.f.})

maillist->(abmTabla(,,,,aDatos,,,NIL))

Return

Procedure ABM_coef_moratoria()
Local aDatos:= {}, aIndices:= {}

if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

aAdd(aDatos,{"CUOTA","M","CUOTA" ,"99",".T.",".T.",Nil   })
aAdd(aDatos,{"COEF","M","COEF" ,"999.999999",".T.",".T.",Nil   })

mcoef->(abmTabla(,,,,aDatos,,,NIL))

Return


Procedure buscamail()
local xmail:= space(40)
local nuevomail:= space(40)
if !n_Login()
   Return
endif
while .t.
   xmail:= space(40)
   nuevomail:= space(40)
   nrecu(5,5,23,70)
   @ 6,6 Say "Mail:" Get xmail valid !empty(xmail) .and. "@"$xmail .and. "."$xmail
   read
   if lastkey()==27
      exit
   endif
   xmail:= padr(alltrim(strtran(xmail,"mailto:","")),40)
   auxmail:= upper(alltrim(xmail))
   select mae_cli
   set filter to upper(alltrim(email))==auxmail
   dbgotop()
   xr:= 8
   while !eof()
      /* controlar que este mail no este chequeado 
         mailchk1 str(dni)+upper(email)
      */
      if mailchk->(dbseek(str(mae_cli->codigo)+padr(auxmail,50),.f.))
         Error("Este mail ya ha sido chequeado el dia",dtoc(mailchk->fecha)+" "+mailchk->hora,"Verifique")
      else
         @ xr,6 Say mae_cli->(nombre+" TE:"+telefono)
         nuevomail:= padr(alltrim(xmail),40)
         xr++
         @ xr,6 Say "Nuevo mail:" get nuevomail valid alltrim(nuevomail)=="SIN MAIL" .or.  (empty(nuevomail) .or. (len(alltrim(nuevomail))>7 .and. "@"$nuevomail .and. "."$nuevomail))
         xr++
         read
         if lastkey()==13
            mae_cli->(nrlock())
	    mailhist->(ndbappend())
	    mailhist->fecha:= mydate()
	    mailhist->hora:= time()
	    mailhist->dni:= mae_cli->codigo	 
	    mailhist->mailant:= mae_cli->email
	    mailhist->mailnue:= alltrim(nuevomail)
            mae_cli->email:= alltrim(nuevomail)
	    dbunlockall()
	    dbcommitall()
        endif
      endif
      dbskip()
   enddo
enddo
Return

Procedure ActualizaMail()
local xmail:= ""
local getlist:= {}
local scr:= savescreen()
if alltrim(mae_cli->email)<>"SIN MAIL"
	if empty(mae_cli->email) .or. !("@"$mae_cli->email .and. "."$mae_cli->email)
		xmail:= mae_cli->email
		if empty(xmail)
			xmail:= "@"+space(len(xmail)-1)
		endif
		nRecu(5,5,8,60)
		@ 6,6 Say "Cliente: "+mae_cli->nombre Color nGetColor(6)
		@ 7,6 Say "EMail:" Color nGetColor(6) get xmail  valid alltrim(xmail)=="SIN MAIL" .or.  (empty(xmail) .or. (len(alltrim(xmail))>7 .and. "@"$xmail .and. "."$xmail))
		read
		if lastkey()==13
			if !empty(xmail)
				mae_cli->(nrlock())
				mae_cli->email:= alltrim(xmail)
				mae_cli->(dbunlock())
				mae_cli->(dbcommit())
			endif
		endif
	endif
endif
restore screen from scr
Return

Procedure ValidaCUIT(c,d)
local dv:= 0
local j
local fm
if EMPTY(C) 
   return .t.
endif
if LEN(ALLTRIM(STR(C)))==11
   //validar cuit
   /*
   VERIFICACION DE CUIT/CUIL (genérico) El CUIL consta de 11 números. 
   Los 10 primeros (2 + 8) constituyen el código de identificación 
   y el último, el dígito de verificación. 
   Para obtener esta verificación se procede de la siguiente forma: 
   A cada dígito del código, se lo multiplica por los siguientes números 
   (respectivamente) 5, 4, 3, 2, 7, 6, 5, 4, 3, 2 y cada valor obtenido, 
   se suma para obtener una expresión (que llamaremos "valor 1". 
   A este "valor 1", se le saca el resto de la división entera a 11. 
   Se obtiene de esta forma un número (del 0 al 10) (que llamamos "valor 2"). 
   Sacamos la diferencia entre 11 y el "valor 2", 
   y obtenemos un valor comprendido entre 1 y 11 (llamémosle "valor 3"). 
   Si "valor 3"=11, el código verificador es cero. Si "valor 3"=10, 
   el código verificador es 9. 
   En cualquier otro caso, el código verificador es "valor 3". 
   Ejemplo numérico con un número de CUIT, que es 20-17254359-7.
   2 0 1 7 2 5 4 3 5 9
   x
   5 4 3 2 7 6 5 4 3 2
   ------------------------------------------------
   10 + 00 + 03 + 14 + 14 + 30 + 20 + 12 + 15 + 18 = 136 
   v1 = 136 
   136 mod 11 = 4 
   v2 = 4 
   11 - 4 = 7 
   v3 = 7 => Código de verificación es siete.
   */
   fm:= {5,4,3,2,7,6,5,4,3,2}
   dv:= 0
   for j:= 1 to 10
     dv+= val(substr(str(c,11),j,1))*fm[j]
   endfor
   dv:= 11-mod(dv,11)
   if dv==11
      dv:= 0
   else
      if dv==10
         dv:= 9
      endif
   endif
   if dv<>val(substr(str(c,11),11,1))
      Error("Error digito verificador")
      return .f.
   endif
   if d<>0
      return val(substr(str(c,11),3,8))==d
   else
      d:= val(substr(str(c,11),3,8))
      field->dni:= d
      return .t.
   endif
else
   return .f.
endif


Procedure ABM_uif()
Local aDatos:= {}, aIndices:= {}

if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Select (ca)
   return
endif

aAdd(aDatos,{"NOMBRE","M","NOMBRE" ,"@!@S50",".T.",".T.",Nil   })
aAdd(aDatos,{"DNI","M","DNI" ,"99999999",".T.",".T.",Nil   })
aAdd(aDatos,{"CUIT","M","CUIT" ,"99999999999",".T.","validacuit(cuit,dni)",Nil   })

aAdd(aIndices,{"NOMBRE:",3,'',.f.,.f.})
aAdd(aIndices,{"DNI:",1,'',.f.,.f.})
aAdd(aIndices,{"CUIT:",2,'',.f.,.f.})

uif->(abmTabla(,,,,aDatos,,,aIndices))

Return

Procedure ABM_quiebras()
Local aDatos:= {}, aIndices:= {}

if !n_Login()
   Return
endif

xrs:= ""
xfecha:= ctod("")


aAdd(aDatos,{"NOMBRE/RAZON SOCIAL","M","RS" ,"@!@S60","WHEN_RS(1)","VALI_RS(1)",Nil   })
aAdd(aDatos,{"FECHA","M","FECHA","" ,"WHEN_RS(2)","VALI_RS(2)",Nil   })
aAdd(aDatos,{"CARGA","M","CARGA","" ,".F.",".T.",Nil   })
aAdd(aDatos,{"USUARIO","M","USERID","" ,".F.",".T.",Nil   })

aAdd(aIndices,{"NOMBRE:",1,'',.f.,.t.})
aAdd(aIndices,{"CARGA:",2,'',.f.,.t.})

quiebras->(abmTabla(,,,,aDatos,,,aIndices))

Return


Function when_rs(xmodo)
if xmodo==1
   xrs:= quiebras->RS
else
   xfecha:= quiebras->FECHA
endif
return .t.

Function vali_rs(xmodo)
local modi:= .f.
if BuscaRepetido(quiebras->RS,quiebras->FECHA)
   Error("DATO YA CARGADO","VERIFIQUE")
   return .f.
endif
if xmodo==1
   if quiebras->RS<>xrs
      modi:= .t.
   endif
else
   if quiebras->FECHA<>xfecha
      modi:= .t.
   endif
endif
if modi
   quiebras->carga:= mydate()
   quiebras->userid:= n_userid()
endif
Return .t.

Function BuscaRepetido(xrs,xfecha)
local rn:= quiebras->(recno())
local or:= quiebras->(indexord())
local rta:= .f.
quiebras->(dbsetorder(1))
if quiebras->(dbseek(xrs,.f.))
   if quiebras->(recno())<>rn
      rta:= .t.
   else
      quiebras->(dbskip())
      if quiebras->rs==xrs
         rta:= .t.
      endif
   endif
endif
quiebras->(dbsetorder(or))
quiebras->(dbgoto(rn))
Return rta

Procedure ABM_Cli()

Local aDatos:= {}, aIndices:= {}
CondicionIva:={"1-RESP. INSC.",;
               "2-RESP. NO INSC.",;
               "3-EXENTO",;
               "4-CONS.FINAL"}

aAdd(aDatos,{"DNI"                 ,"M","CODIGO"         ,"99999999"  ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"TIPO"                ,"M","TIPODOC"        ,"9"         ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"APELLIDO Y NOMBRE(S)","M","NOMBRE"         ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"SEXO"                ,"M","SEXO"           ,"!"         ,".T.","Sexo$mf"           ,Nil   })
aAdd(aDatos,{"FECHA;NACIM."        ,"M","FECNAC"         ,""          ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"FALLECIDO EL"        ,"M","FECDEF"         ,""          ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"      ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"BARRIO"              ,"M","BARRIO"         ,"9999"      ,".T.","AyuBarrios(BARRIO)",Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","BARRIOS(BARRIO)","@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"CODIGO;POSTAL"       ,"M","CODPOST"        ,"9999999999",".T.",".T."               ,"5000"})
aAdd(aDatos,{"TELEFONO"            ,"M","TELEFONO"       ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"PAIS (54)"           ,"M","PAIS"           ,"9999"      ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"CELULAR"             ,"M","CELULAR"        ,"9999999999",".T.",".T."               ,Nil   })
aAdd(aDatos,{"LOCALIDAD"           ,"M","LOCALIDAD"      ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"TIPO;CONTR"          ,"M","CONDIVA"        ,"9"         ,".T.","AyuIva(CondIva,CondicionIva)",Nil})
aAdd(aDatos,{"CUIT/CUIL"           ,"M","CUIT"           ,"99-99999999-9",".T.",".T."            ,Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.f.,.f.})
aAdd(aIndices,{"DNI:"   ,1,'',.f.,.f.})

mf:= "MF"

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
mae_cli->(abmTabla(,,,,aDatos,2,,aIndices))
Return

Procedure ABM_CliTel()

Local aDatos:= {}, aIndices:= {}
CondicionIva:={"1-RESP. INSC.",;
               "2-RESP. NO INSC.",;
               "3-EXENTO",;
               "4-CONS.FINAL"}

aAdd(aDatos,{"DNI"                 ,"M","CODIGO"         ,"99999999"  ,".F.",".T."               ,Nil   })
aAdd(aDatos,{"APELLIDO Y NOMBRE(S)","M","NOMBRE"         ,"@!"        ,".F.",".T."               ,Nil   })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"      ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"BARRIO"              ,"M","BARRIO"         ,"9999"      ,".T.","AyuBarrios(BARRIO)",Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","BARRIOS(BARRIO)","@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"CODIGO;POSTAL"       ,"M","CODPOST"        ,"9999999999",".T.",".T."               ,"5000"})
aAdd(aDatos,{"TELEFONO"            ,"M","TELEFONO"       ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"LOCALIDAD"           ,"M","LOCALIDAD"      ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"CELULAR"             ,"M","CELULAR"        ,"9999999999","whencelu()","LEN(ALLTRIM(STR(CELULAR)))==10"     ,Nil   })
aAdd(aDatos,{"PAIS (54)"           ,"M","PAIS"           ,"9999"      ,"FIELD->PAIS:= 54,.T.",".T."               ,Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.f.,.f.})
aAdd(aIndices,{"DNI:"   ,1,'',.f.,.f.})

mf:= "MF"

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
select mae_cli
set filter to mallocalidad()
mae_cli->(abmTabla(,,,,aDatos,2,{|| .f.},aIndices,{|| .f.}))
set filter to
Return

function whencelu()
local x:= confirm("Celular?",{mae_cli->localidad,mae_cli->telefono})
local l:= ""
local i
local n:= ""
do case
case x==0
    return .t.
case x==1
    l:= alltrim(mae_cli->localidad)
case x==2
    l:= alltrim(mae_cli->telefono)
endcase
for i:= 1 to len(l)
    if isdigit(substr(l,i,1))
	n+= substr(l,i,1)
    endif
endfor
n:= alltrim(str(val(n)))
do case
case len(n)==10 .and. left(n,2)<>"15"
    mae_cli->celular:= val(n)
    mae_cli->pais:= 54
case left(n,2)=="15" .and. len(n)==9
    //comienza con 15 y de 9 digitos
    mae_cli->celular:= val("351"+substr(n,3))
    mae_cli->pais:= 54
case left(n,5)=="35115" .and. len(n)==12
    //comienza con 35115 y de 12 digitos
    mae_cli->celular:= val("351"+substr(n,6))
    mae_cli->pais:= 54
case left(n,6)=="354315" .and. len(n)==12
    //comienza con 354315 y de 12 digitos
    mae_cli->celular:= val("3543"+substr(n,7))
    mae_cli->pais:= 54
case left(n,6)=="354115" .and. len(n)==12
    //comienza con 354115 y de 12 digitos
    mae_cli->celular:= val("3541"+substr(n,7))
    mae_cli->pais:= 54
endcase
return .t.

function mallocalidad()
local l:= alltrim(mae_cli->localidad)
local i
local n:= 0
for i:= 1 to len(l)
    if isdigit(substr(l,i,1))
	n++
    endif
endfor
return n>=6

Procedure ABM_TipoGas()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO","M","CODINT" ,"99999",".T.",".T.",Nil   })
aAdd(aDatos,{"NOMBRE","M","DESCRIP","@!" ,".T.",".T.",Nil   })
aAdd(aDatos,{"I/E","M","INGEGR","!" ,".T.","ingegr$sn",Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

sn:= "IEA"
tipogas->(abmTabla(,,,,aDatos,,,aIndices))

Return

Procedure ABM_Accion()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO","M","CODINT" ,"99999",".T.",".T.",Nil   })
aAdd(aDatos,{"NOMBRE","M","DESCRIP","@!" ,".T.",".T.",Nil   })

aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

accion->(abmTabla(,,,,aDatos,,,aIndices))

Return

Procedure ABM_Puertos()
Local aDatos:= {}, aIndices:= {}
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

aAdd(aDatos,{"PRINTER","V","PRINTER" ,"" ,".F.",".F.",Nil   })
aAdd(aDatos,{"QUEUE"  ,"M","QUEUE"   ,"" ,".T.",".T.",Nil   })
//aAdd(aDatos,{"QUEUE4" ,"M","QUEUE4"  ,"" ,".T.",".T.",Nil   })

aAdd(aIndices,{"PRINTER:",1,'',.t.,.t.})

puertos->(abmTabla(,,,,aDatos,1,{|| .f.},aIndices,{|| .f.}))

puertos->(dbgotop())
while puertos->(!eof())
	if !empty(puertos->queue)
		hb_run("cupsenable "+alltrim(puertos->queue))
	endif
	puertos->(dbskip())
enddo

Return

Procedure ABM_localidad()
Local aDatos:= {}, aIndices:= {}

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif


aAdd(aDatos,{"CODIGO","M","ID" ,"9999999",".T.",".T.",Nil   })
aAdd(aDatos,{"NOMBRE","M","NOMBRE","@!" ,".T.",".T.",Nil   })
aAdd(aDatos,{"INFORME","M","INFORME","9999999.99" ,".T.",".T.",Nil   })
aAdd(aDatos,{"KM","M","KM","9999" ,".T.",".T.",Nil   })

aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})
aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})

localida->(abmTabla(,,,,aDatos,,,aIndices))

Return

Procedure ABM_ZONAS()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO","M","COD" ,"999",".T.",".T.",Nil   })
aAdd(aDatos,{"NOMBRE","M","ZONA","@!" ,".T.",".T.",Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

zonas->(abmTabla(,,,,aDatos,,,aIndices))

Return


Procedure ABM_Barrios()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO","M","CODIGO" ,"9999",".T.",".T.",Nil   })
aAdd(aDatos,{"NOMBRE","M","DESCRIP","@!" ,".T.",".T.",Nil   })
aAdd(aDatos,{"COD."  ,"M","ZONA"   ,"999",".T.","ayuzonas(zona)",Nil   })
aAdd(aDatos,{"ZONA"  ,"V","ZONA(zona)" ,"@!"  ,".T.",".T.",Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

barrios->(abmTabla(,,,,aDatos,,,aIndices))

Return

Function AyuZonas(x)
local rta:= .f.
if empty(x)
   ayuda2("CODIGO DESCRIPCION","STR(COD)+'�'+ZONA","STR(COD)","ZONAS",{{"Nombre:",2},{"C�digo:",1}})
   rta:= .f.
else
   rta:= zonas->(cmpReturn(x,,1,.f.))
endif
Return rta

Function Zona(x)
Return zonas->(cmpreturn(x,{|| zona},1,.f.))

Procedure ABM_TipoComerc()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO","M","COD_TIP" ,"99999",".T.",".T.",Nil   })
aAdd(aDatos,{"NOMBRE","M","DESCRIP" ,"@!"   ,".T.",".T.",Nil   })
aAdd(aDatos,{"BCRA","M","BCRA" ,"99"   ,".T.",".T.",Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

com_tipo->(abmTabla(,,,,aDatos,,,aIndices))

Return


Procedure ABM_Comercios()
Local aDatos:= {}, aIndices:= {}

if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

//if Autorizado("SUPER")
   aAdd(aDatos,{"CODIGO"              ,"M","COMERCIO"       ,"99999"     ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"RAZON SOCIAL"        ,"M","NOMBRE"         ,"@!"        ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"HABILITADO"          ,"M","HABILITADO"     ,"!"         ,".T.","HABILITADO$'SN'"         ,Nil   })
   aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"      ,"@!"        ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"BARRIO"              ,"M","BARRIO"         ,"9999"       ,".T.","AyuBarrios(BARRIO)"      ,Nil   })
   aAdd(aDatos,{"NOMBRE"              ,"V","BARRIOS(BARRIO)","@!"        ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"CODIGO;POSTAL"       ,"M","CODPOST"        ,"9999999999",".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"LOCALIDAD"           ,"M","LOCALIDAD"      ,"@!"        ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"TELEFONO"            ,"M","TELEFONO"       ,"@!"        ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"PRESONA;RESPONSABLE" ,"M","RESPONSAB"      ,"@!"        ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"CHEQUES;A NOMBRE DE" ,"M","CHEQUES"        ,"@!"        ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"FORMA DE PAGO"       ,"M","FORMAPAGO"      ,"@!"        ,".T.","FORMAPAGO$fp"            ,Nil   })
   aAdd(aDatos,{"CAJA DE AHORRO"      ,"M","CTABANC"        ,"@!"        ,"FORMAPAGO=='CC'",".T."                     ,Nil   })
   aAdd(aDatos,{"IMPU.CHEQUE"         ,"M","IMPUCH"         ,"!"         ,".T.","IMPUCH$'SN'"             ,Nil   })
   aAdd(aDatos,{"C.U.I.T."            ,"M","CUIT"           ,"@!"        ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"ING.BRUTOS"          ,"M","INGBRU"         ,"@!"        ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"TIPO;DE IVA"         ,"M","CONDIVA"        ,"@!"        ,".T.","CONDIVA>=1 .AND. CONDIVA<=5","1"   })
   aAdd(aDatos,{"RET.IVA"             ,"M","LRETIVA"        ,"!"         ,".T.","SN"                      ,Nil   })
   aAdd(aDatos,{"RET.IVA"             ,"M","FRETIVA"        ,""          ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"RET.GAN"             ,"M","LRETGAN"        ,"!"         ,".T.","SN"                      ,Nil   })
   aAdd(aDatos,{"RET.GAN"             ,"M","FRETGAN"        ,""          ,".T.",".T."                     ,Nil   })
//   aAdd(aDatos,{"RET.IBR"             ,"M","LRETIBR"        ,"!"         ,".T.","SN"                      ,Nil   })
//   aAdd(aDatos,{"RET.IBR"             ,"M","FRETIBR"        ,""          ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"ADELANTO;EFECTIVO"   ,"M","PAGOADEL"       ,"999.99"    ,".T.",".T."        ,Nil   })
   aAdd(aDatos,{"PROMOTOR"            ,"M","PROMOTOR"       ,"@!"        ,".T.",".T."        ,Nil   })
   aAdd(aDatos,{"FECHA DE ALTA"       ,"V","FECALTA"        ,""          ,".T.",".T."                     ,"myDate()" })
   aAdd(aDatos,{"EMAIL"               ,"M","EMAIL"          ,""          ,".T.",".T."                     ,Nil })
   aAdd(aDatos,{"CODIGOS"             ,"F","'ENTER'"        ,"@!"        ,"CodCom(COMERCIO)",".T."        ,Nil   })
if Autorizado("EXTRASUP")
   aAdd(aDatos,{"PLANES DE;TARJETAS  ","F","'ENTER'"        ,"@!"        ,"CodTar(COMERCIO)",".T."        ,Nil   })
   aAdd(aDatos,{"TOPE;DEBITOS","M","TOPEMENS"        ,"9999999.99"       ,"comercio==103",".T."        ,Nil   })
endif
   aAdd(aDatos,{"TIPO"                ,"F","'ENTER'"        ,"@!"        ,"TipCom(COMERCIO)",".T."        ,Nil   })
   aAdd(aDatos,{"SUCURSALES"          ,"F","'ENTER'"        ,"@!"        ,"SucCom(COMERCIO)",".T."        ,Nil   })


   aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
   aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

   fp:= "^CH^EF^CC^"

   comercio->(abmTabla(,,,,aDatos,2,,aIndices))
/*   
Else
   aAdd(aDatos,{"CODIGO"              ,"V","COMERCIO"       ,"99999"     ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"RAZON SOCIAL"        ,"V","NOMBRE"         ,"@!"        ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"CHEQUES;A NOMBRE DE" ,"M","CHEQUES"        ,"@!"        ,".T.",".T."                     ,Nil   })
   aAdd(aDatos,{"FORMA DE PAGO"       ,"M","FORMAPAGO"      ,"@!"        ,".T.","FORMAPAGO$fp"            ,Nil   })
   aAdd(aDatos,{"CAJA DE AHORRO"      ,"M","CTABANC"        ,"@!"        ,"FORMAPAGO=='CC'",".T."                     ,Nil   })

   aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
   aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

   fp:= "^CH^EF^CC^"

   comercio->(abmTabla(,,,,aDatos,2,{|| .f.},aIndices,{|| .f.}))
endif
*/
Return

Procedure ABM_BComercios()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"M","COMERCIO"       ,"99999"     ,".F.",".T."                     ,Nil   })
aAdd(aDatos,{"RAZON SOCIAL"        ,"M","NOMBRE"         ,"@!"        ,".F.",".T."                     ,Nil   })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"      ,"@!"        ,".F.",".T."                     ,Nil   })
aAdd(aDatos,{"BARRIO"              ,"M","BARRIO"         ,"9999"       ,".F.","AyuBarrios(BARRIO)"      ,Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","BARRIOS(BARRIO)","@!"        ,".T.",".T."                     ,Nil   })
aAdd(aDatos,{"CODIGO;POSTAL"       ,"M","CODPOST"        ,"9999999999",".F.",".T."                     ,Nil   })
aAdd(aDatos,{"TELEFONO"            ,"M","TELEFONO"       ,"@!"        ,".F.",".T."                     ,Nil   })
aAdd(aDatos,{"PRESONA;RESPOMSABLE" ,"M","RESPONSAB"      ,"@!"        ,".F.",".T."                     ,Nil   })
aAdd(aDatos,{"C.U.I.T."            ,"M","CUIT"           ,"@!"        ,".F.",".T."                     ,Nil   })
aAdd(aDatos,{"TIPO;DE IVA"         ,"M","CONDIVA"        ,"@!"        ,".F.","CONDIVA=1 .OR. CONDIVA=2","1"   })
aAdd(aDatos,{"RET.IVA"             ,"M","LRETIVA"        ,"!"         ,".F.","SN"                      ,Nil   })
aAdd(aDatos,{"RET.GAN"             ,"M","LRETGAN"        ,"!"         ,".F.","SN"                      ,Nil   })
/*
aAdd(aDatos,{"CODIGOS"             ,"F","'ENTER'"        ,"@!"        ,"CodCom(COMERCIO)",".T."        ,Nil   })
aAdd(aDatos,{"PLANES DE;TARJETAS  ","F","'ENTER'"        ,"@!"        ,"CodTar(COMERCIO)",".T."        ,Nil   })
*/

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
bcomerci->(abmTabla(,,,,aDatos,2,{|| .f.},aIndices,{|| .f.}))
Return


********************

Function codcom(x)

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"M","CODOP"               ,"@!"                 ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"DENOMINACION"        ,"V","codoper(codop)"      ,"@!"                 ,".T.",".T."  ,Nil   })

aAdd(aIndices,{"CODIGO:",com_oper->(indexcount())+1,'',.t.,.t.})

com_oper->(abmTabla(,,,,aDatos,0,,aIndices,{|oB| Alta_CodCom(oB)},{1,Str(x,5),"comercio=="+AllTrim(Str(x,5)),".t.","CODOP"}))

Return nil


Function Alta_CodCom(oB)
local oc,scr:=SaveScreen(),;
      alta:= Confirm("CONFIRMA ALTA:",{"SI","NO"})==1,;
      cod:= '   '
if alta
   nRecu(10,10,16,55)
   oc:= setCursor(1)
   @ 12,11 Say "COMERCIO: "+comercio->nombre Color nGetColor(6)
   @ 14,11 Say "CODIGO..:" Color nGetColor(6) Get COD  Picture "@!" valid {|| xx:= ayuCodOper(COD) .and. !com_oper->(cmpreturn(str(comercio->comercio)+cod,,1,.f.)), Say(MAE_OPER->DESCRIP,14,27) ,xx }
   Read
   setCursor(oc)
   if lastkey()!=27 .and. Confirm("CONFIRMA:",{"SI","NO"})==1
      com_oper->(nDBAppend())
      replace com_oper->userid   with n_UserId()
      replace com_oper->Comercio with comercio->comercio
      replace com_oper->codop    with cod
      com_oper->(ndbunlock())
      com_oper->(dbCommit())
   endif
endif
Restore Screen From Scr
Return .f.

************

Function tipcom(x)

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"M","COD_TIP"             ,"99999"              ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"DENOMINACION"        ,"V","tipcome(cod_tip)"      ,"@!"               ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"SUCURSALES"          ,"M","SUCURSAL"              ,"@!"               ,".T.",".T."  ,Nil   })

aAdd(aIndices,{"CODIGO:",com_deta->(indexcount())+1,'',.t.,.t.})

com_deta->(abmTabla(8,,,,aDatos,0,,aIndices,{|oB| Alta_tipcome(oB)},{1,Str(x,5),"comercio=="+AllTrim(Str(x,5)),".t.","Str(COD_TIP)"}))

Return nil

*****************

Function Alta_tipcome(oB)
local oc,scr:=SaveScreen(),;
      alta:= Confirm("CONFIRMA ALTA:",{"SI","NO"})==1,;
      cod:= 0
if alta
   nRecu(10,10,16,55)
   oc:= setCursor(1)
   @ 12,11 Say "COMERCIO: "+comercio->nombre Color nGetColor(6)
   @ 14,11 Say "TIPO....:" Color nGetColor(6) Get COD  Picture "99999" valid {|| xx:= ayuTipCome(COD) .and. !com_deta->(cmpreturn(str(comercio->comercio)+str(cod,5),,1,.f.)), Say(com_tipo->DESCRIP,14,27) ,xx }
   Read
   setCursor(oc)
   if lastkey()!=27 .and. Confirm("CONFIRMA:",{"SI","NO"})==1
      com_deta->(nDBAppend())
      replace com_deta->Comercio with comercio->comercio
      replace com_deta->cod_tip  with cod
      replace com_deta->fecha with myDate()
      com_deta->(ndbunlock())
      com_deta->(dbCommit())
   endif
endif
Restore Screen From Scr
Return .f.


function tipcome(x)
return com_tipo->(cmpreturn(x,{|| descrip},1,.f.))

*****************
function ayutipcome(x)
if empty(x)
   ayuda2("CODIGO DESCRIPCION","STR(COD_TIP)+'�'+DESCRIP","STR(COD_TIP)","COM_TIPO",{{"Nombre:",2},{"C�digo:",1}})
   return .f.
else
   return com_tipo->(cmpReturn(x,,1,.f.))
endif

***************************************************************
************

Function succom(x)

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"SUCURSAL"            ,"M","NROSUC"         ,"99999"     ,".T.",".T."                     ,Nil   })
aAdd(aDatos,{"FANTASIA"            ,"M","FANTASIA"       ,"@!"        ,".T.",".T."                     ,Nil   })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"      ,"@!"        ,".T.",".T."                     ,Nil   })
aAdd(aDatos,{"BARRIO"              ,"M","BARRIO"         ,"9999"      ,".T.","AyuBarrios(BARRIO)"      ,Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","BARRIOS(BARRIO)","@!"        ,".T.",".T."                     ,Nil   })
aAdd(aDatos,{"CODIGO;POSTAL"       ,"M","CP"             ,"99999"     ,".T.",".T."                     ,Nil   })
aAdd(aDatos,{"LOCALIDAD"           ,"M","LOCALIDAD"      ,"@!"        ,".T.",".T."                     ,Nil   })
aAdd(aDatos,{"TELEFONO"            ,"M","TELEFONO"       ,"@!"        ,".T.",".T."                     ,Nil   })
aAdd(aDatos,{"PRESONA;RESPOMSABLE" ,"M","RESPONS"        ,"@!"        ,".T.",".T."                     ,Nil   })

aAdd(aIndices,{"CODIGO:",com_sucu->(indexcount())+1,'',.t.,.t.})

com_sucu->(abmTabla(8,,,,aDatos,0,,aIndices,{|oB| Alta_sucur(oB)},{1,Str(x,5),"comercio=="+AllTrim(Str(x,5)),".t.","Str(NROSUC)"}))

Return nil

*****************

Function Alta_sucur(oB)
local oc,scr:=SaveScreen(),;
      alta:= Confirm("CONFIRMA ALTA:",{"SI","NO"})==1
if alta
   com_sucu->(nDBAppend())
   replace com_sucu->Comercio with comercio->comercio
endif
Restore Screen From Scr
Return .f.


***************************************************************


**********

Function CodTar(xx)

Local aDatos:= {}, aIndices:= {}

Local ca:= Select()
/*
if !n_Login()
   Select (ca)
   return
endif
if !Autorizado("EXTRASUP")
   Select (ca)
   return
endif
*/

Private x:=xx
aAdd(aDatos,{"CODIGO;COMERCIO   ","V","COMERCIO" ,"9999"  ,".T.",".T."           ,"x" })
aAdd(aDatos,{"PLAN              ","M","PLAN"     ,"@!"    ,".T.","!Empty(plan)  ",Nil })
aAdd(aDatos,{"CUOTAS            ","M","CUOTAS"   ,"99"    ,".T.","!Empty(cuotas)",Nil })
aAdd(aDatos,{"DIA DE;CIERRE MEN.","M","DIACIERRE","99"    ,".T.",".T."           ,Nil })
aAdd(aDatos,{"DIA DE;CIERRE SEM.","M","DIAPAGO2" ,"99"    ,".T.",".T."           ,Nil })
aAdd(aDatos,{"DIA DE;PAGO       ","M","DIAPAGO"  ,"99"    ,".T.",".T."           ,Nil })
aAdd(aDatos,{"DIA DE;PAGO EF.   ","M","DIAPAGOE" ,"99"    ,".T.",".T."           ,Nil })
aAdd(aDatos,{"COMISION;$        ","M","COMISION" ,"999.99",".T.",".T."           ,Nil })
aAdd(aDatos,{"COMISION;U$S      ","M","COMISIOND","999.99",".T.",".T."           ,Nil })
aAdd(aDatos,{"COEF;$            ","M","PCOEF"    ,"9.99999999",".T.",".T."           ,Nil })
aAdd(aDatos,{"COEF;U$S          ","M","DCOEF"    ,"9.99999999",".T.",".T."           ,Nil })
aAdd(aDatos,{"PLAZO"             ,"M","CHEQUES"  ,"@!"    ,".T.",".T."           ,Nil })
aAdd(aDatos,{"ACTIVO"            ,"M","HABILITADO","!"    ,".T.","SN"            ,Nil    })

aAdd(aIndices,{"CUOTAS:",PlanTarj->(indexcount())+1,'',.t.,.t.})

PlanTarj->(abmTabla(8,,,,aDatos,3,,aIndices,,{1,Str(x,5),"Comercio=="+AllTrim(Str(x,5)),".t.","CUOTAS"}))

Select (ca)
return

Function PlanGral()

Local aDatos:= {}, aIndices:= {}
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   return
endif

aAdd(aDatos,{"PLAN"              ,"M","PLAN"     ,"@!"    ,".T.","!Empty(plan)  ",Nil })
aAdd(aDatos,{"CUOTAS"            ,"M","CUOTAS"   ,"99"    ,".T.","!Empty(cuotas)",Nil })
aAdd(aDatos,{"DIA DE;CIERRE MEN.","M","DIACIERRE","99"    ,".T.",".T."           ,Nil })
aAdd(aDatos,{"DIA DE;CIERRE SEM.","M","DIAPAGO2" ,"99"    ,".T.",".T."           ,Nil })
aAdd(aDatos,{"DIA DE;PAGO       ","M","DIAPAGO"  ,"99"    ,".T.",".T."           ,Nil })
aAdd(aDatos,{"DIA DE;PAGO EF.   ","M","DIAPAGOE" ,"99"    ,".T.",".T."           ,Nil })
aAdd(aDatos,{"COMISION;$"        ,"M","COMISION" ,"999.99",".T.",".T."           ,Nil })
aAdd(aDatos,{"COMISION;U$S"      ,"M","COMISIOND","999.99",".T.",".T."           ,Nil })
aAdd(aDatos,{"COEF;$"            ,"M","PCOEF"    ,"9.99999999",".T.",".T."           ,Nil })
aAdd(aDatos,{"COEF;U$S"          ,"M","DCOEF"    ,"9.99999999",".T.",".T."           ,Nil })
aAdd(aDatos,{"PLAZO"             ,"M","CHEQUES"  ,"@!"    ,".T.",".T."           ,Nil })
aAdd(aDatos,{"ACTIVO"            ,"M","HABILITADO","!"    ,".T.","SN"            ,Nil    })

aAdd(aIndices,{"CUOTAS:",1,'',.t.,.t.})

PlanGral->(abmTabla(8,,,,aDatos,2,,aIndices))
return



*******************
Function Ctrl_Rep(Campo,Valor,Indice)
Local Rta:= .t.
Local PrevOrd:= IndexOrd()
Local rn:= RecNo()
dbSetOrder(Indice)
dbSeek(Valor,.f.)
While !Eof() .and. &Campo==Valor
   if Recno()!=Rn
      Rta:= .f.
      Exit
   endif
   dbSkip()
EndDo
dbSetOrder(PrevOrd)
dbGoto(rn)
if !Rta
   Error("Clave Repetida","Verifique!")
endif
Return Rta
***********

*******************
Function Ctrl_Empty(Valor)
Local Rta:= .t.
if Empty(Valor)
   Error("Campo vacio","Verifique!")
   Rta:= .f.
endif
Return Rta
**********


**********

Procedure ABM_Abogados()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"M","CODIGO"         ,"999"       ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"NOMBRE"              ,"M","NOMBRE"         ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"      ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"BARRIO"              ,"M","BARRIO"         ,"9999"      ,".T.","AyuBarrios(BARRIO)" ,Nil    })
aAdd(aDatos,{"NOMBRE"              ,"V","BARRIOS(BARRIO)","@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"CODIGO;POSTAL"       ,"M","CODPOST"        ,"9999999999",".T.",".T."                ,Nil    })
aAdd(aDatos,{"TELEFONO"            ,"M","TELEFONO"       ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"MAIL"                ,"M","MAIL"           ,""        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"LOCALIDAD"           ,"M","LOCALIDAD"      ,"@!"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"ACTIVO"              ,"M","HABILITADO"     ,"!"         ,".T.","SN"                 ,Nil    })
aAdd(aDatos,{"MATRICULA"           ,"M","MATRICULA"      ,"@!"        ,".T.",".T."                ,Nil    })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

abogado->(abmTabla(,,,,aDatos,2,,aIndices))

Return

Procedure ABM_Cobrador()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"M","CODIGO"         ,"999"       ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"NOMBRE"              ,"M","NOMBRE"         ,"@!"        ,".T.",".T."                ,Nil    })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

cobrador->(abmTabla(,,,,aDatos,2,,aIndices))

Return

Procedure ABM_MotDev()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"M","CODIGO"         ,"99"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"NOMBRE"              ,"M","NOMBRE"         ,"@!"        ,".T.",".T."                ,Nil    })

aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

motdev->(abmTabla(,,,,aDatos,1,,aIndices))

Return

Procedure ABM_TipoCarta()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"              ,"M","CODIGO"         ,"99"        ,".T.",".T."                ,Nil    })
aAdd(aDatos,{"NOMBRE"              ,"M","NOMBRE"         ,"@!"        ,".T.",".T."                ,Nil    })

aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

tipocar->(abmTabla(,,,,aDatos,1,,aIndices))

Return



Procedure ABM_Estados()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"     ,"M","ESTADO" ,"99",".T.",".T.",Nil   })
aAdd(aDatos,{"DESCRIPCION","M","DESCRIP","@!",".T.",".T.",Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

estados->(abmTabla(,,,,aDatos,2,,aIndices))

Return

Procedure ABM_CodOper()
Local aDatos:= {}, aIndices:= {}


valant:= 0

aAdd(aDatos,{"CODIGO"                     ,"M","CODOP"    ,"@!"      ,"wmo()","vmo()",Nil   })
aAdd(aDatos,{"DESCRIPCION"                ,"M","DESCRIP"  ,"@!"      ,"wmo()","vmo()",Nil   })
aAdd(aDatos,{"LINEA"                      ,"M","LINEA"    ,"@!"      ,"wmo()","vmo()",Nil   })
aAdd(aDatos,{"ACTIVO"                     ,"M","ACTIVO"   ,"!"       ,".T.","SN" ,Nil   })
aAdd(aDatos,{"SUCURSAL"                   ,"M","SUCURSAL" ,"99"      ,"wmo()","vmo()",Nil   })
aAdd(aDatos,{"1-PESOS;2-DOLAR;3-CECOR"    ,"M","MONEDA"   ,"9"       ,"wmo()","RANGOS(MONEDA,1,3) .and. vmo()",Nil   })
aAdd(aDatos,{"SELLADO"                    ,"M","SELLA"    ,"!"       ,"wmo()","SN" ,Nil   })
aAdd(aDatos,{"SELLADO;DESDE"              ,"M","SELLAINI" ,"9999999.99","wmo()","Sellaini>=0 .and. vmo()",Nil   })
aAdd(aDatos,{"FIRMAS"                     ,"M","FIRMAS"   ,"9"       ,"wmo()","RANGOS(FIRMAS,0,2) .and. vmo()",Nil   })
aAdd(aDatos,{"JUBILADO"                   ,"M","JUBILADO" ,"!"       ,".T.","SN",Nil   })
aAdd(aDatos,{"MUTUAL"                     ,"M","MUTUAL"   ,"!"       ,".T.","SN",Nil   })
aAdd(aDatos,{"COMERCIO"                   ,"M","COMERCIO" ,"!"       ,".T.","SN",Nil   })
aAdd(aDatos,{"CUOTAS;(MAXIMO)"            ,"M","MAXCUOTAS","99"      ,"wmo()","RANGOS(MAXCUOTAS,1) .and. vmo()",Nil   })
aAdd(aDatos,{"DIA DE;CORTE"               ,"M","DIACORTE" ,"99"      ,"wmo()","RANGOS(DIACORTE,1,31) .and. vmo()",Nil   })
aAdd(aDatos,{"PERIODO"                    ,"M","PERIODO"  ,"9"       ,"wmo()","RANGOS(PERIODO,1,9) .and. vmo()",Nil   })
aAdd(aDatos,{"DIA DE;VENCIM."             ,"M","DIAVENC"  ,"99"      ,"wmo()","RANGOS(DIAVENC,1,31) .and. vmo()",Nil   })
aAdd(aDatos,{"DIA DE;VEN.REAL"            ,"M","DIAVENC2" ,"99"      ,"wmo()","RANGOS(DIAVENC2,1,31) .and. vmo()",Nil   })
aAdd(aDatos,{"TASA DE;INTER.JUD."         ,"M","TASAJINT" ,"9.999999","wmo()","vmo()",Nil   })
aAdd(aDatos,{"TASA DE;INTER."             ,"M","TASAINT"  ,"9.999999","wmo()","vmo()",Nil   })
aAdd(aDatos,{"CAPITAL;MINIMO"             ,"M","CAPMIN"   ,"999999999.99","wmo()","RANGOS(CAPMIN,1) .and. vmo()",Nil   })
aAdd(aDatos,{"CAPITAL;MAXIMO"             ,"M","CAPMAX"   ,"999999999.99","wmo()","RANGOS(CAPMAX,CAPMIN) .and. vmo()",Nil })
aAdd(aDatos,{"RANGO;(0-SIN RANGO)"        ,"M","RANGO"    ,"99999.99","wmo()","RANGOS(RANGO,0) .and. vmo()",Nil   })
aAdd(aDatos,{"IMPORTE;CARTAS M1"          ,"M","IMPCARTA" ,"9999999.99"   ,"wmo()","RANGOS(IMPCARTA,0) .and. vmo()",Nil   })
aAdd(aDatos,{"IMPORTE;CARTAS M2"          ,"M","IMPCARTA2" ,"9999999.99"   ,"wmo()","RANGOS(IMPCARTA2,0) .and. vmo()",Nil   })
aAdd(aDatos,{"IMPORTE;CARTAS M3+"         ,"M","IMPCARTA3" ,"9999999.99"   ,"wmo()","RANGOS(IMPCARTA3,0) .and. vmo()",Nil   })
aAdd(aDatos,{"TASAS"                      ,"F","'ENTER'"  ,"@!"      ,"Tasas(CODOP)",".T.",Nil   })
aAdd(aDatos,{"PREMIO;PUNT."               ,"M","PUNTUAL"  ,"!"       ,".T."  ,"SN",Nil   })
aAdd(aDatos,{"DESC.;PUNT."                ,"M","DESCPUNT" ,"99999.9999",".T."  ,".T.",Nil   })
aAdd(aDatos,{"DESC.;PUNT.VIP"             ,"M","DESCPUNTVP","99999.9999",".T."  ,".T.",Nil   })
aAdd(aDatos,{"DESC.;PUNT."                ,"F","'ENTER'"  ,"@!"      ,"TasPun(CODOP)",".T.",Nil   })
aAdd(aDatos,{"CARGO;OTORG."               ,"F","'ENTER'"  ,"@!"      ,"CargOt(CODOP)",".T.",Nil   })
aAdd(aDatos,{"SEG.VIDA"                   ,"M","TASASEG" ,"99999.9999"   ,"wmo()","RANGOS(TASASEG,0) .and. vmo()",Nil   })
aAdd(aDatos,{"SEG.VIDA;JUB"                   ,"M","TASASEGJ" ,"99999.9999"   ,"wmo()","RANGOS(TASASEGJ,0) .and. vmo()",Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.t.    ,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.    ,.t.})

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if confirm("Seleccione",{"Solo Activos","Todos"})==1
	select mae_oper
	set filter to activo
endif
mae_oper->(abmTabla(,,,,aDatos,2,,aIndices))
select mae_oper
set filter to
Return

Function wmo()
local var:= readvar()
valant := &var
if alltrim(var)=="CODOP" .and. !empty(valant)
   return .f.
endif
Return .t.

Function vmo()
local var:= readvar()
if valant<>&var
   modi_ope->(ndbappend())
   modi_ope->tipo  := "M"
   modi_ope->codop := mae_oper->codop
   modi_ope->fecha := myDate()
   modi_ope->hora  := time()
   modi_ope->userid:= n_userid()
   modi_ope->campo := var
   modi_ope->valorant:= allTrim(xtos(valant))
   modi_ope->valoract:= allTrim(xtos(&var))
   modi_ope->(dbunlock())
   modi_ope->(dbcommit())
endif
return .t.

function tasapun()
local rta:= 0
local _mc_imp:= 0
local _mc_pun:= 0
local _ic_pun:= 0
_mc_imp:= (1/cuotas)+tasaint
_mc_pun:= _mc_imp*(1-mae_oper->descpunt/100)
_ic_pun:= _mc_pun-(1/cuotas)
rta:= _ic_pun
return rta

function whtp()
local scr:= savescreen()
local tp:= tasapun()
local xr:= row()
local xc:= col()
local _mc_imp:= 0
local _mc_pun:= 0
local _ic_pun:= 0

@ xr,xc get tp picture "99.999999999"
read
if lastkey()==13
    _mc_pun:= (1/cuotas)+tp
    _mc_imp:= _mc_pun/(1-mae_oper->descpunt/100)
    _ic_imp:= _mc_imp-(1/cuotas)
    if str(_ic_imp,12,9)<>str(mae_tas->tasaint,12,9)
	//cambiar la tasa
	_xtasaant:= mae_tas->tasaint
	mae_tas->(nrlock())
	mae_tas->tasaint:= _ic_imp
	mae_tas->(dbunlock())
	mae_tas->(dbcommit())
        modi_tas->(ndbAppend())
        modi_tas->tipo   := "M"
        modi_tas->codop  := mae_tas->codop
        modi_tas->cuotas := mae_tas->cuotas
        modi_tas->tasaant:= _xtasaant
        modi_tas->tasanue:= mae_tas->tasaint
        modi_tas->userid := n_UserId()
        modi_tas->fecha  := myDate()
        modi_tas->hora   := time()
        modi_tas->(dbunLock())
        modi_tas->(dbCommit())
    endif
endif
restore screen from scr
return .f.

function tasapunvip()
local rta:= 0
local _mc_imp:= 0
local _mc_pun:= 0
local _ic_pun:= 0
_mc_imp:= (1/cuotas)+tasaint
_mc_pun:= _mc_imp*(1-mae_oper->descpuntvp/100)
_ic_pun:= _mc_pun-(1/cuotas)
rta:= _ic_pun
return rta

function whtpvip()
local scr:= savescreen()
local tp:= tasapunvip()
local xr:= row()
local xc:= col()
local _mc_imp:= 0
local _mc_pun:= 0
local _ic_pun:= 0

@ xr,xc get tp picture "99.999999999"
read
if lastkey()==13
    _mc_pun:= (1/cuotas)+tp
    _mc_imp:= _mc_pun/(1-mae_oper->descpuntvp/100)
    _ic_imp:= _mc_imp-(1/cuotas)
    if str(_ic_imp,12,9)<>str(mae_tas->tasaint,12,9)
	//cambiar la tasa
	_xtasaant:= mae_tas->tasaint
	mae_tas->(nrlock())
	mae_tas->tasaint:= _ic_imp
	mae_tas->(dbunlock())
	mae_tas->(dbcommit())
        modi_tas->(ndbAppend())
        modi_tas->tipo   := "M"
        modi_tas->codop  := mae_tas->codop
        modi_tas->cuotas := mae_tas->cuotas
        modi_tas->tasaant:= _xtasaant
        modi_tas->tasanue:= mae_tas->tasaint
        modi_tas->userid := n_UserId()
        modi_tas->fecha  := myDate()
        modi_tas->hora   := time()
        modi_tas->(dbunLock())
        modi_tas->(dbCommit())
    endif
endif
restore screen from scr
return .f.


********************
Function tasas(x)
Local aDatos:= {}, aIndices:= {}

xtasaAnt:= 0
xcomision:= 0
xCuotas:= 0
xcargos:= 0

aAdd(aDatos,{"CUOTAS"      ,"V","CUOTAS"     ,"99"       ,".F.      " ,".T.       "  ,Nil   })
aAdd(aDatos,{"TASA"        ,"M","TASAINT"    ,"99.999999999"  ,"whentasa()","valitasa()"  ,Nil   })
if mae_oper->descpunt<>0
   aAdd(aDatos,{"TASA PUNT"        ,"F","TASAPUN()"  ,"99.999999999"  ,"whtp()",".F."  ,Nil   })
endif
if mae_oper->descpuntvp<>0
   aAdd(aDatos,{"TASA PUNT VIP"    ,"F","TASAPUNVIP()"  ,"99.999999999"  ,"whtpvip()",".F."  ,Nil   })
endif
if mae_oper->comercio
   aAdd(aDatos,{"COMISION"    ,"M","COMISION"   ,"99.999999999"  ,"whencomi()","valicomi()"  ,Nil   })
endif
aAdd(aDatos,{"CARGOS"        ,"M","CARGOS"    ,"99.99"  ,"whencargo()","valicargo()"  ,Nil   })

aAdd(aIndices,{"CUOTAS:",mae_tas->(indexcount())+1,'',.t.,.t.})

mae_tas->(abmTabla(,,,,aDatos,0,{|| bajaTasa(),.t.},aIndices,{|oB| Alta_Tasas(oB)},{1,x,"CODOP=='"+x+"'",".t.","STR(CUOTAS)"}))

Return nil

Function WhenTasa()
xtasaant:= tasaint
return .t.

Function WhenCargo()
   xcargos:= cargos
   return .t.
   
Function WhenComi()
xcomision:= comision
return .t.

function BajaTasa()
   modi_tas->(ndbAppend())
   modi_tas->tipo   := "B"
   modi_tas->codop  := mae_tas->codop
   modi_tas->cuotas := mae_tas->cuotas
   modi_tas->tasaant:= mae_tas->tasaint
   modi_tas->tasanue:= 0
   modi_tas->comiant:= mae_tas->comision
   modi_tas->cominue:= 0
   modi_tas->userid := n_UserId()
   modi_tas->fecha  := myDate()
   modi_tas->hora   := time()
   modi_tas->(dbunLock())
   modi_tas->(dbCommit())
return .t.

Function ValiCargo()
   if cargos <> xcargos
      //cambio de tasa
      modi_tas->(ndbAppend())
      modi_tas->tipo   := "M"
      modi_tas->codop  := mae_tas->codop
      modi_tas->cuotas := mae_tas->cuotas
      modi_tas->cargosant:= xcargos
      modi_tas->cargosnue:= mae_tas->cargos
      modi_tas->userid := n_UserId()
      modi_tas->fecha  := myDate()
      modi_tas->hora   := time()
      modi_tas->(dbunLock())
      modi_tas->(dbCommit())
   endif
   return .t.
   

Function ValiTasa()
if tasaint <> xtasaant
   //cambio de tasa
   modi_tas->(ndbAppend())
   modi_tas->tipo   := "M"
   modi_tas->codop  := mae_tas->codop
   modi_tas->cuotas := mae_tas->cuotas
   modi_tas->tasaant:= xtasaant
   modi_tas->tasanue:= mae_tas->tasaint
   modi_tas->userid := n_UserId()
   modi_tas->fecha  := myDate()
   modi_tas->hora   := time()
   modi_tas->(dbunLock())
   modi_tas->(dbCommit())
endif
return .t.

Function ValiComi()
if comision <> xcomision
   //cambio de tasa
   modi_tas->(ndbAppend())
   modi_tas->tipo   := "M"
   modi_tas->codop  := mae_tas->codop
   modi_tas->cuotas := mae_tas->cuotas
   modi_tas->comiant:= xcomision
   modi_tas->cominue:= mae_tas->comision
   modi_tas->userid := n_UserId()
   modi_tas->fecha  := myDate()
   modi_tas->hora   := time()
   modi_tas->(dbunLock())
   modi_tas->(dbCommit())
endif
return .t.

*********************
Function Alta_Tasas(oB)
local oc,scr:=SaveScreen(),;
      alta:= Confirm("CONFIRMA ALTA:",{"SI","NO"})==1,;
      ctas:= 0, tasa:= 0,comi:= 0
if alta
   nRecu(10,10,18,55)
   oc:= setCursor(1)
   @ 12,11 Say "CODIGO: "+mae_oper->(codop+'-'+descrip) Color nGetColor(6)
   @ 14,11 Say "CUOTAS:" Color nGetColor(6) Get CTAS Picture "99" valid !mae_tas->(dbseek(mae_oper->codop+str(cuotas,2),.f.))
   @ 16,11 Say "TASA..:" Color nGetColor(6) Get TASA Picture "99.9999" valid tasa>=0
   if mae_oper->comercio
      @ 17,11 Say "COMIS.:" Color nGetColor(6) Get COMI Picture "99.9999" valid Comi>=0
   endif
   Read
   setCursor(oc)
   if lastkey()!=27 .and. Confirm("CONFIRMA:",{"SI","NO"})==1
      mae_tas->(nDBAppend())
      replace mae_tas->userid   with n_UserId()
      replace mae_tas->CodOp    with mae_oper->codop
      replace mae_tas->cuotas   with ctas
      replace mae_tas->tasaint  with tasa
      replace mae_tas->comision with comi
      modi_tas->(ndbAppend())
      modi_tas->tipo   := "A"
      modi_tas->codop  := mae_tas->codop
      modi_tas->cuotas := ctas
      modi_tas->tasaant:= 0
      modi_tas->tasanue:= tasa
      modi_tas->comiant:= 0
      modi_tas->cominue:= comi
      modi_tas->userid := n_UserId()
      modi_tas->fecha  := myDate()
      modi_tas->hora   := time()
      modi_tas->(dbunLock())
      modi_tas->(dbCommit())
      mae_tas->(ndbunlock())
      mae_tas->(dbCommit())
   endif
endif
Restore Screen From Scr
Return .f.

********************
Function cargot(x)
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CAPITAL;HASTA"     ,"M","CAPHASTA"      ,"9999999.99"       ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"CARGO"             ,"M","CARGO"         ,"9999999.99"       ,".T.",".T."  ,Nil   })

aAdd(aIndices,{"CAPITAL:",gasotor->(indexcount())+1,'',.t.,.t.})

gasotor->(abmTabla(,,,,aDatos,0,,aIndices,{|oB| Alta_Gasto(oB)},{1,x,"CODOP=='"+x+"'",".t.","STR(CAPHASTA)"}))

Return nil

Function Alta_Gasto(oB)
local oc,scr:=SaveScreen(),;
      alta:= Confirm("CONFIRMA ALTA:",{"SI","NO"})==1,;
      cap:= 0, car:= 0
if alta
   nRecu(10,10,18,55)
   oc:= setCursor(1)
   @ 12,11 Say " CODIGO: "+mae_oper->(codop+'-'+descrip) Color nGetColor(6)
   @ 14,11 Say "CAPITAL:" Color nGetColor(6) Get Cap Picture "9999999.99" valid !gasotor->(dbseek(mae_oper->codop+str(cap,10,2),.f.))
   @ 16,11 Say "  CARGO:" Color nGetColor(6) Get Car Picture "9999999.99" valid car>=0
   Read
   setCursor(oc)
   if lastkey()!=27 .and. Confirm("CONFIRMA:",{"SI","NO"})==1
      gasotor->(nDBAppend())
      replace gasotor->CodOp with mae_oper->codop
      replace gasotor->Caphasta   with cap
      replace gasotor->Cargo      with car
      gasotor->(ndbunlock())
      gasotor->(dbCommit())
   endif
endif
Restore Screen From Scr
Return .f.



********************
Function taspun(x)
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CUOTA"       ,"M","CUOTA"      ,"99"       ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"%"           ,"M","PORCENT"    ,"99.9999"  ,".T.",".T."  ,Nil   })

aAdd(aIndices,{"CUOTAS:",descpunt->(indexcount())+1,'',.t.,.t.})

descpunt->(abmTabla(,,,,aDatos,0,,aIndices,{|oB| Alta_Desc(oB)},{1,x,"CODOPER=='"+x+"'",".t.","STR(CUOTA)"}))

Return nil

Function Alta_Desc(oB)
local oc,scr:=SaveScreen(),;
      alta:= Confirm("CONFIRMA ALTA:",{"SI","NO"})==1,;
      ctas:= 0, tasa:= 0
if alta
   nRecu(10,10,18,55)
   oc:= setCursor(1)
   @ 12,11 Say "CODIGO: "+mae_oper->(codop+'-'+descrip) Color nGetColor(6)
   @ 14,11 Say "CUOTA:" Color nGetColor(6) Get CTAS Picture "99" valid !descpunt->(dbseek(mae_oper->codop+str(ctas,2),.f.))
   @ 16,11 Say "PORCENTAJE:" Color nGetColor(6) Get TASA Picture "99.9999" valid tasa>0
   Read
   setCursor(oc)
   if lastkey()!=27 .and. Confirm("CONFIRMA:",{"SI","NO"})==1
      descpunt->(nDBAppend())
      replace descpunt->CodOper with mae_oper->codop
      replace descpunt->cuota   with ctas
      replace descpunt->porcent with tasa
      descpunt->(ndbunlock())
      descpunt->(dbCommit())
   endif
endif
Restore Screen From Scr
Return .f.



*****************************
Procedure ABM_Feriados()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"FECHA"      ,"M","FECHA"  ,"",".T.",".T.",Nil   })

aAdd(aIndices,{"FECHA:",1,'',.t.,.t.})

feriado->(abmTabla(,,,,aDatos,0,,aIndices))

Return

Procedure ABM_Motivos()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"     ,"M","MOTIVO" ,"99",".T.",".T.",Nil   })
aAdd(aDatos,{"DESCRIPCION","M","DESCRIP","@!",".T.",".T.",Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

motivos->(abmTabla(,,,,aDatos,2,,aIndices))

Return

Procedure ABM_MotGast()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"     ,"M","CODIGO" ,"99",".T.",".T.",Nil   })
aAdd(aDatos,{"DESCRIPCION","M","DESCRIP","@!",".T.",".T.",Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

mot_gast->(abmTabla(,,,,aDatos,2,,aIndices))

Return

Function VerHist(x)
Local scr:= SaveScreen(),hoja:= 1
startprn(,,10)
tarjHist->(ordSetFocus(2))
tarjhist->(cmpReturn(x,,2,.f.))
while tarjhist->(!eof()) .and. tarjhist->dni==x
   if hoja==1 .or. prow()>(ObtUltLin()-6)
      if hoja>1
         eject
      endif
      ? nExpande("HISTORICO DE TARJETAS DE CREDITO")
      ?
      ? "TITULAR..:",tarjhist->TITULAR,nomcli(tarjhist->TITULAR)
      ?
      ? "ADICIONAL:",tarjhist->DNI    ,nomcli(tarjhist->DNI)
      ?
      ? "EMISION:",myDate(),"                          HOJA:",str(hoja,3)
      setComp(.T.)
      ? Replicate("-",132)
      ? "  FECHA  HORA   TARJETA ANTERIOR     TARJETA NUEVA          MOTIVO                    OBSERVACIONES             PROV/DEF.   RECUPERADA  BOLETIN"
      ? Replicate("-",132)
      SetComp(.f.)
      hoja++
   endif
   SetComp(.t.)
   ? tarjhist->FECHA,;
     tarjhist->HORA,;
     tarjhist->NTARJVIE,;
     tarjhist->NTARJNUE,;
     motivos(tarjhist->motivo),;
     tarjhist->OBSERV,;
     if(tarjhist->PROVIS, "PROVISORIA","DEFINITIVA"),;
     if(tarjhist->ANULADA," RECUPERADA  ","SIN RECUPERAR"),;
     tarjhist->FBOLETIN
   SetComp(.f.)
   tarjhist->(dbskip())
enddo
eject
endprn()
tarjHist->(ordSetFocus(1))
Restore Screen From Scr
Return nil

********************
Function Recupera(x)
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"TARJETA;ANTERIOR"    ,"V","NTARJVIE"            ,"@!"                 ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"FECHA"               ,"V","FECHA"               ,"@!"                 ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"HORA"                ,"V","NToT(HORA)"          ,"@!"                 ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"RECUPERACION"        ,"F","IF(ANULADA,'v',' ')" ,"!"                  ,"recup(ANULADA)",".T."  ,Nil   })
aAdd(aDatos,{"MOTIVO"              ,"V","MOTIVOS(motivo)"     ,"@!"                 ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"OBSERVACIONES"       ,"M","OBSERV"              ,"@!"                 ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"TITULAR"             ,"M","TITULAR"             ,"99999999"           ,".F.",".T."  ,Nil   })

aAdd(aIndices,{"TARJETA:",tarjhist->(indexcount()),'',.t.,.t.})

tarjhist->(abmTabla(,,,,aDatos,1,{|| .F.},aIndices,{|| .F.},{2,Str(x,8),"tarjHist->dni=="+AllTrim(Str(x,8)),"!anulada","nTarjVie"}))

Return nil

********************
Function Motivos(x)
Return motivos->(cmpreturn(x,{|| descrip },1,.f.))

********************
Function Recup(x)
nRlock()
Replace ANULADA with !ANULADA
ndbunlock()
dbCommit()
Return Nil


************************************************************
Function vGetTarjeta(xtitular,xadicional,modo)
local str:= '',dniaux:= 0,adic:= 1,xInc:= 0
local xx:= 1
if empty(xadicional)
   dniaux:=xtitular
else
   dniaux:=xadicional
endif
if tarjetas->(cmpreturn(dniaux,,1,.f.))
   str:= tarjetas->ntarj
else
   tarjetas->(cmpreturn(xtitular,,2,.f.))
   tarjetas->(ordSetFocus(2))
   while tarjetas->(!eof()) .and. tarjetas->titular==xtitular
      adic++
      tarjetas->(dbSkip())
   enddo
   tarjetas->(ordSetFocus(1))
   str:= if(val(GetEnv('SUC'))==1,'02','03')+'-0000-'+StrTran(Str(xtitular,8),' ','0')+'-'+StrTran(Str(adic,2),' ','0')
endif
if modo=='P'
   if val(getenv("SUC"))==1
      str:= left(str,3)+StrTran(Str(ActRecurso(5),4),' ','0')+SubStr(str,pos('-',str,2))
   else
      str:= left(str,3)+StrTran(Str(ActRecurso(32),4),' ','0')+SubStr(str,pos('-',str,2))
   endif
else
   copias:= 0
   xInc:= 0
   tarjhist->(cmpreturn(dniaux,,2,.f.))
   tarjhist->(ordSetFocus(2))
   while tarjhist->(!eof()) .and. tarjhist->dni==dniaux
      if !tarjhist->provis
         if val(subStr(tarjhist->nTarjVie,4,2))>copias
            copias:=val(subStr(tarjhist->nTarjVie,4,2))
         endif
         if motivos->(cmpReturn(tarjHist->motivo,,1,.f.)) .and. motivos->cambionum
            xInc:= 1
         else
            xInc:= 0
         endif
         if motivos->motivo==5 //significa que estuvo en extrajudicial
            copias:= 50
            xInc:= 0
            exit
         endif
      endif
      tarjhist->(dbSkip())
   enddo
   tarjhist->(ordSetFocus(1))
   str:= left(str,3)+StrTran(Str(copias+xInc,2),' ','0')+SubStr(str,pos('-',str,2))
endif
Return str //string de 19


**************************
Procedure ABM_Cierres()

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"A�O"                 ,"V","ANO"            ,"9999"      ,".F.","RANGOS(ANO,YEAR(myDate()))"                                            ,"Nuevo_Ano()"})
aAdd(aDatos,{"MES"                 ,"V","MES"            ,"99"        ,".F.","RANGOS(MES,1,12)"                                                    ,"Nuevo_Mes()"})
aAdd(aDatos,{"CIERRE"              ,"M","FECCIERRE"      ,""          ,".T.","RANGOS(FECCIERRE,ATOD({01,MES,ANO}),LSTDAY(ATOD({01,MES,ANO})))" ,Nil          })
aAdd(aDatos,{"VENCIMIENTO"         ,"M","FECVENC"        ,""          ,".T.","RANGOS(FECVENC  ,LSTDAY(ATOD({01,MES,ANO}))+1,LSTDAY(LSTDAY(ATOD({01,MES,ANO}))+1))"     ,Nil          })
aAdd(aDatos,{"PAGO MINIMO"         ,"M","PAGOMIN"        ,"99999.9999",".T.","RANGOS(PAGOMIN,5,100)"     ,Nil          })

aAdd(aIndices,{"PERIODO:",1,'',.t.,.t.})

if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if Autorizado({"EXTRASUP"})
aAdd(aDatos,{"TEM        "         ,"M","TEM"            ,"999.9999"  ,"!cerrado",".T."     ,Nil          })
endif
cierres->(abmTabla(,,,,aDatos,2,,aIndices))

Return

***************
Function Nuevo_ano()
local rta,rn
if lastrec()>0
   rn:= cierres->(recno())
   cierres->(dbGoBottom())
   rta:= cierres->ano
   if cierres->mes==12
      rta++
   endif
   cierres->(dbGoTo(rn))
else
   rta:= year(myDate())
endif
return rta

***************
Function Nuevo_mes()
local rta,rn
if lastrec()>0
   rn:= cierres->(recno())
   cierres->(dbGoBottom())
   rta:= cierres->mes+1
   if rta>12
      rta:=1
   endif
   cierres->(dbGoTo(rn))
else
   rta:= month(myDate())
endif
return rta

***************

Function ABM_Servicio()

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO"               ,"M","CODIGO"         ,"99999"     ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"DENOMINACION"         ,"M","DESCRIP"        ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;PAGAR 1"    ,"M","IMPORTE1"       ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;PAGAR 2"    ,"M","IMPORTE2"       ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;PAGAR 3"    ,"M","IMPORTE3"       ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;PAGAR 4"    ,"M","IMPORTE4"       ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;PAGAR 5"    ,"M","IMPORTE5"       ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;PAGAR 6"    ,"M","IMPORTE6"       ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;PAGAR 7"    ,"M","IMPORTE7"       ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;PAGAR 8"    ,"M","IMPORTE8"       ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;PAGAR 9"    ,"M","IMPORTE9"       ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;PAGAR 10"   ,"M","IMPORTE10"      ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;ACOBRAR 1"  ,"M","COBRO1"         ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;ACOBRAR 2"  ,"M","COBRO2"         ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;ACOBRAR 3"  ,"M","COBRO3"         ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;ACOBRAR 4"  ,"M","COBRO4"         ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;ACOBRAR 5"  ,"M","COBRO5"         ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;ACOBRAR 6"  ,"M","COBRO6"         ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;ACOBRAR 7"  ,"M","COBRO7"         ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;ACOBRAR 8"  ,"M","COBRO8"         ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;ACOBRAR 9"  ,"M","COBRO9"         ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE A;ACOBRAR 10" ,"M","COBRO10"        ,"9999999.99",".T.",".T."               ,Nil   })

aAdd(aIndices,{"DESCRIPCION:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:"     ,1,'',.t.,.t.})

Servicio->(AbmTabla(,,,,aDatos,2,,aIndices))
Return


Function ABM_Boletin()
local scr:=savescreen()
Local aDatos:= {}, aIndices:= {}
Local campos:={},descris:={},indices:={}
local control:={"wboalta()","vboalta()",".T.   ","vbobaja()"}
private oldmot,oldnmot

if !n_Login()
      rest scre from scr
      Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      rest scre from scr
      Return
endif
@5,1 to 5,78
Say(" "+n_WhoAmi()+" ",5,7)

sn:= "SN "

aAdd(campos,'{"NTARJ"          ,"M"  ,".f.",".f."}')
aAdd(campos,'{"FECHA"          ,"M"  ,".f.",".F."}')
aAdd(campos,'{"CODIGO"         ,"M"  ,"wNmotivo(CODIGO)","vNmotivo(CODIGO)"}')
aAdd(campos,'{"MOTIVO"         ,"M"  ,"wmotivo(motivo)","!empty(motivo).and.vmotivo(motivo)"}')
aAdd(campos,'{"TITULAR"        ,"M"  ,".F.",".F."}')
aAdd(campos,'{"NomCli(TITULAR)","M"  ,".F.",".F."}')
aAdd(campos,'{"Imprime"        ,"M"  ,".t.","Imprime$sn"}')

aAdd(descris,'{"NUM. TARJETA"   ,""    , ""}')
aAdd(descris,'{"FECHA"          ,"",""                 }')
aAdd(descris,'{"CODIGO"         ,""    , "99"               }')
aAdd(descris,'{"MOTIVO"         ,""    , "@!"               }')
aAdd(descris,'{"DOCUMENTO"      ,""    , "99999999"         }')
aAdd(descris,'{"NOMBRE TITULAR" ,""    , "@S25"             }')
aAdd(descris,'{"IMPRIME"        ,""    , "!"                }')

aAdd(Indices,'{"DOCUMENTO  ",   "BOLETIN1"  ,.F.,.F.,"2"}')
aAdd(Indices,'{"NUM.TARJETA ",  "BOLETIN2"  ,.F.,.F.,"1"}')

// Cajas(3,10,6,69)
aKey:= {{"F6","DNI",K_F6,"BUSCARDNI()"}}
aKey:= {{"F7","BORRA",K_F7,"borrabole()"}}
boletin->(AbmInSitu(Campos,Descris,Indices,Control,6,1,22,MaxCol()-1,,,,aKey))
boletin->(dbcommit())
Restore Screen From scr
Return

Procedure borrabole(xdni)
local getlist:= {}
local scr:= saveScreen()
local ndni:= boletin->titular
local rn:= boletin->(recno())
local or:= boletin->(indexord())
local aStr:= {}
local aRec:= {}
While .t.
   rn:= boletin->(recno())
   aStr:= {}
   aRec:= {}
   nRecu(5,5,8,70)
   if xdni==nil
      @ 6,6 Say "DNI:" get nDni Picture "99999999" Valid AyuCli(@ndni) // .and. CtrlDni(ndni,.f.)
      Read
      if lastkey()==27
         exit
      endif
   else
      nDNI:= xdni
      @ 6,6 Say "DNI: "+str(nDni,8)
      ayucli(@ndni)
   endif
   @ 6,30 Say mae_cli->nombre
   boletin->(dbSetOrder(2))
   if !boletin->(cmpreturn(ndni,,2,.f.))
      error("NO ESTA EN BOLETIN")
      boletin->(dbgoto(rn))
   else
      if caj_tarj->(dbSeek(ndni,.f.))
         ERROR("LA CUENTA ESTA EN DEP.LEGALES","REACTIVAR PRIMERO")
      else
         while boletin->(!Eof() .and. titular==ndni)
            boletin->(aAdd(aStr,ntarj+"�"+str(codigo)+"�"+motivo))
            boletin->(aAdd(aRec,recno()))
            boletin->(dbSkip())
         enddo
         aSel:= nPickLst(aStr,9,6)
         if len(aSel)==0
            error("NO MARCO NINGUN REGISTRO")
         else
            for i:= 1 to len(aSel)
                boletin->(dbGoto(aRec[aSel[i]]))
                boletin->(nrlock())
                modibole->(ndbappend())
                replace modibole->Fecmod with myDate(),modibole->horamod with left(time(),5),;
                        modibole->UserId with n_UserId(),modibole->Operacion with "B",;
                        modibole->ntarj with boletin->ntarj,modibole->VieMotiv with boletin->motivo,;
                        modibole->VieFec with boletin->fecha,;
                        modibole->VieNMotiv with boletin->codigo
                modibole->(ndbunlock())
                modibole->(dbcommit())
                replace boletin->userid with n_UserID()
                boletin->(dbDelete())
            endfor
         endif
      endif	 
      boletin->(dbSeek(ndni,.t.))
   endif
   if xdni<>nil
      exit
   endif
enddo
boletin->(dbsetorder(or))
restore Screen from scr
Return

Function buscardni()
local getlist:= {}
local scr:= saveScreen()
local ndni:= 0
local rn:= boletin->(recno())
local or:= boletin->(indexord())
nRecu(5,5,8,70)
@ 6,6 Say "DNI:" get nDni Picture "99999999" Valid AyuCli(@ndni) // .and. CtrlDni(ndni,.f.)
Read
if ndni<>0
   if !boletin->(cmpreturn(ndni,,2,.f.))
      error("NO ESTA EN BOLETIN")
      boletin->(dbgoto(rn))
   endif
endif
boletin->(dbsetorder(or))
restore Screen from scr
Return

Function wbofec(fec)
// registrar fecha anterior y UserID
modibole->(ndbappend())
replace modibole->Fecmod with myDate(),modibole->horamod with left(time(),5),;
        modibole->UserId with n_UserId(),modibole->Operacion with "M",;
        modibole->ntarj with boletin->ntarj,modibole->VieFec with fec,;
        modibole->NueFec with myDate(),modibole->Viemotiv with boletin->motivo
modibole->(ndbunlock())
modibole->(dbcommit())
// Efectuar la modificacion
replace boletin->fecha with myDate(),userid with n_UserID()
return .f.

Function wmotivo(mot)
oldmot:=mot
return .t.

Function wNmotivo(mot)
oldnmot:=mot
return .t.

Function vmotivo(nuemot)
// registrar motivo anterior y UserID
if nuemot!=oldmot
   modibole->(ndbappend())
   replace modibole->Fecmod with myDate(),modibole->horamod with left(time(),5),;
           modibole->UserId with n_UserId(),modibole->Operacion with "M",;
           modibole->ntarj with boletin->ntarj,modibole->VieMotiv with oldmot,;
           modibole->NueMotiv with nuemot,modibole->viefec with boletin->fecha
   modibole->(ndbunlock())
   modibole->(dbcommit())
   // Efectuar la modificacion
   replace boletin->userid with n_UserID()
   replace boletin->fecha with myDate()
endif
return .t.

Function vNmotivo(nuemot)
// registrar motivo anterior y UserID
if !ayudamot(nuemot)
   return .f.
else
   if nuemot!=oldNmot
      modibole->(ndbappend())
      replace modibole->Fecmod with myDate(),modibole->horamod with left(time(),5),;
              modibole->UserId with n_UserId(),modibole->Operacion with "M",;
              modibole->ntarj with boletin->ntarj,modibole->VieNMotiv with oldNmot,;
              modibole->NueNMotiv with nuemot,modibole->viefec with boletin->fecha
      modibole->(ndbunlock())
      modibole->(dbcommit())
      // Efectuar la modificacion
      replace boletin->userid with n_UserID()
      if empty(boletin->fecha) .or. oldNMot<>0
         replace boletin->fecha with myDate()
      endif
   endif
   return .t.
endif

Function VboBaja()
// registrar datos tarjeta y UserID
modibole->(ndbappend())
replace modibole->Fecmod with myDate(),modibole->horamod with left(time(),5),;
        modibole->UserId with n_UserId(),modibole->Operacion with "B",;
        modibole->ntarj with boletin->ntarj,modibole->VieMotiv with boletin->motivo,;
        modibole->VieFec with boletin->fecha,;
        modibole->VieNMotiv with boletin->codigo
modibole->(ndbunlock())
modibole->(dbcommit())
// Efectuar la modificacion
rst=boletin->(rlock())
if rst
   replace boletin->userid with n_UserID()
   boletin->(ndbunlock())
 else
   replace boletin->userid with n_UserID()
endif
return .t.


Function WboAlta(xdni)
local scr:=savescreen(),getlist:={}
cajas(10,10,19,78)
do while .t.
   nntarj:=space(19)
   ndni:=0
   mtv:=space(7)
   ntv:= 0
   set cursor on
   @13,12 SAY "Tarjeta Nro:" color ngetcolor(6)
   if xdni==nil
      @11,12 say "D.N.I.:" get ndni picture "99999999"
      read
      if lastkey()=27
         exit
      endif
   else
      ndni:= xdni
      @11,12 say "D.N.I.: "+str(ndni,8)
   endif
   if !Eval({|| xx:= ayuTarj(@nDNI,@NNTarj), If(xx,Say(mae_cli->nombre,11,32),Say(space(40),11,32)), If(xx,Say(tarjetas->ntarj,13,25),Say(space(20),13,25)),xx})
      if xdni==nil
         loop
      else
         exit
      endif
   Endif
   if boletin->(CmpReturn(nntarj,,1))
       error("La tarjeta ya est� en bolet�n")
       if xdni==nil
          loop
       else
          exit
       endif
   endif
   @15,12 say "Fecha: "+dtoc(myDate()) color ngetcolor(6)
   @17,12 say "Motivo:" color ngetcolor(6) get ntv  picture "99" valid ayudamot(ntv)
   @18,12 say "Observ:" color ngetcolor(6) get mtv  picture "@!" valid !empty(mtv) when {|| mtv:= left(mot_bole->descrip,7),.t.}
   read
   if lastkey()=27
      exit
   endif
   // registrar datos tarjeta y UserID
   modibole->(ndbappend())
   replace modibole->Fecmod with myDate(),modibole->horamod with left(time(),5),;
        modibole->UserId with n_UserId(),modibole->Operacion with "A",;
        modibole->ntarj with nntarj,modibole->NueMotiv with mtv,;
        modibole->NueNMotiv with ntv,;
        modibole->NueFec with myDate()
   modibole->(ndbunlock())
   modibole->(dbcommit())
   // Efectuar el alta
   tarjetas->(cmpreturn(ndni,,1,.f.))
   rst=boletin->(rlock())
   rnum=boletin->(recno())
   boletin->(ndbappend())
   replace boletin->Fecha with myDate()
   replace boletin->UserId with n_UserId()
   replace boletin->ntarj with nntarj
   replace boletin->motivo with mtv
   replace boletin->titular with tarjetas->titular
   replace boletin->codigo with ntv
   if right(boletin->ntarj,2)=="PR"
      replace boletin->imprime with "N"
   endif
   boletin->(ndbunlock())
   boletin->(dbcommit())
   boletin->(dbgoto(rnum))
   if !rst
       boletin->(nrlock())
   endif
   if xdni<>nil
      Error("TARJETA"+nntarj,"EN BOLETIN")
      KEYBOARD CHR(27)
      exit
   endif
enddo
set cursor off
rest scree from scr
return .f.

Function VboAlta()
RETURN .T.


Function Tar_Nue2()
local scr:= saveScreen(),xdni:= 0,xNombre:= Space(28),op,xTitular:= 0
While .t.
   xdni:= 0
   xNombre:= Space(28)
   xTarjeta:= Space(17)
   xTitular:= 0
   xVenc:= ctod('')
   nRecu(10,10,17,70)
   @ 12,12 Say "DNI (0 -> ayuda)..:" color nGetColor(6) get xdni picture "99999999" valid {|| ayucli(@xdni), ctrldni(xdni,.f.), ok:= Carga_Datos(xdni,@xTarjeta,@xNombre,@xVenc,@xTitular) ,ok}
   @ 13,12 Say "TITULAR...........:" color nGetColor(6) get xTitular picture "99999999" when xTitular>0 valid {|| ok:= ayucli(@xtitular), ok:= if(ok,ctrldni(xtitular,.f.),ok), ok}
   @ 14,12 Say "NOMBRE DEL USUARIO:" color nGetColor(6) get xNombre Picture "@!" valid !Empty(xNombre)
   @ 15,12 Say "TARJETA ..........:" color nGetColor(6) get xTarjeta Picture "@!" valid valinumTarj(xTarjeta,xdni,xTitular)
   @ 16,12 Say "VENCIMIENTO.......:" color nGetColor(6) get xVenc Valid xVenc>myDate()
   read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma operaci�n",{"Si","No"})==1
      plastico->(cmpReturn(Str(xdni,8)+dtos(myDate()-dow(myDate())+2),,2,.t.))
      if plastico->titular==xdni .and. rangos(plastico->fecha,myDate()-dow(myDate())+2,myDate()-dow(myDate())+8)
         //persona ya fue cargada
         if plastico->norden>0
            error("persona ya enviada.")
            loop
         endif
         op:= confirm("persona ya fue enviada",{"Borra","Modifica"})
         if op==0
            loop
         endif
         plastico->(nrLock())
         if op==1
            plastico->(dbDelete())
            plastico->(ndbunlock())
            plastico->(dbCommit())
            Loop
         endif
      else
         plastico->(ndbAppend())
      endif
      replace plastico->fecha   with myDate()
      replace plastico->norden  with 0
      replace plastico->nombre  with xnombre
      replace plastico->tarjeta with xtarjeta
      replace plastico->vto     with xVenc
      replace plastico->titular with xDni
      plastico->(ndbunlock())
      plastico->(dbCommit())
   endif
endDo
Restore Screen From Scr
Return


Procedure ABM_Juzgados()

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"NRO"                 ,"M","NRO"            ,"9999"      ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"JUZGADO"             ,"M","JUZGADO"        ,"99"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"SECRETARIA"          ,"M","SECRETARIA"     ,"@!"        ,".T.",".T."               ,Nil   })

aAdd(aIndices,{"NRO:"   ,1,'',.t.,.t.})

if !n_Login()
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
SECRETAR->(abmTabla(,,,,aDatos,2,,aIndices))
Return

Procedure ABM_TListas()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO","M","LISTA" ,"99999",".T.",".T.",Nil   })
aAdd(aDatos,{"NOMBRE","M","DESCRIP","@!" ,".T.",".T.",Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

listas->(abmTabla(,,,,aDatos,,,aIndices))

Return
